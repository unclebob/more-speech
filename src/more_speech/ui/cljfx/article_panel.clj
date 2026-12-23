(ns more-speech.ui.cljfx.article-panel
  "cljfx implementation of the article panel.
   Shows selected event content and metadata with WebView rendering,
   context menus, reaction buttons, and history navigation.

   Migrated to the new architecture:
   - Ephemeral state lives in state/*ui-state under [:article]
   - Cross-component communication via events/dispatch!
   - Navigation via navigation/select-event!, navigation/go-back!,
     navigation/go-forward!
   - WebView lifecycle isolated in web-view-adapter
   - Async article loading uses the request-id guard pattern
     (state/begin-article-load! / state/commit-article-load!) to discard
     stale async results
   - Views are pure functions of the state maps passed in by the parent
     (main-window/root-view passes [:article]) — no state/DB/mem reads
     during render; event handlers may still read state at event-time"
  (:require
    [cljfx.api :as fx]
    [clojure.java.browse :as browse]
    [clojure.string :as string]
    [more-speech.bech32 :as bech32]
    [more-speech.config :refer [get-db]]
    [more-speech.config :as config]
    [more-speech.db.gateway :as gateway]
    [more-speech.logger.default :refer [log-pr]]
    [more-speech.mem :refer :all]
    [more-speech.nostr.contact-list :as contact-list]
    [more-speech.nostr.event-composers :as composers]
    [more-speech.nostr.events :as nostr-events]
    [more-speech.nostr.protocol :as protocol]
    [more-speech.nostr.util :as util]
    [more-speech.nostr.zaps :as zaps]
    [more-speech.ui.formatter-util :as formatter-util]
    [more-speech.ui.formatter-util :as f-util]
    [more-speech.ui.formatters :as formatters]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.ui.cljfx.events :as events]
    [more-speech.ui.cljfx.navigation :as navigation]
    [more-speech.ui.cljfx.web-view-adapter :as web-view]
    [more-speech.ui.cljfx.edit-window :as edit-window]
    [more-speech.ui.cljfx.user-info-interface :as user-info-interface])
  (:import (javafx.scene.control ContextMenu MenuItem)))

;; --- WebView ID ---

(def ^:private web-view-id :article-web-view)

;; --- HTML generation ---

(defn- make-html-document [style body]
  (str "<head>" style "</head>"
       "<body>" body "</body>"))

(defn make-article-html [event]
  (make-html-document
    config/editor-pane-stylesheet
    (formatters/reformat-article-into-html
      (formatters/replace-references event))))

;; --- Reaction helpers ---

(defn has-my-reaction? [event]
  (let [me (get-mem :pubkey)
        reactions (:reactions event)]
    (some #(= me (first %)) reactions)))

;; --- User profile lookup (decoupled from UI framework) ---

(defn- show-user-profile [id]
  "Open the user profile window via the interface namespace (implemented
   by more-speech.ui.cljfx.show-user-info). Only opens when the profile
   is cached in the DB."
  (user-info-interface/show-user-profile id))

;; --- Article data building (pure function) ---

(defn- trim-relay-name [url]
  (re-find config/relay-pattern url))

(defn- build-article-data
  "Pure function: compute all article display data from an event and its
   related DB records. Returns a map suitable for commit-article-load!.
   Does NOT request missing data from relays — that is a side effect
   handled by the :article/load event handler."
  [event selected-id]
  (let [author (:pubkey event)
        profile (gateway/get-profile (get-db) author)
        [root-id _ referent] (nostr-events/get-references event)
        replied-event (if (some? referent)
                        (gateway/get-event (get-db) referent)
                        nil)
        root-event-exists? (if (some? root-id)
                             (gateway/event-exists? (get-db) root-id)
                             nil)
        article-html (make-article-html event)
        zapped? (some? (:zaps event))
        reacted? (has-my-reaction? event)
        reactions-count (count (:reactions event))
        reply-to-id (when (some? replied-event) (:pubkey replied-event))
        reply-to-name (when reply-to-id (formatters/format-user-id reply-to-id 50))
        citing-text (cond
                      (nil? referent) ""
                      (nil? replied-event) "[]"
                      :else "[Citing]")
        citing-bold? (and (some? referent) (some? replied-event))
        root-text (cond
                    (nil? root-id) ""
                    (= root-id referent) ""
                    root-event-exists? "[Root]"
                    :else "[]")
        root-bold? (and (some? root-id) root-event-exists? (not= root-id referent))
        relays (or (:relays event) [])
        relays-summary (if (empty? relays)
                         ""
                         (format "%d %s"
                                 (count relays)
                                 (-> relays first trim-relay-name (f-util/abbreviate 40))))
        has-replies? (not (empty? (:references event)))
        avatar-url (:picture profile)]
    {:event event
     :event-id (:id event)
     :html article-html
     :author-name (formatters/format-user-id author 50)
     :author-id author
     :created-at (f-util/format-time (:created-at event))
     :subject (or (formatters/get-subject (:tags event)) "")
     :reactions-count reactions-count
     :reacted? reacted?
     :zapped? zapped?
     :id-abbrev (f-util/abbreviate (util/num32->hex-string (:id event)) 20)
     :reply-to-name (or reply-to-name "")
     :reply-to-id reply-to-id
     :citing-text citing-text
     :citing-id referent
     :citing-bold? citing-bold?
     :root-text root-text
     :root-id root-id
     :root-bold? root-bold?
     :relays-summary relays-summary
     :has-replies? has-replies?
     :avatar-url avatar-url
     ;; Data needed by the event handler for relay requests (not displayed)
     :_author author
     :_root-id root-id
     :_root-event-exists? root-event-exists?
     :_referent referent
     :_replied-event replied-event}))

;; --- Relay requests for missing data ---

(defn- request-missing-data!
  "Request profiles, contacts and missing referenced notes from relays.
   Only called when the article ID changes (new-id?)."
  [article-data]
  (let [author (:_author article-data)
        root-id (:_root-id article-data)
        root-event-exists? (:_root-event-exists? article-data)
        referent (:_referent article-data)
        replied-event (:_replied-event article-data)
        notes-to-request (remove nil? [(if root-event-exists? nil root-id)
                                       (if (some? replied-event) nil referent)])]
    (protocol/request-profiles-and-contacts-for [author])
    (when-not (empty? notes-to-request)
      (protocol/request-notes notes-to-request))))

;; --- Event handlers ---

;; Load an article by event-id. Uses the request-id guard pattern:
;; commit-article-load! only commits if the request-id still matches
;; (discarding stale async results from superseded selections).
;;
;; The request-id can be provided by the caller (e.g. navigation/select-event!
;; assigns it synchronously before dispatching). If not provided, one is
;; generated here.
;;
;; WebView content updates are declarative: commit-article-load! stores
;; :html-content in state, and the view passes it as :html to the WebView
;; adapter, which reloads only when the string changes.
(defmethod events/handle-event :article/load [{:keys [event-id request-id]}]
  (let [request-id (or request-id (state/begin-article-load!))]
    (future
      (try
        (let [event (gateway/get-event (get-db) event-id)]
          (if (some? event)
            (let [current-event-id (get-in (state/get-ui-state) [:article :data :event-id])
                  new-id? (not= current-event-id event-id)
                  article-data (build-article-data event event-id)
                  ;; Strip internal keys before committing to state
                  commit-data (dissoc article-data
                                      :_author :_root-id :_root-event-exists?
                                      :_referent :_replied-event)]
              ;; Request missing data from relays only on new ID
              (when new-id?
                (request-missing-data! article-data))
              ;; Commit (request-id guard discards stale results).
              ;; WebView updates flow declaratively from the committed state.
              (state/commit-article-load! request-id commit-data))
            ;; Event not yet arrived from relay — release the loading guard
            ;; so the 1s reload timer can retry once the event arrives.
            (state/fail-article-load! request-id)))
        (catch Exception e
          (log-pr 1 'article/load (.getMessage e))
          (state/fail-article-load! request-id))))))

;; Handle reaction button clicks (RZ-01). Dispatches the reaction
;; composition asynchronously and immediately marks the article as
;; reacted to prevent double-reacts.
(defmethod events/handle-event :article/react [{:keys [polarity]}]
  (let [article-data (get-in (state/get-ui-state) [:article :data])
        event (:event article-data)
        reacted? (:reacted? article-data)]
    (when (and event (not reacted?))
      (future
        (try
          (composers/compose-and-send-reaction-event event polarity)
          (catch Exception e
            (log-pr 1 'article/react (.getMessage e)))))
      ;; Blank both arrows immediately to prevent double-react
      (state/update-ui-state! assoc-in [:article :data :reacted?] true))))

;; --- Hyperlink handling (HL-01 to HL-07) ---

(defn- reload-current-article! []
  "Reload the current article HTML into the WebView. Used after
   hyperlink interception to reset the WebView location."
  (let [html (get-in (state/get-ui-state) [:article :html-content])]
    (when html
      (web-view/load-content! web-view-id html))))

(defn- get-user-id-from-subject [subject]
  (try
    (cond
      (.startsWith subject "@")
      (composers/find-user-id (subs subject 1))

      (or (.startsWith subject "npub1")
          (.startsWith subject "nprofile1"))
      (bech32/address->number subject)

      :else
      (let [petname-id (contact-list/get-pubkey-from-petname subject)]
        (if (some? petname-id)
          petname-id
          (gateway/get-id-from-username (get-db) subject))))
    (catch Exception _e
      nil)))

(defn- pop-up-name-menu [subject]
  "Handle ms-namereference:// links - resolve name and show popup or request profile."
  (let [id (get-user-id-from-subject subject)]
    (if (some? id)
      (let [profile (gateway/get-profile (get-db) id)]
        (if (some? profile)
          (show-user-profile id)
          (protocol/request-profiles-and-contacts-for [id])))
      (log-pr 1 'pop-up-name-menu 'unresolved subject))))

(defn- select-article!
  "Navigate to an event from within the article panel (hyperlinks,
   citing/root clicks, reply selection). Uses the shared navigation
   path so history, read-marking and article loading all stay in sync."
  [event-id]
  (let [tab-index (get-in (state/get-ui-state) [:navigation :selected-tab-index] 0)]
    (navigation/select-event! tab-index event-id)))

(defn- handle-ms-idreference [subject]
  (let [id (util/unhexify subject)]
    (protocol/request-note id)
    (protocol/request-profiles-and-contacts-for [id])
    (select-article! id)))

(defn- handle-ms-notereference [subject]
  (try
    (let [id (bech32/address->number subject)]
      (protocol/request-note id)
      (select-article! id))
    (catch Exception e
      (log-pr 1 'handle-ms-notereference (.getMessage e)))))

(defn- handle-ms-neventreference [subject]
  (try
    (let [tlv (bech32/address->tlv subject)
          hex-id (:special tlv)
          id (util/unhexify hex-id)]
      (protocol/request-note id)
      (select-article! id))
    (catch Exception e
      (log-pr 1 'handle-ms-neventreference (.getMessage e)))))

(defn- handle-location-change [new-val]
  "Handle WebView location changes for hyperlink interception."
  (when (and (some? new-val)
             (not (string/starts-with? new-val "data:"))
             (not (string/starts-with? new-val "about:"))
             (not (string/blank? new-val)))
    (let [[type subject] (string/split new-val #"://" 2)]
      (fx/on-fx-thread
        (try
          (cond
            (or (= type "http") (= type "https"))
            (do
              (browse/browse-url new-val)
              (reload-current-article!))

            (= type "ms-idreference")
            (do
              (handle-ms-idreference subject)
              (reload-current-article!))

            (= type "ms-notereference")
            (do
              (handle-ms-notereference subject)
              (reload-current-article!))

            (= type "ms-neventreference")
            (do
              (handle-ms-neventreference subject)
              (reload-current-article!))

            (= type "ms-namereference")
            (do
              (pop-up-name-menu subject)
              (reload-current-article!))

            :else
            (log-pr 1 'handle-location-change 'unknown-type type 'subject subject))
          (catch Exception e
            (log-pr 1 'handle-location-change (.getMessage e))))))))

;; --- Context menu helpers ---

(defn- show-context-menu [^javafx.scene.input.ContextMenuEvent e items]
  "Show a context menu at the event location with the given items.
   items is a sequence of {:text string :on-action fn} maps."
  (let [cm (ContextMenu.)]
    (doseq [{:keys [text on-action]} items]
      (let [mi (MenuItem. (str text))]
        (.setOnAction mi
                      (reify javafx.event.EventHandler
                        (handle [_ event] (on-action))))
        (.add (.getItems cm) mi)))
    (.show cm (.getSource e) (.getScreenX e) (.getScreenY e))))

(defn- copy-to-clipboard [text]
  (util/copy-to-clipboard text))

;; --- Popup menu builders (AP-01 to AP-07) ---
;; These read the current event from state, not from mem.

(defn- current-article-event []
  (get-in (state/get-ui-state) [:article :data :event]))

(defn- author-popup-items [author-id event]
  "AP-01: Author/reply-to name popup - Copy hex, Copy npub, Get info..., Zap author..."
  (let [hex-id (util/hexify author-id)
        npub (bech32/encode "npub" author-id)
        profile (gateway/get-profile (get-db) author-id)
        items [{:text (str "Copy " (f-util/abbreviate hex-id 10) "...")
                :on-action #(copy-to-clipboard hex-id)}
               {:text (str "Copy " (f-util/abbreviate npub 10) "...")
                :on-action #(copy-to-clipboard npub)}]]
    (cond-> items
      (some? profile)
      (conj {:text "Get info..."
             :on-action #(show-user-profile author-id)})

      (and (some? profile) (some? event))
      (conj {:text "Zap author..."
             :on-action #(zaps/zap-author event nil)}))))

(defn- id-popup-items [event-id]
  "AP-02: id label popup - Copy hex, Copy nostr:note..."
  (let [hex-id (util/hexify event-id)
        note-id (str "nostr:" (bech32/encode "note" event-id))]
    [{:text (str "Copy " (f-util/abbreviate hex-id 10) "...")
      :on-action #(copy-to-clipboard hex-id)}
     {:text (str "Copy " (f-util/abbreviate note-id 16) "...")
      :on-action #(copy-to-clipboard note-id)}]))

(defn- reactions-popup-items []
  "AP-03: Reactions▶ popup - list of reactions with formatted names."
  (let [event (current-article-event)
        reactions (:reactions event)]
    (map (fn [[id content]]
           (let [name (formatters/format-user-id id 50)]
             {:text (str content " " name)
              :on-action (fn [])}))
         reactions)))

(defn- mentions-popup-items []
  "AP-04: To: & CC:▶ popup - list of mentioned users from p-tags."
  (let [event (current-article-event)
        p-tags (nostr-events/get-tag event :p)
        hex-ids (map first p-tags)
        ids (map util/unhexify hex-ids)]
    (map (fn [id]
           {:text (formatters/format-user-id id 50)
            :on-action (fn [])})
         ids)))

(defn- relays-popup-items []
  "AP-05: Relays▶ popup - list of shortened relay URLs."
  (let [event (current-article-event)]
    (map (fn [url]
           {:text (or (trim-relay-name url) url)
            :on-action (fn [])})
         (:relays event))))

(defn- replies-popup-items []
  "AP-06: Replies▶ popup - navigable list of replies."
  (let [event (current-article-event)
        reply-ids (:references event)]
    (map (fn [id]
           (let [reply-event (gateway/get-event (get-db) id)
                 header (formatters/format-header reply-event :menu-item)]
             {:text header
              :on-action #(select-article! id)}))
         reply-ids)))

(defn- format-zap [[_lnurl zap]]
  (format "%s sats %d - %s"
          (formatter-util/format-time (:created-at zap))
          (:amount zap)
          (:comment zap)))

(defn- zaps-popup-items []
  "AP-07: Zap icon popup - list of zaps with time, amount, comment."
  (let [event (current-article-event)]
    (map (fn [zap-entry]
           {:text (format-zap zap-entry)
            :on-action (fn [])})
         (:zaps event))))

;; --- Context menu event handlers ---
;; These read from state, not from the old *article-state atom.

(defn- on-author-context-menu [e]
  (let [{:keys [author-id event]} (get-in (state/get-ui-state) [:article :data])]
    (when author-id
      (show-context-menu e (author-popup-items author-id event)))))

(defn- on-reply-to-context-menu [e]
  (let [{:keys [reply-to-id event]} (get-in (state/get-ui-state) [:article :data])]
    (when reply-to-id
      (show-context-menu e (author-popup-items reply-to-id event)))))

(defn- on-id-context-menu [e]
  (let [{:keys [event-id]} (get-in (state/get-ui-state) [:article :data])]
    (when event-id
      (show-context-menu e (id-popup-items event-id)))))

(defn- on-citing-context-menu [e]
  (let [{:keys [citing-id]} (get-in (state/get-ui-state) [:article :data])]
    (when citing-id
      (show-context-menu e (id-popup-items citing-id)))))

(defn- on-root-context-menu [e]
  (let [{:keys [root-id]} (get-in (state/get-ui-state) [:article :data])]
    (when root-id
      (show-context-menu e (id-popup-items root-id)))))

(defn- on-reactions-context-menu [e]
  (show-context-menu e (reactions-popup-items)))

(defn- on-mentions-context-menu [e]
  (show-context-menu e (mentions-popup-items)))

(defn- on-relays-context-menu [e]
  (show-context-menu e (relays-popup-items)))

(defn- on-replies-context-menu [e]
  (show-context-menu e (replies-popup-items)))

(defn- on-zaps-context-menu [e]
  (show-context-menu e (zaps-popup-items)))

;; --- Click handlers for navigation ---

(defn- on-citing-click []
  (let [{:keys [citing-id]} (get-in (state/get-ui-state) [:article :data])]
    (when citing-id
      (select-article! citing-id))))

(defn- on-root-click []
  (let [{:keys [root-id]} (get-in (state/get-ui-state) [:article :data])]
    (when root-id
      (select-article! root-id))))

;; --- Reaction buttons (RZ-01) ---
;; Dispatch events instead of direct composer calls.

(defn up-click [_]
  (events/dispatch! {:event/type :article/react :polarity "+"}))

(defn dn-click [_]
  (events/dispatch! {:event/type :article/react :polarity "-"}))

;; --- History navigation (HN-01 to HN-04) ---
;; Uses the shared navigation namespace.

(defn go-back [_]
  (navigation/go-back!))

(defn go-forward [_]
  (navigation/go-forward!))

;; --- Periodic reload (called by main-window's 1s timer) ---

(defn reload-article []
  "Reload the selected article from the DB. Called every 1s by the
   main-window timer to pick up new reactions, zaps, and profiles.

   Reads event-id from [:navigation :selected-event-id] (current selection),
   NOT from [:article :data :event-id] (last displayed article), so the
   timer never supersedes a user's newer selection.

   Skips if a load is already in flight ([:article :loading?]) to avoid
   invalidating a pending request-id.

   Assigns the request-id synchronously before dispatching so the guard
   is set before any async work begins."
  (let [ui-state (state/get-ui-state)
        loading? (get-in ui-state [:article :loading?])
        event-id (get-in ui-state [:navigation :selected-event-id])]
    (when (and (some? event-id) (not loading?))
      (let [request-id (state/begin-article-load!)]
        (events/dispatch! {:event/type :article/load
                           :event-id event-id
                           :request-id request-id})))))

;; --- View components ---
;; All views are pure functions of the state maps passed in by the
;; parent — no state/DB/mem reads during render. The context-menu and
;; click handlers referenced from the descriptions run at event-time
;; and may read state.

(defn- bold-label [text]
  {:fx/type :label
   :text (str text)
   :style "-fx-font-weight: bold;"})

(defn- valid-image-url?
  "Check that a URL is well-formed and points to an http(s) image resource.
   Prevents malformed avatar URLs from crashing cljfx's coerce/image
   (which constructs a JavaFX Image synchronously and throws
   IllegalArgumentException on bad URLs)."
  [url]
  (try
    (java.net.URL. url)
    (boolean (re-matches #"https?://.*\.(jpg|jpeg|png|gif|webp)"
                         (string/lower-case url)))
    (catch Exception _ false)))

(defn- avatar-view [{:keys [avatar-url]}]
  ;; cljfx's coerce/image rejects nil, so only associate :image when a
  ;; usable URL exists. The map is passed to coerce/image which reads
  ;; :url directly (there is no :image fx-type).
  (cond-> {:fx/type :image-view
           :id "article-avatar"
           :fit-width 100
           :fit-height 100
           :preserve-ratio true}
    (and (not (string/blank? avatar-url))
         (valid-image-url? avatar-url))
    (assoc :image {:url avatar-url
                   :background-loading true})))

(defn- metadata-panel-view [article-data]
  "Avatar on the left, 3-column metadata grid on the right.
   Row 0: Author+zap | Subject | Reactions▶+count+thumbs
   Row 1: Created at | To:&CC▶+recipient | Relays▶+summary
   Row 2: id | [Citing] [Root] | Replies▶"
  {:fx/type :h-box
   :spacing 10
   :padding {:fx/type :insets :top 5 :right 10 :bottom 5 :left 10}
   :children [(avatar-view article-data)
              {:fx/type :grid-pane
               :hgap 15
               :vgap 5
               :children [
                          ;; Row 0, Col 0: Author + zap icon
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 0
                           :grid-pane/row 0
                           :children [(bold-label "Author:")
                                      {:fx/type :label
                                       :text (or (:author-name article-data) "")
                                       :on-context-menu-requested on-author-context-menu}
                                      {:fx/type :label
                                       :text (if (:zapped? article-data) "❗⚡" "")
                                       :on-context-menu-requested on-zaps-context-menu}]}

                          ;; Row 0, Col 1: Subject
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 1
                           :grid-pane/row 0
                           :children [(bold-label "Subject:")
                                      {:fx/type :label :text (or (:subject article-data) "")}]}

                          ;; Row 0, Col 2: Reactions + count + thumbs
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 2
                           :grid-pane/row 0
                           :children [{:fx/type :label
                                       :text "Reactions▶"
                                       :style "-fx-font-weight: bold;"
                                       :on-context-menu-requested on-reactions-context-menu}
                                      {:fx/type :label :text (str (or (:reactions-count article-data) 0))}
                                      {:fx/type :label
                                       :text (if (:reacted? article-data) " " "👍🏻")
                                       :on-mouse-clicked up-click}
                                      {:fx/type :label
                                       :text (if (:reacted? article-data) " " "👎🏻")
                                       :on-mouse-clicked dn-click}]}

                          ;; Row 1, Col 0: Created at
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 0
                           :grid-pane/row 1
                           :children [(bold-label "Created at:")
                                      {:fx/type :label :text (or (:created-at article-data) "")}]}

                          ;; Row 1, Col 1: To: & CC: + recipient
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 1
                           :grid-pane/row 1
                           :children [{:fx/type :label
                                       :text "To: & CC:▶"
                                       :style "-fx-font-weight: bold;"
                                       :on-context-menu-requested on-mentions-context-menu}
                                      {:fx/type :label
                                       :text (or (:reply-to-name article-data) "")
                                       :on-context-menu-requested on-reply-to-context-menu}]}

                          ;; Row 1, Col 2: Relays + summary
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 2
                           :grid-pane/row 1
                           :children [{:fx/type :label
                                       :text "Relays▶"
                                       :style "-fx-font-weight: bold;"
                                       :on-context-menu-requested on-relays-context-menu}
                                      {:fx/type :label :text (or (:relays-summary article-data) "")}]}

                          ;; Row 2, Col 0: id
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 0
                           :grid-pane/row 2
                           :children [(bold-label "id:")
                                      {:fx/type :label
                                       :text (or (:id-abbrev article-data) "")
                                       :style "-fx-font-size: 11px;"
                                       :on-context-menu-requested on-id-context-menu}]}

                          ;; Row 2, Col 1: [Citing] [Root]
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 1
                           :grid-pane/row 2
                           :children [{:fx/type :label
                                       :text (or (:citing-text article-data) "")
                                       :style (if (:citing-bold? article-data)
                                                "-fx-font-size: 11px; -fx-font-weight: bold;"
                                                "-fx-font-size: 11px;")
                                       :on-mouse-clicked (fn [_] (on-citing-click))
                                       :on-context-menu-requested on-citing-context-menu}
                                      {:fx/type :label :text " "}
                                      {:fx/type :label
                                       :text (or (:root-text article-data) "")
                                       :style (if (:root-bold? article-data)
                                                "-fx-font-size: 11px; -fx-font-weight: bold;"
                                                "-fx-font-size: 11px;")
                                       :on-mouse-clicked (fn [_] (on-root-click))
                                       :on-context-menu-requested on-root-context-menu}]}

                          ;; Row 2, Col 2: Replies▶
                          {:fx/type :h-box
                           :spacing 5
                           :alignment :center-left
                           :grid-pane/column 2
                           :grid-pane/row 2
                           :children [{:fx/type :label
                                       :text (if (:has-replies? article-data) "Replies▶" "")
                                       :style "-fx-font-weight: bold;"
                                       :on-context-menu-requested on-replies-context-menu}]}]}]})

(defn- web-view-panel [html]
  "WebView panel using the reusable web-view-adapter.
   HTML is passed declaratively as :html — the adapter reloads content
   only when the string changes, so the 1s reload timer does not reset
   scroll position or text selection."
  (web-view/web-view-desc
    {:id web-view-id
     :html html
     :on-location-change handle-location-change}))

(defn- control-panel-view []
  {:fx/type :border-pane
   :padding {:fx/type :insets :top 5 :right 10 :bottom 5 :left 10}
   :left {:fx/type :button
          :text "Back"
          :on-action go-back}
   :right {:fx/type :button
           :text "Forward"
           :on-action go-forward}
   :center {:fx/type :h-box
            :spacing 10
            :alignment :center
            :children [{:fx/type :button
                        :text "Reply"
                        :on-action (fn [_] (edit-window/show-edit-window :reply))}
                       {:fx/type :button
                        :text "Create"
                        :on-action (fn [_] (edit-window/show-edit-window :send))}]}})

;; --- Main view ---

(defn article-panel-view
  "Returns the cljfx description for the article panel.
   BorderPane with metadata grid (:top), WebView (:center), controls (:bottom).
   Pure function of the [:article] state map passed in by the parent
   (main-window/root-view): {:data ... :html-content ...}."
  [{:keys [data html-content]}]
  {:fx/type :border-pane
   :top (metadata-panel-view data)
   :center (web-view-panel html-content)
   :bottom (control-panel-view)})
