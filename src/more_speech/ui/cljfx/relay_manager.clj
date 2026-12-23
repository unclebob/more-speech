(ns more-speech.ui.cljfx.relay-manager
  "cljfx/JavaFX implementation of the relay manager window (user stories §5).

  The window is a single Stage (800x500) whose scene root is a ScrollPane
  containing a VBox of relay rows. Row order: <add-relay> placeholder,
  active relays (sorted), inactive relays (sorted). Each row has an
  editable name TextField, connection mark (✓/X, $+paid), clickable read
  and write status labels (ContextMenu), an ℹ info button (opens a NIP-11
  WebView stage), an event counter, and a notice label.

  Migrated to the new architecture:
  - All ephemeral view state lives in state/*ui-state under
    [:windows :relay-manager]; this namespace keeps no local state of
    its own and uses no dynamic namespace resolution. Relay domain data
    still comes from mem (get-mem :relays etc.) -- that is persistent
    data, not view state.
  - A 1s java.util.Timer touches [:windows :relay-manager :last-refresh]
    via state/update-ui-state!, which triggers a re-render because the
    renderer is mounted on state/*ui-state. The Timer instance itself is
    stored in ui-state at [:windows :relay-manager :timer].
  - The NIP-11 info WebView is managed by web-view-adapter
    (web-view/web-view-desc). The info HTML is computed ONCE at
    event-time in show-relay-info (mem read) and stored in ui-state at
    [:windows :relay-manager :info-html]; the view passes it to the
    adapter declaratively as :html, so the adapter loads it on create
    and reloads only when the string changes.
  - FIX: all relay metadata interpolated into the NIP-11 HTML is
    HTML-escaped (escape-html) to prevent XSS from malicious relay
    info.
  - Menu disabled state is read by main-window directly from ui-state
    ([:windows :relay-manager :showing?]); the old vestigial mem flags
    are gone."
  (:require
    [cljfx.api :as fx]
    [clojure.string :as str]
    [more-speech.config :as config]
    [more-speech.data-storage :as data-storage]
    [more-speech.mem :refer :all]
    [more-speech.nostr.protocol :as protocol]
    [more-speech.nostr.relays :as relays]
    [more-speech.nostr.util :as util]
    [more-speech.ui.dialogs :as dialogs]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.ui.cljfx.web-view-adapter :as web-view])
  (:import (java.util Timer TimerTask)))

;; ---------------------------------------------------------------------------
;; State helpers -- all view state lives at [:windows :relay-manager].

(declare close-relay-manager)

(defn- rm-state []
  (get-in (state/get-ui-state) [:windows :relay-manager]))

(defn- touch!
  "Update ui-state so the cljfx renderer re-renders the component tree.
   Safe to call from any thread (rendering is enqueued on the FX thread)."
  []
  (state/update-ui-state! assoc-in [:windows :relay-manager :last-refresh]
                          (System/currentTimeMillis)))

;; ---------------------------------------------------------------------------
;; Relay helpers

(defn- is-connected? [url]
  (some? (get-mem [:relays url :connection])))

(defn- paid? [url]
  (let [relay-info (get-mem [:relays url :relay-info])]
    (get-in relay-info ["limitation" "payment_required"])))

(defn- connection-mark [url]
  (str (if (paid? url) "$" " ")
       (if (is-connected? url) "✓" "X")))

(defn valid-relay-url? [url]
  (let [prefix (re-find config/relay-pattern url)]
    (and (re-matches config/url-pattern url)
         (some? prefix)
         (.startsWith ^String url prefix))))

(defn- reconnect-to-relay [url]
  (let [relay (or (get-mem [:relays url :connection])
                  (protocol/make-relay url))
        now (util/get-now)]
    (set-mem [:relays url :retries] 0)
    (protocol/unsubscribe relay)
    (protocol/close-relay relay)
    (protocol/reconnect-to-relay url now now)))

;; ---------------------------------------------------------------------------
;; Relay CRUD

(defn- set-relay-read [url read-type]
  (set-mem [:relays url :read] read-type)
  (data-storage/write-relays)
  (reconnect-to-relay url)
  (touch!))

(defn- set-relay-write [url write-type]
  (set-mem [:relays url :write] write-type)
  (data-storage/write-relays)
  (reconnect-to-relay url)
  (touch!))

(defn- delete-url [url]
  (update-mem :relays dissoc url)
  (data-storage/write-relays)
  (state/update-ui-state!
    (fn [s]
      (-> s
          (update-in [:windows :relay-manager :relays]
                     (fn [urls] (vec (remove #(= url %) urls))))
          (update-in [:windows :relay-manager :field-texts] dissoc url)
          (update-in [:windows :relay-manager :field-dark?] dissoc url)))))

(defn- commit-valid-url [new-url old-url]
  (if (some? old-url)
    ;; Edit: carry settings over to the new URL, remove the old one.
    (let [old-settings (get-mem [:relays old-url])]
      (set-mem [:relays new-url] old-settings)
      (update-mem :relays dissoc old-url))
    ;; Add: new relay with default settings.
    (set-mem [:relays new-url] {:read :read-none :write false}))
  (data-storage/write-relays)
  ;; Rebuild the relay list preserving sort order.
  (let [all-urls (set (keys (get-mem :relays)))
        active-urls (sort (filter protocol/is-active-url? all-urls))
        inactive-urls (sort (remove protocol/is-active-url? all-urls))]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :relay-manager :relays]
                      (vec (concat active-urls inactive-urls)))
            (update-in [:windows :relay-manager :field-texts] dissoc old-url)
            (update-in [:windows :relay-manager :field-dark?] dissoc old-url))))))

(defn- revert-field [url]
  (state/update-ui-state!
    (fn [s]
      (-> s
          (update-in [:windows :relay-manager :field-texts] dissoc url)
          (update-in [:windows :relay-manager :field-dark?] dissoc url)))))

(defn- commit-url [new-url old-url]
  (let [new-url (str/trim (or new-url ""))]
    (cond
      ;; Clear field + Enter on existing relay → confirm delete.
      (and (empty? new-url) (some? old-url))
      (if (dialogs/confirm (str "Delete " old-url "?"))
        (delete-url old-url)
        (revert-field old-url))

      ;; Clear field + Enter on add-relay placeholder → just revert.
      (empty? new-url)
      (revert-field (or old-url :add-relay))

      ;; No change → just revert visual state.
      (= new-url old-url)
      (revert-field old-url)

      ;; Invalid URL → revert + alert.
      (not (valid-relay-url? new-url))
      (do
        (revert-field (or old-url :add-relay))
        (dialogs/alert (str new-url " is invalid.")))

      ;; Valid new URL → commit.
      :else
      (commit-valid-url new-url old-url))))

;; ---------------------------------------------------------------------------
;; Field event handlers

(defn- on-field-text-changed [url text]
  (state/update-ui-state!
    (fn [s]
      (-> s
          (assoc-in [:windows :relay-manager :field-texts url] text)
          (assoc-in [:windows :relay-manager :field-dark? url] true)))))

(defn- on-field-action [url]
  (let [text (or (get-in (rm-state) [:field-texts url]) url)]
    (state/update-ui-state! assoc-in [:windows :relay-manager :field-dark? url] false)
    (commit-url text url)))

(defn- on-add-field-mouse-clicked []
  (let [current (get-in (rm-state) [:field-texts :add-relay])]
    (when (or (nil? current)
              (.startsWith ^String current "<"))
      (state/update-ui-state! assoc-in [:windows :relay-manager :field-texts :add-relay] "wss://"))))

(defn- on-add-field-action []
  (let [text (or (get-in (rm-state) [:field-texts :add-relay]) "")]
    (state/update-ui-state! assoc-in [:windows :relay-manager :field-dark? :add-relay] false)
    (commit-url text nil)))

;; ---------------------------------------------------------------------------
;; Context menu descriptions (declarative cljfx)

(defn- menu-item-desc [text handler]
  {:fx/type :menu-item
   :text text
   :on-action (fn [_] (handler))})

(defn- read-context-menu [url]
  {:fx/type :context-menu
   :items [(menu-item-desc "none" #(set-relay-read url :read-none))
           (menu-item-desc "all" #(set-relay-read url :read-all))
           (menu-item-desc "trusted" #(set-relay-read url :read-trusted))
           (menu-item-desc "web of trust" #(set-relay-read url :read-web-of-trust))]})

(defn- write-context-menu [url]
  {:fx/type :context-menu
   :items [(menu-item-desc "true" #(set-relay-write url true))
           (menu-item-desc "false" #(set-relay-write url false))]})

;; ---------------------------------------------------------------------------
;; NIP-11 relay info window (WebView via web-view-adapter)

(def ^:private info-web-view-id :relay-info-web-view)

(defn- escape-html
  "Escape a string for safe interpolation into HTML (XSS prevention).
   Single-pass char replacement, so & is never double-escaped."
  [s]
  (str/escape (str (or s ""))
              {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;" \' "&apos;"}))

(defn- make-info-html [relay-info]
  (str "<head>" config/editor-pane-stylesheet "</head>"
       "<body>"
       "<h2>Name:</h2>" (escape-html (get relay-info "name"))
       "<h2>Description:</h2>" (escape-html (get relay-info "description"))
       "<h2>Pubkey:</h2>" (escape-html (get relay-info "pubkey"))
       "<h2>Contact:</h2>" (escape-html (get relay-info "contact"))
       "<h2>Software:</h2>" (escape-html (get relay-info "software"))
       " V:" (escape-html (get relay-info "version"))
       "</body>"))

(defn- info-html-for-url [url]
  (when (some? url)
    (when-let [relay-info (get-mem [:relays url :relay-info])]
      (make-info-html relay-info))))

(defn- show-relay-info [url]
  "Event-time: compute the NIP-11 info HTML from mem ONCE and store it
   in ui-state together with the url. The state swap re-renders the
   window; the view passes :info-html to the WebView adapter
   declaratively, which loads it on create and reloads only when the
   string changes (e.g. info window already open for another relay)."
  (let [html (info-html-for-url url)]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :relay-manager :info-url] url)
            (assoc-in [:windows :relay-manager :info-html] html))))))

(defn- close-relay-info []
  (state/update-ui-state!
    (fn [s]
      (-> s
          (assoc-in [:windows :relay-manager :info-url] nil)
          (assoc-in [:windows :relay-manager :info-html] nil)))))

(defn relay-info-view
  "Stage showing NIP-11 relay info in a WebView. Returns nil when no info
   window is requested, so it can sit in the component tree.
   Pure function of the relay-manager state map passed in by the parent:
   the info HTML arrives as the :info-html snapshot computed at
   event-time, and is passed to the adapter declaratively."
  [{:keys [info-url info-html]}]
  (when (some? info-url)
    {:fx/type :stage
     :fx/key "relay-info-stage"
     :showing true
     :title (str "Relay info for " (relays/get-domain-name info-url))
     :width 500
     :height 600
     :on-close-request (fn [_] (close-relay-info))
     :scene {:fx/type :scene
             :root (web-view/web-view-desc
                     {:id info-web-view-id
                      :html info-html})}}))

;; ---------------------------------------------------------------------------
;; Row views

(defn- add-relay-row-view
  "Pure function of the relay-manager window state (field-texts /
   field-dark? for the :add-relay placeholder)."
  [{:keys [field-texts field-dark?]}]
  (let [text (or (get field-texts :add-relay) "<add-relay>")
        dark? (get field-dark? :add-relay true)]
    {:fx/type :v-box
     :spacing 2
     :style "-fx-border-color: lightgrey; -fx-border-width: 0 0 1 0;"
     :children [{:fx/type :h-box
                 :spacing 10
                 :padding 5
                 :alignment :center-left
                 :children [{:fx/type :label
                             :text "X"
                             :pref-width 30}
                            {:fx/type :text-field
                             :text text
                             :pref-width 450
                             :style (str "-fx-font-family: monospace; "
                                         (if dark? "-fx-text-fill: darkgrey;" "-fx-text-fill: black;"))
                             :on-text-changed (fn [t] (on-field-text-changed :add-relay t))
                             :on-action (fn [_] (on-add-field-action))
                             :on-mouse-clicked (fn [_] (on-add-field-mouse-clicked))
                             :h-box/hgrow :always}
                            {:fx/type :label
                             :text ":read-none"
                             :pref-width 100}
                            {:fx/type :label
                             :text "false"
                             :pref-width 50}]}
                {:fx/type :label
                 :text ""
                 :padding {:fx/type :insets :left 5 :bottom 3}}]}))

(defn- relay-row-view
  "One relay row. Window state (field-texts / field-dark?) arrives as a
   parameter; relay domain data (settings, connection mark, event count,
   notice) is persistent data read from mem — see namespace docstring."
  [{:keys [field-texts field-dark?]} url]
  (let [relay (get-mem [:relays url])
        relay-info (:relay-info relay)
        field-text (get field-texts url)
        dark? (get field-dark? url false)
        display-text (or field-text url)
        event-count (or (get-mem [:events-by-relay url]) 0)
        notice (or (get-mem [:relay-notice url]) "")]
    {:fx/type :v-box
     :spacing 2
     :style "-fx-border-color: lightgrey; -fx-border-width: 0 0 1 0;"
     :children [{:fx/type :h-box
                 :spacing 10
                 :padding 5
                 :alignment :center-left
                 :children [{:fx/type :label
                             :text (connection-mark url)
                             :pref-width 30}
                            {:fx/type :text-field
                             :text display-text
                             :pref-width 450
                             :style (str "-fx-font-family: monospace; "
                                         (if dark? "-fx-text-fill: darkgrey;" "-fx-text-fill: black;"))
                             :on-text-changed (fn [t] (on-field-text-changed url t))
                             :on-action (fn [_] (on-field-action url))
                             :h-box/hgrow :always}
                            {:fx/type :label
                             :text (str (or (:read relay) :read-none))
                             :pref-width 100
                             :context-menu (read-context-menu url)}
                            {:fx/type :label
                             :text (str (or (:write relay) false))
                             :pref-width 50
                             :context-menu (write-context-menu url)}
                            {:fx/type :label
                             :text (if (some? relay-info) "ℹ" "")
                             :pref-width 20
                             :style "-fx-text-fill: red;"
                             :on-mouse-clicked (fn [_] (when (some? relay-info)
                                                         (show-relay-info url)))}
                            {:fx/type :label
                             :text (str event-count)
                             :pref-width 60}]}
                {:fx/type :label
                 :text notice
                 :padding {:fx/type :insets :left 5 :bottom 3}}]}))

;; ---------------------------------------------------------------------------
;; Main window view

(defn relay-manager-view
  "Returns an fx/ext-many containing the main Relays stage and the NIP-11
   info stage (when visible). Returns nil when the relay manager is hidden,
   so it can sit in main-window's secondary windows list.
   Pure function of the [:windows :relay-manager] state map passed in by
   the parent; relay domain data is read from mem (persistent data, see
   namespace docstring) — no ui-state reads here."
  [{:keys [showing? relays] :as window-state}]
  (when showing?
    {:fx/type fx/ext-many
     :desc (vec (remove nil?
                        [{:fx/type :stage
                          :fx/key "relay-manager-stage"
                          :showing true
                          :title "Relays"
                          :width 800
                          :height 500
                          :on-close-request (fn [_] (close-relay-manager))
                          :scene {:fx/type :scene
                                  :root {:fx/type :scroll-pane
                                         :fit-to-width true
                                         :content {:fx/type :v-box
                                                   :children (vec (cons (add-relay-row-view window-state)
                                                                        (map #(relay-row-view window-state %) relays)))}}}}
                         (relay-info-view window-state)]))}))

;; ---------------------------------------------------------------------------
;; 1s refresh timer

(defn- refresh-relay-status! []
  "Called by the 1s timer. Touches ui-state to trigger a re-render;
   the view functions read fresh values from mem on each render."
  (when (state/window-showing? :relay-manager)
    (touch!)))

(defn- start-refresh-timer []
  (let [timer (Timer. "relay-manager-timer")
        task (proxy [TimerTask] []
               (run [] (refresh-relay-status!)))]
    (.schedule timer task 1000 1000)
    timer))

;; ---------------------------------------------------------------------------
;; Lifecycle

(defn show-relay-manager []
  "Open the relay manager window. Single-instance guard: no-op if already
   open. Visibility is tracked in ui-state; main-window reads
   [:windows :relay-manager :showing?] to disable the Manage → Relays...
   menu item while the window is open."
  (when-not (state/window-showing? :relay-manager)
    (let [all-relay-urls (set (keys (get-mem :relays)))
          active-urls (sort (filter protocol/is-active-url? all-relay-urls))
          inactive-urls (sort (remove protocol/is-active-url? all-relay-urls))
          timer (start-refresh-timer)]
      (state/update-ui-state!
        (fn [s]
          (-> s
              (assoc-in [:windows :relay-manager :relays]
                        (vec (concat active-urls inactive-urls)))
              (assoc-in [:windows :relay-manager :field-texts] {})
              (assoc-in [:windows :relay-manager :field-dark?] {})
              (assoc-in [:windows :relay-manager :info-url] nil)
              (assoc-in [:windows :relay-manager :info-html] nil)
              (assoc-in [:windows :relay-manager :timer] timer))))
      (state/show-window! :relay-manager))))

(defn close-relay-manager []
  "Close the relay manager window. Cancels the refresh timer and hides
   the window via ui-state (which also re-enables the Manage → Relays...
   menu item in main-window)."
  (let [timer (get-in (rm-state) [:timer])]
    (when timer
      (.cancel ^Timer timer)))
  (state/update-ui-state!
    (fn [s]
      (-> s
          (assoc-in [:windows :relay-manager :relays] [])
          (assoc-in [:windows :relay-manager :field-texts] {})
          (assoc-in [:windows :relay-manager :field-dark?] {})
          (assoc-in [:windows :relay-manager :info-url] nil)
          (assoc-in [:windows :relay-manager :info-html] nil)
          (assoc-in [:windows :relay-manager :timer] nil))))
  (state/hide-window! :relay-manager))
