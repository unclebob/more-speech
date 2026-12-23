(ns more-speech.ui.cljfx.tabs
  "cljfx/JavaFX implementation of the tab content: event lists, filtering,
   search and context menus (user stories 1.2-1.8).

   All ephemeral view state lives in state/*ui-state under
   [:tabs :by-name tab-name]:
     :events      -> vector of entry maps sorted by created-at descending
                     (newest first). Each entry is:
                       {:id ... :created-at ... :header ... :read? ... :dm? ... :event ...}
                     Display data (:header :read? :dm?) is pre-computed when
                     the event is added, so view functions never read from DB.
     :search      -> {:text ... :status ... :target ... :n ... :results [...]
                      :generation ...} ; incremented on each search/clear,
                                      ; guards against stale async results
     :selected-id -> currently selected event id for this tab
   The event info window state lives at [:tabs :info-event].

   Cross-component communication goes through events/dispatch! and
   navigation/select-event! — no requiring-resolve, no circular deps.
   State changes via state/update-ui-state! auto-trigger re-renders."
  (:require
    [cljfx.ext.list-view :as ext.list-view]
    [clojure.pprint :as pprint]
    [more-speech.config :as config]
    [more-speech.config :refer [get-db]]
    [more-speech.db.gateway :as gateway]
    [more-speech.logger.default :refer [log-pr]]
    [more-speech.mem :refer :all]
    [more-speech.nostr.events :as nostr-events]
    [more-speech.nostr.search-matcher :as search-matcher]
    [more-speech.nostr.trust-updater :as trust-updater]
    [more-speech.nostr.util :as util]
    [more-speech.nostr.zaps :as zaps]
    [more-speech.tab-filtering :as tab-filtering]
    [more-speech.tab-utils :as tab-utils]
    [more-speech.ui.dialogs :as dialogs]
    [more-speech.ui.formatters :as formatters]
    [more-speech.ui.cljfx.edit-window :as edit-window]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.ui.cljfx.events :as events]
    [more-speech.ui.cljfx.navigation :as navigation]))

;; ---------------------------------------------------------------------------
;; Event-time state accessors. NEVER called from view functions — views
;; receive their state as parameters from the parent (main-window/
;; tab-pane-view). These helpers exist only for event handlers and
;; background tasks (search, pruning).

(defn- tab-events
  "Vector of event entry maps for a tab, sorted newest first.
   Event-time only."
  [tab-name]
  (or (get-in (state/get-ui-state) [:tabs :by-name tab-name :events]) []))

(defn- tab-search
  "Search state map for a tab: {:text ... :status ... :target ... :n ... :results [...]}
   Event-time only."
  [tab-name]
  (or (get-in (state/get-ui-state) [:tabs :by-name tab-name :search]) {}))

(defn- search-text [tab-name]
  (or (:text (tab-search tab-name)) ""))

;; ---------------------------------------------------------------------------
;; Event storage and pruning (TF-01..TF-06, PR-01..PR-02)

(defn- find-chronological-insertion-point
  "Binary search for the index at which to insert a new event so the
   collection stays sorted by created-at descending (newest first).
   Mirrors the Swing tabs-util/find-chronological-insertion-point."
  [entries created-at]
  (loop [lo 0
         hi (count entries)]
    (if (>= lo hi)
      lo
      (let [mid (quot (+ lo hi) 2)
            mid-created-at (:created-at (nth entries mid))]
        (if (> mid-created-at created-at)
          (recur (inc mid) hi)    ; existing entry is newer: insert after it
          (recur lo mid))))))     ; existing entry is older or equal: insert at mid

(defn- precompute-event-display
  "Pre-compute display data for an event so views never need to read from
   the DB during render. Also retains the full event for context menu
   actions (get-info, trust, zap, DM, add/block author/note)."
  [event]
  {:id (bigint (:id event))
   :created-at (or (:created-at event) 0)
   :header (or (formatters/format-header event :short) "")
   :read? (boolean (:read event))
   :dm? (= 4 (:kind event))
   :event event})

(defn add-event-to-tab
  "Store the event in state under [:tabs :by-name tab-name :events] when the
   tab's filters accept it (more-speech.tab-filtering/should-add-event?).
   Display data is pre-computed here so views never read from the DB.
   Entries are kept sorted newest first, because events may arrive in any
   order (history loading returns them newest first, live events arrive as
   they come). Also records the event in the mem node-map for dedup."
  [tab event]
  (when (tab-filtering/should-add-event? tab event)
    (let [tab-name (:name tab)
          entry (precompute-event-display event)
          event-id (:id entry)
          created-at (:created-at entry)]
      (state/update-ui-state!
        (fn [s]
          (let [entries (vec (or (get-in s [:tabs :by-name tab-name :events]) []))
                idx (find-chronological-insertion-point entries created-at)
                new-entries (vec (concat (subvec entries 0 idx)
                                         [entry]
                                         (subvec entries idx)))]
            (assoc-in s [:tabs :by-name tab-name :events] new-entries))))
      (update-mem [:node-map event-id] (fnil conj []) [tab-name event-id]))))

(defn prune-tabs
  "PR-01/PR-02: remove the oldest rows once a tab exceeds
   config/max-nodes-per-tab and purge the removed ids from the node-map.
   Entries are sorted newest first, so the oldest rows are at the end.

   The whole read-compute-write cycle runs INSIDE a single swap! per tab,
   so a concurrent event insertion cannot be lost between read and write.
   Removed ids are captured in a volatile from inside the swap function:
   swap! may retry its function on contention, but the successful
   invocation is always the last one, so the volatile ends up holding
   exactly the ids removed by the committed swap (reset on every
   invocation, including the non-pruning path)."
  []
  (log-pr 2 'prune-tabs)
  (doseq [tab (get-mem :tabs-list)]
    (let [tab-name (:name tab)
          removed-ids (volatile! [])]
      (state/update-ui-state!
        (fn [s]
          (let [entries (vec (or (get-in s [:tabs :by-name tab-name :events]) []))]
            (if (> (count entries) config/max-nodes-per-tab)
              (let [kept (subvec entries 0 config/max-nodes-per-tab)
                    removed (subvec entries config/max-nodes-per-tab)]
                (vreset! removed-ids (mapv :id removed))
                (log-pr 2 'pruning tab-name 'removing (count removed))
                (assoc-in s [:tabs :by-name tab-name :events] (vec kept)))
              (do
                (vreset! removed-ids [])
                s)))))
      (doseq [id @removed-ids]
        (set-mem [:node-map id]
                 (vec (remove #(= tab-name (first %))
                              (or (get-mem [:node-map id]) []))))))))

(defn refresh-event-display!
  "Re-compute the cached display data (:header :read? :dm?) for every
   event entry in every tab. precompute-event-display snapshots the
   header at insertion time, so rows go stale when profile, reaction or
   zap metadata arrives later. Called at event-time from the repaint
   timer when the :refresh-main-window flag is set (main-window).

   Events are re-fetched from the DB OUTSIDE the state swap — DB reads
   are acceptable here because this runs on the timer thread, never
   during render. Fresh event maps include reactions/zaps merged since
   insertion, and format-header re-reads profiles live. The refreshed
   entries are then committed in a single swap! that maps over the
   CURRENT entries by id, so events inserted concurrently are preserved."
  []
  (let [entries-by-tab (reduce-kv
                         (fn [m tab-name tab-data]
                           (assoc m tab-name (or (:events tab-data) [])))
                         {}
                         (get-in (state/get-ui-state) [:tabs :by-name] {}))
        ;; Event-time DB reads, outside the swap.
        fresh-by-tab (reduce-kv
                       (fn [m tab-name entries]
                         (assoc m tab-name
                                (into {}
                                      (keep (fn [entry]
                                              (when-let [event (gateway/get-event (get-db) (:id entry))]
                                                (let [fresh (precompute-event-display event)]
                                                  [(:id entry)
                                                   ;; Preserve a read-mark that was cached
                                                   ;; before the DB write landed
                                                   ;; (mark-event-read-in-cache!).
                                                   (assoc fresh :read?
                                                          (or (:read? entry) (:read? fresh)))]))))
                                      entries)))
                       {}
                       entries-by-tab)]
    (state/update-ui-state!
      (fn [s]
        (update-in s [:tabs :by-name]
                   (fn [by-name]
                     (reduce-kv
                       (fn [m tab-name fresh-map]
                         (if-let [tab-data (get by-name tab-name)]
                           (assoc m tab-name
                                  (assoc tab-data :events
                                         (mapv (fn [entry]
                                                 (get fresh-map (:id entry) entry))
                                               (or (:events tab-data) []))))
                           m))
                       (or by-name {})
                       fresh-by-tab)))))))

;; ---------------------------------------------------------------------------
;; Search within a tab (SR-01..SR-06). The matching logic lives in
;; more-speech.nostr.search-matcher; this section keeps the search state in
;; state/*ui-state under [:tabs :by-name tab-name :search] and drives the view.

(defn clear-search
  "❌ button (SR-06): clear text, status, position and result list.
   Increments the per-tab search generation so any in-flight background
   search sees its captured generation is stale and discards its results."
  [tab-name]
  (state/update-ui-state!
    (fn [s]
      (-> s
          (update-in [:tabs :by-name tab-name :search :generation] (fnil inc 0))
          (assoc-in [:tabs :by-name tab-name :search :text] "")
          (assoc-in [:tabs :by-name tab-name :search :status] "")
          (assoc-in [:tabs :by-name tab-name :search :target] nil)
          (assoc-in [:tabs :by-name tab-name :search :n] 0)
          (assoc-in [:tabs :by-name tab-name :search :results] [])))))

(defn- event-matches? [target event-id]
  (try
    (boolean (search-matcher/event-matches target event-id))
    (catch Exception e
      (log-pr 1 'event-matches? (.getMessage e))
      false)))

(defn- apply-search-results!
  "Update state with search results: n, results, status, and selected-id.
   The generation guard discards stale results from a background search
   that was superseded by a newer search or a clear (same pattern as the
   article request-id guard).

   After a successful commit, explicitly navigates to the first match via
   navigation/select-event!: cljfx suppresses change-listeners during
   rendering, so updating :selected-id alone never fires on-row-selected
   and the article panel would not update. select-event! loads the
   article and marks the event read."
  [tab-name generation results]
  (let [n (if (empty? results) 0 1)
        status (format "%d of %d" n (count results))
        selected-id (when (pos? n) (first results))
        ;; Set on every swap! invocation (which may retry); the successful
        ;; invocation is always the last one, so the volatile ends up
        ;; reflecting the committed decision (same pattern as prune-tabs).
        committed? (volatile! false)]
    (state/update-ui-state!
      (fn [s]
        (if (= generation (get-in s [:tabs :by-name tab-name :search :generation]))
          (do
            (vreset! committed? true)
            (cond-> (-> s
                        (assoc-in [:tabs :by-name tab-name :search :n] n)
                        (assoc-in [:tabs :by-name tab-name :search :results] results)
                        (assoc-in [:tabs :by-name tab-name :search :status] status))
              (some? selected-id)
              (assoc-in [:tabs :by-name tab-name :selected-id] selected-id)))
          (do
            (vreset! committed? false)
            s))))  ; stale generation — discard
    (when (and @committed? (some? selected-id))
      (when-let [tab-index (tab-utils/get-tab-index tab-name)]
        (navigation/select-event! tab-index selected-id)))))

(defn run-search
  "Enter in the Find field (SR-01): reset the results, show
   \"Searching...\", scan the loaded rows in the background, select the
   first hit and update the n-of-total status. Empty query just resets.

   Increments the per-tab search generation and captures the new value;
   the background search only commits its results if the generation is
   still current when it finishes, so a search that was cleared or
   superseded while running cannot overwrite newer state."
  [tab-name]
  (let [target (search-text tab-name)]
    (if (empty? target)
      (clear-search tab-name)
      (let [new-state (state/update-ui-state!
                        (fn [s]
                          (-> s
                              (update-in [:tabs :by-name tab-name :search :generation] (fnil inc 0))
                              (assoc-in [:tabs :by-name tab-name :search :target] target)
                              (assoc-in [:tabs :by-name tab-name :search :n] 0)
                              (assoc-in [:tabs :by-name tab-name :search :results] [])
                              (assoc-in [:tabs :by-name tab-name :search :status] "Searching..."))))
            generation (get-in new-state [:tabs :by-name tab-name :search :generation])]
        (future
          (try
            (let [event-ids (mapv :id (tab-events tab-name))
                  results (vec (filter #(event-matches? target %) event-ids))]
              (apply-search-results! tab-name generation results))
            (catch Exception e
              (log-pr 1 'run-search (.getMessage e))
              (state/update-ui-state!
                (fn [s]
                  (if (= generation (get-in s [:tabs :by-name tab-name :search :generation]))
                    (assoc-in s [:tabs :by-name tab-name :search :status] "error")
                    s))))))))))

(defn- inc-n [n results]
  (if (zero? (count results))
    n
    (if (= n (count results)) 1 (inc n))))

(defn- dec-n [n results]
  (if (zero? (count results))
    n
    (if (<= n 1) (count results) (dec n))))

(defn- navigate-results
  "⬇/⬆ buttons (SR-05): cycle through the matches with wrapping and
   select the row; the list view scrolls to the selection.
   Explicitly calls navigation/select-event! for the new match: cljfx
   suppresses change-listeners during rendering, so updating :selected-id
   alone never fires on-row-selected and the article panel would not
   follow the search navigation (article load + read-marking)."
  [tab-name update-f]
  (let [{:keys [n results]} (tab-search tab-name)]
    (when (pos? (count results))
      (let [new-n (update-f (or n 0) results)
            selected-id (nth results (dec new-n))]
        (state/update-ui-state!
          (fn [s]
            (-> s
                (assoc-in [:tabs :by-name tab-name :search :n] new-n)
                (assoc-in [:tabs :by-name tab-name :search :status]
                          (format "%d of %d" new-n (count results)))
                (assoc-in [:tabs :by-name tab-name :selected-id] selected-id))))
        (when-let [tab-index (tab-utils/get-tab-index tab-name)]
          (navigation/select-event! tab-index selected-id))))))

(defn select-next-result [tab-name]
  (navigate-results tab-name inc-n))

(defn select-prev-result [tab-name]
  (navigate-results tab-name dec-n))

;; ---------------------------------------------------------------------------
;; Event selection (TB-03). Row clicks go through navigation/select-event!
;; which handles read-marking, history recording and article loading.

(defn- mark-event-read-in-cache!
  "Update the cached :read? flag for an event in every tab's event list,
   atomically in a single swap!. Called via the :tab/mark-read event right
   after the DB read-marking in navigation/select-event!, so the unread
   marker (🔵) clears immediately. Read status is per-event in the DB, so
   every tab containing the event is updated; tabs that don't contain it
   are left untouched. Views stay pure — they keep reading the
   pre-computed :read? from the entry map."
  [event-id]
  (state/update-ui-state!
    (fn [s]
      (update-in s [:tabs :by-name]
                 (fn [by-name]
                   (reduce-kv
                     (fn [m tab-name tab-data]
                       (let [entries (or (:events tab-data) [])]
                         (if (some (fn [entry] (= event-id (:id entry))) entries)
                           (assoc m tab-name
                                  (assoc tab-data :events
                                         (mapv (fn [entry]
                                                 (if (= event-id (:id entry))
                                                   (assoc entry :read? true)
                                                   entry))
                                               entries)))
                           (assoc m tab-name tab-data))))
                     {}
                     (or by-name {})))))))

(defn- on-row-selected
  "Handle a row selection in the event list. Updates the per-tab selected-id
   in state (which scrolls the list view), then delegates to
   navigation/select-event! for history and article loading.

   navigation/select-event! is called SYNCHRONOUSLY (not inside a future) so
   that rapid successive clicks assign history entries and request-ids in
   deterministic click order. The DB read-marking and article load inside
   navigation/select-event! run async in a future."
  [tab-name event-id]
  (when (some? event-id)
    (state/update-ui-state! assoc-in [:tabs :by-name tab-name :selected-id] event-id)
    (when-let [tab-index (tab-utils/get-tab-index tab-name)]
      (navigation/select-event! tab-index event-id))))

;; ---------------------------------------------------------------------------
;; Tab management. Shared list manipulation is delegated to
;; more-speech.tab-utils.

(defn get-tab-index [tab-name]
  (tab-utils/get-tab-index tab-name))

(defn- select-tab! [tab-name]
  (when-let [idx (tab-utils/get-tab-index tab-name)]
    (set-mem :selected-tab idx)
    (state/select-tab! idx)))

(defn- if-new-tab
  "Resolve the <new-tab> submenu entry: ask for a name, deduplicate it
   and append a fresh tab descriptor to :tabs-list. Returns the tab name
   to use, or nil when the dialog was cancelled. Dispatches
   :tab/sync-descriptors so the new tab becomes visible in the UI
   immediately instead of waiting for the periodic repaint."
  [tab-name]
  (if (= tab-name "<new-tab>")
    (let [new-name (dialogs/input "New tab name:")
          new-name (when (seq new-name)
                     (tab-utils/unduplicate-tab-name new-name))]
      (when (seq new-name)
        (tab-utils/add-tab-to-tabs-list new-name)
        (events/dispatch! {:event/type :tab/sync-descriptors})
        new-name))
    tab-name))

(defn add-author-to-tab
  "NM-03: add the pubkey to the tab's :selected filters, switch to the
   tab and backfill the author's events from the last 24h."
  [public-key tab-name]
  (when-let [tab-name (if-new-tab tab-name)]
    (tab-utils/add-filter-to-tab tab-name :selected public-key)
    (events/dispatch! {:event/type :tab/sync-descriptors})
    (let [since (- (util/get-now) 86400)
          tab (tab-utils/get-tab-by-name tab-name)
          ids (gateway/get-ids-by-author-since (get-db) public-key since)]
      (select-tab! tab-name)
      (log-pr 2 'adding (count ids) 'events)
      (doseq [id ids]
        (add-event-to-tab tab (gateway/get-event (get-db) id))))))

(defn block-author-from-tab
  "NM-04: add the pubkey to the tab's :blocked filters. Existing rows
   remain visible."
  [public-key tab-name]
  (when-let [tab-name (if-new-tab tab-name)]
    (tab-utils/add-filter-to-tab tab-name :blocked public-key)
    (events/dispatch! {:event/type :tab/sync-descriptors})))

(defn add-article-to-tab
  "NM-05: add the thread root to the tab's :selected filters, switch to
   the tab and backfill root + event + citations from the last 24h."
  [event-id tab-name]
  (when-let [tab-name (if-new-tab tab-name)]
    (let [root-id (nostr-events/get-root-of-thread event-id)]
      (tab-utils/add-filter-to-tab tab-name :selected root-id)
      (events/dispatch! {:event/type :tab/sync-descriptors})
      (let [since (- (util/get-now) 86400)
            tab (tab-utils/get-tab-by-name tab-name)
            ids (gateway/get-ids-that-cite-since (get-db) root-id since)
            ids (set (concat [root-id event-id] ids))]
        (select-tab! tab-name)
        (log-pr 2 'adding (count ids) 'events)
        (doseq [id ids]
          (add-event-to-tab tab (gateway/get-event (get-db) id)))))))

(defn block-article-from-tab
  "NM-06: add the event id to the tab's :blocked filters. Replies and
   the rest of the thread remain eligible."
  [event-id tab-name]
  (when-let [tab-name (if-new-tab tab-name)]
    (tab-utils/add-filter-to-tab tab-name :blocked event-id)
    (events/dispatch! {:event/type :tab/sync-descriptors})))

;; ---------------------------------------------------------------------------
;; Context menu actions (NM-01..NM-08)

(defn get-info
  "NM-01: show the pretty-printed hexified event dump in a window. The
   window is mounted as part of the component tree (see
   event-info-window-view, mounted by main-window)."
  [event]
  (state/update-ui-state! assoc-in [:tabs :info-event] event))

(defn close-event-info []
  (state/update-ui-state! assoc-in [:tabs :info-event] nil))

(defn event-info-window-view
  "Stage showing the hexified event dump for NM-01. Returns nil when no
   info window is requested, so it can sit in main-window's secondary
   windows list. Pure function of the [:tabs :info-event] value passed
   in by the parent."
  [info-event]
  (when (some? info-event)
    (let [dump (with-out-str (pprint/pprint (formatters/hexify-event info-event)))]
      {:fx/type :stage
       :showing true
       :title "Event info"
       :width 700
       :height 500
       :on-close-request (fn [_] (close-event-info))
       :scene {:fx/type :scene
               :root {:fx/type :text-area
                      :editable false
                      :wrap-text true
                      :text dump}}})))

(defn dm-author
  "NM-07: open the send window prefilled with D @<best-name>."
  [event]
  (let [content (str "D @" (formatters/get-best-name (:pubkey event)) " ")]
    (edit-window/show-edit-window :send content)))

;; ---------------------------------------------------------------------------
;; Note row context menu description (NM-01..NM-08)

(defn- menu-item-desc [text handler]
  {:fx/type :menu-item
   :text text
   :on-action (fn [_] (handler))})

(defn- tab-submenu-desc
  "Submenu listing the changeable tabs plus <new-tab>. The tab names
   arrive as a parameter (derived from the ui-state tab descriptors by
   the parent) — no mem read during render. Menu item handlers run at
   event-time."
  [text tab-names handler-fn]
  (let [tab-names (conj (vec tab-names) "<new-tab>")]
    {:fx/type :menu
     :text text
     :items (mapv (fn [tab-name]
                    (menu-item-desc tab-name #(handler-fn tab-name)))
                  tab-names)}))

(defn context-menu-desc
  "Row context menu description. tab-names (changeable tabs) is passed
   in from the parent; the menu item handlers themselves run at
   event-time and may read mem/DB."
  [tab-name tab-names event]
  {:fx/type :context-menu
   :items [(menu-item-desc "Get info..."
            #(get-info event))
           (menu-item-desc "Trust this author..."
            #(trust-updater/trust-author-of-this-event event nil))
           (tab-submenu-desc "Add author to tab" tab-names
            #(add-author-to-tab (:pubkey event) %))
           (tab-submenu-desc "Block author from tab" tab-names
            #(block-author-from-tab (:pubkey event) %))
           (tab-submenu-desc "Add note to tab" tab-names
            #(add-article-to-tab (bigint (:id event)) %))
           (tab-submenu-desc "Block note from tab" tab-names
            #(block-article-from-tab (bigint (:id event)) %))
           (menu-item-desc "DM author..."
            #(dm-author event))
           (menu-item-desc "Zap author..."
            #(zaps/zap-author event nil))]})

;; ---------------------------------------------------------------------------
;; Views. All views are pure functions of the state maps passed in by the
;; parent — no state/DB/mem reads during render. Display data is
;; pre-computed in add-event-to-tab; event handlers referenced from the
;; descriptions (on-text-changed, on-action, ...) run at event-time.

(defn- search-bar-view
  "Pure function of the tab name (for event handlers) and the tab's
   :search state map."
  [tab-name search]
  {:fx/type :h-box
   :spacing 5
   :alignment :center-left
   :children [{:fx/type :label
               :text "Find:"}
              {:fx/type :text-field
               :text (or (:text search) "")
               :prompt-text "search..."
               :pref-width 300
               :on-text-changed (fn [text]
                                  (state/update-ui-state!
                                    assoc-in [:tabs :by-name tab-name :search :text] text))
               :on-action (fn [_] (run-search tab-name))}
              {:fx/type :label
               :text "❌"
               :on-mouse-clicked (fn [_] (clear-search tab-name))}
              {:fx/type :label
               :text (or (:status search) "")
               :min-width 80}
              {:fx/type :label
               :text "⬇"
               :on-mouse-clicked (fn [_] (select-next-result tab-name))}
              {:fx/type :label
               :text "⬆"
               :on-mouse-clicked (fn [_] (select-prev-result tab-name))}]})

(defn- event-cell-props
  "List-cell factory describe fn: formatted header with an unread marker,
   blue text for kind-4 DMs, and the right-click context menu.
   Reads pre-computed display data from the entry map — NO DB reads.
   tab-names arrives as a param for the context menu submenus."
  [tab-name tab-names entry]
  (let [{:keys [header read? dm? event]} entry]
    {:text (str (if read? "  " "🔵") header)
     :wrap-text true
     :text-fill (if dm? :blue :black)
     :context-menu (context-menu-desc tab-name tab-names event)}))

(defn tab-content-view
  "cljfx description of one tab's content: the search bar on top and the
   event list below. Pure function of its params:
     tab        - the tab descriptor (only :name is used, for event handlers)
     tab-state  - the [:tabs :by-name tab-name] state map
                  ({:events [...] :search {...} :selected-id ...}), passed
                  in by the parent from ui-state
     tab-names  - changeable tab names for the context menu submenus
   Event entries are pre-computed display maps sorted newest first."
  [tab {:keys [events search selected-id]} tab-names]
  (let [tab-name (:name tab)
        entries (or events [])
        selected-entry (when (some? selected-id)
                         (first (filter #(= selected-id (:id %)) entries)))]
    {:fx/type :border-pane
     :top (search-bar-view tab-name search)
     :center {:fx/type ext.list-view/with-selection-props
              :props (cond-> {:on-selected-item-changed
                              (fn [entry]
                                (when (some? entry)
                                  (on-row-selected tab-name (:id entry))))}
                       (some? selected-entry)
                       (assoc :selected-item selected-entry))
              :desc {:fx/type :list-view
                     :items entries
                     :fixed-cell-size 65
                     :cell-factory {:fx/cell-type :list-cell
                                    :describe (fn [entry]
                                                (event-cell-props tab-name tab-names entry))}}}}))

;; ---------------------------------------------------------------------------
;; Event handlers — registered with the cross-component dispatch system.

(defmethod events/handle-event :tab/add-event [{:keys [tab-name event]}]
  (when-let [tab (tab-utils/get-tab-by-name tab-name)]
    (add-event-to-tab tab event)))

(defmethod events/handle-event :tab/mark-read [{:keys [event-id]}]
  "Dispatched by navigation/select-event! right after the DB read-marking.
   Updates the cached :read? flag so the unread marker clears immediately."
  (when (some? event-id)
    (mark-event-read-in-cache! event-id)))
