(ns more-speech.ui.cljfx.tabs-window
  "cljfx/JavaFX implementation of the tabs manager window (user story 1.7).

   A single Stage titled 'Tabs Manager' with a TabPane containing one Tab
   per changeable tab (excludes 'all' and 'trusted'). Each tab shows three
   areas:
     - Selected list (ListView): numeric IDs + string regexes (keywords hidden)
     - Selection pattern TextField: type regex + Enter to add
     - Blocked list (ListView): blocked IDs

   List entries render as: event ID -> compact header, user ID -> formatted
   name, string -> 'match:<regex>'. Right-click shows a ContextMenu with
   Select (known event), Get Info... (known user), Remove from tab (always).

   A 1s repaint timer upgrades IDs to names as profiles arrive. On close:
   write tabs to disk, clear memory, cancel timer. The Manage > Tabs... menu
   item is disabled while the window is open (main-window reads
   [:windows :tabs-manager :showing?] from ui-state to set the menu item's
   :disable prop).

   Migrated to the new architecture: ephemeral state lives in
   state/*ui-state under [:windows :tabs-manager] (:showing?, :timer,
   :last-refresh and :tabs). Filter display data (rendered text plus
   :event?/:user? flags per item) is PRE-COMPUTED at event-time — on
   window open, on each 1s timer tick, and after every filter
   add/remove — into [:windows :tabs-manager :tabs], so cell rendering
   never queries the DB and every view is a pure function of the state
   map passed in by the parent. Event selection goes through
   navigation/select-event! — no requiring-resolve. The 1s timer
   refreshes the display-data snapshot (upgrading IDs to names as
   profiles arrive) and touches :last-refresh, which re-renders the
   whole component tree."
  (:require
    [more-speech.bech32 :as bech32]
    [more-speech.config :as config]
    [more-speech.data-storage :as data-storage]
    [more-speech.db.gateway :as gateway]
    [more-speech.mem :refer :all]
    [more-speech.nostr.protocol :as protocol]
    [more-speech.nostr.util :as util]
    [more-speech.tab-utils :as tab-utils]
    [more-speech.ui.dialogs :as dialogs]
    [more-speech.ui.formatters :as formatters]
    [more-speech.ui.formatter-util :as f-util]
    [more-speech.ui.cljfx.navigation :as navigation]
    [more-speech.ui.cljfx.state :as state])
  (:import (java.util Timer TimerTask)))

;; ---------------------------------------------------------------------------
;; State access — window state lives at [:windows :tabs-manager]. View
;; functions receive their state map as a parameter from the parent;
;; only event-time code (timer/lifecycle/refresh) reads the global atom.

;; ---------------------------------------------------------------------------
;; Re-render plumbing

;; ---------------------------------------------------------------------------
;; Filter item display data (TX-02) — pre-computed at event-time

(defn- precompute-filter-item
  "Event-time: build the display data for one filter list entry.
   Numeric IDs that resolve to events show a compact header; other
   numeric IDs show a formatted user name; strings show as
   'match:<regex>'. Also captures :event?/:user? flags so the view's
   context menu needs no DB queries. Returns
   {:item ... :text ... :event? ... :user? ...}."
  [item]
  (if (number? item)
    (let [db (config/get-db)
          event (gateway/get-event db item)
          profile (gateway/get-profile db item)]
      {:item item
       :text (if (some? event)
               (or (formatters/format-header event :menu-item) (str item))
               (formatters/format-user-id item 70 40))
       :event? (some? event)
       :user? (some? profile)})
    {:item item
     :text (if (string? item) (str "match:" item) (str item))
     :event? false
     :user? false}))

(defn- build-tabs-display-data
  "Event-time: pre-compute the filter display data for all changeable
   tabs. Keywords in :selected are hidden (TX-02). Reads the tab
   descriptors from mem and resolves each item against the DB once per
   refresh; the result is stored in ui-state and passed to the views."
  []
  (mapv (fn [tab]
          {:name (:name tab)
           :selected (mapv precompute-filter-item
                           (filter #(or (number? %) (string? %))
                                   (:selected tab)))
           :blocked (mapv precompute-filter-item (:blocked tab))})
        (tab-utils/get-changeable-tab-descriptors)))

;; ---------------------------------------------------------------------------
;; Re-render plumbing

(defn- refresh-tabs-display-data!
  "Event-time: recompute the filter display data from mem/DB and store
   it in [:windows :tabs-manager :tabs], touching :last-refresh so the
   renderer re-renders. Called on window open, on each 1s timer tick
   (upgrades IDs to names as profiles arrive), and after filter
   add/remove. Views never call this — they render the snapshot.
   The mem/DB reads happen OUTSIDE the swap! (swap functions must be
   pure — they may be retried on contention)."
  []
  (let [tabs (build-tabs-display-data)]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :tabs-manager :tabs] tabs)
            (assoc-in [:windows :tabs-manager :last-refresh]
                      (System/currentTimeMillis)))))))

;; ---------------------------------------------------------------------------
;; Context menu actions (TX-04)

(defn- select-event!
  "Select a known event: load it and navigate to it. Uses the shared
   navigation path (navigation/select-event!) so history, read-marking
   and article loading all stay in sync — no requiring-resolve."
  [id]
  (let [tab-index (get-in (state/get-ui-state) [:navigation :selected-tab-index] 0)]
    (navigation/select-event! tab-index id)))

(defn- show-user-info!
  "Show profile info for a known user via the UI-agnostic dialog system."
  [id]
  (let [profile (gateway/get-profile (config/get-db) id)
        hex-id (util/hexify id)
        npub (try
               (bech32/encode "npub" id)
               (catch Exception _e hex-id))
        name (or (:name profile) (f-util/abbreviate hex-id 20))
        about (or (:about profile) "")
        message (format "Name: %s\nHex: %s\nNpub: %s\nAbout: %s"
                        name hex-id npub about)]
    (dialogs/alert message)))

(defn- remove-filter!
  "Remove a filter entry from a tab's :selected or :blocked list."
  [tab-name key item]
  (tab-utils/remove-id-from-tab tab-name key item)
  (refresh-tabs-display-data!))

(defn- filter-context-menu-desc
  "Context menu for a filter list entry, built from the pre-computed
   :event?/:user? flags in the display-data map — NO DB queries at
   render time. 'Select' appears for known events, 'Get Info...' for
   known users, 'Remove from tab' always. The menu actions themselves
   run at event-time and may query the DB."
  [tab-name key {:keys [item event? user?]}]
  (let [items (cond-> []
                event?
                (conj {:fx/type :menu-item
                       :text "Select"
                       :on-action (fn [_] (select-event! item))})

                (and user? (not event?))
                (conj {:fx/type :menu-item
                       :text "Get Info..."
                       :on-action (fn [_] (show-user-info! item))})

                true
                (conj {:fx/type :menu-item
                       :text "Remove from tab"
                       :on-action (fn [_] (remove-filter! tab-name key item))}))]
    {:fx/type :context-menu
     :items items}))

(defn- filter-cell-props
  "List-cell factory describe fn: pre-computed text + right-click
   context menu. Reads only the display-data map — NO DB queries."
  [tab-name key display-item]
  {:text (:text display-item)
   :context-menu (filter-context-menu-desc tab-name key display-item)})

;; ---------------------------------------------------------------------------
;; Regex input (TX-03)

(defn- add-regex-to-tab!
  "Enter in the Selection pattern field: add the regex to the tab's
   :selected filters, clear the field, persist. Empty expressions match
   any text; invalid regexes are logged (caught at filter time), no dialog."
  [tab-name text-field]
  (let [regex (.getText text-field)]
    (.clear text-field)
    (when (seq regex)
      (tab-utils/add-filter-to-tab tab-name :selected regex)
      (refresh-tabs-display-data!))))

;; ---------------------------------------------------------------------------
;; Tab content view

(defn- filter-list-view
  "A ListView of pre-computed filter display items with custom cell
   rendering and context menus. Pure function of its params."
  [tab-name key items]
  {:fx/type :list-view
   :pref-height 150
   :items (vec items)
   :cell-factory {:fx/cell-type :list-cell
                  :describe (fn [item]
                              (filter-cell-props tab-name key item))}})

(defn- tab-config-view
  "View for one changeable tab: Selected list, Selection pattern field,
   Blocked list. Rendered purely from the tab's pre-computed display
   data map {:name .. :selected [display-item ..] :blocked [...]} —
   keywords in :selected were already hidden at pre-compute time (TX-02)."
  [{:keys [name selected blocked]}]
  (let [tab-name name]
    {:fx/type :v-box
     :spacing 10
     :padding 10
     :children [{:fx/type :label
                 :text "Selected"
                 :style "-fx-font-weight: bold;"}
                (filter-list-view tab-name :selected selected)
                {:fx/type :h-box
                 :spacing 10
                 :alignment :center-left
                 :children [{:fx/type :label :text "Selection pattern:"}
                            {:fx/type :text-field
                             :prompt-text "regex + Enter to add"
                             :on-action (fn [e]
                                          (add-regex-to-tab! tab-name (.getSource e)))
                             :h-box/hgrow :always}]}
                {:fx/type :label
                 :text "Blocked"
                 :style "-fx-font-weight: bold;"}
                (filter-list-view tab-name :blocked blocked)]}))

;; ---------------------------------------------------------------------------
;; Lifecycle: show / close / timer (TX-01, TX-05). The timer handle
;; lives in ui-state under [:windows :tabs-manager :timer]; each tick
;; touches :last-refresh, which re-renders the whole component tree.

(defn- collect-all-filter-ids
  "Collect all numeric IDs from :selected and :blocked across all
   changeable tabs, for profile/contact/note requests on open."
  []
  (let [tabs (tab-utils/get-changeable-tab-descriptors)]
    (vec (distinct
           (mapcat (fn [tab]
                     (filter number?
                             (concat (:selected tab) (:blocked tab))))
                   tabs)))))

(defn- stop-repaint-timer! []
  (when-let [^Timer timer (get-in (state/get-ui-state) [:windows :tabs-manager :timer])]
    (.cancel timer)))

(defn- start-repaint-timer!
  "Start the 1s repaint timer (TX-01). Each tick refreshes the filter
   display-data snapshot in ui-state (upgrading IDs to names as
   profiles arrive) and touches :last-refresh to trigger a re-render.
   Returns the timer."
  []
  (stop-repaint-timer!)
  (let [timer (Timer. "Tabs window timer")
        task (proxy [TimerTask] []
               (run []
                 (when (state/window-showing? :tabs-manager)
                   (refresh-tabs-display-data!))))]
    (.schedule timer task 1000 1000)
    timer))

(defn show-tabs-window
  "Open the Tabs Manager window (TX-01). Requests profiles/contacts/notes
   for all filter IDs and pre-computes the filter display data into
   ui-state. The Manage > Tabs... menu item is disabled while open
   (main-window reads [:windows :tabs-manager :showing?])."
  []
  (let [all-ids (collect-all-filter-ids)]
    (protocol/request-profiles-and-contacts-for all-ids)
    (protocol/request-notes all-ids))
  (state/show-window! :tabs-manager
    {:timer (start-repaint-timer!)
     :tabs (build-tabs-display-data)}))

(defn close-tabs-window
  "Close the Tabs Manager window (TX-05): write tabs to disk, clear
   memory, cancel the repaint timer. The menu item is re-enabled because
   :showing? becomes false."
  []
  (stop-repaint-timer!)
  (data-storage/write-tabs)
  ;; Clear any tabs-window-specific mem entries
  (set-mem :tabs-window nil)
  (state/hide-window! :tabs-manager {:timer nil :tabs []}))

;; ---------------------------------------------------------------------------
;; Root view — pure function of the [:windows :tabs-manager] state map
;; passed in by the parent; renders the pre-computed display data.

(defn tabs-window-view
  "Stage description for the Tabs Manager. Returns nil when not showing
   so it can sit in main-window's secondary windows list. Pure function
   of the window state map — no mem/DB reads during render."
  [{:keys [showing? tabs]}]
  (when showing?
    {:fx/type :stage
     :showing true
     :title "Tabs Manager"
     :width 700
     :height 600
     :on-close-request (fn [_] (close-tabs-window))
     :scene {:fx/type :scene
             :root {:fx/type :tab-pane
                    :tabs (mapv (fn [tab]
                                  {:fx/type :tab
                                   :text (str (:name tab))
                                   :closable false
                                   :content {:fx/type :scroll-pane
                                             :fit-to-width true
                                             :content (tab-config-view tab)}})
                                tabs)}}}))
