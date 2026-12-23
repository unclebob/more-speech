(ns more-speech.ui.cljfx.main-window
  "cljfx/JavaFX implementation of the main application window.

  The main window is a single Stage (1000x1000) whose scene root is a
  BorderPane: the MenuBar lives INSIDE the scene as :top, and a vertical
  50/50 SplitPane sits at :center with the TabPane (one Tab per entry in
  (get-mem :tabs-list)) above the article panel. Secondary windows (edit,
  relay manager, stats, users, profile, tabs manager) are mounted as
  siblings of the main stage via fx/ext-many.

  All UI state lives in state/*ui-state (more-speech.ui.cljfx.state).
  The renderer mounted on state/*ui-state re-renders the whole component
  tree on every swap!, so every state change must flow through
  state/update-ui-state!. Cross-component communication goes through
  events/dispatch! (more-speech.ui.cljfx.events). Rendering itself is
  always enqueued by cljfx on the JavaFX application thread, so swap! is
  safe from any thread."
  (:require
    [cljfx.api :as fx]
    [cljfx.platform :as platform]
    [cljfx.ext.tab-pane :as ext.tab-pane]
    [clojure.core.async :as async]
    [more-speech.config :as config]
    [more-speech.logger.default :refer [log-pr]]
    [more-speech.mem :refer :all :as mem]
    [more-speech.nostr.event-dispatcher :as handlers]
    [more-speech.tab-utils :as tab-utils]
    [more-speech.tabs-defaults :as tabs-defaults]
    [more-speech.ui.cljfx.article-panel :as article-panel]
    [more-speech.ui.cljfx.dialogs :as dialogs]
    [more-speech.ui.cljfx.edit-window :as edit-window]
    [more-speech.ui.cljfx.events :as events]
    [more-speech.ui.cljfx.profile-window :as profile-window]
    [more-speech.ui.cljfx.relay-manager :as relay-manager]
    [more-speech.ui.cljfx.show-user-info :as show-user-info]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.ui.cljfx.stats-window :as stats-window]
    [more-speech.ui.cljfx.tabs :as tabs]
    [more-speech.ui.cljfx.tabs-window :as tabs-window]
    [more-speech.ui.cljfx.users-window :as users-window]
    [more-speech.ui.dialogs :as ui-dialogs])
  (:import (java.util Timer TimerTask)
           (javafx.scene.control ContextMenu MenuItem)))

;; ---------------------------------------------------------------------------
;; Helpers

(defn- headless? []
  (config/is-test-run?))

(defn- tabs-from-mem
  "Current tab descriptors from mem, with the default all/trusted tabs
  guaranteed to be present (shared logic lives in more-speech.tabs-defaults)."
  []
  (-> (or (get-mem :tabs-list) [])
      tabs-defaults/ensure-tab-list-has-defaults
      vec))

(defn- sync-tabs!
  "Sync tab descriptors from mem into ui-state under [:tabs :descriptors].
  Calling this triggers a re-render because the renderer is mounted on
  state/*ui-state. Called after any operation that modifies the tabs list
  (new/rename/delete/add-pattern) and periodically by the repaint timer.
  Also maintains [:tabs :order] (tab names in display order) so
  state/select-from-history! can map a tab-index back to a tab name and
  sync the per-tab row highlight.
  Note: per-tab event/search data lives under [:tabs :by-name ...] and is
  managed directly by the tabs namespace."
  []
  (let [tabs (tabs-from-mem)]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:tabs :descriptors] tabs)
            (assoc-in [:tabs :order] (mapv :name tabs)))))))

;; ---------------------------------------------------------------------------
;; Event intake

(defn add-event
  "Offer a new text event to every tab (deduplicated via node-map).
  tabs/add-event-to-tab updates state/*ui-state which auto-triggers
  re-renders. Runs on the FX thread when the UI is up."
  [event]
  (when (empty? (get-mem [:node-map (:id event)]))
    (doseq [tab (get-mem :tabs-list)]
      (tabs/add-event-to-tab tab event))))

(defrecord CljfxHandler []
  handlers/event-handler
  (handle-text-event [_handler event]
    (if (headless?)
      (add-event event)
      (fx/on-fx-thread (add-event event))))
  (immediate-add-text-event [_handler event]
    (add-event event)))

;; ---------------------------------------------------------------------------
;; Event handlers for tab operations. These bridge mem updates (persistent
;; data) with ui-state updates (which trigger re-renders).

(defmethod events/handle-event :tab/new [_]
  (let [new-name (ui-dialogs/input "New tab name:")]
    (when (seq new-name)
      (tab-utils/add-tab-to-tabs-list (tab-utils/unduplicate-tab-name new-name))
      (sync-tabs!))))

(defmethod events/handle-event :tab/rename [{:keys [tab-name]}]
  (let [new-name (ui-dialogs/input (format "Rename %s to:" tab-name)
                                   :value tab-name)]
    (when (and (seq new-name) (not= new-name tab-name))
      (let [new-name (tab-utils/unduplicate-tab-name new-name)]
        (tab-utils/change-tabs-list-name tab-name new-name)
        ;; Carry the per-tab ui-state over to the new name so the tab
        ;; keeps its events and search state.
        (state/update-ui-state!
          (fn [s]
            (let [tab-data (get-in s [:tabs :by-name tab-name])]
              (-> s
                  (assoc-in [:tabs :by-name new-name] tab-data)
                  (update-in [:tabs :by-name] dissoc tab-name)))))
        (sync-tabs!)))))

(defmethod events/handle-event :tab/delete [{:keys [tab-name]}]
  (when (ui-dialogs/confirm (format "Confirm delete %s" tab-name))
    (tab-utils/delete-tab-from-tabs-list tab-name)
    ;; Clean up per-tab ui-state
    (state/update-ui-state! update-in [:tabs :by-name] dissoc tab-name)
    (sync-tabs!)))

(defmethod events/handle-event :tab/add-pattern [{:keys [tab-name]}]
  (let [pattern (ui-dialogs/input "pattern:")]
    (when (seq pattern)
      (tab-utils/add-filter-to-tab tab-name :selected pattern)
      (sync-tabs!))))

(defmethod events/handle-event :tab/sync-descriptors [_]
  ;; Single sync point for tab descriptor changes made outside this
  ;; namespace (e.g. tabs.clj context menus: add/block author/note,
  ;; <new-tab>). Copies mem :tabs-list into ui-state so the change is
  ;; visible immediately instead of waiting for the periodic repaint.
  (sync-tabs!))

(defmethod events/handle-event :tab/select [{:keys [tab-index]}]
  (set-mem :selected-tab tab-index)
  (state/select-tab! tab-index))

(defmethod events/handle-event :window/close-main [_]
  (state/update-ui-state! assoc-in [:main :visible?] false)
  (when-let [send-chan (get-mem :send-chan)]
    (future (async/>!! send-chan [:closed]))))

;; ---------------------------------------------------------------------------
;; Event handlers for menu actions. All secondary windows now manage
;; their own ui-state visibility inside their show functions, so these
;; handlers just delegate.

(defmethod events/handle-event :menu/show-relays [_]
  (relay-manager/show-relay-manager))

(defmethod events/handle-event :menu/show-stats [_]
  (stats-window/show-stats-window))

(defmethod events/handle-event :menu/show-users [_]
  (users-window/show-users-window))

(defmethod events/handle-event :menu/show-profile [_]
  (profile-window/show-profile-window))

(defmethod events/handle-event :menu/show-tabs-manager [_]
  (tabs-window/show-tabs-window))

;; ---------------------------------------------------------------------------
;; Menu bar. It lives INSIDE the scene, as :top of the BorderPane
;; (NOT as :menu-bar on the stage).

(defn- menu-item-view [{:keys [text on-action disable]}]
  {:fx/type :menu-item
   :text text
   :on-action on-action
   :disable (or disable false)})

(defn- menu-view [{:keys [text items]}]
  {:fx/type :menu
   :text text
   :items (mapv menu-item-view items)})

(defn menubar-view
  "Pure function of state. Reads window visibility from ui-state."
  [ui-state]
  (let [tabs-window-open? (get-in ui-state [:windows :tabs-manager :showing?] false)
        relays-window-open? (get-in ui-state [:windows :relay-manager :showing?] false)
        stats-window-open? (get-in ui-state [:windows :stats :showing?] false)]
    {:fx/type :menu-bar
     :menus [(menu-view
               {:text "Manage"
                :items [{:text "Relays..."
                         :disable relays-window-open?
                         :on-action (fn [_] (events/dispatch! {:event/type :menu/show-relays}))}
                        {:text "Stats..."
                         :disable stats-window-open?
                         :on-action (fn [_] (events/dispatch! {:event/type :menu/show-stats}))}
                        {:text "Users..."
                         :on-action (fn [_] (events/dispatch! {:event/type :menu/show-users}))}
                        {:text "Profile..."
                         :on-action (fn [_] (events/dispatch! {:event/type :menu/show-profile}))}
                        {:text "Tabs..."
                         :disable tabs-window-open?
                         :on-action (fn [_] (events/dispatch! {:event/type :menu/show-tabs-manager}))}]})]}))

;; ---------------------------------------------------------------------------
;; Main window title

(defn- make-main-window-title
  "Pure function of the user-name snapshot in ui-state ([:main :user-name],
   populated from mem at setup and on profile save) — no mem reads at
   render time."
  [user-name]
  (let [title (str "More-Speech: " (or user-name "unknown") " - " config/version)]
    (if (config/is-test-run?)
      (str title " - TEST")
      title)))

;; ---------------------------------------------------------------------------
;; Tab header context menu: New tab..., Change name..., Delete <name>...,
;; Add pattern... Rename and delete are disabled for the protected
;; "all"/"trusted" tabs. All operations go through events/dispatch!.

(defn- tab-menu-item [text on-action disable?]
  (let [mi (MenuItem. (str text))]
    (.setDisable mi (boolean disable?))
    (.setOnAction mi (reify javafx.event.EventHandler
                       (handle [_ _event]
                         (on-action))))
    mi))

(defn- show-tab-context-menu [^javafx.scene.input.ContextMenuEvent e tab-name]
  (let [protected? (tab-utils/is-unchangeable-tab-name tab-name)
        cm (ContextMenu.)]
    (doseq [mi [(tab-menu-item "New tab..."
                               #(events/dispatch! {:event/type :tab/new})
                               false)
                (tab-menu-item "Change name..."
                               #(events/dispatch! {:event/type :tab/rename :tab-name tab-name})
                               protected?)
                (tab-menu-item (str "Delete " tab-name "...")
                               #(events/dispatch! {:event/type :tab/delete :tab-name tab-name})
                               protected?)
                (tab-menu-item "Add pattern..."
                               #(events/dispatch! {:event/type :tab/add-pattern :tab-name tab-name})
                               false)]]
      (.add (.getItems cm) mi))
    (.show cm (.getSource e) (.getScreenX e) (.getScreenY e))))

;; ---------------------------------------------------------------------------
;; Tab pane. Selection is handled through the cljfx tab-pane selection
;; extension (:selected-index / :on-selected-index-changed), NOT through
;; :on-selection-changed on individual tabs. Selection changes are
;; dispatched as events.

(defn tab-pane-view
  "Pure function of state. Reads tab descriptors and selected index from
  the ui-state map, and passes each tab's state sub-map (plus the
  changeable tab names for context menus) down to tab-content-view."
  [ui-state]
  (let [tabs (get-in ui-state [:tabs :descriptors] [])
        by-name (get-in ui-state [:tabs :by-name] {})
        ;; Changeable tab names for the row context menus, derived from
        ;; the descriptors already in ui-state (pure predicate, no mem
        ;; read during render).
        changeable-tab-names (vec (remove tab-utils/is-unchangeable-tab-name
                                          (map :name tabs)))
        selected-tab-index (get-in ui-state [:navigation :selected-tab-index] 0)
        tab-count (count tabs)
        selected-index (if (zero? tab-count)
                         0
                         (-> (or selected-tab-index 0)
                             (max 0)
                             (min (dec tab-count))))]
    {:fx/type ext.tab-pane/with-selection-props
     :props {:selected-index selected-index
             :on-selected-index-changed
             (fn [idx]
               (events/dispatch! {:event/type :tab/select :tab-index idx}))}
     :desc {:fx/type :tab-pane
            :tabs (mapv (fn [tab]
                          (let [tab-name (str (:name tab))]
                            {:fx/type :tab
                             :closable false
                             ;; The header is a Label because Tab itself is
                             ;; not a Node and cannot host the context menu.
                             :graphic {:fx/type :label
                                       :text tab-name
                                       :on-context-menu-requested
                                       (fn [e] (show-tab-context-menu e tab-name))}
                             :content (tabs/tab-content-view tab
                                                             (get by-name (:name tab))
                                                             changeable-tab-names)}))
                        tabs)}}))

;; ---------------------------------------------------------------------------
;; Root view: BorderPane with the MenuBar at :top and a vertical 50/50
;; SplitPane at :center (TabPane above, article panel below).

(defn root-view
  "Pure function of state. Passes the [:article] sub-map down to the
   article panel."
  [ui-state]
  {:fx/type :border-pane
   :top (menubar-view ui-state)
   :center {:fx/type :split-pane
            :orientation :vertical
            :divider-positions [0.5]
            :items [(tab-pane-view ui-state)
                    (article-panel/article-panel-view (:article ui-state))]}})

;; ---------------------------------------------------------------------------
;; Main stage

(defn main-window-view
  "Pure function of state."
  [ui-state]
  {:fx/type :stage
   :showing (get-in ui-state [:main :visible?] true)
   :title (make-main-window-title (get-in ui-state [:main :user-name]))
   :width (get-in ui-state [:main :width] 1000)
   :height (get-in ui-state [:main :height] 1000)
   :on-close-request (fn [_]
                       (events/dispatch! {:event/type :window/close-main}))
   :scene {:fx/type :scene
           :root (root-view ui-state)}})

;; ---------------------------------------------------------------------------
;; Secondary windows, mounted as siblings of the main stage. Each child gets
;; a stable :fx/key so cljfx's many-lifecycle matches components across
;; renders even when hidden windows (nil descriptions) are filtered out.
;;
;; Every child view is a pure function of the state sub-map passed in
;; here — no child re-reads the global atom during render.

(defn- keyed [k desc]
  (when (some? desc)
    (assoc desc :fx/key k)))

(defn secondary-windows-view
  "Pure function of state. Passes each window's [:windows k] sub-map
   (and [:tabs :info-event] for the event info window) down to the
   child views."
  [{:keys [windows tabs]}]
  [(keyed ::edit-window (edit-window/edit-window-view (:edit windows)))
   (keyed ::relay-manager (relay-manager/relay-manager-view (:relay-manager windows)))
   (keyed ::stats-window (stats-window/stats-window-view (:stats windows)))
   (keyed ::users-window (users-window/users-window-view (:users windows)))
   (keyed ::profile-window (profile-window/profile-window-view (:profile windows)))
   (keyed ::user-profile-window (show-user-info/user-profile-window-view (:user-profile windows)))
   (keyed ::tabs-window (tabs-window/tabs-window-view (:tabs-manager windows)))
   (keyed ::tabs-event-info (tabs/event-info-window-view (:info-event tabs)))])

(defn app-view
  "Top-level view: main stage + secondary windows via fx/ext-many.
  Pure function of state."
  [ui-state]
  {:fx/type fx/ext-many
   :desc (vec (remove nil?
                      (cons (keyed ::main-window (main-window-view ui-state))
                            (secondary-windows-view ui-state))))})

;; ---------------------------------------------------------------------------
;; Background timers: repaint every 3s (gated on :refresh-main-window),
;; article reload every 1s, prune tabs per config, mem conform every 5s in
;; test runs. All state updates go through state/update-ui-state! (via
;; sync-tabs!) which triggers re-renders.

(defn- repaint-main-window! []
  (when-not (headless?)
    (when (get-mem :refresh-main-window)
      (set-mem :refresh-main-window false)
      (sync-tabs!)
      ;; The flag also means profile/reaction/zap metadata has arrived
      ;; since the rows were inserted; refresh the cached event display
      ;; data so headers don't show stale values. Runs on the timer
      ;; thread (event-time), so the DB reads inside are acceptable.
      (tabs/refresh-event-display!))))

(defn setup-main-timer []
  (let [main-timer (Timer. "main timer")
        spec-task (proxy [TimerTask] []
                     (run [] (mem/conform-mem)))
        prune-tabs-task (proxy [TimerTask] []
                          (run [] (tabs/prune-tabs)))
        repaint-task (proxy [TimerTask] []
                       (run [] (repaint-main-window!)))
        reload-article-task (proxy [TimerTask] []
                              (run [] (article-panel/reload-article)))
        prune-tabs-frequency (* config/prune-tabs-frequency-in-minutes 60 1000)]
    (.schedule main-timer
               prune-tabs-task
               (long prune-tabs-frequency)
               (long prune-tabs-frequency))
    (.schedule main-timer repaint-task 3000 3000)
    (.schedule main-timer reload-article-task 1000 1000)
    (when (config/is-test-run?)
      (.schedule main-timer spec-task 5000 5000))
    main-timer))

;; ---------------------------------------------------------------------------
;; Main window setup. In headless mode (test runs) all JavaFX initialization
;; is skipped. The renderer is mounted on state/*ui-state so any swap! on
;; that atom re-renders the whole component tree.

(defn setup-main-window
  "Set up the main window. Returns the event handler."
  []
  (if (headless?)
    (do
      (dialogs/init-headless!)
      (set-mem :frame :headless-frame)
      (log-pr 2 'setup-main-window 'headless-mode)
      (setup-main-timer)
      (->CljfxHandler))
    (do
      (dialogs/init!)
      ;; Dev/test JVM opts set cljfx.skip-javafx-initialization=true so
      ;; headless test runs can load cljfx namespaces without a display.
      ;; When actually showing the GUI, initialize the JavaFX toolkit
      ;; explicitly here (no-op when it was already initialized at load).
      (platform/initialize)
      ;; Initialize ui-state with current data from mem.
      (state/update-ui-state!
        (fn [s]
          (let [tabs (tabs-from-mem)]
            (-> s
                (assoc-in [:main :visible?] true)
                (assoc-in [:main :user-name] (or (:name (get-mem :keys)) "unknown"))
                (assoc-in [:navigation :selected-tab-index] (or (get-mem :selected-tab) 0))
                (assoc-in [:tabs :descriptors] tabs)
                (assoc-in [:tabs :order] (mapv :name tabs))))))
      (let [renderer (fx/create-renderer
                       :middleware (fx/wrap-map-desc
                                     (fn [desc]
                                       (assoc desc :fx/type app-view)))
                       :opts {})]
        (fx/mount-renderer state/*ui-state renderer))
      (setup-main-timer)
      (log-pr 2 'setup-main-window 'creating-cljfx-handler)
      (->CljfxHandler))))
