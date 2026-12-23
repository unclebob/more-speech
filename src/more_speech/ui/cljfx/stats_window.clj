(ns more-speech.ui.cljfx.stats-window
  "cljfx/JavaFX implementation of the stats window (user stories §6).

  The window is a single Stage titled \"Stats\" containing a VBox of stat
  rows (label + value). Rows: Incoming events, Processed events, Backlog,
  Duplicate events, then one row per event kind (Kind:0...Kind:N, sorted).

  Migrated to the new architecture:
  - All ephemeral view state lives in state/*ui-state under
    [:windows :stats]; this namespace keeps no local state of its own.
  - A 1s java.util.Timer touches [:windows :stats :last-refresh] via
    state/update-ui-state!, which triggers a re-render because the
    renderer is mounted on state/*ui-state. The Timer instance itself is
    stored in ui-state at [:windows :stats :timer].
  - Stats counter values are domain data from mem, read ONCE at
    event-time (window open + each timer tick) into
    [:windows :stats :counters]; the view renders purely from that
    snapshot — no mem reads during render.
  - Kind rows are captured at open time only — new kinds that appear
    while the window is open do NOT get a row until the window is
    reopened (see ST-03).
  - Menu disabled state is read by main-window directly from ui-state
    ([:windows :stats :showing?]); the old vestigial mem flags are gone."
  (:require
    [more-speech.mem :refer :all]
    [more-speech.ui.cljfx.state :as state])
  (:import (java.util Timer TimerTask)))

;; ---------------------------------------------------------------------------
;; State helpers -- all view state lives at [:windows :stats].

(declare close-stats-window)

(defn- stats-state []
  (get-in (state/get-ui-state) [:windows :stats]))

(defn- read-counters
  "Snapshot the stats counters from mem. Event-time only (called from
   show-stats-window and the 1s refresh timer) — never from a view
   function. Returns {:incoming n :processed n :backlog n :duplicates n
   :kind-counts {kind n}}."
  []
  {:incoming (or (get-mem :incoming-events) 0)
   :processed (or (get-mem [:event-counter :total]) 0)
   :backlog (or (get-mem :websocket-backlog) 0)
   :duplicates (or (get-mem [:event-counter :dups]) 0)
   :kind-counts (or (get-mem [:event-counter :kinds]) {})})

;; ---------------------------------------------------------------------------
;; Stat row view

(defn- stat-row [label value]
  {:fx/type :h-box
   :spacing 10
   :children [{:fx/type :label
               :text label
               :pref-width 200
               :style "-fx-font-weight: bold;"}
              {:fx/type :label
               :text (str value)
               :pref-width 100}]})

;; ---------------------------------------------------------------------------
;; Main window view

(defn stats-window-view
  "Stage description for the stats window. Returns nil when not showing
   so it can sit in main-window's secondary windows list.
   Pure function of the [:windows :stats] state map passed in by the
   parent — counter values come from the :counters snapshot that
   event-time code (window open / 1s timer) read from mem once."
  [{:keys [showing? kinds counters]}]
  (when showing?
    (let [{:keys [incoming processed backlog duplicates kind-counts]} counters]
      {:fx/type :stage
       :showing true
       :title "Stats"
       :on-close-request (fn [_] (close-stats-window))
       :scene {:fx/type :scene
               :root {:fx/type :v-box
                      :spacing 10
                      :padding 20
                      :children (vec
                                  (concat
                                    [(stat-row "Incoming events:" (or incoming 0))
                                     (stat-row "Processed events:" (or processed 0))
                                     (stat-row "Backlog:" (or backlog 0))
                                     (stat-row "Duplicate events:" (or duplicates 0))]
                                    (map (fn [kind]
                                           (stat-row (str "Kind:" kind)
                                                     (or (get kind-counts kind) 0)))
                                         kinds)))}}})))

;; ---------------------------------------------------------------------------
;; 1s refresh timer

(defn- refresh-stats! []
  "Called by the 1s timer. Re-reads the counters from mem ONCE (event-time,
   outside the swap! — swap functions must be pure) into
   [:windows :stats :counters] and touches :last-refresh to trigger a
   re-render; the view function renders purely from the snapshot."
  (when (state/window-showing? :stats)
    (let [counters (read-counters)]
      (state/update-ui-state!
        (fn [s]
          (-> s
              (assoc-in [:windows :stats :counters] counters)
              (assoc-in [:windows :stats :last-refresh]
                        (System/currentTimeMillis))))))))

(defn- start-refresh-timer []
  (let [timer (Timer. "stats-timer")
        task (proxy [TimerTask] []
               (run [] (refresh-stats!)))]
    (.schedule timer task 1000 1000)
    timer))

;; ---------------------------------------------------------------------------
;; Lifecycle

(defn show-stats-window []
  "Open the stats window. Captures the current set of event kinds (new
   kinds appearing later need a reopen to get their own row).
   Visibility is tracked in ui-state; main-window reads
   [:windows :stats :showing?] to disable the Manage → Stats... menu
   item while the window is open."
  (when-not (state/window-showing? :stats)
    (let [kinds (sort (keys (or (get-mem [:event-counter :kinds]) {})))
          counters (read-counters)
          timer (start-refresh-timer)]
      (state/update-ui-state!
        (fn [s]
          (-> s
              (assoc-in [:windows :stats :kinds] (vec kinds))
              (assoc-in [:windows :stats :counters] counters)
              (assoc-in [:windows :stats :timer] timer))))
      (state/show-window! :stats))))

(defn close-stats-window []
  "Close the stats window. Cancels the refresh timer and hides the
   window via ui-state (which also re-enables the Manage → Stats...
   menu item in main-window)."
  (let [timer (get-in (stats-state) [:timer])]
    (when timer
      (.cancel ^Timer timer)))
  (state/update-ui-state!
    (fn [s]
      (-> s
          (assoc-in [:windows :stats :kinds] [])
          (assoc-in [:windows :stats :counters] {})
          (assoc-in [:windows :stats :timer] nil))))
  (state/hide-window! :stats))
