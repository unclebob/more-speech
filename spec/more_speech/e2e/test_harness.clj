;; Set before the ns form so the property is in place before any cljfx
;; namespace (transitively required below) loads: cljfx.api initializes the
;; JavaFX toolkit at load time unless this property is set, which fails on
;; headless machines (no display).
(System/setProperty "cljfx.skip-javafx-initialization" "true")

(ns more-speech.e2e.test-harness
  "E2E test harness for the cljfx UI. Runs headless (no JavaFX toolkit
   initialization) by setting config/test-run! before any UI setup."
  (:require
    [speclj.core :refer :all]
    [more-speech.config :as config]
    [more-speech.mem :refer :all]
    [more-speech.tab-utils :as tab-utils]
    [more-speech.ui.cljfx.main-window :as cljfx-main]
    [more-speech.ui.cljfx.tabs :as cljfx-tabs]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.db.gateway :as gateway]
    [more-speech.nostr.util :as util]))

(defn setup-test-env
  "Set up the test environment with in-memory DB and clean mem."
  []
  (config/test-run!)
  (config/set-db! :in-memory)
  (clear-mem)
  (state/reset-ui-state!)
  (set-mem :keys {:name "test-user"
                  :public-key "0000000000000000000000000000000000000000000000000000000000000001"
                  :private-key "0000000000000000000000000000000000000000000000000000000000000002"})
  (set-mem :pubkey 1)
  (set-mem :tabs-list [{:name "all" :selected [] :blocked []}
                       {:name "trusted" :selected [:trusted] :blocked []}]))

(defn teardown-test-env []
  (clear-mem)
  (state/reset-ui-state!)
  ;; Reset config state to avoid leaking into other tests
  (reset! config/test-run? false)
  (reset! config/db-type nil))

(defn setup-main-window
  "Set up the cljfx main window in headless mode. Returns the event handler."
  []
  (cljfx-main/setup-main-window))

(defn select-tab
  "Select a tab by name or index, mirroring cljfx main-window behavior.
   Updates both mem (persistent) and ui-state (ephemeral view state)."
  [tab-selector]
  (let [tab-index (if (number? tab-selector)
                    tab-selector
                    (tab-utils/get-tab-index tab-selector))]
    (when (some? tab-index)
      (set-mem :selected-tab tab-index)
      (state/select-tab! tab-index))))

(defn add-event-to-tab
  "Add an event to a specific tab using the cljfx tabs logic."
  [tab event]
  (cljfx-tabs/add-event-to-tab tab event))

(defn add-test-event
  "Add a test event to the database."
  [event]
  (gateway/add-event (config/get-db) event))

(defn make-test-event
  "Create a test event with sensible defaults."
  ([id]
   (make-test-event id {}))
  ([id overrides]
   (merge {:id id
           :pubkey 1
           :created-at (util/get-now)
           :kind 1
           :content (str "Test event " id)
           :tags []
           :sig "test-sig"}
          overrides)))

(defn wait-for-ui
  "Wait for UI to process events. Useful for async UI updates."
  ([] (wait-for-ui 100))
  ([ms]
   (Thread/sleep ms)))

;; Assertion helpers

(defn should-have-tab-count [expected-count]
  (let [tabs (get-mem :tabs-list)]
    (should= expected-count (count tabs))))

(defn should-have-event-in-tab [tab-name event-id]
  (let [entries (get-in (state/get-ui-state) [:tabs :by-name tab-name :events] [])]
    (should (some #(= event-id (:id %)) entries))))

(defn should-not-have-event-in-tab [tab-name event-id]
  (let [entries (get-in (state/get-ui-state) [:tabs :by-name tab-name :events] [])]
    (should-not (some #(= event-id (:id %)) entries))))

(defn should-have-selected-event [expected-id]
  (should= expected-id (get-in (state/get-ui-state) [:navigation :selected-event-id])))

(defn should-have-selected-tab [expected-index]
  (should= expected-index (get-in (state/get-ui-state) [:navigation :selected-tab-index])))
