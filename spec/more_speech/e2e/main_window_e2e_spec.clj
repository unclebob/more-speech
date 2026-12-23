(ns more-speech.e2e.main-window-e2e-spec
  "End-to-end tests for the cljfx main window. Runs headless."
  (:require
    [speclj.core :refer :all]
    [more-speech.e2e.test-harness :refer :all]
    [more-speech.config :as config]
    [more-speech.mem :refer :all]
    [more-speech.ui.cljfx.main-window :as cljfx-main]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.db.gateway :as gateway]))

(describe "Main Window E2E - cljfx"
  (before (setup-test-env))
  (after (teardown-test-env))

  (context "window initialization"
    (it "sets up the main window with default tabs"
      (setup-main-window)
      (wait-for-ui)
      (should-have-tab-count 2)
      (should= "all" (:name (first (get-mem :tabs-list))))
      (should= "trusted" (:name (second (get-mem :tabs-list)))))

    (it "stores the frame reference in mem"
      (setup-main-window)
      (wait-for-ui)
      (should (some? (get-mem :frame)))
      (should= :headless-frame (get-mem :frame))))

  (context "event handling"
    (it "adds events to the 'all' tab"
      (setup-main-window)
      (wait-for-ui)
      (let [event (make-test-event 100)]
        (add-test-event event)
        (add-event-to-tab {:name "all" :selected [] :blocked []} event)
        (wait-for-ui)
        (should-have-event-in-tab "all" 100)))

    (it "filters events based on tab criteria"
      (setup-main-window)
      (wait-for-ui)
      (let [event (make-test-event 200 {:pubkey 999})
            tab {:name "filtered" :selected [1] :blocked []}]
        (add-test-event event)
        (add-event-to-tab tab event)
        (wait-for-ui)
        (should-not-have-event-in-tab "filtered" 200))))

  (context "tab selection"
    (it "selects a tab by name"
      (setup-main-window)
      (wait-for-ui)
      (select-tab "trusted")
      (wait-for-ui)
      (should-have-selected-tab 1)
      (should= 1 (get-mem :selected-tab)))

    (it "selects a tab by index"
      (setup-main-window)
      (wait-for-ui)
      (select-tab 0)
      (wait-for-ui)
      (should-have-selected-tab 0)
      (should= 0 (get-mem :selected-tab)))))
