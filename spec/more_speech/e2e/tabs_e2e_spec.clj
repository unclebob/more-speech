(ns more-speech.e2e.tabs-e2e-spec
  "E2E tests for cljfx tab functionality. Runs headless."
  (:require
    [speclj.core :refer :all]
    [more-speech.e2e.test-harness :refer :all]
    [more-speech.config :as config]
    [more-speech.mem :refer :all]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.db.gateway :as gateway]
    [more-speech.nostr.util :as util]))

(describe "Tab Filtering E2E - cljfx"
  (before (setup-test-env))
  (after (teardown-test-env))

  (before (setup-main-window))
  (before (wait-for-ui))

  (it "allows all events when filters are empty"
    (let [event (make-test-event 1)
          tab {:name "test" :selected [] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 1)))

  (it "allows selected event ids"
    (let [event (make-test-event 42)
          tab {:name "test" :selected [42] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 42)))

  (it "blocks selected event ids"
    (let [event (make-test-event 42)
          tab {:name "test" :selected [42] :blocked [42]}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-not-have-event-in-tab "test" 42)))

  (it "allows selected pubkeys"
    (let [event (make-test-event 1 {:pubkey 100})
          tab {:name "test" :selected [100] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 1)))

  (it "blocks selected pubkeys"
    (let [event (make-test-event 1 {:pubkey 100})
          tab {:name "test" :selected [] :blocked [100]}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-not-have-event-in-tab "test" 1)))

  (it "allows events matching content regex"
    (let [event (make-test-event 1 {:content "hello world"})
          tab {:name "test" :selected ["hello"] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 1)))

  (it "rejects events not matching content regex"
    (let [event (make-test-event 1 {:content "hello world"})
          tab {:name "test" :selected ["goodbye"] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-not-have-event-in-tab "test" 1)))

  (it "allows events matching subject regex"
    (let [event (make-test-event 1 {:tags [[:subject "important"]]})
          tab {:name "test" :selected ["important"] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 1)))

  (it "allows events from trusted authors with :trusted filter"
    (set-mem :pubkey 99)
    (gateway/add-contacts (config/get-db) 99 [{:pubkey 10}])
    (let [event (make-test-event 1 {:pubkey 10})
          tab {:name "test" :selected [:trusted] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 1)))

  (it "rejects events from untrusted authors with :trusted filter"
    (set-mem :pubkey 99)
    (gateway/add-contacts (config/get-db) 99 [{:pubkey 10}])
    (let [event (make-test-event 1 {:pubkey 20})
          tab {:name "test" :selected [:trusted] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-not-have-event-in-tab "test" 1)))

  (it "allows events citing selected pubkeys in p tags"
    (let [event (make-test-event 1 {:tags [[:p (util/hexify 50)]]})
          tab {:name "test" :selected [50] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 1)))

  (it "allows events with selected root thread id"
    (let [event (make-test-event 1 {:tags [[:e (util/hexify 100) "" "root"]]})
          tab {:name "test" :selected [100] :blocked []}]
      (add-test-event event)
      (add-event-to-tab tab event)
      (wait-for-ui)
      (should-have-event-in-tab "test" 1))))

(describe "Tab Management E2E - cljfx"
  (before (setup-test-env))
  (after (teardown-test-env))

  (it "maintains tabs-list in mem"
    (setup-main-window)
    (wait-for-ui)
    (let [tabs (get-mem :tabs-list)]
      (should= 2 (count tabs))
      (should= "all" (:name (first tabs)))
      (should= "trusted" (:name (second tabs)))))

  (it "allows selecting tabs by name"
    (setup-main-window)
    (wait-for-ui)
    (select-tab "trusted")
    (wait-for-ui)
    (should-have-selected-tab 1)
    (should= 1 (get-mem :selected-tab)))

  (it "allows selecting tabs by index"
    (setup-main-window)
    (wait-for-ui)
    (select-tab 0)
    (wait-for-ui)
    (should-have-selected-tab 0)
    (should= 0 (get-mem :selected-tab))))
