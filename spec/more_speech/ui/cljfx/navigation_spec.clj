(ns more-speech.ui.cljfx.navigation-spec
  (:require [more-speech.ui.cljfx.state :as state]
            [more-speech.ui.cljfx.events :as events]
            [speclj.core :refer :all]))

(describe "navigation history"
  (before (state/reset-ui-state!))

  (it "select-event! appends to history and resets back-count"
    (state/select-event! 0 1)
    (state/select-event! 0 2)
    (state/select-event! 0 3)
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2] [0 3]] history)
      (should= 0 back-count)
      (should= 3 selected-event-id)))

  (it "select-from-history! does NOT append to history or reset back-count"
    (state/select-event! 0 1)
    (state/select-event! 0 2)
    (state/select-event! 0 3)
    ;; Simulate: navigate-back! then select-from-history!
    (state/navigate-back!)
    (state/select-from-history! 0 2)
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2] [0 3]] history)  ; unchanged
      (should= 1 back-count)                   ; set by navigate-back!, not reset
      (should= 2 selected-event-id)))

  (it "back/forward through events/dispatch! preserves history"
    ;; Select 1, 2, 3
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 1})
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 2})
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 3})
    (let [{:keys [history selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2] [0 3]] history)
      (should= 3 selected-event-id))

    ;; Back → should select 2
    (events/dispatch! {:event/type :navigation/back})
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2] [0 3]] history)  ; unchanged
      (should= 1 back-count)
      (should= 2 selected-event-id))

    ;; Back → should select 1
    (events/dispatch! {:event/type :navigation/back})
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2] [0 3]] history)  ; unchanged
      (should= 2 back-count)
      (should= 1 selected-event-id))

    ;; Forward → should select 2
    (events/dispatch! {:event/type :navigation/forward})
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2] [0 3]] history)  ; unchanged
      (should= 1 back-count)
      (should= 2 selected-event-id)))

  (it "back at the beginning of history is a no-op"
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 1})
    (events/dispatch! {:event/type :navigation/back})
    (events/dispatch! {:event/type :navigation/back})  ; already at start
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1]] history)
      (should= 0 back-count)
      (should= 1 selected-event-id)))

  (it "forward at the end of history is a no-op"
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 1})
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 2})
    (events/dispatch! {:event/type :navigation/forward})  ; already at end
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2]] history)
      (should= 0 back-count)
      (should= 2 selected-event-id)))

  (it "new selection after going back resets back-count and truncates forward history"
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 1})
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 2})
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 3})
    (events/dispatch! {:event/type :navigation/back})  ; now at 2, back-count=1
    (events/dispatch! {:event/type :navigation/back})  ; now at 1, back-count=2
    ;; New selection: should append and reset
    (events/dispatch! {:event/type :navigation/select-event :tab-index 0 :event-id 4})
    (let [{:keys [history back-count selected-event-id]} (get-in (state/get-ui-state) [:navigation])]
      (should= [[0 1] [0 2] [0 3] [0 4]] history)
      (should= 0 back-count)
      (should= 4 selected-event-id))))
