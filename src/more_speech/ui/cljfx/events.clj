(ns more-speech.ui.cljfx.events
  "Event dispatch system for the cljfx UI.

   Replaces requiring-resolve calls for cross-component communication.
   All cross-component communication goes through here. Components
   register handlers for the events they own; dispatchers never need
   to know who handles an event."
  (:require [more-speech.ui.cljfx.state :as state]))

;; Event multimethod - dispatch on :event/type
(defmulti handle-event :event/type)

;; Register event handlers:
(defmethod handle-event :navigation/select-event [{:keys [tab-index event-id from-history?]}]
  (if from-history?
    (state/select-from-history! tab-index event-id)
    (state/select-event! tab-index event-id))
  ;; Effect: load article (will be registered by article_panel)
  (let [request-id (state/begin-article-load!)]
    (handle-event {:event/type :article/load
                   :event-id event-id
                   :request-id request-id})))

(defmethod handle-event :navigation/back [_]
  (state/navigate-back!)
  (let [{:keys [history back-count]} (get-in (state/get-ui-state) [:navigation])
        pos (- (count history) back-count 1)
        [tab-index event-id] (nth history pos nil)]
    (when event-id
      ;; Directly update selection from history — do NOT go through
      ;; :navigation/select-event which would append to history again.
      (state/select-from-history! tab-index event-id)
      (let [request-id (state/begin-article-load!)]
        (handle-event {:event/type :article/load
                       :event-id event-id
                       :request-id request-id})))))

(defmethod handle-event :navigation/forward [_]
  (state/navigate-forward!)
  (let [{:keys [history back-count]} (get-in (state/get-ui-state) [:navigation])
        pos (- (count history) back-count 1)
        [tab-index event-id] (nth history pos nil)]
    (when event-id
      (state/select-from-history! tab-index event-id)
      (let [request-id (state/begin-article-load!)]
        (handle-event {:event/type :article/load
                       :event-id event-id
                       :request-id request-id})))))

(defmethod handle-event :window/show [{:keys [window-key]}]
  (state/show-window! window-key))

(defmethod handle-event :window/hide [{:keys [window-key]}]
  (state/hide-window! window-key))

(defmethod handle-event :tab/add-event [{:keys [tab-name event]}]
  ;; Will be implemented by tabs namespace
  nil)

(defmethod handle-event :tab/mark-read [{:keys [event-id]}]
  ;; Implemented by tabs namespace: updates the cached :read? flag in
  ;; [:tabs :by-name tab-name :events] after the DB read-marking, so the
  ;; unread marker disappears without waiting for a reload.
  nil)

(defmethod handle-event :tab/sync-descriptors [_]
  ;; Implemented by main-window namespace: copies mem :tabs-list into
  ;; ui-state [:tabs :descriptors] after any component modifies tab
  ;; descriptors in mem (e.g. tabs.clj context menus).
  nil)

(defmethod handle-event :article/load [{:keys [event-id request-id]}]
  ;; Implemented by article_panel namespace.
  ;; :request-id is optionally provided by the caller (e.g. navigation/select-event!
  ;; assigns it synchronously). If absent, the handler generates one.
  nil)

;; Convenience dispatch function:
(defn dispatch! [event]
  (handle-event event))
