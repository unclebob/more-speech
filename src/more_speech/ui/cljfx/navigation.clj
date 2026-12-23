(ns more-speech.ui.cljfx.navigation
  "Shared navigation operations. Single place for select-event logic.
   Eliminates circular deps between tabs and article_panel.

   [:navigation] in state/*ui-state is the AUTHORITATIVE source for all
   navigation state (selected-event-id, history, back-count). The DB is
   only touched for read-marking via nostr-events/mark-event-read."
  (:require [more-speech.ui.cljfx.state :as state]
            [more-speech.ui.cljfx.events :as events]
            [more-speech.mem :refer :all]
            [more-speech.nostr.events :as nostr-events]
            [more-speech.db.gateway :as gateway]
            [more-speech.config :refer [get-db]]
            [more-speech.logger.default :refer [log-pr]]))

(defn select-event!
  "Unified event selection. Called from tabs, article history, search results, hyperlinks.

   Navigation state updates and request-id assignment happen SYNCHRONOUSLY
   so rapid selections order deterministically. DB read-marking and article
   loading run async in a future. The request-id is assigned before the
   future starts, guaranteeing call-order assignment."
  [tab-index event-id & {:keys [from-history?]}]
  ;; Synchronous: assign request-id BEFORE any async work begins.
  ;; This ensures rapid clicks get request-ids in call order.
  (let [request-id (state/begin-article-load!)]
    ;; Synchronous: update navigation state (authoritative: state/*ui-state [:navigation])
    (if from-history?
      (state/select-from-history! tab-index event-id)
      (state/select-event! tab-index event-id))
    ;; Async: DB read-marking + article load
    (future
      (try
        (when-not from-history?
          (nostr-events/mark-event-read event-id)
          ;; Update the cached :read? flag in the tab event lists in the
          ;; same async flow as the DB read-marking, so the unread marker
          ;; (🔵) clears immediately. Handled by the tabs namespace.
          (events/dispatch! {:event/type :tab/mark-read :event-id event-id}))
        (events/dispatch! {:event/type :article/load
                           :event-id event-id
                           :request-id request-id})
        (catch Exception e
          (log-pr 1 'select-event! (.getMessage e)))))
    event-id))

(defn go-back! []
  (events/dispatch! {:event/type :navigation/back}))

(defn go-forward! []
  (events/dispatch! {:event/type :navigation/forward}))
