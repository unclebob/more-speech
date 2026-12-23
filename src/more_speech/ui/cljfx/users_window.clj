(ns more-speech.ui.cljfx.users-window
  "cljfx implementation of the users window (user stories section 4.1).

   Stage titled \"Users\" with a 3-column layout: the Trusted list
   (left), the operation buttons <-Trust / Untrust-> / Reload (middle)
   and the selection panel (right) with the Recent users / Web of
   trust radio buttons above a ListView.

   - Recent users: authors active in the last 24h, minus trusted.
   - Web of trust: 2nd-degree contacts, minus trusted.
   - Trust: petname dialog (validated, retry loop) -> entrust; the
     contact list is published when the window closes.
   - Untrust: removes from contacts and publishes immediately.
   - Right-click a user: Get Info... + Add author to tab submenu.
   - On close: if the contact list changed, publish it and reconnect
     all relays.
   - A 1s timer re-renders while the window is open so formatted names
     update as profiles arrive.

   Migrated to the new architecture: all ephemeral state lives in
   state/*ui-state under [:windows :users] (including the refresh
   timer handle). The renderer is mounted on state/*ui-state, so every
   state/update-ui-state! re-renders the component tree. Trust/untrust
   button clicks go through events/dispatch!. The view is a pure
   function of the [:windows :users] state map passed in by the parent
   (main-window/secondary-windows-view) and returns nil when the window
   is hidden. User lists are presentation data derived from mem/DB and
   are stored in ui-state."
  (:require
    [cljfx.ext.list-view :as ext.list-view]
    [clojure.set :as set]
    [more-speech.config :as config]
    [more-speech.config :refer [get-db]]
    [more-speech.db.gateway :as gateway]
    [more-speech.mem :refer :all]
    [more-speech.nostr.contact-list :as contact-list]
    [more-speech.nostr.event-composers :as composers]
    [more-speech.nostr.protocol :as protocol]
    [more-speech.nostr.trust-updater :as trust-updater]
    [more-speech.nostr.util :as util]
    [more-speech.tab-utils :as tab-utils]
    [more-speech.ui.formatters :as formatters]
    [more-speech.ui.cljfx.events :as events]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.ui.cljfx.tabs :as tabs]
    [more-speech.ui.cljfx.user-info-interface :as user-info-interface])
  (:import (java.util Timer TimerTask)))

;; ---------------------------------------------------------------------------
;; State accessors — all view state lives at [:windows :users].

(defn- users-state
  "The users window's state map."
  []
  (get-in (state/get-ui-state) [:windows :users]))

;; ---------------------------------------------------------------------------
;; Data loading (UW-02, UW-03, UW-06). List items are [display id]
;; pairs sorted by the display string; cells re-format the id at render
;; time so names update live on every re-render.

(defn make-sorted-listbox-items [ids]
  (sort-by first
           (map #(vector (formatters/format-user-id % 70 40) %)
                ids)))

(defn load-trusted-users! []
  (let [trusted-users (contact-list/get-trustees)]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :users :trusted-users] trusted-users)
            (assoc-in [:windows :users :trusted-user-items]
                      (make-sorted-listbox-items trusted-users)))))
    (protocol/request-profiles-and-contacts-for trusted-users)))

(defn load-recent-users! []
  (let [after (- (util/get-now) 86400)
        recent-users (set/difference
                       (set (gateway/get-some-recent-event-authors (get-db) after))
                       (set (or (:trusted-users (users-state)) #{})))]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :users :recent-users] recent-users)
            (assoc-in [:windows :users :recent-user-items]
                      (make-sorted-listbox-items recent-users)))))
    (protocol/request-profiles-and-contacts-for recent-users)))

(defn load-web-of-trust-users! []
  (let [web-of-trust-ids (contact-list/get-web-of-trust)
        reduced-web-of-trust-users (set/difference
                                     (set web-of-trust-ids)
                                     (set (or (:trusted-users (users-state)) #{})))]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :users :web-of-trust-users] reduced-web-of-trust-users)
            (assoc-in [:windows :users :web-of-trust-items]
                      (make-sorted-listbox-items reduced-web-of-trust-users)))))
    (protocol/request-profiles-and-contacts-for reduced-web-of-trust-users)))

(defn load-user-window-data! []
  (load-trusted-users!)
  (if (= (:selection-group (users-state)) :web-of-trust-items)
    (load-web-of-trust-users!)
    (load-recent-users!)))

(defn reload! []
  (load-user-window-data!))

;; ---------------------------------------------------------------------------
;; Window lifecycle + 1s refresh timer (UW-01, UW-07). The timer handle
;; lives in ui-state under [:windows :users :timer]; each tick touches
;; :last-refresh, which re-renders the whole component tree.

(defn- stop-refresh-timer! []
  (when-let [^Timer timer (get-in (state/get-ui-state) [:windows :users :timer])]
    (.cancel timer)))

(defn- start-refresh-timer! []
  (stop-refresh-timer!)
  (let [timer (Timer. "Users window timer")
        task (proxy [TimerTask] []
               (run []
                 (when (state/window-showing? :users)
                   (state/update-ui-state!
                     assoc-in [:windows :users :last-refresh]
                     (System/currentTimeMillis)))))]
    (.schedule timer task 1000 1000)
    timer))

(defn show-users-window []
  (state/show-window! :users
    {:selection-group :recent-user-items
     :contact-list-changed? false
     :selected-trusted []
     :selected-candidate nil
     :web-of-trust-users #{}
     :web-of-trust-items []
     :timer (start-refresh-timer!)})
  (load-user-window-data!))

(defn close-users-window []
  (let [changed? (get-in (state/get-ui-state) [:windows :users :contact-list-changed?])]
    (stop-refresh-timer!)
    (state/hide-window! :users
      {:timer nil
       :contact-list-changed? false
       :selected-trusted []
       :selected-candidate nil})
    (when changed?
      (when-not (config/is-test-run?)
        (let [my-pubkey (get-mem :pubkey)
              contacts (gateway/get-contacts (get-db) my-pubkey)]
          (composers/compose-and-send-contact-list contacts)))
      (future (protocol/reconnect-all-relays)))))

;; ---------------------------------------------------------------------------
;; Radio button selection

(defn select-recent-users! []
  (state/update-ui-state!
    (fn [s]
      (-> s
          (assoc-in [:windows :users :selection-group] :recent-user-items)
          (assoc-in [:windows :users :selected-candidate] nil))))
  (load-recent-users!))

(defn select-web-of-trust! []
  (state/update-ui-state!
    (fn [s]
      (-> s
          (assoc-in [:windows :users :selection-group] :web-of-trust-items)
          (assoc-in [:windows :users :selected-candidate] nil))))
  (when (empty? (:web-of-trust-items (users-state)))
    (load-web-of-trust-users!)))

;; ---------------------------------------------------------------------------
;; Trust / Untrust (UW-04, UW-05). Button clicks dispatch events; the
;; handlers below are registered with the cross-component dispatch
;; system.

(defn- remove-item-from-lists!
  "Remove pubkey from the candidate lists after it became trusted."
  [pubkey]
  (state/update-ui-state!
    (fn [s]
      (-> s
          (update-in [:windows :users :recent-users] disj pubkey)
          (update-in [:windows :users :recent-user-items]
                     (fn [items] (vec (remove #(= pubkey (second %)) items))))
          (update-in [:windows :users :web-of-trust-users] disj pubkey)
          (update-in [:windows :users :web-of-trust-items]
                     (fn [items] (vec (remove #(= pubkey (second %)) items))))
          (assoc-in [:windows :users :selected-candidate] nil)))))

(defn trust-selection!
  "<-Trust: petname dialog (validated, retry loop, cancel aborts) ->
   entrust. The contact list is published on window close."
  []
  (when-let [[_ pubkey] (:selected-candidate (users-state))]
    (when-let [petname (trust-updater/ask-for-petname pubkey)]
      (trust-updater/entrust pubkey petname)
      (state/update-ui-state! assoc-in [:windows :users :contact-list-changed?] true)
      (load-trusted-users!)
      (remove-item-from-lists! pubkey))))

(defn untrust-selection!
  "Untrust->: remove the selected trusted users from contacts, show
   them again under Recent users and publish the contact list
   immediately. D-12 fix: an empty selection does nothing."
  []
  (let [selected (vec (or (:selected-trusted (users-state)) []))]
    (when (seq selected)
      (doseq [[_ pubkey] selected]
        (trust-updater/untrust pubkey))
      (state/update-ui-state!
        (fn [s]
          (-> s
              (assoc-in [:windows :users :contact-list-changed?] true)
              (assoc-in [:windows :users :selection-group] :recent-user-items)
              (assoc-in [:windows :users :selected-trusted] []))))
      (load-trusted-users!)
      (load-recent-users!)
      (let [removed-ids (map second selected)]
        (state/update-ui-state!
          (fn [s]
            (let [recent (into (or (get-in s [:windows :users :recent-users]) #{}) removed-ids)]
              (-> s
                  (assoc-in [:windows :users :recent-users] recent)
                  (assoc-in [:windows :users :recent-user-items]
                            (make-sorted-listbox-items recent)))))))
      (composers/compose-and-send-contact-list
        (gateway/get-contacts (get-db) (get-mem :pubkey))))))

(defmethod events/handle-event :users/trust-selection [_]
  (trust-selection!))

(defmethod events/handle-event :users/untrust-selection [_]
  (untrust-selection!))

;; ---------------------------------------------------------------------------
;; Right-click context menu (UW-08), shared with the user profile window

(defn- menu-item-desc [text handler]
  {:fx/type :menu-item
   :text text
   :on-action (fn [_] (handler))})

(defn user-context-menu-desc
  "Context menu for a user row: Get Info... (opens the profile window
   only when the profile is cached) and the Add author to tab submenu
   (changeable tabs + <new-tab>)."
  [user-id]
  (let [tab-names (conj (vec (tab-utils/get-changeable-tab-names)) "<new-tab>")]
    {:fx/type :context-menu
     :items [(menu-item-desc "Get Info..."
              #(user-info-interface/show-user-profile user-id))
             {:fx/type :menu
              :text "Add author to tab"
              :items (mapv (fn [tab-name]
                             (menu-item-desc tab-name
                               #(tabs/add-author-to-tab user-id tab-name)))
                           tab-names)}]}))

(defn- request-user-data!
  "Request the profile on every row click."
  [user-id]
  (protocol/request-profiles-and-contacts-for [user-id]))

;; ---------------------------------------------------------------------------
;; View — pure functions of the [:windows :users] state map passed in by
;; the parent; no state reads during render.

(defn- user-cell-props
  "List-cell describe fn: freshly formatted name (updates live as
   profiles arrive), right-click context menu, profile request on
   click."
  [item]
  (let [user-id (second item)]
    {:text (formatters/format-user-id user-id 70 40)
     :context-menu (user-context-menu-desc user-id)
     :on-mouse-clicked (fn [_] (request-user-data! user-id))}))

(defn- trusted-users-panel-view [{:keys [trusted-user-items selected-trusted]}]
  {:fx/type :v-box
   :spacing 5
   :children [{:fx/type :label
               :text "Trusted"
               :style "-fx-font-weight: bold;"}
              {:fx/type ext.list-view/with-selection-props
               :props {:selection-mode :multiple
                       :selected-items (vec selected-trusted)
                       :on-selected-items-changed
                       (fn [items]
                         (state/update-ui-state!
                           assoc-in [:windows :users :selected-trusted] (vec items)))}
               :desc {:fx/type :list-view
                      :id "trusted-users-listview"
                      :items (vec trusted-user-items)
                      :pref-width 500
                      :v-box/vgrow :always
                      :cell-factory {:fx/cell-type :list-cell
                                     :describe user-cell-props}}}]})

(defn- operations-panel-view []
  {:fx/type :v-box
   :spacing 10
   :alignment :center
   :children [{:fx/type :button
               :text "<-Trust"
               :on-action (fn [_] (events/dispatch! {:event/type :users/trust-selection}))}
              {:fx/type :button
               :text "Untrust->"
               :on-action (fn [_] (events/dispatch! {:event/type :users/untrust-selection}))}
              {:fx/type :button
               :text "Reload"
               :on-action (fn [_] (reload!))}]})

(defn- selection-panel-view [{:keys [selection-group selected-candidate]
                              :as window-state}]
  (let [items (if (= selection-group :web-of-trust-items)
                (:web-of-trust-items window-state)
                (:recent-user-items window-state))]
    {:fx/type :v-box
     :spacing 5
     :children [{:fx/type :radio-button
                 :id "web-of-trust-button"
                 :text "Web of trust"
                 :selected (= selection-group :web-of-trust-items)
                 :on-action (fn [_] (select-web-of-trust!))}
                {:fx/type :radio-button
                 :id "recent-button"
                 :text "Recent users"
                 :selected (= selection-group :recent-user-items)
                 :on-action (fn [_] (select-recent-users!))}
                {:fx/type ext.list-view/with-selection-props
                 :props {:selected-item selected-candidate
                         :on-selected-item-changed
                         (fn [item]
                           (state/update-ui-state!
                             assoc-in [:windows :users :selected-candidate] item))}
                 :desc {:fx/type :list-view
                        :id "selected-users-listview"
                        :items (vec items)
                        :pref-width 500
                        :v-box/vgrow :always
                        :cell-factory {:fx/cell-type :list-cell
                                       :describe user-cell-props}}}]}))

(defn users-window-view
  "Stage description for the users window. Returns nil when hidden so
   it can sit in main-window's secondary windows list. Pure function
   of the [:windows :users] state map passed in by the parent."
  [{:keys [showing?] :as window-state}]
  (when showing?
    {:fx/type :stage
     :showing true
     :title "Users"
     :width 1200
     :height 800
     :on-close-request (fn [_] (close-users-window))
     :scene {:fx/type :scene
             :root {:fx/type :h-box
                    :spacing 20
                    :padding 20
                    :children [(trusted-users-panel-view window-state)
                               (operations-panel-view)
                               (selection-panel-view window-state)]}}}))
