(ns more-speech.ui.cljfx.show-user-info
  "cljfx implementation of the user profile window (user stories
   section 4.2).

   Stage titled \"User Profile for <name>\": left pane is a WebView
   rendering the HTML profile (name, petname, pubkey, about, display
   name, banner, website, zap address, identifier, as-of, picture),
   right pane is a ListView of the users this user trusts.

   The Actions menu (inside the scene, as :top of the BorderPane)
   offers Trust user... / Untrust user... (immediate publish) and
   Add user to tab... submenu. Right-click in the trusted list shows
   the same popup as the users window (drill down through the web of
   trust).

   Opens only when the profile is cached in the DB. A 1s timer
   re-renders while open so names update as profiles arrive; the timer
   is cancelled on close (D-09 fix).

   Migrated to the new architecture: all ephemeral state lives in
   state/*ui-state under [:windows :user-profile] (including the
   refresh timer handle). The WebView lifecycle is isolated in
   web-view-adapter; the profile HTML is computed at event-time into
   [:windows :user-profile :html] and passed to the adapter
   declaratively. Trust/untrust menu clicks go through
   events/dispatch!. The view is a pure function of the
   [:windows :user-profile] state map passed in by the parent and
   returns nil when the window is hidden.

   XSS fix: all profile data interpolated into the HTML document is
   HTML-escaped — profile fields come from remote nostr events and
   must never be able to inject markup or script into the WebView.

   This namespace is the single implementation of
   more-speech.ui.cljfx.user-info-interface/show-user-profile; callers
   reach it through that interface to avoid circular dependencies."
  (:require
    [clojure.java.browse :as browse]
    [clojure.string :as string]
    [more-speech.config :as config]
    [more-speech.config :refer [get-db]]
    [more-speech.db.gateway :as gateway]
    [more-speech.mem :refer :all]
    [more-speech.nostr.contact-list :as contact-list]
    [more-speech.nostr.protocol :as protocol]
    [more-speech.nostr.trust-updater :as trust-updater]
    [more-speech.nostr.util :as util]
    [more-speech.tab-utils :as tab-utils]
    [more-speech.ui.formatter-util :as formatter-util]
    [more-speech.ui.formatters :as formatters]
    [more-speech.ui.cljfx.events :as events]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.ui.cljfx.tabs :as tabs]
    [more-speech.ui.cljfx.user-info-interface :as user-info-interface]
    [more-speech.ui.cljfx.users-window :as users-window]
    [more-speech.ui.cljfx.web-view-adapter :as web-view])
  (:import (java.util Timer TimerTask)))

;; ---------------------------------------------------------------------------
;; State access — all view state lives at [:windows :user-profile]. View
;; functions receive their state map as a parameter from the parent;
;; only event-time code (timer/lifecycle) reads the global atom here.

(def ^:private web-view-id :user-profile-web-view)

;; ---------------------------------------------------------------------------
;; HTML profile document (UP-02). All remote data is escaped (XSS fix).

(defn- escape-html
  "Escape a string for safe interpolation into HTML text and attribute
   values. Profile data comes from remote nostr events, so nothing may
   be interpolated raw."
  [s]
  (-> (str (or s ""))
      (string/replace "&" "&amp;")
      (string/replace "<" "&lt;")
      (string/replace ">" "&gt;")
      (string/replace "\"" "&quot;")
      (string/replace "'" "&#39;")))

(defn- make-html-document [style body]
  (str "<head>" style "</head>"
       "<body>" body "</body>"))

(defn- profile-html [id profile]
  (let [created-at (:created-at profile)
        petname (contact-list/get-petname id)
        about (-> (or (:about profile) "")
                  (string/replace "\n" " ")
                  (formatter-util/wrap-and-trim 80 10)
                  escape-html
                  (string/replace "\n" "<br>"))
        picture (escape-html (:picture profile))]
    (make-html-document
      config/editor-pane-stylesheet
      (str "<h2> Name:</h2>" (escape-html (:name profile))
           "<h2> Petname:</h2>" (escape-html petname)
           "<h2> Pubkey:</h2>" (util/hexify id)
           "<h2> About: </h2>" about
           "<h2> Display name: </h2>" (escape-html (:display-name profile))
           "<h2> Banner: </h2>" (escape-html (:banner profile))
           "<h2> Website: </h2>" (escape-html (:website profile))
           "<h2> Zap Addr: </h2>" (escape-html (:lud16 profile)) " " (escape-html (:lud06 profile))
           "<h2> Identifier: </h2>" (escape-html (:nip05 profile))
           "<h2> As of: </h2>" (if (nil? created-at) "?" (formatter-util/format-time created-at))
           "<p><img src=\"" picture "\" width=\"350\">"
           "<p>" (formatters/linkify picture)
           "<p>" (escape-html (apply str (keys profile)))))))

;; ---------------------------------------------------------------------------
;; Hyperlink handling. http/https links open in the system browser
;; (HL-01); the profile HTML only contains such links. The WebView
;; itself is managed by web-view-adapter.

(defn- handle-location-change [new-val]
  (when (and (some? new-val)
             (or (string/starts-with? new-val "http://")
                 (string/starts-with? new-val "https://")))
    (future (browse/browse-url new-val))))

;; ---------------------------------------------------------------------------
;; Data loading + window lifecycle (UP-01)

(defn- refresh-profile-data!
  "Re-read the profile and the trusted list from the DB, store them in
   ui-state together with the profile HTML snapshot (computed here at
   event-time — mem/DB reads never happen in view functions), and let
   the state swap re-render the window (menubar label, trusted list,
   WebView content via the declarative :html)."
  [id]
  (let [profile (gateway/get-profile (get-db) id)
        trusted-users (vec (contact-list/get-trustees id))
        html (if (some? profile) (profile-html id profile) "")]
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :user-profile :user-id] id)
            (assoc-in [:windows :user-profile :profile] profile)
            (assoc-in [:windows :user-profile :trusted-users] trusted-users)
            (assoc-in [:windows :user-profile :html] html))))
    (protocol/request-profiles-and-contacts-for trusted-users)))

(defn- stop-refresh-timer! []
  (when-let [^Timer timer (get-in (state/get-ui-state) [:windows :user-profile :timer])]
    (.cancel timer)))

(defn- start-refresh-timer! []
  (stop-refresh-timer!)
  (let [timer (Timer. "User profile window timer")
        task (proxy [TimerTask] []
               (run []
                 (when (state/window-showing? :user-profile)
                   (state/update-ui-state!
                     assoc-in [:windows :user-profile :last-refresh]
                     (System/currentTimeMillis)))))]
    (.schedule timer task 1000 1000)
    timer))

(defn show-profile!
  "Open the profile window for id. Only opens when the profile is
   cached in the DB (UP-01)."
  [id]
  (when-let [profile (gateway/get-profile (get-db) id)]
    (state/show-window! :user-profile
      {:user-id id
       :profile profile
       :html nil
       :timer (start-refresh-timer!)})
    (refresh-profile-data! id)))

(defn close! []
  (stop-refresh-timer!)
  (state/hide-window! :user-profile
    {:timer nil
     :user-id nil
     :profile nil
     :trusted-users []
     :html nil}))

;; ---------------------------------------------------------------------------
;; Actions (UP-03, UP-04, UP-05). Menu clicks dispatch events; the
;; handlers are registered below.

(defn- trust!
  "Trust user...: petname dialog -> entrust-and-send (immediate
   publish), then refresh (the state swap re-renders the window in
   place, even when the dialog was cancelled)."
  [id]
  (when-let [petname (trust-updater/ask-for-petname id)]
    (trust-updater/entrust-and-send id petname))
  (refresh-profile-data! id))

(defn- untrust!
  "Untrust user...: confirm dialog (name + hex + npub) ->
   untrust-and-send (immediate publish), then refresh."
  [id]
  (when (= :success (trust-updater/verify-untrust id))
    (trust-updater/untrust-and-send id))
  (refresh-profile-data! id))

(defmethod events/handle-event :user-profile/trust [{:keys [user-id]}]
  (trust! user-id))

(defmethod events/handle-event :user-profile/untrust [{:keys [user-id]}]
  (untrust! user-id))

(defn- menu-item-desc [text handler]
  {:fx/type :menu-item
   :text text
   :on-action (fn [_] (handler))})

(defn- actions-menu-bar
  "Actions menu. Lives INSIDE the scene as :top of the BorderPane
   (NOT as :menu-bar on the stage)."
  [id]
  (let [trusted? (some? (contact-list/get-petname id))
        tab-names (conj (vec (tab-utils/get-changeable-tab-names)) "<new-tab>")]
    {:fx/type :menu-bar
     :menus [{:fx/type :menu
              :text "Actions"
              :items [(menu-item-desc
                        (if trusted? "Untrust user..." "Trust user...")
                        #(events/dispatch! {:event/type (if trusted?
                                                         :user-profile/untrust
                                                         :user-profile/trust)
                                            :user-id id}))
                      {:fx/type :menu
                       :text "Add user to tab..."
                       :items (mapv (fn [tab-name]
                                      (menu-item-desc tab-name
                                        #(tabs/add-author-to-tab id tab-name)))
                                    tab-names)}]}]}))

;; ---------------------------------------------------------------------------
;; View — pure functions of the [:windows :user-profile] state map passed
;; in by the parent; no state reads during render.

(defn- web-view-panel [html]
  "Profile WebView via the reusable web-view-adapter. The HTML snapshot
   (computed at event-time in refresh-profile-data!) is passed
   declaratively — the adapter loads it on create and reloads only when
   the string changes."
  (web-view/web-view-desc
    {:id web-view-id
     :html html
     :on-location-change handle-location-change}))

(defn- trusted-users-pane-view [trusted-users]
  {:fx/type :v-box
   :spacing 5
   :padding 10
   :children [{:fx/type :label
               :text "Trusted Users"
               :style "-fx-font-weight: bold;"}
              {:fx/type :list-view
               :id "trusted-users-listview"
               :items (vec trusted-users)
               :v-box/vgrow :always
               :cell-factory {:fx/cell-type :list-cell
                              :describe (fn [user-id]
                                          {:text (formatters/get-best-name user-id)
                                           ;; UP-06: same popup as the users window.
                                           :context-menu (users-window/user-context-menu-desc user-id)
                                           :on-mouse-clicked
                                           (fn [_] (protocol/request-profiles-and-contacts-for [user-id]))})}}]})

(defn user-profile-window-view
  "Stage description for the user profile window. Returns nil when
   hidden so it can sit in main-window's secondary windows list. Pure
   function of the [:windows :user-profile] state map passed in by the
   parent."
  [{:keys [showing? user-id profile trusted-users html]}]
  (when (and showing? (some? user-id) (some? profile))
    {:fx/type :stage
     :showing true
     :title (str "User Profile for "
                 (or (:name profile) (formatters/get-best-name user-id)))
     :width 1000
     :height 700
     :on-close-request (fn [_] (close!))
     :scene {:fx/type :scene
             :root {:fx/type :border-pane
                    :top (actions-menu-bar user-id)
                    :center {:fx/type :split-pane
                             :divider-positions [0.6]
                             :items [(web-view-panel html)
                                     (trusted-users-pane-view trusted-users)]}}}}))

;; ---------------------------------------------------------------------------
;; Interface implementation (the one implementation that breaks the cycle)

(defmethod user-info-interface/show-user-profile :user-info [id]
  (show-profile! id))
