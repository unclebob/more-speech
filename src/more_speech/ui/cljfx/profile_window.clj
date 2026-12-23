(ns more-speech.ui.cljfx.profile-window
  "cljfx implementation of the profile window (user stories section 3).

   Stage titled \"Profile\" with the profile form (name, about, picture,
   read-only public keys, NIP05, LUD16, private key with show checkbox)
   and the OK / Cancel / Change password / Wallet Connect buttons.

   All dialogs go through more-speech.ui.dialogs (alert / confirm /
   input / custom dialog), whose handler is installed by
   more-speech.ui.cljfx.dialogs at startup.

   Migrated to the new architecture: all ephemeral state lives in
   state/*ui-state under [:windows :profile]. The renderer is mounted
   on state/*ui-state, so every state/update-ui-state! re-renders the
   component tree. The view is a pure function of the [:windows :profile]
   state map passed in by the parent and returns nil when the window is
   hidden."
  (:require
    [more-speech.bech32 :as bech32]
    [more-speech.config :as config]
    [more-speech.data-storage :as data-storage]
    [more-speech.mem :refer :all]
    [more-speech.nostr.elliptic-signature :as es]
    [more-speech.nostr.event-composers :as event-composers]
    [more-speech.nostr.protocol :as protocol]
    [more-speech.nostr.util :as util]
    [more-speech.ui.dialogs :as dialogs]
    [more-speech.ui.cljfx.state :as state]))

;; ---------------------------------------------------------------------------
;; State accessors — all view state lives at [:windows :profile].

(defn- profile-state
  "The profile window's state map."
  []
  (get-in (state/get-ui-state) [:windows :profile]))

(defn- set-form-field!
  "Update one form field in ui-state (triggers a re-render)."
  [key value]
  (state/update-ui-state! assoc-in [:windows :profile key] value))

;; ---------------------------------------------------------------------------
;; Window lifecycle

(defn show-profile-window
  "Populate the form from mem :keys and show the window. The public key
   displays are read-only and captured here; they cannot change while
   the window is open (the only writer is this window's OK button,
   which closes it)."
  []
  (let [keys (or (get-mem :keys) {})
        public-key-hex (or (:public-key keys) "")
        npub (when-not (empty? public-key-hex)
               (bech32/encode "npub" (util/unhexify public-key-hex)))]
    (state/show-window! :profile
      {:name (or (:name keys) "")
       :about (or (:about keys) "")
       :picture (or (:picture keys) "")
       :nip05 (or (:nip05 keys) "")
       :lud16 (or (:lud16 keys) "")
       :private-key ""
       :show-private-key? false
       :public-key-hex public-key-hex
       :npub (or npub "")})))

(defn close-profile-window []
  (state/hide-window! :profile
    {:show-private-key? false
     :private-key ""}))

;; ---------------------------------------------------------------------------
;; Validation (PF-01..PF-08, PA-06). Validation order on OK is
;; private-key -> name -> about -> picture -> nip05 -> lud16; the `and`
;; chain short-circuits so the first failure aborts.

(defn validate-private-key
  "Returns the private key as a number when valid, or an error string."
  [private-key]
  (if (re-matches config/hex-key-pattern private-key)
    (util/unhexify private-key)
    (if-not (.startsWith ^String private-key "nsec")
      "Bad format."
      (try
        (bech32/address->number private-key)
        (catch Exception e
          (.getMessage e))))))

(defn- query-and-change-private-key
  "PA-06: a different key requires an OK/Cancel confirm showing the key
   in all its forms (hex, nsec, pubkey hex, npub)."
  [private-key-number private-key-string]
  (let [pubkey (util/bytes->num (es/get-pub-key (util/num->bytes 32 private-key-number)))
        question (str "Change private key to:\n"
                      private-key-string "\n"
                      (bech32/encode "nsec" private-key-number) "\n\n"
                      "public-key:\n"
                      (util/hexify pubkey) "\n"
                      (bech32/encode "npub" pubkey))]
    (boolean (dialogs/confirm question))))

(defn- private-key-valid? [private-key]
  (if (empty? private-key)
    true
    (let [validation (validate-private-key private-key)]
      (if (number? validation)
        (let [current-hex (or (get-mem [:keys :private-key]) "")]
          (if (and (not (empty? current-hex))
                   (= validation (util/unhexify current-hex)))
            true
            (query-and-change-private-key validation private-key)))
        (do (dialogs/alert (str "Private key invalid: " validation))
            false)))))

(defn- name-valid? [name]
  (cond
    (empty? name)
    (do (dialogs/alert "Enter a name.") false)

    (not (re-matches config/user-name-chars name))
    (do (dialogs/alert "Name can only contain letters, numbers, and -.") false)

    (> (count name) 20)
    (do (dialogs/alert "Name cannot be more than 20 characters.") false)

    :else true))

(defn- about-valid? [about]
  (cond
    (empty? about)
    (do (dialogs/alert "About: Gosh, at least say hi.") false)

    (> (count about) 256)
    (do (dialogs/alert "About: Maybe don't say quite so much.  256 chars should be enough.") false)

    :else true))

(defn- picture-valid? [picture]
  (cond
    (empty? picture)
    true

    (= picture (or (get-mem [:keys :picture]) ""))
    true

    (re-matches config/url-pattern picture)
    true

    :else
    (do (dialogs/alert "Picture must be a url of some kind.") false)))

(defn- nip05-valid? [nip05]
  (cond
    (empty? nip05)
    true

    (= nip05 (or (get-mem [:keys :nip05]) ""))
    true

    (re-matches config/email-pattern nip05)
    true

    :else
    (do (dialogs/alert "Nip-05 internet identifier must look like an email address.") false)))

(defn- lud16-valid? [lud16]
  (cond
    (empty? lud16)
    true

    (= lud16 (or (get-mem [:keys :lud16]) ""))
    true

    (re-matches config/email-pattern lud16)
    true

    :else
    (do (dialogs/alert "LUD-16 Zap address must look like an email address.") false)))

;; ---------------------------------------------------------------------------
;; Save (PA-02)

(defn save-profile
  "Save the profile keys, write them to disk and send the metadata
   event. D-01 fix: the new key map is merged into the existing one so
   the password and Wallet Connect settings are NOT dropped."
  [name private-key-string about picture nip05 lud16]
  (let [private-key (validate-private-key private-key-string)
        private-key-string (if (number? private-key)
                             (util/hexify private-key)
                             (or (get-mem [:keys :private-key]) ""))
        public-key (when (number? private-key)
                     (->> private-key
                          (util/num->bytes 32)
                          es/get-pub-key
                          util/bytes->num))
        public-key-string (if (some? public-key)
                            (util/hexify public-key)
                            (or (get-mem [:keys :public-key]) ""))
        new-keys (assoc (or (get-mem :keys) {})
                        :private-key private-key-string
                        :public-key public-key-string
                        :name name
                        :about about
                        :picture picture
                        :nip05 nip05
                        :lud16 lud16)]
    (when (some? public-key)
      (set-mem :pubkey public-key))
    (set-mem :keys new-keys)
    ;; Keep the main window title's user-name snapshot in ui-state in
    ;; sync (the title view reads [:main :user-name], not mem).
    (state/update-ui-state! assoc-in [:main :user-name] (or name "unknown"))
    (data-storage/write-keys (get-mem :keys))
    (future
      (event-composers/compose-and-send-metadata-event)
      (protocol/request-profiles-and-contacts-for [(get-mem :pubkey)]))))

(defn validate-and-save-profile!
  "OK button: validate in order (key -> name -> about -> picture ->
   nip05 -> lud16), first failure aborts; on success save, send
   metadata and close. Form data is read from ui-state."
  []
  (let [{:keys [name about picture nip05 lud16 private-key]} (profile-state)
        valid? (and (private-key-valid? private-key)
                    (name-valid? name)
                    (about-valid? about)
                    (picture-valid? picture)
                    (nip05-valid? nip05)
                    (lud16-valid? lud16))]
    (when valid?
      (save-profile name private-key about picture nip05 lud16)
      (close-profile-window))))

;; ---------------------------------------------------------------------------
;; Private key show checkbox (PA-01)

(defn- valid-password? []
  (let [pw (get-mem [:keys :password])]
    (if (empty? pw)
      true
      (= pw (dialogs/input "Enter password")))))

(defn toggle-show-private-key!
  "Show checkbox: reveal the private key (prompting for the password
   when one is configured). Wrong or cancelled password clears the
   field and unchecks the box."
  [selected?]
  (if (and selected? (valid-password?))
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :profile :show-private-key?] true)
            (assoc-in [:windows :profile :private-key]
                      (or (get-mem [:keys :private-key]) "")))))
    (state/update-ui-state!
      (fn [s]
        (-> s
            (assoc-in [:windows :profile :show-private-key?] false)
            (assoc-in [:windows :profile :private-key] ""))))))

;; ---------------------------------------------------------------------------
;; Change password (PA-04) and Wallet Connect (PA-05). Both write
;; immediately, independent of OK/Cancel (PA-03).

(defn change-password []
  (let [result (dialogs/dialog {:title "Change password"
                                :content "Enter the current password and the new password twice."
                                :fields [{:id :current-pw :label "Current password" :value ""}
                                         {:id :new-pw :label "New password" :value ""}
                                         {:id :new-pw2 :label "New password (confirm)" :value ""}]})
        pw (or (get-mem [:keys :password]) "")]
    (when (some? result)
      (let [old (or (:current-pw result) "")
            new (or (:new-pw result) "")
            new2 (or (:new-pw2 result) "")]
        (cond
          (not= old pw)
          (dialogs/alert "Wrong password")

          (not= new new2)
          (dialogs/alert "New passwords don't match")

          :else
          (do
            (set-mem [:keys :password] new)
            (data-storage/write-keys (get-mem :keys))
            (dialogs/alert "password changed.")))))))

(defn update-wallet-connect []
  (let [wc (dialogs/input "Enter Wallet Connect String"
                          :value (if (nil? (get-mem [:keys :wallet-connect]))
                                   "-You won't see this string again!-"
                                   "-You've got one. Replace it here.-")
                          :title "Wallet Connect")]
    (when (some? wc)
      (set-mem [:keys :wallet-connect] (if (empty? wc) nil wc))
      (data-storage/write-keys (get-mem :keys)))))

;; ---------------------------------------------------------------------------
;; View — pure function of the [:windows :profile] state map (passed in
;; by the parent); form field writes go through set-form-field! at
;; event-time.

(defn- form-field
  "One label + text-field row. Read-only fields are not editable and
   are not bound to the state. Node ids are strings (JavaFX
   requirement). Editable fields write back to ui-state on every
   change."
  [label value key editable? id]
  {:fx/type :h-box
   :spacing 10
   :alignment :center-left
   :children [{:fx/type :label
               :text label
               :pref-width 150
               :style "-fx-font-weight: bold;"}
              (cond-> {:fx/type :text-field
                       :id id
                       :text (or value "")
                       :editable editable?
                       :h-box/hgrow :always}
                editable?
                (assoc :on-text-changed (fn [text] (set-form-field! key text))))]})

(defn- private-key-field-view [{:keys [private-key show-private-key?]}]
  {:fx/type :h-box
   :spacing 10
   :alignment :center-left
   :children [{:fx/type :label
               :text "Private key:"
               :pref-width 150
               :style "-fx-font-weight: bold;"}
              {:fx/type :text-field
               :id "private-key-field"
               :text (or private-key "")
               :editable true
               :on-text-changed (fn [text] (set-form-field! :private-key text))
               :h-box/hgrow :always}
              {:fx/type :check-box
               :id "show-box"
               :text "show"
               :selected (boolean show-private-key?)
               :on-action (fn [e]
                            (let [^javafx.scene.control.CheckBox src (.getSource e)]
                              (toggle-show-private-key! (.isSelected src))))}]})

(defn profile-window-view
  "Stage description for the profile window. Returns nil when hidden so
   it can sit in main-window's secondary windows list. Pure function
   of the [:windows :profile] state map passed in by the parent."
  [{:keys [showing? name about picture nip05 lud16 public-key-hex npub]
    :as window-state}]
  (when showing?
    {:fx/type :stage
     :showing true
     :title "Profile"
     :width 1000
     :on-close-request (fn [_] (close-profile-window))
     :scene {:fx/type :scene
             :root {:fx/type :border-pane
                    :center {:fx/type :v-box
                             :spacing 10
                             :padding 20
                             :children [(form-field "Name: " name :name true "name-field")
                                        (form-field "About:" about :about true "about-field")
                                        (form-field "Picture:" picture :picture true "picture-field")
                                        (form-field "Public key (hex):" public-key-hex :public-key-hex false "pubkey-field")
                                        (form-field "Public key (npub):" npub :npub false "npub-field")
                                        (form-field "NIP05 Internet Id:" nip05 :nip05 true "nip05-field")
                                        (form-field "LUD16 Zap Address:" lud16 :lud16 true "lud16-field")
                                        (private-key-field-view window-state)]}
                    :bottom {:fx/type :h-box
                             :spacing 10
                             :padding 20
                             :alignment :center-right
                             :children [{:fx/type :button
                                         :text "Cancel"
                                         :on-action (fn [_] (close-profile-window))}
                                        {:fx/type :button
                                         :text "OK"
                                         :on-action (fn [_] (validate-and-save-profile!))}
                                        {:fx/type :button
                                         :text "Change password"
                                         :on-action (fn [_] (change-password))}
                                        {:fx/type :button
                                         :text "Wallet Connect"
                                         :on-action (fn [_] (update-wallet-connect))}]}}}}))
