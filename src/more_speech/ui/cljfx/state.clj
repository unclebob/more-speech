(ns more-speech.ui.cljfx.state
  "Single consolidated UI state atom for the cljfx UI.

   Replaces the 11 separate state atoms previously scattered across
   cljfx namespaces. All ephemeral view state lives here; persistent
   data still lives in mem / DB.")

(defonce *ui-state
  (atom {:main {:visible? true
                :width 1000
                :height 1000
                :user-name "unknown"} ; snapshot of (get-mem :keys :name) for the
                                      ; window title — views must not read mem;
                                      ; refreshed at setup and on profile save
         :navigation {:selected-tab-index 0
                      :selected-event-id nil
                      :history []
                      :back-count 0
                      :backing-up? false}
         :tabs {:order []           ; vector of tab names in display order,
                                    ; populated by main-window (setup + sync-tabs!);
                                    ; maps tab-index -> tab-name for row-highlight sync
                :by-name {}}        ; map of tab-name -> {:events [...] :search {...} :selected-id nil}
                                     ; :search includes a :generation counter (incremented on each
                                     ; search start/clear) guarding against stale async results
         :article {:request-id 0    ; incremented on each load, guards against stale async results
                   :data nil        ; {:event ... :html ... :author-name ... :subject ... etc}
                   :loading? false
                   :html-content nil}
         :windows {:edit {:showing? false
                          :kind nil          ; :reply or :send
                          :event nil         ; event being replied to (nil for :send)
                          :draft-subject ""  ; live draft text -- preserved across
                          :draft-content ""} ;   hide/show, cleared only on send/cancel
                   :relay-manager {:showing? false
                                   :relays []        ; ordered relay URLs (active sorted, then inactive sorted)
                                   :field-texts {}   ; url -> current TextField text (nil = not being edited)
                                   :field-dark? {}   ; url -> true while typing (dark grey), false on Enter (black)
                                   :timer nil        ; java.util.Timer for the 1s refresh
                                   :info-url nil     ; url whose NIP-11 info window is showing (nil = hidden)
                                   :info-html nil    ; NIP-11 info HTML snapshot, computed at event-time
                                                     ; (show-relay-info) so the view passes it declaratively
                                   :last-refresh 0}  ; timestamp touched by the 1s timer to trigger re-render
                   :stats {:showing? false
                           :kinds []         ; sorted kind numbers captured at open time
                           :counters {}      ; {:incoming n :processed n :backlog n
                                              ;  :duplicates n :kind-counts {kind n}}
                                              ; snapshot read from mem ONCE at event-time
                                              ; (window open + each 1s timer tick) so the
                                              ; view stays a pure function of its params
                           :timer nil        ; java.util.Timer for the 1s refresh
                           :last-refresh 0}  ; timestamp touched by the 1s timer to trigger re-render
                   :users {:showing? false
                          :selection-group :recent-user-items  ; or :web-of-trust-items
                          :trusted-users #{}                   ; set of trusted pubkeys
                          :trusted-user-items []               ; sorted [display id] pairs for the ListView
                          :recent-users #{}
                          :recent-user-items []
                          :web-of-trust-users #{}
                          :web-of-trust-items []
                          :contact-list-changed? false         ; publish contact list on close when true
                          :selected-trusted []                 ; vector of selected [display id] items
                          :selected-candidate nil              ; selected [display id] item
                          :timer nil                           ; java.util.Timer for the 1s refresh
                          :last-refresh 0}                     ; timestamp touched by the 1s timer to trigger re-render
                   :profile {:showing? false
                             :name ""                          ; form fields, populated from mem :keys on show
                             :about ""
                             :picture ""
                             :nip05 ""
                             :lud16 ""
                             :private-key ""                   ; empty unless the show checkbox is checked
                             :show-private-key? false
                             :public-key-hex ""                ; read-only display, captured on show
                             :npub ""}
                   :user-profile {:showing? false
                                  :user-id nil                 ; pubkey whose profile is displayed
                                  :profile nil                 ; profile map from the DB
                                  :trusted-users []            ; pubkeys this user trusts
                                  :html nil                    ; profile HTML snapshot, computed at
                                                               ; event-time (refresh-profile-data!) so
                                                               ; the view passes it declaratively
                                  :timer nil                   ; java.util.Timer for the 1s refresh
                                  :last-refresh 0}             ; timestamp touched by the 1s timer to trigger re-render
                   :tabs-manager {:showing? false
                                  :timer nil                   ; java.util.Timer for the 1s repaint
                                  :last-refresh 0              ; timestamp touched by the 1s timer to trigger re-render
                                  :tabs []}}}))                ; pre-computed filter display data:
                                                               ; [{:name ... :selected [{:item .. :text .. :event? .. :user? ..} ..]
                                                               ;   :blocked [...]} ..]
                                                               ; computed at event-time (open / timer tick / filter
                                                               ; change) so cell rendering never queries the DB

;; Helper functions for common state operations:
(defn get-ui-state [] @*ui-state)
(defn update-ui-state! [f & args] (apply swap! *ui-state f args))
(defn set-ui-state! [k v] (swap! *ui-state assoc k v))

;; Reset state to initial values (used by test harness)
(def ^:private initial-ui-state @*ui-state)
(defn reset-ui-state! [] (reset! *ui-state initial-ui-state))

;; Navigation helpers:
(defn select-tab! [tab-index]
  (swap! *ui-state assoc-in [:navigation :selected-tab-index] tab-index))

(defn select-event! [tab-index event-id]
  (swap! *ui-state
    (fn [state]
      (-> state
          (assoc-in [:navigation :selected-event-id] event-id)
          (assoc-in [:navigation :selected-tab-index] tab-index)
          (update-in [:navigation :history] conj [tab-index event-id])
          (assoc-in [:navigation :back-count] 0)
          (assoc-in [:navigation :backing-up?] false)))))

(defn select-from-history!
  "Update selection from history navigation (back/forward).
   Does NOT append to history or reset back-count — those are managed
   by navigate-back!/navigate-forward! which adjust back-count.
   Also syncs the per-tab :selected-id so the ListView row highlight
   matches the article being displayed. The tab name is resolved from
   [:tabs :order] (populated by main-window/sync-tabs! and at setup);
   when the index has no known tab name the per-tab sync is skipped."
  [tab-index event-id]
  (swap! *ui-state
    (fn [s]
      (let [tab-name (get-in s [:tabs :order tab-index])]
        (cond-> s
          true (assoc-in [:navigation :selected-event-id] event-id)
          true (assoc-in [:navigation :selected-tab-index] tab-index)
          (some? tab-name) (assoc-in [:tabs :by-name tab-name :selected-id] event-id))))))

(defn navigate-back! []
  (swap! *ui-state
    (fn [state]
      (let [history (get-in state [:navigation :history])
            back-count (get-in state [:navigation :back-count])
            new-count (-> (inc back-count) (max 0) (min (dec (count history))))]
        (if (empty? history)
          state
          (-> state
              (assoc-in [:navigation :back-count] new-count)
              (assoc-in [:navigation :backing-up?] true)))))))

(defn navigate-forward! []
  (swap! *ui-state
    (fn [state]
      (let [history (get-in state [:navigation :history])
            back-count (get-in state [:navigation :back-count])
            new-count (-> (dec back-count) (max 0) (min (dec (count history))))]
        (if (empty? history)
          state
          (-> state
              (assoc-in [:navigation :back-count] new-count)
              (assoc-in [:navigation :backing-up?] true)))))))

;; Article loading with request-id guard:
(defn begin-article-load! []
  "Atomically increment :request-id and set :loading? true.
   Returns the new request-id. Single swap! to avoid races."
  (let [result (swap! *ui-state
                 (fn [s]
                   (-> s
                       (update-in [:article :request-id] inc)
                       (assoc-in [:article :loading?] true))))]
    (get-in result [:article :request-id])))

(defn commit-article-load!
  "Commit article data only if request-id still matches (guards against
   stale async results). Returns true if committed, false if discarded."
  [request-id article-data]
  (let [committed? (atom false)]
    (swap! *ui-state
      (fn [state]
        (if (= request-id (get-in state [:article :request-id]))
          (do
            (reset! committed? true)
            (-> state
                (assoc-in [:article :data] article-data)
                (assoc-in [:article :loading?] false)
                (assoc-in [:article :html-content] (:html article-data))))
          state)))  ; Stale result - discard
    @committed?))

(defn fail-article-load!
  "Clear :loading? only if request-id still matches (guards against
   an older failure cancelling a newer in-flight load). Returns true
   if the failure was applied, false if discarded as stale."
  [request-id]
  (let [applied? (atom false)]
    (swap! *ui-state
      (fn [s]
        (if (= request-id (get-in s [:article :request-id]))
          (do
            (reset! applied? true)
            (assoc-in s [:article :loading?] false))
          s)))
    @applied?))

;; Window visibility. The 2-arity versions merge a data map into the
;; window's state in the SAME swap as the visibility change, so showing
;; a window with freshly populated data (or hiding it while clearing
;; sensitive fields) causes a single re-render instead of two.
(defn show-window!
  ([window-key]
   (swap! *ui-state assoc-in [:windows window-key :showing?] true))
  ([window-key data]
   (swap! *ui-state
     (fn [s]
       (-> s
           (update-in [:windows window-key] merge data)
           (assoc-in [:windows window-key :showing?] true))))))

(defn hide-window!
  ([window-key]
   (swap! *ui-state assoc-in [:windows window-key :showing?] false))
  ([window-key data]
   (swap! *ui-state
     (fn [s]
       (-> s
           (update-in [:windows window-key] merge data)
           (assoc-in [:windows window-key :showing?] false))))))

(defn window-showing? [window-key]
  (get-in @*ui-state [:windows window-key :showing?]))
