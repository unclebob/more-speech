(ns more-speech.ui.cljfx.edit-window
  "cljfx/JavaFX implementation of the edit/compose window (user story 7).

   A single Stage titled 'reply' or 'send' (1000x500) with:
     - Subject TextField at top
     - Body TextArea (wrapping, scrollable) in center
     - Cancel and Send buttons at bottom

   Reply mode (:reply): prefilled from the selected event -- subject from
   the event's subject tag, body with From: line, quoted content (> prefix
   per line), and deduplicated CC: lines. If the event is a DM, 'D @author'
   is prepended. No stored event -> no window.

   Send mode (:send): empty or prefilled content. DM mode is :send with
   'D @<name> ' prefilled (see tabs.clj/dm-author).

   Send: compose + push to send channel, close window immediately. No
   empty-body validation, no relay confirmation wait, no retry dialog.

   Migrated to the new architecture:
   - All ephemeral state lives in state/*ui-state under [:windows :edit];
     this namespace keeps no local state of its own.
   - The draft (live subject + body text) is stored in state
     (:draft-subject / :draft-content) and updated on every text change
     via state/update-ui-state!. The cljfx renderer always reads the
     latest state on the FX thread at render time, so the :text props
     always match the control's current text and cljfx's .setText calls
     are no-ops -- the caret is never reset while typing.
   - Cross-component communication goes through events/dispatch!
     (:edit/send, :edit/cancel).
   - DRAFT PRESERVATION: the draft survives hiding and re-opening the
     window. show-edit-window only initializes the draft from the
     reply/send prefill when NO draft is in progress (both draft fields
     blank); while a draft exists it merely re-shows the window without
     clobbering :kind/:event/the draft text -- opening a new compose
     window never loses an existing draft. The draft is cleared ONLY on
     explicit send (:edit/send) or explicit cancel (Cancel button /
     :edit/cancel). Closing the window via the title-bar X
     (close-edit-window) just hides it and keeps the draft, so
     re-opening restores it."
  (:require
    [clojure.string :as string]
    [more-speech.config :refer [get-db]]
    [more-speech.db.gateway :as gateway]
    [more-speech.mem :refer :all]
    [more-speech.nostr.event-composers :as composers]
    [more-speech.ui.formatters :as formatters]
    [more-speech.ui.cljfx.state :as state]
    [more-speech.ui.cljfx.events :as events]))

;; ---------------------------------------------------------------------------
;; State helpers -- all view state lives at [:windows :edit] in ui-state.

(defn- edit-state []
  (get-in (state/get-ui-state) [:windows :edit]))

(defn- clear-draft! []
  (state/update-ui-state!
    (fn [s]
      (-> s
          (assoc-in [:windows :edit :draft-subject] "")
          (assoc-in [:windows :edit :draft-content] "")
          (assoc-in [:windows :edit :kind] nil)
          (assoc-in [:windows :edit :event] nil)))))

(defn- draft-in-progress? []
  (let [{:keys [draft-subject draft-content]} (edit-state)]
    (or (not (string/blank? draft-subject))
        (not (string/blank? draft-content)))))

;; ---------------------------------------------------------------------------
;; Lifecycle

(defn show-edit-window
  "Show the edit window. kind is :reply or :send. content is optional
   initial body text for :send mode (e.g. 'D @name ' for DMs).

   ED-01: :send opens a 1000x500 window, both fields start empty (or
   with the provided content).
   ED-02: :reply prefills from the selected event; no stored event ->
   no window. Changing selection does not retarget the draft.
   ED-03: DM mode is :send with 'D @<name> ' as content.

   DRAFT PRESERVATION: if a draft is already in progress (non-blank
   subject or body), this only re-shows the window and leaves
   :kind/:event/the draft text untouched -- the existing draft is never
   lost by opening a new compose window. Send or cancel the current
   draft first to start a new one."
  ([kind]
   (show-edit-window kind ""))
  ([kind content]
   (let [reply? (= kind :reply)
         selected-id (if reply?
                       (or (get-in (state/get-ui-state) [:navigation :selected-event-id])
                           (get-mem :selected-event))
                       nil)
         db (get-db)
         event (if reply?
                 (gateway/get-event db selected-id)
                 nil)]
     (when (or (not reply?)
               (and reply? (some? event)))
       (if (draft-in-progress?)
         ;; Existing draft -- preserve it, just re-show the window.
         (state/show-window! :edit)
         (let [subject (if reply?
                         (or (formatters/get-subject (:tags event)) "")
                         "")
               initial-content (if reply?
                                 (formatters/format-reply event)
                                 content)]
           (state/update-ui-state!
             (fn [s]
               (-> s
                   (assoc-in [:windows :edit :kind] kind)
                   (assoc-in [:windows :edit :event] event)
                   (assoc-in [:windows :edit :draft-subject] subject)
                   (assoc-in [:windows :edit :draft-content] initial-content))))
           (state/show-window! :edit)))))))

(defn close-edit-window
  "Hide the edit window (title-bar X). The draft is PRESERVED in state,
   so re-opening the window restores it. To discard a draft use the
   Cancel button (:edit/cancel) or send it (:edit/send)."
  []
  (state/hide-window! :edit))

;; ---------------------------------------------------------------------------
;; Event handlers

(defmethod events/handle-event :edit/send [_]
  "ED-04: compose + push to send channel, close window immediately. No
   empty-body guard, no relay confirmation wait, no retry dialog.
   Clears the draft -- this is one of the only two paths that do."
  (let [{:keys [event draft-subject draft-content]} (edit-state)]
    (composers/compose-and-send-text-event event
                                           (or draft-subject "")
                                           (or draft-content ""))
    (clear-draft!)
    (state/hide-window! :edit)))

(defmethod events/handle-event :edit/cancel [_]
  "Explicit cancel: discard the draft and hide the window. The other
   path that clears the draft is :edit/send."
  (clear-draft!)
  (state/hide-window! :edit))

;; ---------------------------------------------------------------------------
;; View

(defn edit-window-view
  "Stage description for the edit/compose window. Returns nil when not
   showing so it can sit in main-window's secondary windows list.
   Pure function of the [:windows :edit] state map, passed in by the
   parent (main-window/secondary-windows-view) — no state reads here.
   Event handlers (on-text-changed, on-action, on-close-request) still
   write to state/*ui-state; those run at event-time, not render-time."
  [{:keys [showing? kind draft-subject draft-content]}]
  (when showing?
    {:fx/type :stage
     :showing true
     :title (name (or kind :send))
     :width 1000
     :height 500
     :on-close-request (fn [_] (close-edit-window))
     :scene {:fx/type :scene
             :root {:fx/type :border-pane
                    :top {:fx/type :h-box
                          :spacing 10
                          :padding 10
                          :alignment :center-left
                          :children [{:fx/type :label
                                      :text "Subject:"}
                                     {:fx/type :text-field
                                      :text (or draft-subject "")
                                      :on-text-changed (fn [text]
                                                         (state/update-ui-state!
                                                           assoc-in [:windows :edit :draft-subject] text))
                                      :h-box/hgrow :always}]}
                    :center {:fx/type :text-area
                             :text (or draft-content "")
                             :wrap-text true
                             :on-text-changed (fn [text]
                                                (state/update-ui-state!
                                                  assoc-in [:windows :edit :draft-content] text))}
                    :bottom {:fx/type :h-box
                             :spacing 10
                             :alignment :center-right
                             :padding 10
                             :children [{:fx/type :button
                                         :text "Cancel"
                                         :on-action (fn [_]
                                                      (events/dispatch! {:event/type :edit/cancel}))}
                                        {:fx/type :button
                                         :text "Send"
                                         :on-action (fn [_]
                                                      (events/dispatch! {:event/type :edit/send}))}]}}}}))
