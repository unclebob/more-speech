(ns more-speech.ui.dialogs
  "UI-agnostic dialog functions. Implementations provided by the active UI framework.
   Non-UI code (nostr/*, etc.) calls these instead of framework-specific dialogs."
  (:require [more-speech.mem :refer :all]))

;; The active dialog handler is set by the UI framework at startup.
;; In headless/test mode, a stub handler is used.
(def ^:private *dialog-handler (atom nil))

(defn set-dialog-handler! [handler]
  (reset! *dialog-handler handler))

(defn- handler []
  (or @*dialog-handler
      (throw (Exception. "No dialog handler set. UI not initialized?"))))

(defn alert
  "Show an alert dialog with a message. Returns nil."
  [message]
  ((handler) :alert message))

(defn confirm
  "Show a confirmation dialog. Returns true if confirmed, false otherwise."
  [message]
  ((handler) :confirm message))

(defn input
  "Show an input dialog. Returns the entered string, or nil if cancelled."
  ([prompt]
   ((handler) :input prompt nil nil))
  ([prompt & {:keys [value title]}]
   ((handler) :input prompt value title)))

(defn dialog
  "Show a custom dialog. The handler receives a map describing the dialog.
   Returns the dialog result."
  [dialog-spec]
  ((handler) :dialog dialog-spec))
