(ns more-speech.ui.cljfx.dialogs
  "cljfx/JavaFX implementation of the dialog handler."
  (:require
    [cljfx.api :as fx]
    [more-speech.ui.dialogs :as dialogs])
  (:import (javafx.scene.control Alert Alert$AlertType ButtonType)
           (javafx.scene.layout VBox)
           (javafx.scene.control Label TextField)
           (javafx.geometry Insets)
           (javafx.scene Scene)
           (javafx.stage Stage Modality)))

(defn- show-alert [message]
  (let [alert (Alert. Alert$AlertType/INFORMATION)]
    (.setTitle alert "Alert")
    (.setHeaderText nil)
    (.setContentText (str message))
    (.showAndWait alert)
    nil))

(defn- show-confirm [message]
  (let [alert (Alert. Alert$AlertType/CONFIRMATION)]
    (.setTitle alert "Confirm")
    (.setHeaderText nil)
    (.setContentText (str message))
    (let [result (.showAndWait alert)]
      (and (.isPresent result)
           (= ButtonType/OK (.get result))))))

(defn- show-input [prompt value title]
  (let [stage (Stage.)
        text-field (TextField. (or value ""))
        label (Label. (str prompt))
        result (atom nil)
        ok-button (javafx.scene.control.Button. "OK")
        cancel-button (javafx.scene.control.Button. "Cancel")
        button-box (javafx.scene.layout.HBox. (double 10)
                                              (into-array javafx.scene.Node [ok-button cancel-button]))
        vbox (VBox. (double 10) (into-array javafx.scene.Node [label text-field button-box]))]
    (.setPadding vbox (Insets. 20 20 20 20))
    (.setTitle stage (or title "Input"))
    (.initModality stage Modality/APPLICATION_MODAL)
    (.setOnAction ok-button
                  (reify javafx.event.EventHandler
                    (handle [_ event]
                      (reset! result (.getText text-field))
                      (.close stage))))
    (.setOnAction cancel-button
                  (reify javafx.event.EventHandler
                    (handle [_ event]
                      (reset! result nil)
                      (.close stage))))
    (.setScene stage (Scene. vbox))
    (.showAndWait stage)
    @result))

(defn- show-custom-dialog [dialog-spec]
  ;; For custom dialogs, we use a generic approach.
  ;; The dialog-spec contains :content (string), :fields (list of field specs),
  ;; and returns a map of field-values.
  (let [{:keys [title content fields]} dialog-spec
        stage (Stage.)
        result (atom nil)
        field-inputs (atom {})
        field-nodes (mapv (fn [{:keys [id label value]}]
                            (let [tf (TextField. (or value ""))]
                              (swap! field-inputs assoc id tf)
                              (VBox. (double 5)
                                     (into-array javafx.scene.Node [(Label. (str label)) tf]))))
                          fields)
        ok-button (javafx.scene.control.Button. "OK")
        cancel-button (javafx.scene.control.Button. "Cancel")
        button-box (javafx.scene.layout.HBox. (double 10)
                                              (into-array javafx.scene.Node [ok-button cancel-button]))
        content-node (if content (Label. (str content)) (Label. ""))
        vbox (VBox. (double 10))]
    (.setPadding vbox (Insets. 20 20 20 20))
    (.addAll (.getChildren vbox)
             (into [content-node] (concat field-nodes [button-box])))
    (.setTitle stage (or title "Dialog"))
    (.initModality stage Modality/APPLICATION_MODAL)
    (.setOnAction ok-button
                  (reify javafx.event.EventHandler
                    (handle [_ event]
                      (reset! result (into {} (map (fn [[id tf]] [id (.getText tf)]) @field-inputs)))
                      (.close stage))))
    (.setOnAction cancel-button
                  (reify javafx.event.EventHandler
                    (handle [_ event]
                      (reset! result nil)
                      (.close stage))))
    (.setScene stage (Scene. vbox))
    (.showAndWait stage)
    @result))

(defn handle-dialog [type & args]
  @(fx/on-fx-thread
    (case type
      :alert (show-alert (first args))
      :confirm (show-confirm (first args))
      :input (apply show-input args)
      :dialog (show-custom-dialog (first args)))))

(defn init! []
  (dialogs/set-dialog-handler! handle-dialog))

;; Headless stub for testing
(defn init-headless! []
  (dialogs/set-dialog-handler!
    (fn [type & args]
      (case type
        :alert nil
        :confirm true
        :input "test-input"
        :dialog {}))))
