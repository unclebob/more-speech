(ns more-speech.ui.cljfx.web-view-adapter
  "Reusable WebView adapter for cljfx.

   Isolates WebView lifecycle management (instance references, location
   listeners, content loading) so that view namespaces can stay pure
   functions of state. Each WebView is identified by a unique :id keyword.

   HTML content is declarative: pass :html and cljfx automatically calls
   .loadContent only when the value changes (via cljfx.ext.web-view/
   with-engine-props and mutator/setter's replace! guard). This makes
   WebView content a pure function of state — no imperative load-content!
   calls needed for normal updates.

   Usage:
     (web-view/web-view-desc {:id :my-web-view
                              :html some-html-string
                              :on-location-change (fn [url] ...)})
     (web-view/load-content! :my-web-view html)  ; imperative reset only"
  (:require [cljfx.api :as fx]
            [cljfx.ext.web-view :as ext.web-view]
            [clojure.string :as string])
  (:import (javafx.application Platform)
           (javafx.scene.web WebView)))

(def ^:private *web-views
  "Map of :id -> WebView instance. Managed by the adapter for imperative
   operations (e.g. resetting content after hyperlink interception)."
  (atom {}))

(defn web-view-desc
  "Returns a cljfx description for a WebView with lifecycle management.

   Options:
     :id                  - unique keyword identifying this WebView instance
     :html                - HTML content string. Declarative: cljfx loads it
                            on create and reloads only when the string changes.
     :on-location-change  - optional fn called with the new URL string
                            whenever the WebView location changes
     :on-created          - optional fn called with the WebView instance
                            after the adapter has registered it"
  [{:keys [id html on-location-change on-created]}]
  {:fx/type fx/ext-on-instance-lifecycle
   :desc {:fx/type ext.web-view/with-engine-props
          :props (cond-> {}
                   (some? html)
                   (assoc :content html)

                   (some? on-location-change)
                   (assoc :on-location-changed on-location-change))
          :desc {:fx/type :web-view
                 :id (name id)}}
   :on-created (fn [^WebView wv]
                 (let [engine (.getEngine wv)]
                   ;; Security: disable JavaScript — the app displays untrusted
                   ;; Nostr content; JS execution would enable XSS.
                   (.setJavaScriptEnabled engine false)
                   ;; Security: restrict navigation to supported schemes.
                   ;; Content arrives via loadContent (HTML string), so any
                   ;; location change to an external URL is a hyperlink click.
                   ;; Block schemes outside the allowlist to prevent the
                   ;; WebView from loading arbitrary content.
                   (.addListener (.locationProperty engine)
                                 (reify javafx.beans.value.ChangeListener
                                   (changed [_ _ _ new-val]
                                     (when (and (some? new-val)
                                                (not (string/blank? new-val))
                                                (not (string/starts-with? new-val "data:"))
                                                (not (string/starts-with? new-val "about:")))
                                       (let [scheme (first (string/split new-val #"://" 2))]
                                         (when-not (or (= scheme "http")
                                                       (= scheme "https")
                                                       (string/starts-with? scheme "ms-"))
                                           (.loadContent engine ""))))))))
                 (swap! *web-views assoc id wv)
                 (when on-created
                   (on-created wv)))
   :on-deleted (fn [_]
                 (swap! *web-views dissoc id))})

(defn load-content!
  "Imperatively load HTML content into the WebView identified by :id.
   Safe to call from any thread (wraps in fx/on-fx-thread).
   No-op if the WebView has not been created yet.

   Use only for cases where declarative :html won't trigger a reload
   (e.g. resetting the WebView location after hyperlink interception,
   where the HTML string hasn't changed)."
  [id html]
  (fx/on-fx-thread
    (when-let [^WebView wv (get @*web-views id)]
      (.loadContent (.getEngine wv) (or html "")))))

(defn load-initial-content!
  "Load initial HTML content into the WebView identified by :id.
   Defers via Platform/runLater so the WebView is fully initialized.
   No-op if the HTML is blank or the WebView does not exist.

   Deprecated: prefer passing :html to web-view-desc for declarative
   content management. Kept for backward compatibility with views that
   have not yet migrated."
  [id html]
  (Platform/runLater
    (fn []
      (when-not (string/blank? html)
        (when-let [^WebView wv (get @*web-views id)]
          (.loadContent (.getEngine wv) html))))))

(defn with-web-view
  "Call f with the WebView instance identified by :id, if it exists.
   Returns nil otherwise. Useful for operations not covered by the
   adapter's convenience functions."
  [id f]
  (when-let [wv (get @*web-views id)]
    (f wv)))
