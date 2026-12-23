(ns more-speech.nostr.tab-searcher
  "UI glue for tab search. The pure matching logic lives in
   more-speech.nostr.search-matcher. The functions below are coupled to the
   UI framework; they are stubbed pending the cljfx rewrite."
  (:require [more-speech.mem :refer :all]))

;; TODO: re-implement the stubbed functions below for cljfx.

(defn get-search-target [tab-name]
  nil)

(defn get-status-field [tab-name]
  nil)

(defn set-search-status [tab-name status]
  nil)

(defn add-id-to-results [[target n results] id]
  [target n (conj results id)])

(defn update-search-status [tab-name]
  (let [[_ n results] (get-mem [:tab-search tab-name])]
    (set-search-status tab-name (format "%d of %d" n (count results)))))

(defn inc-n [[target n results]]
  (if (zero? (count results))
    [target n results]
    (let [next-n (if (= n (count results)) 1 (inc n))]
      [target next-n results])))

(defn dec-n [[target n results]]
  (if (zero? (count results))
    [target n results]
    (let [next-n (if (<= n 1) (count results) (dec n))]
      [target next-n results])))

(defn update-position-and-select [tab-name update-f]
  (when (some? (get-mem [:tab-search tab-name]))
    (let [[_ n results] (update-mem [:tab-search tab-name] update-f)]
      (when (> (count results) 0)
        (update-search-status tab-name))
      ;; TODO: select the node for (nth results (dec n)) in the cljfx tree view.
      nil)))

(defn select-next [tab-name _e]
  (update-position-and-select tab-name inc-n))

(defn select-prev [tab-name _e]
  (update-position-and-select tab-name dec-n))

(defn load-tab-search [tab-name]
  ;; TODO: re-implement for cljfx. Matching logic lives in
  ;; more-speech.nostr.search-matcher/event-matches.
  nil)

(defn search-event [tab-name e]
  ;; TODO: re-implement for cljfx key events.
  nil)
