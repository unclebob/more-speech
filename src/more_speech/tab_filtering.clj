(ns more-speech.tab-filtering
  (:require
    [clojure.set :as set]
    [more-speech.logger.default :refer [log-pr]]
    [more-speech.nostr.contact-list :as contact-list]
    [more-speech.nostr.events :as events]
    [more-speech.nostr.util :as util]))

(defn valid-ptag? [ptag]
  (= 64 (count (second ptag))))

(defn should-add-event? [filters event]
  (try
    (let [selected-ids (filter number? (:selected filters))
          selected-regexs (map re-pattern (filter string? (:selected filters)))
          selected-keywords-set (set (filter keyword? (:selected filters)))
          blocked (:blocked filters)
          [root _mentions _referent] (events/get-references event)
          tags (:tags event)
          ptags (filter #(= :p (first %)) tags)
          ptags (filter valid-ptag? ptags)
          pubkey-citings (map #(util/hex-string->num (second %)) ptags)
          content (or (:content event) "")
          subject (or (ffirst (events/get-tag event :subject)) "")
          author (:pubkey event)]
      (and
        (or
          (empty? (:selected filters))
          (some #(= % author) selected-ids)
          (some #(= % (:id event)) selected-ids)
          (some #(= % root) selected-ids)
          (not-empty (set/intersection (set pubkey-citings) (set selected-ids)))
          (some #(re-find % content) selected-regexs)
          (some #(re-find % subject) selected-regexs)
          (and
            (selected-keywords-set :trusted)
            (contact-list/is-trusted? author))
          )
        (not
          (or
            (some #(= % author) blocked)
            (some #(= % (:id event)) blocked)))))
    (catch Exception _e
      (log-pr 1 'should-add-event? 'bad-tag event)
      false)))
