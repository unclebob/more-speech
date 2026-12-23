(ns more-speech.nostr.search-matcher
  "Pure event-matching logic for tab search. No UI dependencies."
  (:require [more-speech.bech32 :as bech32]
            [more-speech.config :as config :refer [get-db]]
            [more-speech.db.gateway :as gateway]
            [more-speech.mem :refer :all]
            [more-speech.nostr.contact-list :as contact-list]
            [more-speech.nostr.util :as util]
            [more-speech.ui.formatters :as formatters]))

(defn get-subject [event]
  (let [subject-tags (filter #(= :subject (first %)) (:tags event))]
    (second (first subject-tags))))

(defn id-matches-tag [id tags]
  (some #(= (util/hexify id) (second %)) tags))

(defn match-id [id event]
  (or (= id (:pubkey event))
      (= id (:id event))
      (id-matches-tag id (:tags event))))

(defn match-hex-id [target event]
  (let [id (util/unhexify target)]
    (match-id id event)))

(defn match-string-target [target event]
  (let [content (formatters/replace-references event)
        author-name (:name (gateway/get-profile (get-db) (:pubkey event)))
        author-id (contact-list/get-pubkey-from-petname target)
        author-id (or author-id (gateway/get-id-from-username (get-db) target))
        petname (contact-list/get-petname (:pubkey event))
        subject (get-subject event)
        re-target (re-pattern target)]
    (or (re-find re-target content)
        (and subject (re-find re-target subject))
        (and author-name (re-find re-target author-name))
        (and petname (re-find re-target petname))
        (and author-id (match-id author-id event)))))

(defn match-npub [target event]
  (match-id (bech32/address->number target) event))

(defn is-npub? [target]
  (try
    (bech32/address->number target)
    true
    (catch Exception _e
      false)))

(defn match-target [target event]
  (cond
    (is-npub? target)
    (match-npub target event)

    (re-matches #"\#\".*\"" target)
    (match-string-target (read-string target) event)

    (re-matches config/hex-key-pattern target)
    (match-hex-id target event)

    :else
    (match-string-target target event)))

(defn event-matches [target id]
  (let [event (gateway/get-event (get-db) id)]
    (match-target target event)))

