(ns more-speech.tab-utils
  (:require [more-speech.mem :refer :all]))

(defn is-unchangeable-tab-name [tab-name]
  (#{"all" "trusted"} tab-name))

(defn get-changeable-tab-names []
  (vec (remove is-unchangeable-tab-name
               (map :name (get-mem :tabs-list)))))

(defn get-changeable-tab-descriptors []
  (vec (remove #(is-unchangeable-tab-name (:name %))
               (get-mem :tabs-list))))

(defn get-tab-by-name [name]
  (first (filter #(= name (:name %)) (get-mem :tabs-list))))

(defn get-tab-index [name]
  (loop [tab-list (get-mem :tabs-list)
         index 0]
    (cond
      (empty? tab-list) nil
      (= name (:name (first tab-list))) index
      :else (recur (rest tab-list) (inc index)))))

(defn unduplicate-tab-name [tab-name]
  (if (some? (get-tab-index tab-name))
    (str tab-name "-" (rand-int 1000000))
    tab-name))

(defn add-tab-to-tabs-list [tab-name]
  (let [tabs-list (get-mem :tabs-list)
        tab-desc {:name tab-name :selected [:empty] :blocked []}
        new-tabs-list (conj tabs-list tab-desc)]
    (set-mem :tabs-list new-tabs-list)
    tab-desc))

(defn delete-tab-from-tabs-list
  ([tab-name]
   (update-mem :tabs-list delete-tab-from-tabs-list tab-name))

  ([tabs-list tab-name]
   (loop [tabs-list tabs-list
          new-tabs-list []]
     (cond
       (empty? tabs-list)
       new-tabs-list

       (= tab-name (:name (first tabs-list)))
       (recur (rest tabs-list) new-tabs-list)

       :else
       (recur (rest tabs-list)
              (conj new-tabs-list (first tabs-list)))))))

(defn change-tabs-list-name [old-name new-name]
  (loop [tabs-list (get-mem :tabs-list)
         new-tabs-list []]
    (cond
      (empty? tabs-list)
      (set-mem :tabs-list new-tabs-list)

      (= old-name (:name (first tabs-list)))
      (recur (rest tabs-list)
             (conj new-tabs-list (assoc (first tabs-list) :name new-name)))

      :else
      (recur (rest tabs-list)
             (conj new-tabs-list (first tabs-list))))))

(defn add-filter-to-tab [tab-name key id]
  (loop [tabs-list (get-mem :tabs-list)
         new-tabs-list []]
    (cond
      (empty? tabs-list)
      (set-mem :tabs-list new-tabs-list)

      (= tab-name (:name (first tabs-list)))
      (let [tab-descriptor (first tabs-list)
            id-list (get tab-descriptor key [])
            id-list (conj id-list id)]
        (recur (rest tabs-list) (conj new-tabs-list (assoc tab-descriptor key id-list))))

      :else
      (recur (rest tabs-list)
             (conj new-tabs-list (first tabs-list))))))

(defn remove-id-from-tab [tab-name key id]
  (loop [tabs-list (get-mem :tabs-list)
         new-tabs-list []]
    (cond
      (empty? tabs-list)
      (set-mem :tabs-list new-tabs-list)

      (= tab-name (:name (first tabs-list)))
      (let [tab-descriptor (first tabs-list)
            id-list (get tab-descriptor key [])
            id-list (remove #(= id %) id-list)]
        (recur (rest tabs-list) (conj new-tabs-list (assoc tab-descriptor key id-list))))

      :else
      (recur (rest tabs-list)
             (conj new-tabs-list (first tabs-list))))))
