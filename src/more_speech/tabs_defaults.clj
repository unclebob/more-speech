(ns more-speech.tabs-defaults)

(defn ensure-tab-list-has-all-tab [tab-list]
  (if (some #(= "all" (:name %)) tab-list)
    tab-list
    (conj tab-list {:name "all" :selected [] :blocked []})))

(defn ensure-tab-list-has-trusted-tab [tab-list]
  (if (some #(= "trusted" (:name %)) tab-list)
    tab-list
    (conj tab-list {:name "trusted" :selected [:trusted] :blocked []})))

(defn ensure-tab-list-has-defaults [tab-list]
  (-> tab-list
      ensure-tab-list-has-all-tab
      ensure-tab-list-has-trusted-tab))
