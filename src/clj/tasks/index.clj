(ns tasks.index
  "Database index tasks"
  (:require
    [tasks.setup :refer [connect disconnect]]
    [monger.collection :as mc]
    [monger.db]
    [web.mongodb :as mongodb]))

(defn create-indexes
  "Create indexes for queries in our codebase.
  `create-indexes` can safely be executed multiple times, as long as the
  existing indexes don't conflict with the ones created here."
  ([] (create-indexes nil))
  ([db?]
   (let [{{:keys [db]} :mongodb/connection :as system}
         (if db? {:mongodb/connection {:db db?}} (connect))]
     (try
       (mongodb/create-indexes db)
       (println "Indexes successfully created.")
       (catch Exception e
         (do
           (println "Create indexes failed" (.getMessage e))
           (.printStackTrace e)))
       (finally (when-not db? (disconnect system)))))))

(defn drop-indexes
  "Drop all indexes except the index on the `_id` field."
  []
  (let [{{:keys [db]} :mongodb/connection :as system} (connect)]
    (try
      (doseq [coll (monger.db/get-collection-names db)]
        (mc/drop-indexes db coll)
        (println "Dropped indexes on" coll))
      (println "\nIndexes successfully dropped.")
      (catch Exception e
        (do
          (println "Drop indexes failed" (.getMessage e))
          (.printStackTrace e)))
      (finally (disconnect system)))))
