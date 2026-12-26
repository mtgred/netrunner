(ns web.mongodb.result
  (:import
   [com.mongodb.client.result DeleteResult InsertManyResult InsertOneResult UpdateResult]))

(set! *warn-on-reflection* true)

(defprotocol WriteResult
  (acknowledged? [result]))

(extend-protocol WriteResult
  InsertOneResult
  (acknowledged? [result] (InsertOneResult/.wasAcknowledged result))
  InsertManyResult
  (acknowledged? [result] (InsertManyResult/.wasAcknowledged result))
  UpdateResult
  (acknowledged? [result] (UpdateResult/.wasAcknowledged result))
  DeleteResult
  (acknowledged? [result] (DeleteResult/.wasAcknowledged result)))

(defn updated-existing?
  [result]
  (pos? (UpdateResult/.getMatchedCount result)))
