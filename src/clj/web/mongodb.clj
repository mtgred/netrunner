(ns web.mongodb
  (:import
   org.bson.types.ObjectId))

(defn ->object-id
  ([] (ObjectId.))
  ([id]
   (if (string? id)
     (ObjectId. id)
     id)))
