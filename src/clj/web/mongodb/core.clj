(ns web.mongodb.core
  (:import
   [com.mongodb ConnectionString MongoClientSettings MongoClientSettings$Builder]
   [com.mongodb.client MongoClient MongoClients]
   [org.bson UuidRepresentation]))

(set! *warn-on-reflection* true)

(defn- client-settings
  ^MongoClientSettings [conn-str]
  (-> (MongoClientSettings/builder)
      (MongoClientSettings$Builder/.applyConnectionString conn-str)
      ;; as the 3.x driver did, so stored api-keys UUIDs still match
      (MongoClientSettings$Builder/.uuidRepresentation UuidRepresentation/JAVA_LEGACY)
      (MongoClientSettings$Builder/.build)))

(defn connect-via-uri
  [uri]
  (let [conn-str (ConnectionString. uri)]
    (if-let [db-name (ConnectionString/.getDatabase conn-str)]
      (let [conn (MongoClients/create (client-settings conn-str))]
        {:conn conn :db (MongoClient/.getDatabase conn db-name)})
      (throw (IllegalArgumentException. "No database name specified in URI")))))

(defn disconnect
  [conn]
  (MongoClient/.close conn))
