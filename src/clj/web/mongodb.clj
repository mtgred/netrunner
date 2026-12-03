(ns web.mongodb
  (:require
   [cljc.java-time.local-date :as ld]
   [cljc.java-time.local-date-time :as ldt]
   [cljc.java-time.zone-id :as zid]
   [cljc.java-time.zone-offset :as zoff]
   [cljc.java-time.zoned-date-time :as zdt]
   [monger.collection]
   [monger.conversion :refer [ConvertFromDBObject ConvertToDBObject
                              from-db-object to-db-object]]
   [monger.cursor])
  (:import
   clojure.lang.Keyword
   (java.time
     Instant
     LocalDate
     LocalDateTime
     ZonedDateTime)
   java.util.Date
   org.bson.types.ObjectId))

(extend-protocol ConvertToDBObject
  ;; monger's own writes :msg/type as "type"
  Keyword
  (to-db-object [^Keyword input]
    (str (symbol input)))
  Instant
  (to-db-object [^Instant input]
    (to-db-object (Date/from input)))
  LocalDate
  (to-db-object [^LocalDate input]
    (-> input
        (ld/at-start-of-day (zid/from zoff/utc))
        (zdt/to-instant)
        (Date/from)
        (to-db-object)))
  LocalDateTime
  (to-db-object [^LocalDateTime input]
    (-> input
        (ldt/to-instant (zid/from zoff/utc))
        (Date/from)
        (to-db-object)))
  ZonedDateTime
  (to-db-object [^ZonedDateTime input]
    (-> input
        (zdt/to-instant)
        (Date/from)
        (to-db-object))))

(extend-protocol ConvertFromDBObject
  java.util.Date
  (from-db-object [^java.util.Date input keywordize]
    (ldt/of-instant (.toInstant input) (zid/from zoff/utc))))

(defn ->object-id
  ([] (ObjectId.))
  ([id]
   (if (string? id)
     (ObjectId. id)
     id)))

(defn- create-collation
  [locale strength]
  ;; This feels clumsy but there seems to be no support yet in Monger for doing
  ;; this without falling back to the Java API.
  (-> (com.mongodb.client.model.Collation/builder)
      (.locale locale)
      (.collationStrength (com.mongodb.client.model.CollationStrength/fromInt strength))
      (.build)))

(defn find-one-as-map-case-insensitive
  "Returns a single object converted to Map from this collection matching the query.

  Like `monger.collection/find-one-as-map`, but case-insensitive."
  [db coll query]
  (-> (monger.collection/find db coll query)
      (.setCollation (create-collation "en" 2))
      (.limit 1)
      (monger.cursor/format-as :map)
      (first)))

(defn find-maps-case-insensitive
  "Queries for objects in this collection, returning clojure Seq of Maps.

  Like `monger.collection/find-maps`, but case-insensitive."
  [db coll query]
  (-> (monger.collection/find db coll query)
      (.setCollation (create-collation "en" 2))
      (monger.cursor/format-as :map)))

(def indexes
  (let [case-insensitive-index-opts {:collation {:locale "en" :strength (int 2)}}]
    [["api-keys" (array-map :api-key 1)]
     ["cards" (array-map :code 1)]
     ["cards" (array-map :previous-versions 1)]
     ["cards" (array-map :type 1)]
     ["decks" (array-map :username 1)]
     ["game-logs" (array-map :gameid 1)]
     ["game-logs" (array-map "corp.player.username" 1 :start-date -1)]
     ["game-logs" (array-map "runner.player.username" 1 :start-date -1)]
     ["game-logs" (array-map "corp.player.username" 1 :start-date -1)
      {:name "corp_username_unshared_replay"
       :partialFilterExpression {:has-replay true :replay-shared false}}]
     ["game-logs" (array-map "runner.player.username" 1 :start-date -1)
      {:name "runner_username_unshared_replay"
       :partialFilterExpression {:has-replay true :replay-shared false}}]
     ["game-logs" (array-map "corp.player.username" 1 :start-date -1)
      {:name "corp_username_log"
       :partialFilterExpression {:log {"$exists" true}}}]
     ["game-logs" (array-map "runner.player.username" 1 :start-date -1)
      {:name "runner_username_log"
       :partialFilterExpression {:log {"$exists" true}}}]
     ["messages" (array-map :channel 1 :date -1)]
     ["messages" (array-map :username 1 :date -1)]
     ["news" (array-map :date -1)]
     ["users" (array-map :username 1)]
     ["users" (array-map :username 1) (assoc case-insensitive-index-opts :name "username_ci_1")]
     ["users" (array-map :email 1)]
     ["users" (array-map :email 1) (assoc case-insensitive-index-opts :name "email_ci_1")]
     ["users" (array-map :isadmin 1)]
     ["users" (array-map :ismoderator 1)]
     ["users" (array-map :special 1)]
     ["users" (array-map :resetPasswordToken 1)]]))

(defn create-indexes
  [db]
  (doseq [index-args indexes]
    (apply monger.collection/create-index db index-args)))
