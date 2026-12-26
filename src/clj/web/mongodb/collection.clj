(ns web.mongodb.collection
  (:refer-clojure :exclude [any? count remove update])
  (:require
   [cljc.java-time.local-date :as ld]
   [cljc.java-time.local-date-time :as ldt]
   [cljc.java-time.zone-id :as zid]
   [cljc.java-time.zone-offset :as zoff]
   [cljc.java-time.zoned-date-time :as zdt]
   [mongo-driver-3.collection :as md]
   [mongo-driver-3.model :as model])
  (:import
   [clojure.lang Keyword]
   [com.mongodb.client FindIterable MongoCollection]
   [com.mongodb.client.model Collation CollationStrength IndexOptions]
   [com.mongodb.client.result DeleteResult UpdateResult]
   [java.time Instant LocalDate LocalDateTime ZonedDateTime]
   [java.util Date]
   [org.bson.types ObjectId]))

(set! *warn-on-reflection* true)

(extend-protocol model/ConvertToDocument
  ;; mongo-driver-3's own writes :msg/type as "type"
  Keyword
  (document [^Keyword input]
    (str (symbol input)))
  Instant
  (document [^Instant input]
    (Date/from input))
  LocalDate
  (document [^LocalDate input]
    (-> input
        (ld/at-start-of-day (zid/from zoff/utc))
        (zdt/to-instant)
        (Date/from)))
  LocalDateTime
  (document [^LocalDateTime input]
    (-> input
        (ldt/to-instant (zid/from zoff/utc))
        (Date/from)))
  ZonedDateTime
  (document [^ZonedDateTime input]
    (-> input
        (zdt/to-instant)
        (Date/from))))

(extend-protocol model/ConvertFromDocument
  Date
  (from-document [^Date input _]
    (ldt/of-instant (.toInstant input) (zid/from zoff/utc))))

(defn- ->projection
  [fields]
  (if (map? fields) fields (zipmap fields (repeat 1))))

(defn- lazy-maps
  [it]
  (map #(model/from-document % true) it))

(defn- find-iterable
  [db coll conditions {:keys [projection skip limit] sort-order :sort}]
  (md/find db (name coll) (or conditions {})
           {:raw? true
            :projection (some-> projection ->projection)
            :sort sort-order
            :skip skip
            :limit limit}))

(defn find-maps
  ([db coll] (find-maps db coll {}))
  ([db coll conditions] (find-maps db coll conditions nil))
  ([db coll conditions fields]
   (lazy-maps (find-iterable db coll conditions {:projection fields}))))

(defn find-one-as-map
  ([db coll conditions] (find-one-as-map db coll conditions nil))
  ([db coll conditions fields]
   (-> (find-iterable db coll conditions {:projection fields})
       (FindIterable/.first)
       (model/from-document true))))

(defn query
  [db coll {conditions :filter :as options}]
  (lazy-maps (find-iterable db coll conditions options)))

(defn count
  [db coll conditions]
  (md/count-documents db (name coll) conditions))

(defn any?
  [db coll]
  (pos? (md/count-documents db (name coll) {} {:limit 1})))

(defn aggregate
  [db coll stages]
  (lazy-maps (md/aggregate db (name coll) stages {:raw? true})))

(defn insert
  [db coll document]
  (md/insert-one db (name coll) document))

(defn insert-batch
  [db coll documents]
  (md/insert-many db (name coll) documents))

(defn insert-and-return
  "Insert document, returning it with a generated :_id unless it has one"
  [db coll document]
  (let [doc (assoc document :_id (or (:_id document) (ObjectId.)))]
    (insert db coll doc)
    doc))

(defn update
  (^UpdateResult [db coll conditions document] (update db coll conditions document {}))
  (^UpdateResult [db coll conditions document {:keys [upsert multi]}]
   (if multi
     (md/update-many db (name coll) conditions document {:upsert? upsert})
     (md/update-one db (name coll) conditions document {:upsert? upsert}))))

(defn remove
  (^DeleteResult [db coll] (remove db coll {}))
  (^DeleteResult [db coll conditions]
   (md/delete-many db (name coll) conditions)))

(defn remove-by-id
  [db coll id]
  (md/delete-one db (name coll) {:_id id}))

(defn- ->collation
  ^Collation [{:keys [locale strength] :as options}]
  (when-let [unsupported (not-empty (dissoc options :locale :strength))]
    (throw (ex-info "Unsupported collation options" {:options unsupported})))
  (-> (Collation/builder)
      (.locale locale)
      (.collationStrength (CollationStrength/fromInt strength))
      (.build)))

(def ^:private case-insensitive
  (->collation {:locale "en" :strength 2}))

(defn find-one-as-map-case-insensitive
  "Like `find-one-as-map`, but case-insensitive"
  [db coll conditions]
  (-> (find-iterable db coll conditions {})
      (FindIterable/.collation case-insensitive)
      (FindIterable/.first)
      (model/from-document true)))

(defn- ->index-options
  [{index-name :name partial-filter :partialFilterExpression :keys [collation] :as options}]
  (when-let [unsupported (not-empty (dissoc options :name :collation :partialFilterExpression))]
    (throw (ex-info "Unsupported index options" {:options unsupported})))
  (cond-> (IndexOptions.)
    index-name (IndexOptions/.name index-name)
    collation (IndexOptions/.collation (->collation collation))
    partial-filter (IndexOptions/.partialFilterExpression (model/document partial-filter))))

(defn create-index
  ([db coll fields] (create-index db coll fields {}))
  ([db coll fields options]
   (md/create-index db (name coll) fields {:index-options (->index-options options)})))

(defn drop-indexes
  [db coll]
  (MongoCollection/.dropIndexes (md/collection db (name coll))))
