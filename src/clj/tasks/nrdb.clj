(ns tasks.nrdb
  "NetrunnerDB import tasks"
  (:require
    ;; external
    [org.httpkit.client :as http]
    [org.httpkit.sni-client :as sni-client]
    [throttler.core :refer [throttle-fn]]
    [clojure.java.io :as io]
    [clojure.edn :as edn]
    [clojure.string :as str]
    ;; internal
    [tasks.utils :refer [replace-collection]]
    [tasks.images :refer [add-images]]
    [tasks.index :refer [create-indexes]]
    [tasks.setup :refer [connect disconnect]]
    [web.mongodb.collection :as mc]
    [web.mongodb.operators :refer [$exists $inc $currentDate]])
  (:import [javax.imageio ImageIO]
           [java.io ByteArrayInputStream File]))

(def ^:const jnet-image-url "https://card-images.netrunnerdb.com/v1/large/")
(def ^:const jnet-image-url-v2 "https://card-images.netrunnerdb.com/v2/large/")
(defn- build-edn-url
  [repo branch]
  (str "https://raw.githubusercontent.com/" repo "/" branch "/edn/raw_data.edn"))

(defn download-edn-data
  [localpath repo branch]
  (if localpath
    (-> (str localpath "/edn/raw_data.edn")
        (slurp)
        (edn/read-string))
    (let [{:keys [status body error]} @(http/get (build-edn-url repo branch))]
      (cond
        error (throw (Exception. (str "Failed to download file " error)))
        (= 200 status) (edn/read-string body)
        :else (throw (Exception. (str "Failed to download file, status " status)))))))

(defn write-to-file
  [filename data]
  (io/make-parents filename)
  (spit filename data))

(defn- card-image-file
  "Returns the path to a card's image as a File"
  [code]
  (io/file "resources" "public" "img" "cards" "en" "default" "stock" (str code ".png")))

(defn- download-card-image
  "Download a single card image from NRDB"
  [{:keys [code title]}]
  (binding [org.httpkit.client/*default-client* sni-client/default-client]
    (let [url (str jnet-image-url-v2 code ".jpg")]
      (println "Downloading: " title "\t\t(" url ")")
      (http/get url {:as :byte-array :timeout 120000}
                (fn [{:keys [status body error]}]
                  (case status
                    404 (println "No image for card" code title)
                    200 (let [input-stream (ByteArrayInputStream. body)
                              image (ImageIO/read input-stream)
                              card-path (.getPath (card-image-file code))]
                          (io/make-parents card-path)
                          (ImageIO/write image "png" (File. card-path)))
                    (println "Error downloading art for card" code error)))))))

(def download-card-image-throttled
  (throttle-fn download-card-image 5 :second))

(defn- expand-card
  "Make a card stub for all previous versions specified in a card."
  [acc card]
  (reduce #(conj %1 {:title (:title card) :code (:code %2)}) acc (:previous-versions card)))

(defn- generate-previous-card-stubs
  "The cards database only has the latest version of a card. Create stubs for previous versions of a card."
  [cards]
  (let [c (filter #(contains? % :previous-versions) cards)]
    (reduce expand-card `() c)))

;; Manual face-name -> NRDB-index mappings for cards where auto-derivation
;; from :named-faces + :faces data fails. Keys are card codes.
(def face-download-overrides
  {"09001" {"back" 0}      ; SYNC — no named-faces or card-id in data
   "26120" {"back" 0}})    ; Earth Station — no named-faces in data

(defn- multi-faced-card?
  "True if card has multiple faces (named-faces data or a manual override)."
  [card]
  (or (:named-faces card)
      (get face-download-overrides (:code card))))

(defn- derive-face-name-to-index
  "Returns {\"face-name\" nrdb-index} for a multi-faced card.
   Auto-derives by matching each :named-faces key as a substring of :card-id
   in the :faces vector. Falls back to face-download-overrides."
  [card]
  (if-let [override (get face-download-overrides (:code card))]
    override
    (let [named-faces (:named-faces card)
          faces (filter :card-id (:faces card))
          result (into {}
                       (for [face-name (keys named-faces)
                             :let [matching-face (first (filter #(str/includes? (:card-id %) face-name) faces))]
                             :when matching-face]
                         [face-name (:index matching-face)]))]
      (when (and (seq named-faces) (empty? result))
        (println "Warning: card" (:code card) "has named-faces but no face index could be derived"))
      result)))

(defn- face-download-plan
  "Returns a seq of {:url :file} maps for all faces of a multi-faced card."
  [card]
  (let [code (:code card)
        face-map (derive-face-name-to-index card)]
    (into [{:url (str jnet-image-url-v2 code ".jpg")
            :file (card-image-file (str code "-front"))}]
          (for [[face-name idx] face-map]
            {:url (str jnet-image-url-v2 code "-" idx ".jpg")
             :file (card-image-file (str code "-" face-name))}))))

(defn- download-face-image
  "Download a single face image from NRDB"
  [{:keys [url file]}]
  (binding [org.httpkit.client/*default-client* sni-client/default-client]
    (println "Downloading face:" url)
    (http/get url {:as :byte-array :timeout 120000}
              (fn [{:keys [status body error]}]
                (case status
                  404 (println "No image at" url)
                  200 (let [input-stream (ByteArrayInputStream. body)
                            image (ImageIO/read input-stream)
                            path (.getPath file)]
                        (io/make-parents path)
                        (ImageIO/write image "png" (File. path)))
                  (println "Error downloading" url error))))))

(def download-face-image-throttled
  (throttle-fn download-face-image 5 :second))

(defn- download-face-images
  "Download face images for all multi-faced cards"
  [cards]
  (let [multi-faced (filter multi-faced-card? cards)
        plans (mapcat face-download-plan multi-faced)
        missing (remove #(.exists (:file %)) plans)
        total (count plans)
        missing-count (count missing)]
    (if (pos? missing-count)
      (do
        (println "Have" (- total missing-count) "/" total "face images. Downloading" missing-count "missing...")
        (let [futures (doall (map download-face-image-throttled missing))]
          (doseq [resp futures]
            ; wait for all the GETs to complete
            @resp))
        (println "Finished downloading face images"))
      (println "All" total "face images exist, skipping download"))))

(defn download-card-images
  "Download card images (if necessary) from NRDB"
  [cards]
  (let [img-dir (io/file "resources" "public" "img" "cards" "en" "default" "stock")]
    (io/make-parents img-dir)
    (let [previous-cards (generate-previous-card-stubs cards)
          total-cards (concat cards previous-cards)
          total-cards (remove multi-faced-card? total-cards)
          missing-cards (remove #(.exists (card-image-file (:code %))) total-cards)
          total (count total-cards)
          missing (count missing-cards)]
      (if (pos? missing)
        (do
          (println "Have art for" (str (- total missing) "/" total) "cards. Downloading" missing "missing images...")
          (let [futures (doall (map download-card-image-throttled missing-cards))]
            (doseq [resp futures]
              ; wait for all the GETs to complete
              (:status @resp)))
          (println "Finished downloading card art"))
        (println "All" total "card images exist, skipping download")))))

(defn- update-config
  "Store import meta info in the db"
  [db]
  (mc/update db "config"
             {:cards-version {$exists true}}
             {$inc {:cards-version 1}
              $currentDate {:last-updated true}}
             {:upsert true}))

(defn fetch-data
  [{:keys [card-images db local repo branch]}]
  (let [edn (dissoc (download-edn-data local repo branch) :promos)]
    (doseq [[k data] edn
            :let [filename (str "data/" (name k) ".edn")]]
      (write-to-file filename data)
      (println (str "Wrote " filename " to disk")))
    (when db
      (let [{{:keys [db]} :mongodb/connection :as system} (connect)]
        (try
          (doseq [[k data] edn
                  :let [col (name k)]]
            (replace-collection db col data)
            (println (str "Imported " col " into database")))
          (update-config db)
          (when card-images
            (download-card-images (:cards edn))
            (download-face-images (:cards edn)))
          (add-images db)
          (create-indexes db)
          (finally (disconnect system)))))
    (println (count (:cycles edn)) "cycles imported")
    (println (count (:sets edn)) "sets imported")
    (println (count (:mwls edn)) "MWL versions imported")
    (println (count (:cards edn)) "cards imported")))
