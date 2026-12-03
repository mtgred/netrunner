(ns tasks.replay
  "Make a new replay and save it as test/resources/replays/current.json.
  Copy the current one when making a new version to keep a record of the format."
  (:require
   [cheshire.core :as json]
   [clj-uuid :as uuid]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [game.core.shuffling :as shuffling]
   [game.learn-to-play :as learn-to-play]
   [game.test-framework :refer [new-game]]
   [web.stats :refer [generate-replay]]))

(def replay-file "test/resources/replays/current.json")

(defn- step-per-line
  [replay]
  (let [{:strs [metadata history]} (walk/postwalk #(if (map? %) (into (sorted-map) %) %)
                                                  (json/parse-string replay))]
    (str "{\"metadata\":" (json/generate-string metadata) ",\n"
         "\"history\":[\n"
         (str/join ",\n" (map json/generate-string history))
         "\n]}\n")))

(defn- same-on-every-run
  [replay]
  (-> replay
      (str/replace #"\d{4}-\d\d-\d\dT[\d:.]+Z" "2026-01-01T00:00:00Z")
      (str/replace #"\$eval\d+" "\\$eval")
      (str/replace #"__\d+(@\p{XDigit}+)?" "")))

(defn create
  [& _args]
  (let [ids (atom 0)
        next-id #(java.util.UUID. 0 (swap! ids inc))]
    (with-redefs [random-uuid next-id
                  uuid/v1 next-id
                  uuid/v4 next-id
                  shuffling/shuffle-coll vec
                  shuffle vec
                  rand-nth first]
      (let [state (new-game learn-to-play/game-spec)]
        (learn-to-play/play state)
        (io/make-parents replay-file)
        (spit replay-file (-> (generate-replay state) step-per-line same-on-every-run))
        (println "Saved" replay-file))))
  (System/exit 0))
