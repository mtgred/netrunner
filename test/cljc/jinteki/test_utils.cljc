(ns jinteki.test-utils 
  (:require
   [clojure.edn :as edn]
   [babashka.fs :as fs]
   [jinteki.cards :refer [all-cards]]))

(defn load-cards []
  (->> (fs/file "data" "cards.edn")
       fs/slurp
       edn/read-string
       merge))

(defn load-all-cards []
  (when (empty? @all-cards)
    (->> (load-cards)
         (map (juxt :title identity))
         (into {})
         (reset! all-cards))))
(load-all-cards)
