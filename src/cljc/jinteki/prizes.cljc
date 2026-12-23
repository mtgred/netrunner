(ns jinteki.prizes
  #?(:clj (:require [clojure.edn] [clojure.java.io])))

#?(:clj
   (defmacro load-card-backs [base-card-backs sym]
     "Load the card-backs at compile-time, from the given data file is present"
     (let [res (clojure.java.io/file "data/card-backs.edn")
           data (or (try
                      (and res (-> res slurp clojure.edn/read-string))
                      (catch Exception e
                        (println "Failed to read" (ex-message e))))
                    {})
           _ (println (str (count data) " card backs loaded"))]
       `(def ~sym (merge ~data ~base-card-backs)))))
