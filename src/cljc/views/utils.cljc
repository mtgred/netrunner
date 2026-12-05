(ns views.utils
  #?(:clj (:require [clojure.core.memoize :as memo])))

(defn bounded-memoize
  "memoize, but on the JVM it keeps only the most recently used results, since the server renders
  for every user and game."
  [f]
  #?(:clj (memo/lru f :lru/threshold 10000)
     :cljs (memoize f)))
