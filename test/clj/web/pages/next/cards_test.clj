(ns web.pages.next.cards-test
  (:require
   [clojure.test :refer [are deftest]]
   [web.pages.next.cards :as cards]))

(defn- with-images [card art & files]
  (assoc-in card [:images :en :default art] (map #(str "/img/cards/en/default/stock/" %) files)))

(deftest every-image-has-its-own-key
  (are [k card] (= k (#'cards/card-key {} card))
    "01050" (with-images {:code "01050"} :stock "01050.png")
    "26066-front" (with-images {:code "26066"} :stock "26066-front.png")
    "26066-back" (with-images {:code "26066"} :stock "26066-back.png")
    "01050:alt01" (with-images {:code "01050" :art :alt0 :art-index 1} :alt0 "01050.png" "01050.png")
    "99003missing" {:code "99003"}))
