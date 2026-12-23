(ns web.pages.next.about
  (:require
   [views.about :refer [about-content]]
   [web.data :as data]))

(defn page [{db :system/db}]
  [:div.page-container
   [:div.about-bg]
   [about-content {:donors (data/donors db) :alt-info (data/alt-info db)} {}]])
