(ns web.pages.next.about
  (:require
   [monger.collection :as mc]
   [views.about :refer [about-content]]
   [web.data :as data]))

(defn content [{db :system/db}]
  [:div.page-container
   [:div.about-bg]
   [about-content {:donors (data/donors db) :alt-info (mc/find-maps db "altarts")} {}]])
