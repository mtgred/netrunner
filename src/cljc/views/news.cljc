(ns views.news
  (:require
   [views.utils :refer [day-word-date render-icons]]))

(defn news-box [news]
  [:div#news.news-box.panel.blue-shade
   (into
     [:ul.list]
     (for [d news]
       [:li.news-item
        {:key (:date d)}
        [:span.date (day-word-date (:date d))]
        [:span.title (render-icons (:item d ""))]]))])
