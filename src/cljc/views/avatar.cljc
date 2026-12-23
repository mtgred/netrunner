(ns views.avatar
  (:require
   [views.utils :refer [bounded-memoize]]))

(defn avatar-impl [{:keys [emailhash username]} opts]
  (when emailhash
    [:img.avatar
     {:src (str "https://www.gravatar.com/avatar/" emailhash "?d=retro&s=" (get-in opts [:opts :size]))
      :alt username}]))

(def avatar (bounded-memoize 10000 avatar-impl))
