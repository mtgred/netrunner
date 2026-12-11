(ns nr.about
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljs.core.async :refer [<!]]
   [nr.ajax :refer [GET]]
   [nr.appstate :refer [app-state]]
   [nr.utils :refer [set-scroll-top store-scroll-top]]
   [reagent.core :as r]
   [views.about :as view]))

(defn about-content [state scroll-top]
  (r/with-let [donors (r/cursor state [:donors])
               alt-info (r/cursor app-state [:alt-info])
               !node-ref (r/atom nil)]
    (r/create-class
      {:display-name "about-content"
       :component-did-mount (fn [_] (set-scroll-top @!node-ref @scroll-top))
       :component-will-unmount (fn [_] (store-scroll-top @!node-ref scroll-top))
       :reagent-render
       (fn [_ _]
         [view/about-content {:donors @donors :alt-info @alt-info} {:ref #(reset! !node-ref %)}])})))

(defn about []
  (let [about-state (r/atom {})
        scroll-top (atom 0)]
    (go (swap! about-state assoc :donors (:json (<! (GET "/data/donors")))))
    (fn []
      [:div.page-container
       [:div.about-bg]
       [about-content about-state scroll-top]])))
