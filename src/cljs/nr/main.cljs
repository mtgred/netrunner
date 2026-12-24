(ns nr.main
  (:require
   [nr.appstate :refer [app-state]]
   [nr.auth :refer [auth-forms auth-menu]]
   [nr.navbar :refer [navbar navigate]]
   [nr.routes :as routes]
   [nr.status-bar :refer [status]]
   [nr.ws :refer [start-router!]]
   [nr.zoom :as zoom]
   [reagent-modals.modals :as reagent-modals]
   [reagent.core :as r]
   [reagent.dom.client :as rdomc]
   [time-literals.data-readers]
   [time-literals.read-write]))

(time-literals.read-write/print-time-literals-cljs!)

(defn- get-server-data
  [tag]
  (-> (.getElementById js/document "server-originated-data")
      (.getAttribute (str "data-" tag))))

(defn pages []
  (r/with-let [view (r/cursor routes/current-view [:data :view])]
    (r/create-class
     {:display-name "main-pages"
      :component-did-mount
      (fn []
        (let [ver (get-server-data "version")
              rid (get-server-data "replay-id")]
          (swap! app-state assoc :app-version ver :replay-id rid)
          (when rid
            (navigate "/play"))))
      :reagent-render
      (fn []
        [:div#main
         [:div.item
          [@view]]])})))

(defn main-window []
  [:<>
   [:nav.topnav.blue-shade
    [:div#left-menu [navbar]]
    [:div#right-menu [auth-menu]]
    [:div#status [status]]]
   [:div#auth-forms [auth-forms]]
   [reagent-modals/modal-window]
   [pages]])

(defonce root (delay (rdomc/create-root (.getElementById js/document "main-content"))))

(defn mount []
  (rdomc/render @root [main-window]))

(defn init! []
  (routes/init-routes!)
  (start-router!)
  (mount)
  (zoom/apply-zoom! (get-in @app-state [:options :zoom])))
