(ns nr.navbar
  (:require
   [goog.events :as events]
   [goog.history.EventType :as EventType]
   [nr.appstate :refer [app-state]]
   [nr.path :refer [path]]
   [nr.routes :as routes]
   [views.navbar :as view])
  (:import
   goog.history.Html5History))

(def history (Html5History.))

(defn navigate [token]
  (.setToken history token))

(events/listen history EventType/NAVIGATE #(navigate (.-token ^js %)))
(.setUseFragment history false)
(.setPathPrefix history "")
(.setEnabled history true)


(defn navbar []
  [view/navbar @app-state (:path @routes/current-view) path])
