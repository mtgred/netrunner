(ns web.pages.next.prizes
  "Assigning tournament prizes. The loaded user and their ticked prizes are page state, kept here
  until saved."
  (:require
   [starfederation.datastar.clojure.api :as d*]
   [views.prizes :refer [prizes-page]]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.prizes :as prizes]))

(defonce ^:private pages (atom {}))

(defn- act [k data] (ds/post "/next/prizes/act" (assoc data :action k)))

(def ^:private ctx
  {:on (fn [element & [k]]
         (case element
           :load-form {:data-on:submit__prevent (act :load {:username (ds/js "$_prizeUser")})}
           :load-input {:data-bind "_prizeUser"}
           :card-back {:data-on:change (act :card-back {:k k :value (ds/js-edn "el.checked")})}
           :save {:data-on:click (act :save nil)}))})

(defn- page [{:keys [username] :as user}]
  [:div#prizes {:style {:display "contents"}}
   (prizes-page ctx {:user user :selected-user (get @pages username)})])

(defn content [{user :user}]
  (page user))

(defn act-handler
  "Loads a user, ticks a prize, or saves the loaded user's prizes."
  [{db :system/db {:keys [username] :as user} :user :as request}]
  (let [{:keys [action k value] :as data} (ds/data request)
        {:keys [success error]} (case action
                                  :load (prizes/load-user db user (:username data))
                                  :save (let [{:keys [username prizes]} (get @pages username)]
                                          (prizes/update-user! db user username
                                                               {:card-backs (into {} (filter second (:card-backs prizes)))}))
                                  nil)]
    (case action
      :load (when success (swap! pages assoc username (select-keys success [:username :prizes])))
      :card-back (swap! pages update username #(when % (assoc-in % [:prizes :card-backs k] (true? value))))
      :save (when success (swap! pages dissoc username))
      nil)
    (layout/sse-once
      request
      (fn [sse]
        (d*/patch-elements! sse (layout/html (page user)))
        (when-let [toast (cond error (layout/toast "error" error)
                               (= :load action) (layout/toast "info" (str "loaded user: " (:username success)))
                               success (layout/toast "info" success))]
          (d*/patch-elements! sse (layout/html toast) {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))))))
