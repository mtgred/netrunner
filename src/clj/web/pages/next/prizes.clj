(ns web.pages.next.prizes
  "Assigning tournament prizes. The loaded user and their ticked prizes are page state until saved."
  (:require
   [views.prizes :refer [prizes-page]]
   [web.pages.next.ds :as ds :refer [act]]
   [web.prizes :as prizes]))

(defn- page-state [request]
  (ds/page-state request :prizes {}))

(def ^:private ctx
  {:on (fn [element & [k]]
         (case element
           :load-form {:data-on:submit__prevent (str "$_prizeUser.trim() && " (act :load {:username (ds/js "$_prizeUser")}))}
           :load-input {:data-bind "_prizeUser"}
           :card-back {:data-on:change (act :card-back {:k k :value (ds/js "el.checked")})}
           :save {:data-on:click__throttle.1s (act :save)}
           (ds/unhandled :prizes element)))})

(defn page [{user :user :as request}]
  (prizes-page ctx (assoc @(page-state request) :user user)))

(defn act-handler
  [{db :system/db user :user :as request}]
  (let [{:keys [action username k value]} (ds/data request)
        page-state (page-state request)
        page! #(do (apply swap! page-state %&) nil)
        effect (case action
                 :load (let [{:keys [success error]} (prizes/load-user db user username)]
                         (if error
                           {:toast ["error" error]}
                           (do (page! assoc :selected-user (select-keys success [:username :prizes]))
                               {:toast ["info" (str "loaded user: " (:username success))]})))
                 :card-back (page! assoc-in [:selected-user :prizes :card-backs k] (true? value))
                 :save (let [{:keys [username prizes]} (:selected-user @page-state)
                             won (into {} (filter second (:card-backs prizes)))
                             {:keys [success error]} (prizes/update-user! db user username {:card-backs won})]
                         (if error
                           {:toast ["error" error]}
                           (do (page! dissoc :selected-user)
                               {:toast ["info" success]})))
                 nil)]
    (ds/respond request {:page (page request)} effect)))
