(ns web.pages.next.prizes
  "Assigning tournament prizes. The loaded user and their ticked prizes are page state, kept here
  until saved."
  (:require
   [views.prizes :refer [prizes-page]]
   [web.pages.next.ds :as ds]
   [web.prizes :as prizes]))

(defonce ^:private pages (atom {}))

(defn- act
  "JS that POSTs action k, with data, to act-handler."
  ([k] (act k nil))
  ([k data] (ds/post "/next/prizes/act" (merge {:action k} data))))

(def ^:private ctx
  {:on (fn [element & [k]]
         (case element
           :load-form {:data-on:submit__prevent (act :load {:username (ds/js "$_prizeUser")})}
           :load-input {:data-bind "_prizeUser"}
           :card-back {:data-on:change (act :card-back {:k k :value (ds/js-edn "el.checked")})}
           :save {:data-on:click (act :save)}
           (ds/unhandled :prizes element)))})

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
    (ds/respond request {:patch (page user)
                         :toast (cond error ["error" error]
                                      (= :load action) ["info" (str "loaded user: " (:username success))]
                                      success ["info" success])})))
