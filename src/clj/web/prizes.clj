(ns web.prizes
  (:require
   [cheshire.core :as json]
   [clj-uuid :as uuid]
   [cljc.java-time.instant :as inst]
   [clojure.string :as str]
   [jinteki.utils :refer [str->int]]
   [monger.collection :as mc]
   [monger.operators :refer :all]
   [monger.result :refer [acknowledged?]]
   [org.httpkit.client :as http]
   [web.user :refer [active-user?]]
   [web.mongodb :refer [find-maps-case-insensitive]]
   [web.stats :refer [fetch-elapsed]]
   [web.utils :refer [response]]
   [web.ws :as ws]))

(defn auth [_]
  (response 200 {:message "ok"}))

(defn- allowed? [user]
  (and (active-user? user)
       (or (:ismoderator user) (:isadmin user))))

(defn load-user
  "The prizes of username, for user to edit: {:success {:_id :username :prizes}} or {:error text}."
  [db user username]
  (if (allowed? user)
    (if-let [user (mc/find-one-as-map db "users" {:username username} [:_id :username :options])]
      (let [user (dissoc (assoc user :prizes (-> user :options :prizes)) :options)]
        {:success (update user :_id str)})
      {:error "No such user"})
    {:error "Not allowed"}))

(defn update-user!
  "Sets the prizes of username, as user. Returns {:success text} or {:error text}."
  [db user username prizes]
  (if (allowed? user)
    (if-let [user (mc/find-one-as-map db "users" {:username username} [:_id :username :options])]
      (let [new-options (assoc (:options user) :prizes prizes)]
        (if (acknowledged? (mc/update db "users"
                                      {:username username}
                                      {"$set" {:options new-options}}))
          {:success (str "updated prizes for " username)}
          {:error (str "failed updating prizes for " username)}))
      {:error (str "failed updating prizes for " username)})
    {:error (str "failed updating prizes for " username)}))

(defmethod ws/-msg-handler :prizes/load-user
  prizes--load-user
  [{{db :system/db user :user} :ring-req
    {:keys [username]} :?data
    uid :uid}]
  (ws/broadcast-to! [uid] :prizes/load-user (load-user db user username)))

(defmethod ws/-msg-handler :prizes/update-user
  prizes--update-user
  [{{db :system/db user :user} :ring-req
    {:keys [username prizes]} :?data
    uid :uid}]
  (ws/broadcast-to! [uid] :prizes/update-user (update-user! db user username prizes)))
