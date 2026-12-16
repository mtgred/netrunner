(ns nr.users
  (:require
   [clojure.string :as str]
   [nr.appstate :refer [app-state]]
   [nr.utils :refer [non-game-toast]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [views.users :as view]))

(def users-state (r/atom {}))

(defmethod ws/event-msg-handler :admin/fetch-users
  [{{success :success} :?data}]
  (when success
    (reset!
      users-state
      (reduce
        (fn [acc {:keys [ismoderator special tournament-organizer banned] :as user}]
          (cond-> acc
            ismoderator (update :mods conj user)
            special (update :specials conj user)
            tournament-organizer (update :tos conj user)
            banned (update :banned conj user)))
        {}
        success))))

(defmethod ws/event-msg-handler :admin/fetch-ip-bans
  [{{success :success} :?data}]
  (when success
    (swap! users-state assoc :ip-banned success)))

(defmethod ws/event-msg-handler :admin/look-up-ip
  [{{:keys [error success]} :?data}]
  (if success
    (let [{:keys [username last-ip-address]} success]
      (prn "success: " success)
      (swap! users-state assoc :ip-lookup-name username :ip-lookup-result last-ip-address))
    (non-game-toast error nil)))

(defmethod ws/event-msg-handler :admin/ip-ban-user
  [{{:keys [error success]} :?data}]
  (if success
    (let [{:keys [username ip-address]} success]
      (swap! users-state update :ip-banned conj {:username username :ip-address ip-address}))
    (non-game-toast error nil)))

(defmethod ws/event-msg-handler :admin/ip-unban-user
  [{{:keys [error success]} :?data}]
  (if success
    (let [{:keys [username ip-address]} success]
      (swap! users-state update :ip-banned #(filterv (fn [m] (not= username (:username m))) %)))
    (non-game-toast error nil)))

(defmethod ws/event-msg-handler :admin/user-edit
  [{{:keys [error success]} :?data}]
  (cond
    error (non-game-toast error "error" nil)
    success
    (let [{:keys [action user-type user]} success]
      (case action
        :admin/add-user
        (do (swap! users-state update user-type (fnil conj #{}) user)
            (non-game-toast (str "Updated " (:username user)) "success" nil))
        :admin/remove-user
        (do (swap! users-state update user-type
                   (fn [lst elt] (remove #(= (:_id elt) (:_id %)) lst))
                   user)
            (non-game-toast (str "Removed " (:username user)) "success" nil))
        ; else
        (non-game-toast "Wrong action type" "error" nil)))))

(defn- submit
  "On-submit for the form of input k: runs send with the typed username, unless blank."
  [inputs k send]
  {:on-submit #(let [username (get @inputs k "")]
                 (.preventDefault %)
                 (when-not (str/blank? username)
                   (send username)))})

(defn users []
  (r/with-let [user (r/cursor app-state [:user])
               inputs (r/atom {})
               _ (ws/ws-send! [:admin/fetch-users])
               _ (ws/ws-send! [:admin/fetch-ip-bans])
               ctx {:on (fn [element & [k username]]
                          (case element
                            :remove-user {:on-click #(ws/ws-send! [:admin/edit-user {:action :admin/remove-user
                                                                                     :user-type k
                                                                                     :username username}])}
                            :add-form (submit inputs k (fn [username]
                                                         (ws/ws-send! [:admin/edit-user {:action :admin/add-user
                                                                                         :user-type k
                                                                                         :username username}])
                                                         (swap! inputs assoc k "")))
                            :input {:on-change #(swap! inputs assoc k (-> % .-target .-value))}
                            :submit nil
                            :ip-lookup-form (submit inputs :ip-lookup #(ws/ws-send! [:admin/look-up-ip {:username %}]))
                            :ip-unban {:on-click #(ws/ws-send! [:admin/ip-unban-user {:username k}])}
                            :ip-ban-form (submit inputs :ip-ban (fn [username]
                                                                 (ws/ws-send! [:admin/ip-ban-user {:username username}])
                                                                 (swap! inputs assoc :ip-ban "")))))}]
    [view/users-page ctx (assoc @users-state :user @user :inputs @inputs)]))
