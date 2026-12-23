(ns nr.prizes
  (:require
   [clojure.string :as str]
   [nr.appstate :refer [app-state]]
   [nr.utils :refer [non-game-toast]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [views.prizes :refer [prizes-page]]))

(def selected-user (r/atom {}))
(def prizes-state (r/atom {}))

(defmethod ws/event-msg-handler :prizes/load-user
  [{{:keys [error success]} :?data}]
  (cond
    error (non-game-toast error "error" nil)
    success (let [{:keys [username prizes]} success]
              (non-game-toast (str "loaded user: " username) "info" nil)
              (reset! selected-user {:username username :prizes prizes}))))

(defmethod ws/event-msg-handler :prizes/update-user
  [{{:keys [error success]} :?data}]
  (cond
    error (non-game-toast error "error" nil)
    success (do (non-game-toast success "info" nil)
                (reset! selected-user {}))))

(defn- save-user-fn []
  (when (:username @selected-user)
    (let [{:keys [card-backs]} (:prizes @selected-user)
          prizes {:card-backs (into {} (filter second card-backs))}
          username (:username @selected-user)]
    (ws/ws-send! [:prizes/update-user {:username username :prizes prizes}]))))

(def ^:private ctx
  {:on (fn [element & [k]]
         (case element
           :load-form {:on-submit #(let [username (:username @prizes-state "")]
                                     (.preventDefault %)
                                     (when-not (str/blank? username)
                                       (ws/ws-send! [:prizes/load-user {:username username}])))}
           :load-input {:on-change #(swap! prizes-state assoc :username (-> % .-target .-value))}
           :card-back {:on-change #(swap! selected-user assoc-in [:prizes :card-backs k] (.. % -target -checked))}
           :save {:on-click save-user-fn}))})

(defn prizes []
  (r/with-let [user (r/cursor app-state [:user])
               _ (ws/ws-send! [:admin/fetch-users])]
    [prizes-page ctx {:user @user
                      :username (:username @prizes-state "")
                      :selected-user @selected-user}]))
