(ns nr.admin
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljs.core.async :refer [<!]]
   [clojure.string :as s]
   [nr.ajax :refer [DELETE GET POST PUT]]
   [nr.appstate :refer [app-state]]
   [nr.utils :refer [non-game-toast]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [taoensso.sente :as sente]
   [views.admin :as view]))

(def admin-state
  (r/atom {:pause-game-creation (:block-game-creation @app-state)}))

(go (swap! admin-state assoc :news (:json (<! (GET "/data/news")))))
(when (:isadmin (:user @app-state))
  (go (swap! admin-state assoc :version (:json (<! (GET "/admin/version"))))))

(defn- post-data [url callback data]
  (go (let [response (<! (POST url data :json))]
        (callback response))))

(defn- update-news-response [response]
  (if (= 200 (:status response))
    (do
      (go (swap! admin-state assoc :news (:json (<! (GET "/data/news")))))
      (non-game-toast "Updated news items" "success" nil))
    (non-game-toast "Failed to update news items" "error" nil)))

(defn- delete-news-item [id]
  (go (let [response (<! (DELETE (str "/admin/news/" id)))]
        (update-news-response response))))

(defn- post-news-item [msg]
  (post-data "/admin/news" update-news-response {:item msg}))

(defn- update-version-response [response]
  (if (= 200 (:status response))
    (do
      (go (swap! admin-state assoc :version (:json (<! (GET "/admin/version")))))
      (non-game-toast "Updated version" "success" nil))
    (non-game-toast "Failed to update version" "error" nil)))

(defn- update-version-item [msg]
  (go (let [response (<! (PUT "/admin/version" {:version msg} :json))]
        (update-version-response response))))

(defn- update-banned-response [response]
  (if (= 200 (:status response))
    (do
      (go (swap! admin-state assoc :banned (:json (<! (GET "/admin/banned")))))
      (non-game-toast "Updated banned message" "success" nil))
    (non-game-toast "Failed to update banned message" "error" nil)))

(defn- update-banned-item [msg]
  (go (let [response (<! (PUT "/admin/banned" {:banned msg} :json))]
        (update-banned-response response))))

(defn- update-announce-response [response]
  (if (sente/cb-success? response)
    (case response
      200 (non-game-toast "Sent announcement" "success" nil)
      403 (non-game-toast "Not an admin" "error" nil)
      ; else
      (non-game-toast "Failed to send announcement" "error" nil))
    (non-game-toast "Failed to send announcement" "error" nil)))

(defn- post-announce-item [msg]
  (ws/ws-send! [:admin/announce {:message msg}]
               8000
               update-announce-response))

(defn- update-pause-game-creation
  [paused]
  (ws/ws-send! [:admin/block-game-creation paused]
               8000
               (fn [response]
                 (swap! admin-state assoc :pause-game-creation response))))

(def ^:private send!
  {:news-msg post-news-item
   :version-msg update-version-item
   :banned update-banned-item
   :announce-msg post-announce-item})

(defn admin []
  (r/with-let [user (r/cursor app-state [:user])
               inputs (r/atom {})
               ctx {:on (fn [element & [k]]
                          (case element
                            :delete-news {:on-click #(delete-news-item k)}
                            :form {:on-submit #(let [msg (get @inputs k "")]
                                                 (.preventDefault %)
                                                 (when-not (s/blank? msg)
                                                   ((send! k) msg)
                                                   (swap! inputs assoc k "")))}
                            :input {:on-change #(swap! inputs assoc k (-> % .-target .-value))}
                            :submit nil
                            :pause {:on-change #(update-pause-game-creation (.. % -target -checked))}))}]
    [view/admin-page ctx (assoc @admin-state :user @user :inputs @inputs)]))
