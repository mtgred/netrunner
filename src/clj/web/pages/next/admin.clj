(ns web.pages.next.admin
  "Site news, app version, the banned message, announcements and pausing game creation, for admins.
  The typed text stays in the browser."
  (:require
   [clojure.string :as str]
   [views.admin :refer [admin-page]]
   [web.admin :as admin]
   [web.app-state :as app-state]
   [web.data :as data]
   [web.pages.next.ds :as ds :refer [act]]
   [web.ws :as ws]))

(def ^:private ctx
  {:on (fn [element & [k]]
         (case element
           :delete-news {:data-on:click (act :delete-news {:id k})}
           :form {:data-on:submit__prevent (ds/submit-text (ds/signal :admin k)
                                                           (fn [text] (act k {:text text})))}
           :input {:data-bind (ds/signal :admin k)}
           :submit (ds/disabled-while-blank (ds/signal :admin k))
           :pause {:data-on:change (act :pause {:paused (ds/js "el.checked")})}
           (ds/unhandled :admin element)))})

(defn page [{db :system/db user :user :as request}]
  (admin-page ctx {:user user
                   :news (map #(update % :_id str) (data/news db))
                   :version (:body (admin/version-handler request))
                   :pause-game-creation (:block-game-creation @app-state/app-state)}))

(defn act-handler
  [request]
  (let [{:keys [action id text paused]} (ds/data request)
        with-body #(assoc request :body %)
        result-toast (fn [{:keys [status]} what]
                       {:toast (if (= 200 status)
                                 ["success" (str "Updated " what)]
                                 ["error" (str "Failed to update " what)])})
        effect (case action
                 :delete-news (result-toast (admin/news-delete-handler (assoc request :path-params {:id id})) "news items")
                 :news-msg (result-toast (admin/news-create-handler (with-body {:item text})) "news items")
                 :version-msg (result-toast (admin/version-update-handler (with-body {:version text})) "version")
                 :banned (result-toast (admin/banned-message-update-handler (with-body {:banned text})) "banned message")
                 :announce-msg (if (str/blank? text)
                                 {:toast ["error" "Failed to send announcement"]}
                                 (do (doseq [uid (ws/all-uids)]
                                       (ws/chsk-send! uid [:lobby/toast {:message text :type "warning"}]))
                                     {:toast ["success" "Sent announcement"]}))
                 :pause (do (swap! app-state/app-state assoc :block-game-creation (boolean paused))
                            nil)
                 nil)]
    (ds/respond request {:page (page request)} effect)))
