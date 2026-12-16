(ns web.pages.next.admin
  "Site news, app version, the banned message, announcements and pausing game creation, for admins.
  The typed text stays in the browser."
  (:require
   [clojure.string :as str]
   [starfederation.datastar.clojure.api :as d*]
   [views.admin :refer [admin-page]]
   [web.admin :as admin]
   [web.app-state :as app-state]
   [web.data :as data]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.ws :as ws]))

(defn- signal [k]
  (str "_admin" (str/join (map str/capitalize (str/split (name k) #"-")))))

(defn- act [data] (ds/post "/next/admin/act" data))

(def ^:private ctx
  {:on (fn [element & [k]]
         (case element
           :delete-news {:data-on:click (act {:action :delete-news :id k})}
           :form {:data-on:submit__prevent (str "$" (signal k) ".trim() && ("
                                                (act {:action k :text (ds/js (str "$" (signal k)))})
                                                ", $" (signal k) " = '')")}
           :input {:data-bind (signal k)}
           :submit (let [blank (str "!$" (signal k) ".trim()")]
                     {:data-attr:disabled blank :data-class:disabled blank})
           :pause {:data-on:change (act {:action :pause :paused (ds/js-edn "el.checked")})}))})

(defn- page [{db :system/db user :user :as request}]
  [:div#admin-page {:style {:display "contents"}}
   (admin-page ctx {:user user
                    :news (map #(update % :_id str) (data/news db))
                    :version (:body (admin/version-handler request))
                    :pause-game-creation (:block-game-creation @app-state/app-state)})])

(defn content [request]
  (page request))

(defn- ok? [{:keys [status]}] (= 200 status))

(defn act-handler
  [{user :user :as request}]
  (let [{:keys [action id text paused]} (ds/data request)
        with-body #(assoc request :body %)
        toast (case action
                :delete-news (if (ok? (admin/news-delete-handler (assoc request :path-params {:id id})))
                               ["success" "Updated news items"]
                               ["error" "Failed to update news items"])
                :news-msg (if (ok? (admin/news-create-handler (with-body {:item text})))
                            ["success" "Updated news items"]
                            ["error" "Failed to update news items"])
                :version-msg (if (ok? (admin/version-update-handler (with-body {:version text})))
                               ["success" "Updated version"]
                               ["error" "Failed to update version"])
                :banned (if (ok? (admin/banned-message-update-handler (with-body {:banned text})))
                          ["success" "Updated banned message"]
                          ["error" "Failed to update banned message"])
                :announce-msg (if (str/blank? text)
                                ["error" "Failed to send announcement"]
                                (do (doseq [uid (ws/connected-uids)]
                                      (ws/chsk-send! uid [:lobby/toast {:message text :type "warning"}]))
                                    ["success" "Sent announcement"]))
                :pause (do (swap! app-state/app-state assoc :block-game-creation (boolean paused))
                           nil)
                nil)]
    (layout/sse-once
      request
      (fn [sse]
        (d*/patch-elements! sse (layout/html (page (assoc request :user user))))
        (when toast
          (d*/patch-elements! sse (layout/html (apply layout/toast toast))
                              {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))))))
