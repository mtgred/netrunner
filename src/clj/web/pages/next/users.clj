(ns web.pages.next.users
  "User roles and IP bans, for admins and moderators. The typed usernames stay in the browser."
  (:require
   [views.users :refer [users-page]]
   [web.admin :as admin]
   [web.pages.next.ds :as ds :refer [act]]))

(defn- form [k action]
  {:data-on:submit__prevent (ds/submit-text (ds/signal :user k)
                                            (fn [text] (act action {:user-type k :username text})))})

(def ^:private ctx
  {:on (fn [element & [k username]]
         (case element
           :remove-user {:data-on:click (act :remove-user {:user-type k :username username})}
           :add-form (form k :add-user)
           :input {:data-bind (ds/signal :user k)}
           :submit (ds/disabled-while-blank (ds/signal :user k))
           :ip-lookup-form {:data-on:submit__prevent (act :look-up-ip {:username (ds/js "$_userIpLookup")})}
           :ip-unban {:data-on:click (act :ip-unban {:username k})}
           :ip-ban-form (form :ip-ban :ip-ban)
           (ds/unhandled :users element)))})

(defn page [{db :system/db :keys [user ip-lookup-result]}]
  (let [users (:success (admin/fetch-users db user))]
    (users-page ctx {:user user
                     :mods (filter :ismoderator users)
                     :specials (filter :special users)
                     :tos (filter :tournament-organizer users)
                     :banned (filter :banned users)
                     :ip-banned (:success (admin/fetch-ip-bans db user))
                     :ip-lookup-result ip-lookup-result})))

(defn- result-toast
  "The toast that says the :error of result, else done, if any."
  [{:keys [error]} done]
  (cond error {:toast ["error" error]}
        done {:toast ["success" done]}))

(defn act-handler
  [{db :system/db user :user :as request}]
  (let [{:keys [action user-type username]} (ds/data request)
        edit-user! #(admin/edit-user! db user {:action % :user-type user-type :username username})
        looked-up (when (= :look-up-ip action) (admin/look-up-ip db user username))
        effect (case action
                 :add-user (result-toast (edit-user! :admin/add-user) (str "Updated " username))
                 :remove-user (result-toast (edit-user! :admin/remove-user) (str "Removed " username))
                 :ip-ban (result-toast (admin/ip-ban-user! db user username) nil)
                 :ip-unban (result-toast (admin/ip-unban-user! db user username) nil)
                 :look-up-ip (result-toast looked-up nil)
                 nil)
        request (assoc request :ip-lookup-result (get-in looked-up [:success :last-ip-address]))]
    (ds/respond request {:page (page request)} effect)))
