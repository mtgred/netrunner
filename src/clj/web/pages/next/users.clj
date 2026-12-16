(ns web.pages.next.users
  "User roles and IP bans, for admins and moderators. The typed usernames stay in the browser; the
  last IP looked up is page state, kept here."
  (:require
   [views.users :refer [users-page]]
   [web.admin :as admin]
   [web.pages.next.ds :as ds]))

(defonce ^:private pages (atom {}))

(defn- act
  "JS that POSTs action k, with data, to act-handler."
  ([k] (act k nil))
  ([k data] (ds/post "/next/users/act" (merge {:action k} data))))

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

(defn- page [db {:keys [username] :as user}]
  (let [users (:success (admin/fetch-users db user))]
    [:div#users-page {:style {:display "contents"}}
     (users-page ctx {:user user
                      :mods (filter :ismoderator users)
                      :specials (filter :special users)
                      :tos (filter :tournament-organizer users)
                      :banned (filter :banned users)
                      :ip-banned (:success (admin/fetch-ip-bans db user))
                      :ip-lookup-result (get-in @pages [username :ip-lookup-result])})]))

(defn content [{db :system/db user :user}]
  (page db user))

(defn act-handler
  [{db :system/db {my-name :username :as user} :user :as request}]
  (let [{:keys [action user-type username]} (ds/data request)
        {:keys [success error]} (case action
                                  :add-user (admin/edit-user! db user {:action :admin/add-user :user-type user-type :username username})
                                  :remove-user (admin/edit-user! db user {:action :admin/remove-user :user-type user-type :username username})
                                  :look-up-ip (admin/look-up-ip db user username)
                                  :ip-ban (admin/ip-ban-user! db user username)
                                  :ip-unban (admin/ip-unban-user! db user username)
                                  nil)
        toast (cond
                error ["error" error]
                (= action :add-user) ["success" (str "Updated " username)]
                (= action :remove-user) ["success" (str "Removed " username)])]
    (when (and (= action :look-up-ip) success)
      (swap! pages assoc-in [my-name :ip-lookup-result] (:last-ip-address success)))
    (ds/respond request {:patch (page db user) :toast toast})))
