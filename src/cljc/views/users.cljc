(ns views.users
  "User roles and IP bans, for admins and moderators. state has :user, the viewer, the users with
  each role in :mods :specials :tos :banned, :ip-banned, :ip-lookup-result, and the text typed in
  :inputs, by input. ctx's :on handles (:remove-user k username), (:add-form k), (:input k),
  (:submit k blank?), :ip-lookup-form, (:ip-unban username) and :ip-ban-form. The inputs are :mods
  :specials :tos :banned :ip-lookup and :ip-ban."
  (:require
   [clojure.string :as str]))

(defn- on [ctx & args] (apply (:on ctx) args))

(def ^:private rows
  [{:h3 "Moderators" :key :mods :h4 "Add moderator"}
   {:h3 "Alt Art Access" :key :specials :h4 "Give user alt art access"}
   {:h3 "Tournament Organizers" :key :tos :h4 "Add Tournament Organizer"}
   {:h3 "Banned Users" :key :banned :h4 "Ban user"}])

(defn- users-list [ctx users k]
  [:div.users-box.panel.blue-shade
   [:ul.list
    (doall
      (for [d (sort-by #(str/lower-case (:username %)) users)]
        [:li.users-item
         {:key (:_id d)}
         [:span
          [:button.delete (on ctx :remove-user k (:username d))
           "Remove"]]
         [:span.title (:username d "")]]))]])

(defn- ip-bans-list [ctx users]
  [:div.users-box.panel.blue-shade
   [:ul.list
    (doall
      (for [d (sort-by #(str/lower-case (:username %)) users)]
        [:li.users-item
         {:key (:username d)}
         [:span
          [:button.delete (on ctx :ip-unban (:username d))
           "Remove"]]
         [:span.title (:username d "") " - " (:ip-address d)]]))]])

(defn- submit-button [ctx inputs k text]
  (let [disabled (str/blank? (get inputs k ""))]
    [:button (merge {:disabled disabled
                     :class (if disabled "disabled" "")}
                    (on ctx :submit k disabled))
     text]))

(defn- username-input [ctx inputs k]
  [:input (merge {:type "text"
                  :placeholder "Type username"
                  :value (get inputs k "")}
                 (on ctx :input k))])

(defn users-page [ctx {:keys [user inputs ip-banned ip-lookup-result] :as state}]
  [:div.page-container
   [:div.account-bg]
   (when (or (:isadmin user) (:ismoderator user))
     [:div.container.panel.blue-shade.content-page
      (into [:div]
            (->> (for [{:keys [h3 key h4]} rows]
                   [[:h3 h3]
                    (users-list ctx (get state key) key)
                    [:h4 h4]
                    [:form.msg-box (on ctx :add-form key)
                     (username-input ctx inputs key)
                     (submit-button ctx inputs key "Add")]])
                 (interpose [[:br]])
                 (mapcat identity)
                 (map-indexed (fn [idx itm] ^{:key idx} itm))))
      [:br]
      [:h3 "IP Lookup"]
      [:form.msg-box (on ctx :ip-lookup-form)
       (username-input ctx inputs :ip-lookup)
       [:input {:type "text"
                :read-only true
                :value (or ip-lookup-result "")
                :placeholder "Look up an IP"}]
       (submit-button ctx inputs :ip-lookup "Search")]
      [:br]
      [:h3 "Ip Bans"]
      [ip-bans-list ctx ip-banned]
      [:form.msg-box (on ctx :ip-ban-form)
       (username-input ctx inputs :ip-ban)
       (submit-button ctx inputs :ip-ban "IP Ban User")]])])
