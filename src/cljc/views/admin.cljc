(ns views.admin
  "Site news, app version, the banned message, announcements and pausing game creation, for admins.
  state has :user, :news, :version, :pause-game-creation and the text typed in :inputs, by input.
  ctx's :on handles (:delete-news id), (:form k), (:input k), (:submit k) and :pause. The inputs are
  :news-msg :version-msg :banned and :announce-msg."
  (:require
   [clojure.string :as str]
   [views.utils :refer [iso-ish-date render-icons]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn- msg-form [ctx inputs k placeholder button]
  (let [disabled (str/blank? (get inputs k ""))]
    [:form.msg-box (on ctx :form k)
     [:input (merge {:type "text"
                     :placeholder placeholder
                     :value (get inputs k "")}
                    (on ctx :input k))]
     [:button (merge {:disabled disabled
                      :class (if disabled "disabled" "")}
                     (on ctx :submit k))
      button]]))

(defn- admin-container [ctx {:keys [news version pause-game-creation inputs]}]
  [:div.container.panel.blue-shade.content-page
   [:h3 "Site News"]
   [:div.news-box.panel.blue-shade
    [:ul.list
     (doall
       (for [d news]
         [:li.news-item
          {:key (:date d)}
          [:span
           [:button.delete (on ctx :delete-news (:_id d))
            "Delete"]]
          [:span.date
           (iso-ish-date (:date d))]
          [:span.title (render-icons (:item d ""))]]))]]
   [:h4 "Add news item"]
   (msg-form ctx inputs :news-msg "Post something...." "Post")

   [:br]
   [:h3 "App Version"]
   [:div.panel
    [:input {:type "text" :name "version" :value (:version version "") :read-only true}]]
   [:h4 "Update app version string"]
   (msg-form ctx inputs :version-msg "Type something...." "Update")

   [:br]
   [:h3 "Update banned user login failure message"]
   (msg-form ctx inputs :banned "Type something...." "Update")

   [:br]
   [:h3 "Site Announcement"]
   (msg-form ctx inputs :announce-msg "Type something...." "Send")

   [:br]
   [:h3 "Game Creation Control"]
   [:div.panel.blue-shade
    [:label
     [:input (merge {:type "checkbox"
                     :checked (boolean pause-game-creation)}
                    (on ctx :pause))]
     " Pause new game creation (allows draining games before maintenance)"]]])

(defn admin-page [ctx {:keys [user] :as state}]
  [:div.page-container
   [:div.help-bg]
   (when (:isadmin user)
     [admin-container ctx state])])
