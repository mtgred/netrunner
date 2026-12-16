(ns views.prizes
  "Assigning tournament prizes to users, for admins and moderators. state has :user, the viewer,
  :username, typed in the load box, and :selected-user, the loaded one with their :prizes. ctx's :on
  handles :load-form, :load-input, (:card-back k), :save. A button whose handler is nil shows
  disabled."
  (:require
   [clojure.string :as str]
   [jinteki.card-backs :as card-backs]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn- assign-card-backs [ctx {:keys [selected-user]}]
  [:section
   [:h3 "Card Backs"]
   [:p "These are card backs that the player can select in the settings menu. Players can opt to see the card backs other players use, only the ones they select, or only ffg/nsg backs for their opponents."]
   [:br]
   (let [backs (card-backs/just-prizes)]
     (doall
       (for [group (->> backs vals (map :group) distinct sort)]
         ^{:key group}
         [:section
          [:h3 group]
          (doall
            (for [[k {:keys [description] :as prize}] (into {} (filter (fn [[_ v]] (= (:group v) group)) backs))]
              ^{:key k}
              [:div
               [:label [:input (merge {:type "checkbox"
                                       :checked (boolean (get-in selected-user [:prizes :card-backs k] false))}
                                      (on ctx :card-back k))]
                (str (:name prize) " - " description)]]))])))])

(defn- user-save [ctx {:keys [selected-user]}]
  (let [disabled (not (:username selected-user))]
    [:section
     [:p.float-right
      [:button (merge {:disabled disabled
                       :class (if disabled "disabled" "")}
                      (when-not disabled (on ctx :save)))
       "Save User"]]]))

(defn- user-load [ctx {:keys [username]}]
  [:form.msg-box (on ctx :load-form)
   [:input (merge {:type "text"
                   :placeholder "Type username"
                   :value (or username "")}
                  (on ctx :load-input))]
   (let [disabled (and (some? username) (str/blank? username))]
     [:button {:disabled disabled
               :class (if disabled "disabled" "")}
      "Load User"])])

(defn prizes-page [ctx {:keys [user selected-user] :as state}]
  [:div.page-container
   [:div.account-bg]
   (when (or (:isadmin user) (:ismoderator user))
     [:div.container.panel.blue-shade.content-page
      [:section
       [:h3 "Tournament Prizes"]
       [:p "Assign tournament prizes to users. I'm trusting you to be honest. These are done on a per-user basis."]
       [:br]
       [:p "To assign: Load a user. Tick the prizes they should have. Save the user."]
       [user-load ctx state]]
      [:section [:div "User Selected: " (:username selected-user "(nil)")]]
      [assign-card-backs ctx state]
      [user-save ctx state]])])
