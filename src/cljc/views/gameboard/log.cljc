(ns views.gameboard.log
  "The game log. ctx has :options (:log-timestamps, :log-player-highlight), :replay?, :users by
  side, :card-patterns from views.utils/card-patterns, :log-time, a fn from a message's timestamp to
  the time the log shows, like \"[1:59:31]\", and :on, which handles :log-messages, the attrs of the
  messages list, :indicate-action and :show-decklists."
  (:require
   [jinteki.i18n :refer [tr-span]]
   [views.avatar :refer [avatar]]
   [views.utils :refer [player-highlight-class render-message render-player-highlight]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn- log-entry [{:keys [options users card-patterns log-time]} {:keys [user text timestamp]}]
  (let [time (when (:log-timestamps options) (log-time timestamp))]
    (if (= user "__system__")
      [:div.system
       (render-message card-patterns (render-player-highlight text
                                                              (get-in users [:corp :username])
                                                              (get-in users [:runner :username])
                                                              time))]
      [:div.message
       [avatar user {:opts {:size 38}}]
       [:div.content
        (if time
          [:div.timestamp-wrapper
           [:div.username (:username user)]
           [:div.timestamp time]]
          [:div.username (:username user)])
        [:div (render-message card-patterns text)]]])))

(defn log-entries [ctx log]
  (for [{:keys [timestamp] :as entry} log]
    ^{:key timestamp} [log-entry ctx entry]))

(defn log-messages [ctx log]
  (into [:div.messages (merge {:class [(when (:replay? ctx) "panel-bottom")
                                       (player-highlight-class (get-in ctx [:options :log-player-highlight]))]
                               :aria-live "polite"}
                              (on ctx :log-messages))]
        (log-entries ctx log)))

(defn indicate-action [ctx not-spectator?]
  (when not-spectator?
    [:button.indicate-action (merge (on ctx :indicate-action) {:key "Indicate action"})
     [tr-span [:game_indicate-action "Indicate paid ability"]]]))

(defn show-decklists [ctx open-decklists?]
  (when open-decklists?
    [:button.show-decklists (merge (on ctx :show-decklists) {:key "Show Decklists"})
     [tr-span [:game_show-decklists "Show/Hide decklists"]]]))
