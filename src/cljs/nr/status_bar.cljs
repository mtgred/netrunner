(ns nr.status-bar
  (:require
   [nr.appstate :refer [app-state]]
   [nr.gameboard.actions :refer [concede mute-spectators]]
   [nr.gameboard.replay :refer [set-replay-side]]
   [nr.lobby :refer [leave-game]]
   [nr.ws :as ws]
   [nr.zoom :as zoom]
   [reagent.core :as r]
   [views.lobby :refer [filter-games]]
   [views.status-bar :as status-bar :refer [in-game-buttons]]))

(defn current-game-count [user games connected?]
  (r/with-let [c (r/track (fn [] (count (filter-games @user @games (:visible-formats @app-state)))))]
    [status-bar/game-count {:on (fn [_] {:on-click #(ws/chsk-reconnect!)})} @c @connected?]))

(def ^:private in-game-ctx
  {:on (fn [element]
         {:on-click (case element
                      :concede #(concede)
                      :leave-game #(leave-game)
                      :mute-spectators #(mute-spectators))})})

(def ^:private replay-ctx
  {:on (fn [element & [side]]
         {:on-click (case element
                      :leave-game #(leave-game)
                      :replay-side #(set-replay-side side))})})

(defn replay-and-spectator-buttons [gameid]
  [status-bar/replay-buttons replay-ctx @gameid])

(defn spectator-list [current-game]
  (when-let [game @current-game]
    [status-bar/spectator-list game]))

(defn status []
  (r/with-let [user (r/cursor app-state [:user])
               games (r/cursor app-state [:games])
               gameid (r/cursor app-state [:gameid])
               current-game (r/cursor app-state [:current-game])
               connected? (r/cursor app-state [:connected])]
    [:div
     [status-bar/zoom-controls {:on (fn [element]
                                      {:on-click (case element
                                                   :zoom-out zoom/zoom-out!
                                                   :zoom-reset zoom/reset-zoom!
                                                   :zoom-in zoom/zoom-in!)})}
      (zoom/current-zoom)]
     [current-game-count user games connected?]
     [in-game-buttons in-game-ctx @user @current-game @gameid]
     [replay-and-spectator-buttons gameid]
     [spectator-list current-game]]))
