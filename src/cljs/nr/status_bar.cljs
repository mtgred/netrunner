(ns nr.status-bar
  (:require
   [nr.appstate :refer [app-state]]
   [nr.gameboard.actions :refer [concede mute-spectators]]
   [nr.gameboard.replay :refer [set-replay-side]]
   [nr.lobby :refer [filter-games leave-game]]
   [nr.player-view :refer [player-view]]
   [jinteki.i18n :refer [tr tr-span]]
   [nr.ws :as ws]
   [nr.zoom :as zoom]
   [reagent.core :as r]
   [views.status-bar :refer [in-game-buttons]]))

(defn current-game-count [user games connected?]
  (r/with-let [c (r/track (fn [] (count (filter-games @user @games (:visible-formats @app-state)))))]
    [:div.float-right
     [tr-span [:nav_game-count] {:cnt @c}]
     (when (not @connected?)
       [:a.reconnect-button {:on-click #(ws/chsk-reconnect!)} [tr-span [:game_attempt-reconnect "Attempt reconnect"]]])]))

(def ^:private in-game-ctx
  {:on (fn [element]
         {:on-click (case element
                      :concede #(concede)
                      :leave-game #(leave-game)
                      :mute-spectators #(mute-spectators))})})

(defn replay-and-spectator-buttons [gameid]
  (when (not (nil? @gameid))
    [:div.float-right
     [:a {:on-click #(leave-game)}
      (if (= "local-replay" @gameid)
        [tr-span [:game_leave-replay "Leave replay"]]
        [tr-span [:game_leave "Leave game"]])]
     (when (= "local-replay" @gameid)
       [:a.replay-button {:on-click #(set-replay-side :corp)}
        [tr-span [:game_corp-view "Corp View"]]])
     (when (= "local-replay" @gameid)
       [:a.replay-button {:on-click #(set-replay-side :runner)}
        [tr-span [:game_runner-view "Runner View"]]])
     (when (= "local-replay" @gameid)
       [:a.replay-button {:on-click #(set-replay-side :spectator)}
        [tr-span [:game_spec-view "Spectator View"]]])]))

(defn spectator-list [current-game]
  (when-let [game @current-game]
    (when (:started game)
      (let [c (count (:spectators game))]
        (when (pos? c)
          [:div.spectators-count.float-right [tr-span [:game_spec-count] {:cnt c}]
           [:div.blue-shade.spectators
            (for [p (:spectators game)]
              ^{:key (get-in p [:user :_id])}
              [player-view p])]])))))

(defn status []
  (r/with-let [user (r/cursor app-state [:user])
               games (r/cursor app-state [:games])
               gameid (r/cursor app-state [:gameid])
               current-game (r/cursor app-state [:current-game])
               connected? (r/cursor app-state [:connected])]
    [:div
     [zoom/zoom-controls]
     [current-game-count user games connected?]
     [in-game-buttons in-game-ctx @user @current-game @gameid]
     [replay-and-spectator-buttons gameid]
     [spectator-list current-game]]))
