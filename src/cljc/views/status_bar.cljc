(ns views.status-bar
  "The top bar's game buttons. ctx's :on handles :concede, :leave-game and :mute-spectators."
  (:require
   [jinteki.i18n :refer [tr-span]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn in-game-buttons [ctx user game gameid]
  (when (and (:started game)
             (not= "local-replay" gameid))
    (let [user-id (:_id user)
          is-player (some #(= user-id (-> % :user :_id)) (:players game))]
      [:div.float-right
       (when is-player
         [:a.concede-button (on ctx :concede)
          [tr-span [:game_concede "Concede"]]])
       [:a.leave-button (on ctx :leave-game)
        (if (:replay game)
          [tr-span [:game_leave-replay "Leave replay"]]
          [tr-span [:game_leave "Leave game"]])]
       (when is-player
         [:a.mute-button (on ctx :mute-spectators)
          (if (:mute-spectators game)
            [tr-span [:game_unmute "Unmute spectators"]]
            [tr-span [:game_mute "Mute spectators"]])])])))
