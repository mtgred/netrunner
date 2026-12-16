(ns views.status-bar
  "The top bar. ctx's :on handles :zoom-out, :zoom-reset, :zoom-in, :reconnect, :concede,
  :leave-game, :mute-spectators and :replay-side side."
  (:require
   [jinteki.i18n :refer [tr tr-span]]
   [jinteki.settings :refer [zoom-max zoom-min]]
   [views.player-view :refer [player-view]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn zoom-controls
  "factor is the zoom, a fraction."
  [ctx factor]
  (let [pct (str (Math/round (double (* factor 100))) "%")
        at-min? (<= factor zoom-min)
        at-max? (>= factor zoom-max)]
    [:div#zoom-controls.float-right
     [:a (merge {:title (tr [:nav_zoom-out "Zoom out"])}
                (if at-min? {:class "disabled"} (on ctx :zoom-out)))
      "−"] ;; U+2212 minus sign, slightly bigger than normal -, matches + width
     [:a (merge {:title (tr [:nav_zoom-reset "Reset zoom"])}
                (on ctx :zoom-reset))
      pct]
     [:a (merge {:title (tr [:nav_zoom-in "Zoom in"])}
                (if at-max? {:class "disabled"} (on ctx :zoom-in)))
      "+"]]))

(defn game-count [ctx cnt connected?]
  [:div.float-right
   [tr-span [:nav_game-count] {:cnt cnt}]
   (when (not connected?)
     [:a.reconnect-button (on ctx :reconnect) [tr-span [:game_attempt-reconnect "Attempt reconnect"]]])])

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

(defn replay-buttons
  "The leave link of the game gameid, and in a replay, \"local-replay\", the buttons of the side
  it's seen from."
  [ctx gameid]
  (when (some? gameid)
    (let [replay? (= "local-replay" gameid)]
      [:div.float-right
       [:a (on ctx :leave-game)
        (if replay?
          [tr-span [:game_leave-replay "Leave replay"]]
          [tr-span [:game_leave "Leave game"]])]
       (when replay?
         [:a.replay-button (on ctx :replay-side :corp)
          [tr-span [:game_corp-view "Corp View"]]])
       (when replay?
         [:a.replay-button (on ctx :replay-side :runner)
          [tr-span [:game_runner-view "Runner View"]]])
       (when replay?
         [:a.replay-button (on ctx :replay-side :spectator)
          [tr-span [:game_spec-view "Spectator View"]]])])))

(defn spectator-list [game]
  (when (:started game)
    (let [c (count (:spectators game))]
      (when (pos? c)
        [:div.spectators-count.float-right [tr-span [:game_spec-count] {:cnt c}]
         [:div.blue-shade.spectators
          (for [p (:spectators game)]
            ^{:key (get-in p [:user :_id])}
            [player-view p])]]))))
