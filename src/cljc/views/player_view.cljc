(ns views.player-view
  "A player or spectator as the lobby and the top bar show them."
  (:require
   [jinteki.i18n :refer [tr-side tr-span]]
   [views.avatar :refer [avatar]]
   [views.utils :refer [faction-icon]]))

(defn- completion-rate
  "As JS computes it for nil and string stats: too little data under 10 games started."
  [started completed]
  (if (< (or started 0) 10)
    [tr-span [:lobby_too-little-data "Too little data"]]
    (str #?(:clj (format "%.0f" (* 100 (double (/ (or completed 0) started))))
            :cljs (.toFixed (* 100 (/ (or completed 0) started)) 0))
         "%")))

(defn user-status-span
  "Returns a [:span] showing players game completion rate"
  [player]
  [:span.user-status (get-in player [:user :username])
   [:div.status-tooltip.blue-shade
    [:div [tr-span [:lobby_completion-rate "Game Completion Rate"]] ": "
     (completion-rate (get-in player [:user :stats :games-started])
                      (get-in player [:user :stats :games-completed]))]]])

(defn player-view
  ([player] (player-view player nil))
  ([player game]
   [:span.player
    [avatar (:user player) {:opts {:size 22}}]
    [user-status-span player]
    (when (not (:password game))
      (let [side (:side player)
            faction (:faction (:identity (:deck player)))
            identity (:title (:identity (:deck player)))
            specs (:allow-spectator game)]
        (cond
          (and (some? faction)
               (not= "Neutral" faction)
               specs)
          (faction-icon faction identity)
          side
          (str " (" (tr-side side) ")"))))]))
