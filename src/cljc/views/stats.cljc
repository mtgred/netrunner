(ns views.stats
  "The user's stats and game history. state has :user, :options, :stats (the user's), :games,
  :filter-replays, :view-game (with its :log), :card-patterns, :all-cards and :origin, the site's,
  for replay links. ctx's :on handles :return, (:share gameid), (:unshare gameid), (:launch game),
  :clear-stats, (:view-log game), :filter-replays, :game-log and :history."
  (:require
   [game.replay :refer [typing-log?]]
   [jinteki.i18n :refer [tr tr-format tr-room-type tr-side]]
   [views.avatar :refer [avatar]]
   [views.end-of-game-stats :refer [build-game-stats]]
   [views.utils :refer [day-word-date faction-icon notnum->zero player-highlight-class
                        render-message render-player-highlight safe-divide]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn replay-link [origin game]
  (str origin "/replay/" (:gameid game)))

(defn game-details [ctx {:keys [view-game origin]}]
  (let [game view-game]
    [:div.games.panel
     [:p.return-button [:button (on ctx :return) (tr [:stats_view-games "Return to stats screen"])]]
     [:h4 (:title game) (when (:has-replay game) (if (:replay-shared game) " ⭐" " 🟢"))]
     [:div
      [:div.game-details-table
       [:div (tr [:stats_lobby "Lobby:"] {:lobby (tr-room-type (:room game))})]
       [:div (tr [:stats_format "Format:"] {:format (tr-format (:format game))})]
       [:div (tr [:stats_winner "Winner:"] {:winner (when (:winner game)
                                                      (tr-side (:winner game)))})]
       [:div (tr [:stats_win-method "Win method:"] {:reason (:reason game)})]
       [:div (tr [:stats_started "Started:"] {:started (:start-date game)})]
       [:div (tr [:stats_ended "Ended:"] {:ended (:end-date game)})]]
      (when (:stats game)
        [build-game-stats (get-in game [:stats :corp]) (get-in game [:stats :runner])])
      [:p
       (when (:has-replay game)
         (if (:replay-shared game)
           [:button (on ctx :unshare (:gameid game)) (tr [:stats_unshare "Unshare replay"])]
           [:button (on ctx :share (:gameid game)) (tr [:stats_share "Share replay"])]))
       (if (:has-replay game)
         [:span
          [:button (on ctx :launch game) (tr [:stats_launch "Launch Replay"])]
          [:a.button {:href (str "/profile/history/full/" (:gameid game)) :download (str (:title game) ".json")} (tr [:stats_download "Download replay"])]]
         (tr [:stats_unavailable "Replay unavailable"]))]
      (when (:replay-shared game)
        [:p [:input.share-link {:type "text" :read-only true :value (replay-link origin game)}]])]]))

(defn- stat-view [{:keys [start-key complete-key win-key lose-key stats gamestats]}]
  (let [started (notnum->zero (start-key stats))
        completed (notnum->zero (complete-key stats))
        pc (safe-divide completed started)
        win (notnum->zero (win-key stats))
        lose (notnum->zero (lose-key stats))
        pw (safe-divide win (+ win lose))
        pl (safe-divide lose (+ win lose))
        incomplete (notnum->zero (- started completed))
        pi (safe-divide incomplete started)]
    [:section
     [:div (tr [:stats_started "Started"] {:started started})]
     [:div (tr [:stats_completed "Completed"] {:completed completed :percent pc})]
     [:div (tr [:stats_not-completed "Not completed"] {:completed incomplete :percent pi})]
     (when-not (= "none" gamestats)
       [:div [:div (tr [:stats_won "Won"] {:won win :percent pw})]
        [:div (tr [:stats_lost "Lost"] {:lost lose :percent pl})]])]))

(defn stats-panel [ctx {:keys [stats options]}]
  (let [gamestats (:gamestats options)]
    [:div.games.panel
     [:div.games
      [:div
       [:h3 (tr [:stats_game-stats "Game Stats"])]
       [stat-view {:stats stats :gamestats gamestats
                   :start-key :games-started :complete-key :games-completed
                   :win-key :wins :lose-key :loses}]]
      [:div
       [:h3 (tr [:stats_corp-stats "Corp Stats"])]
       [stat-view {:stats stats :gamestats gamestats
                   :start-key :games-started-corp :complete-key :games-completed-corp
                   :win-key :wins-corp :lose-key :loses-corp}]]
      [:div
       [:h3 (tr [:stats_runner-stats "Runner Stats"])]
       [stat-view {:stats stats :gamestats gamestats
                   :start-key :games-started-runner :complete-key :games-completed-runner
                   :win-key :wins-runner :lose-key :loses-runner}]]]
     [:p [:button (on ctx :clear-stats) (tr [:stats_clear-stats "Clear Stats"])]]]))

(defn game-log [ctx {:keys [view-game options card-patterns]}]
  (let [game view-game
        corp (get-in game [:corp :player :username])
        runner (get-in game [:runner :player :username])]
    [:div (merge {:style {:overflow "auto"}} (on ctx :game-log))
     [:div.panel.messages {:class (player-highlight-class (:log-player-highlight options))}
      (if (seq (:log game))
        (doall (map-indexed
                 (fn [i msg]
                   (when-not (typing-log? msg)
                     (if (= (:user msg) "__system__")
                       [:div.system {:key i} (render-message card-patterns (render-player-highlight (:text msg) corp runner))]
                       [:div.message {:key i}
                        [avatar (:user msg) {:opts {:size 38}}]
                        [:div.content
                         [:div.username (get-in msg [:user :username])]
                         [:div (render-message card-patterns (:text msg))]]])))
                 (:log game)))
        [:h4 (tr [:stats_no-log "No log available"])])]]))

(defn game-row
  [ctx {:keys [user all-cards]} {:keys [title corp runner turn winner replay-shared has-replay start-date] :as game}]
  (let [corp-id (get all-cards (:identity corp))
        runner-id (get all-cards (:identity runner))
        turn-count (if turn turn 0)
        user-win (if (= (str winner) "corp")
                   (if (= (:username user) (get-in corp [:player :username])) " (You)" "")
                   (if (= (:username user) (get-in runner [:player :username])) " (You)" ""))
        user-is-corp (= (:username user) (get-in corp [:player :username]))
        user-deck-name (if user-is-corp (:deck-name corp) (:deck-name runner))]
    [:div.gameline {:style {:min-height "auto"
                            :border-color (when winner (if (= user-win " (You)") "#6AB56A" "#Ea7d7f"))}}
     [:button.float-right (on ctx :view-log game)
      (tr [:stats_view-log "View log"])]
     [:h4.log-title
      (when replay-shared
        {:title (tr [:stats_replay-shared "Replay shared"])})
      (tr [:stats_game-title] {:title title
                               :cnt turn-count})
      (when has-replay (if replay-shared " ⭐" " 🟢"))]

     [:div.log-date (day-word-date start-date)]

     [:div
      [:span.player
       [avatar (:player corp) {:opts {:size 24}}]
       (get-in corp [:player :username]) " - "
       [:span.identity-deck
        [:span (faction-icon (:faction corp-id) (:title corp-id)) " " (:title corp-id)]
        (when (and user-is-corp user-deck-name)
          [:span.deck-name user-deck-name])]]]

     [:div
      [:span.player
       [avatar (:player runner) {:opts {:size 24}}]
       (get-in runner [:player :username]) " - "
       [:span.identity-deck
        [:span (faction-icon (:faction runner-id) (:title runner-id)) " " (:title runner-id)]
        (when (and (not user-is-corp) user-deck-name)
          [:span.deck-name user-deck-name])]]]

     (when winner
       [:h4 (tr [:stats_winner "Winner"] {:winner (tr-side winner)}) (str user-win)])]))

(defn history [ctx {:keys [games filter-replays] :as state}]
  (let [games (if filter-replays (filter :replay-shared games) games)
        cnt (count games)]
    [:div.game-list (on ctx :history)
     [:div.controls
      [:button (on ctx :filter-replays)
       (if filter-replays
         (tr [:stats_all-games "Show all games"])
         (tr [:stats_shared-games "Only show shared"]))]
      [:span.log-count (if filter-replays
                         (tr [:stats_log-count-filtered] {:cnt cnt})
                         (tr [:stats_log-count] {:cnt cnt}))]]
     (if (empty? games)
       [:h4 (tr [:stats_no-games "No games"])]
       (doall
         (for [game games]
           ^{:key (:gameid game)}
           [game-row ctx state game])))]))

(defn stats-page [ctx {:keys [view-game] :as state}]
  [:div.page-container
   [:div.stats-bg]
   [:div.lobby.panel.blue-shade
    (if view-game
      [game-details ctx state]
      [stats-panel ctx state])
    (if view-game
      [game-log ctx state]
      [:div.game-panel
       [history ctx state]])]])
