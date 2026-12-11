(ns views.gameboard.board
  "The game board, a pure function of the viewer's game state. ctx is the board's, see
  views.gameboard.card and views.gameboard.zones. The slots hold the parts that aren't shared views
  yet: :overlays (start, decks and win boxes), :right-pane, :timestamp, :button-pane and :bottom."
  (:require
   [jinteki.utils :refer [other-side]]
   [views.gameboard.stats :refer [stats-view]]
   [views.gameboard.zones :refer [board-view-corp board-view-runner hand-view play-area-view rfg-view
                                  scored-view]]
   [views.utils :refer [card-colors-class card-colors-custom-style]]))

(defn- background [{:keys [options replay? replay-side]} gs]
  (let [bg (:background options)]
    [:div {:class (if replay?
                    (case replay-side
                      :runner (get-in gs [:runner :user :options :background] "lobby-bg")
                      :corp (get-in gs [:corp :user :options :background] "lobby-bg")
                      :spectator bg)
                    bg)
           :style (if (= bg "custom-bg")
                    {:background (str "url(\"" (:custom-bg-url options) "\")")
                     :background-size "cover"}
                    {})}]))

(defn board
  "gs is the game state, me-side the side shown at the bottom."
  [{:keys [options] :as ctx} gs me-side {:keys [overlays right-pane timestamp button-pane bottom]}]
  (let [op-side (other-side me-side)
        me (get gs me-side)
        op (get gs op-side)
        spectator? (= (:side ctx) :spectator)
        corp-servers (get-in gs [:corp :servers])
        runner-rig (get-in gs [:runner :rig])
        run (:run gs)]
    [:div.gameview
     [:div {:class [:gameboard
                    (card-colors-class (:card-colors options))
                    (when (and (not spectator?) (:card-unplayable-fade-out options)) :card-unplayable-fade-out)
                    (when (and (not spectator?) (:card-hover-movement options)) :card-hover-movement)
                    (when (:labeled-unrezzed-cards options) :show-unrezzed-card-labels)
                    (when (:labeled-cards options) :show-card-labels)]
            :style (card-colors-custom-style options)}
      overlays

      [background ctx gs]

      right-pane

      [:div.centralpane
       (if (= op-side :corp)
         [board-view-corp ctx me-side (:identity op) (:deck op) (:deck-count op) (:hand op) (:hand-count op) (:discard op) corp-servers run]
         [board-view-runner ctx me-side (:identity op) (:deck op) (:deck-count op) (:hand op) (:hand-count op) (:discard op) runner-rig run corp-servers])
       (if (= me-side :corp)
         [board-view-corp ctx me-side (:identity me) (:deck me) (:deck-count me) (:hand me) (:hand-count me) (:discard me) corp-servers run]
         [board-view-runner ctx me-side (:identity me) (:deck me) (:deck-count me) (:hand me) (:hand-count me) (:discard me) runner-rig run corp-servers])]

      [:div.leftpane
       [:div.opponent
        [hand-view ctx op-side (:hand op) (:hand-size op) (:hand-count op) true spectator? nil]]

       [:div.inner-leftpane
        [:div.left-inner-leftpane
         [:div
          ^{:key [:opponent op-side]} [stats-view ctx op]
          [scored-view ctx (:scored op) (:agenda-point op) (:agenda-point-req op) false]]
         [:div
          [scored-view ctx (:scored me) (:agenda-point me) (:agenda-point-req me) true]
          ^{:key [:me me-side]} [stats-view ctx me]]]

        [:div.right-inner-leftpane
         [:div
          timestamp
          [rfg-view ctx (:rfg op) [:game_rfg "Removed from the game"] [:rfg op-side]]
          [rfg-view ctx (:rfg me) [:game_rfg "Removed from the game"] [:rfg me-side]]
          [rfg-view ctx (:set-aside op) [:game_set-aside "Set aside"] nil]
          [rfg-view ctx (:set-aside me) [:game_set-aside "Set aside"] nil]
          [rfg-view ctx (:destroyed op) [:game_destroyed "Destroyed"] nil]
          [rfg-view ctx (:destroyed me) [:game_destroyed "Destroyed"] nil]
          [play-area-view ctx (:user op) [:game_play-area "Play Area"] (:play-area op)]
          [play-area-view ctx (:user me) [:game_play-area "Play Area"] (:play-area me)]
          [rfg-view ctx (:current op) [:game_current "Current"] nil]
          [rfg-view ctx (:current me) [:game_current "Current"] nil]
          [rfg-view ctx (:last-revealed gs) [:game_last-revealed "Last Revealed"] nil true]]
         button-pane]]

       [:div.me
        [hand-view ctx me-side (:hand me) (:hand-size me) (:hand-count me) true true (:discard me)]]]]
     bottom]))
