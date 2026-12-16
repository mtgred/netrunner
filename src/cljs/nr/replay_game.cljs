(ns nr.replay-game
  (:require
    [game.replay :as game-replay]
    [nr.auth :refer [authenticated]]
    [nr.ws :as ws]
    [reagent.core :as r]
    [views.lobby :as lobby-view]))

(defn on-load [onload-ev]
  (let [replay (-> onload-ev .-target .-result)
        replay (js->clj (.parse js/JSON replay) :keywordize-keys true)]
    (ws/event-msg-handler-wrapper
      {:id :game/start
       :?data (game-replay/replay-init-state-from-history replay "local-replay")})))

(defn start-replay [replay-file]
  (let [reader (js/FileReader.)]
    (aset reader "onload" on-load)
    (.readAsText reader replay-file)))

(defn create-game [state]
  (authenticated
    (fn [_]
      (if-let [replay-file (:replay-file @state)]
        (do (swap! state assoc :flash-message nil)
            (start-replay replay-file))
        (swap! state assoc :flash-message true)))))

(defn start-replay-div [_lobby-state]
  (r/with-let [state (r/atom {:replay-file nil
                              :flash-message nil})]
    (fn [lobby-state]
      [lobby-view/start-replay
       {:on (fn [element]
              (case element
                :start-replay {:on-click #(do (.preventDefault %)
                                              (create-game state))}
                :cancel-replay {:on-click #(do (.preventDefault %)
                                               (swap! lobby-state dissoc :replay))}
                :replay-file {:on-change #(swap! state assoc :replay-file (aget (.. % -target -files) 0))}))}
       (:flash-message @state)])))
