(ns web.pages.next.game
  "The game board. Each viewer's board is rendered from their side's public state, and an SSE stream
  morphs it after every game update. Read only for now: games are played from the SPA."
  (:require
   [game.core.diffs :as diffs]
   [hiccup2.core :as h]
   [jinteki.settings :as settings]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.gameboard.board :refer [board]]
   [web.app-state :as app-state]
   [web.lobby :as lobby]
   [web.pages.next.layout :as layout]))

(defn- user-game
  "The started game the user is in, and the public state they see."
  [{:keys [username]}]
  (when-let [{:keys [started state] :as lobby} (app-state/uid->lobby username)]
    (when (and started state)
      {:lobby lobby
       :state-key (let [in? (fn [k] (some #(= username (get-in % [:user :username])) (k lobby)))]
                    (cond
                      (lobby/player? username lobby) (if (= "Corp" (:side (lobby/player? username lobby)))
                                                        :corp-state
                                                        :runner-state)
                      (in? :corp-spectators) :corp-spect-state
                      (in? :runner-spectators) :runner-spect-state
                      :else :spect-state))})))

(defn- board-ctx
  "What the SPA's board-ctx reads from its game-state and app-state."
  [viewer gs]
  (let [spectator? (= :spectator (:side gs))]
    {:side (:side gs)
     :not-spectator? (not spectator?)
     :spectator-view-hidden? (boolean (and (get-in gs [:options :spectatorhands]) spectator?))
     :prompt-states {:corp (get-in gs [:corp :prompt-state]) :runner (get-in gs [:runner :prompt-state])}
     :encounter-ice (get-in gs [:encounters :ice])
     :button-card nil
     :icon-hovered nil
     :options (merge (settings/defaults) (settings/filter-valid-settings (:options viewer)))
     :users {:corp (get-in gs [:corp :user]) :runner (get-in gs [:runner :user])}
     :on (constantly nil)
     :card-menus (constantly nil)
     :replay? false
     :replay-side :spectator
     :local-replay? false
     :hand-ordering {}
     :stats-tab :stats
     :viewer-id (:_id viewer)}))

(defn- render
  "The viewer's board, from the game's public states."
  [viewer {:keys [lobby state-key]} states]
  (let [gs (get states state-key)
        side (cond
               (= (:_id viewer) (get-in gs [:runner :user :_id])) :runner
               (= (:_id viewer) (get-in gs [:corp :user :_id])) :corp
               :else :spectator)
        gs (assoc gs :side side)
        me-side (case state-key
                  :runner-state :runner
                  :runner-spect-state :runner
                  :corp)]
    (board (board-ctx viewer gs) gs me-side nil)))

(defn- html [x] (str (h/html (layout/expand x))))

(defonce ^:private streams (atom {}))

(defn- send-board! [sse viewer game states]
  (d*/patch-elements! sse (html (render viewer game states)) {d*/selector "#main .gameview"}))

(defn push!
  "Sends every MPA viewer in the lobby their new board. Called after each game update."
  [{:keys [players spectators state]}]
  (try
    (let [uids (keep :uid (concat players spectators))
          subscribed (select-keys @streams uids)]
      (when (and (seq subscribed) state @state)
        (let [states (diffs/public-states state)]
          (doseq [[_ sses] subscribed
                  [sse viewer] sses
                  :let [game (user-game viewer)]
                  :when game]
            (send-board! sse viewer game states)))))
    (catch Exception e
      (timbre/error e "next game push failed"))))

(defn stream-handler
  "A long-lived SSE stream of the user's board."
  [{viewer :user :as request}]
  (layout/sse-response
    request
    {hk-gen/on-open (fn [sse]
                      (swap! streams assoc-in [(:username viewer) sse] viewer)
                      (when-let [game (user-game viewer)]
                        (send-board! sse viewer game (diffs/public-states (get-in game [:lobby :state])))))
     hk-gen/on-close (fn [sse _]
                       (swap! streams (fn [s]
                                        (let [s (update s (:username viewer) dissoc sse)]
                                          (cond-> s (empty? (get s (:username viewer))) (dissoc (:username viewer)))))))}))

(defn content
  "The /play page: the user's game, which then follows the game over SSE."
  [{viewer :user}]
  (if-let [game (user-game viewer)]
    [:<>
     (render viewer game (diffs/public-states (get-in game [:lobby :state])))
     [:div {:data-init "@get('/next/game/stream', {retry: 'always', retryMaxCount: Infinity})"}]]
    [:div.page-container
     [:div.panel.content-page.blue-shade
      [:h3 "No game in progress"]
      [:p "Start or join one from the " [:a {:href "/play"} "lobby"] "."]]]))
