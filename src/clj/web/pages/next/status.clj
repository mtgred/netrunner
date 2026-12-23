(ns web.pages.next.status
  "The top bar of every /next page: zoom, the lobby's game count, and the buttons of the user's
  started game, or of the page's replay. Every page of a signed-in user has the status stream, which keeps the top
  bar up to date. It also has what the websocket sends the user, like toasts and the lobby's sounds,
  see on-event!. A page's own stream leaves those alone."
  (:require
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :as settings]
   [views.lobby :refer [filter-games]]
   [views.status-bar :refer [game-count in-game-buttons replay-buttons spectator-list zoom-controls]]
   [web.app-state :as app-state]
   [web.lobby :as lobby]
   [web.pages.next.ds :as ds]
   [web.pages.next.html :refer [html]]
   [web.pages.next.replay :as replay]
   [web.ws :as ws]))

(defn visible-formats
  "The formats the user shows in the lobby, from their account."
  [user]
  (set (or (get-in user [:options :visible-formats]) settings/default-visible-formats)))

(def ^:private ctx
  {:on (fn [element & [side]]
         (case element
           :zoom-out {:data-on:click "@pageZoom(-1)" :data-class:disabled (str "$_pageZoom <= " settings/zoom-min)}
           :zoom-reset {:data-on:click "@pageZoom(0)" :data-text "Math.round($_pageZoom * 100) + '%'"}
           :zoom-in {:data-on:click "@pageZoom(1)" :data-class:disabled (str "$_pageZoom >= " settings/zoom-max)}
           (:concede :leave-game :mute-spectators) {:data-on:click (ds/post "/next/game/status" {:event element})}
           :replay-side {:data-on:click (ds/post "/next/game/replay/act" {:action :side :side side})}
           (ds/unhandled :status element)))})

(defn- game-count-of
  "The lobby games the top bar counts for user, in the formats they show."
  [user]
  (count (filter-games user (lobby/visible-lobbies user) (visible-formats user))))

(defn status-bar
  "The page's top bar. The zoom is the device's, so the browser has it, in $_pageZoom. While the
  viewer has a started game, the page says that they are there, see
  web.pages.next.game/heartbeat-handler."
  [{{:keys [username] :as viewer} :user :as request}]
  (let [lobby (some-> username app-state/uid->lobby)
        replay (replay/session request)]
    [:div#status
     (when (:started lobby)
       [:div#heartbeat {:data-on-interval__duration.30s.leading (ds/post "/next/game/heartbeat")}])
     [:div
      (zoom-controls ctx settings/zoom-default)
      (game-count ctx (game-count-of viewer) true)
      (in-game-buttons ctx viewer lobby (when replay "local-replay"))
      (when replay
        (replay-buttons ctx "local-replay"))
      (when lobby
        (spectator-list (lobby/lobby-summary lobby true)))]]))

(def ^:private beat-ms
  "How often a stream sends the same top bar again. The browser takes a silence of 12 seconds for a
  lost connection, see watchConnection in mpa.js."
  5000)

(defn stream-handler
  "Sends the top bar when it changed, or as a sign of life, see beat-ms. The system pushes it every
  second: the lobby changes many times a second, and a game count can be a second late."
  [request]
  (let [sent (atom nil)]
    (ds/stream request :status
               (fn [request]
                 (let [bar (status-bar request)
                       text (html bar)
                       now (System/currentTimeMillis)
                       [last-text at] @sent]
                   (when (or (not= text last-text) (< beat-ms (- now at)))
                     (reset! sent [text now])
                     {:patch bar}))))))

(defonce ^{:private true :doc "The users whose game timed out, until a page tells them."}
  timed-out (atom #{}))

(defn timeout-toast!
  "The toast, as the args of ds/toast, that says once that the user's game timed out, if it did."
  [username]
  (let [[before] (swap-vals! timed-out disj username)]
    (when (contains? before username)
      ["error" (tr [:game_inactivity "Game closed due to inactivity"]) {:time-out 0 :close-button true}])))

(defn- on-event!
  "What the /next pages of a user do with an event that the websocket sends them."
  [uid [id data]]
  (case id
    :lobby/state (do (ds/push! :lobby [uid])
                     (ds/push! :status [uid])
                     ;; Without data they left their game: the board goes to the lobby.
                     (when-not data (ds/push! :game [uid])))
    :lobby/toast (ds/push! :status [uid]
                           (fn [_]
                             (let [{:keys [type message]} data]
                               {:toast [type (if (keyword? message) (tr [message]) message)
                                        {:time-out 30000 :close-button true}]})))
    :lobby/notification (ds/push! :status [uid]
                                  (fn [{:keys [user]}]
                                    (when (get-in user [:options :lobby-sounds] true)
                                      {:script (ds/play-sounds [data] 100)})))
    :game/timeout-soon (ds/push! :status [uid]
                                 (fn [{:keys [user]}]
                                   {:toast ["error" (tr [:game_timeout-soon "Game will time out within 30 seconds for inactivity"])
                                            {:time-out 29000 :close-button true}]
                                    :script (ds/play-sounds ["time-out"] (get-in user [:options :sounds-volume] 50))}))
    ;; Their board goes to the lobby, and that page has the toast. An open SPA shows its own.
    :game/timeout (when-not (app-state/get-user uid)
                    (swap! timed-out conj uid))
    :game/error (ds/push! :status [uid]
                          (fn [_]
                            {:toast ["error" (tr [:game_error "Internal Server Error. Please type /bug in the chat and follow the instructions."])
                                     {:time-out 0 :close-button true}]}))
    nil))

(reset! ws/on-send on-event!)
