(ns web.pages.next.game
  "The /play page of a started game or a replay: which one it shows, the stream that sends the user
  their board after every update, and what its requests do. What the board shows is in
  web.pages.next.board, and a replay's own state and requests are in web.pages.next.replay.
  Commands go to the websocket's handlers. The heartbeats of the top bar, on every page, keep the
  user in the game, as the websocket does: they leave after leave-after-ms without one. The stream is
  no sign of life, since it closes while its tab is hidden."
  (:require
   [clojure.core.async :as async]
   [views.gameboard.card-menus :as card-menus]
   [web.app-state :as app-state]
   [web.auth :as auth]
   [web.lobby :as lobby]
   [web.pages.next.account :as account]
   [web.pages.next.board :as board]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.pages.next.lobby :as next-lobby]
   [web.pages.next.replay :as replay]
   [web.ws :as ws]))

;;; The user's game

(defn- seat
  "Where the user sits: the key of the public state they see, their :side, the side at the bottom of
  the board, :me-side, and the :pane-side, whose prompts are in their button pane. A spectator has
  that pane when they watch from a side whose hand they see."
  [username {:keys [corp-spectators runner-spectators spectatorhands] :as lobby}]
  (let [in? (fn [spectators] (some #(= username (:uid %)) spectators))]
    (case (:side (lobby/player? username lobby))
      "Corp" {:state-key :corp-state :side :corp :me-side :corp :pane-side :corp}
      "Runner" {:state-key :runner-state :side :runner :me-side :runner :pane-side :runner}
      (cond
        (in? corp-spectators) {:state-key :corp-spect-state :side :spectator :me-side :corp :pane-side (when spectatorhands :corp)}
        (in? runner-spectators) {:state-key :runner-spect-state :side :spectator :me-side :runner :pane-side (when spectatorhands :runner)}
        :else {:state-key :spect-state :side :spectator :me-side :corp}))))

(defn- user-game
  "What the request's page shows on the board: the :replay that it's for, else the user's started
  game, as its :lobby, and their seat in it."
  [{{:keys [username]} :user :as request}]
  (if-let [session (replay/session request)]
    {:replay session :gameid (:id session)}
    (when-let [{:keys [started state gameid] :as lobby} (app-state/uid->lobby username)]
      (when (and started state @state)
        (assoc (seat username lobby) :lobby lobby :gameid gameid)))))

(defn- live-game
  "The user's game. nil on the page of a replay, which they can open during a game."
  [request]
  (let [game (user-game request)]
    (when (:lobby game) game)))

(defn- run-event!
  "Runs the websocket's handler of event id with data, in the user's game."
  [request {:keys [gameid]} id data]
  (ws/run-event! request id (assoc data :gameid gameid)))

;;; The page

(defn- board-page [request game]
  [:<>
   (board/render (board/board-data request game))
   (ds/connect "/next/game/stream")])

(defn page
  "The /play page: the replay of its URL, else the user's game, else the lobby."
  [request]
  (if-let [game (user-game request)]
    (board-page request game)
    (next-lobby/page request)))

(defn stream-handler
  "Sends the board, or the way to the lobby once the page has no game."
  [request]
  (ds/stream request :game
             (fn [request]
               (if-let [game (user-game request)]
                 {:page (board-page request game)}
                 {:redirect "/next/play"}))))

(defn- push-user!
  "Sends the user their board after a change to the page only. A game's comes from its thread, so that
  it doesn't show a command half done."
  [{{:keys [username]} :user} {:keys [lobby]}]
  (if lobby
    (lobby/game-thread lobby (ds/push! :game [username]))
    (ds/push! :game [username])))

;;; Presence

(def ^:private leave-after-ms
  "Above a minute, which is how far apart a browser can space the timers of a hidden tab."
  150000)

(defonce ^:private heartbeats (atom {}))

(defn present?
  "Whether a user with a started game has a /next page open: one sent a heartbeat within
  leave-after-ms. The pages of other users send none."
  [username]
  (contains? @heartbeats username))

(defn heartbeat-handler
  "A page's sign of life, every 30 seconds, also from a hidden tab. After leave-after-ms without one
  the user leaves their game as the websocket's close does, unless they have the websocket."
  [{{:keys [username]} :user :as request}]
  (let [beat (Object.)
        last? #(identical? beat (get % username))]
    (swap! heartbeats assoc username beat)
    (async/go
      (async/<! (async/timeout leave-after-ms))
      (let [[before] (swap-vals! heartbeats #(cond-> % (last? %) (dissoc username)))]
        (when (and (last? before) (not (contains? (set (ws/connected-uids)) username)))
          (ws/run-event! request :chsk/uidport-close nil)))))
  {:status 204})

;;; Requests

(defn page-handler
  "A change to the page's state, and a game :command with its :args, if any, see
  web.pages.next.board/post-page. A command changes the game, which then sends the board, and the
  answer comes after that. The size of the right pane is the device's at once, the other options when
  they are saved."
  [request]
  (let [{:keys [command args options] :as change} (ds/data request)]
    (when-let [{:keys [lobby] :as game} (user-game request)]
      (board/change-page! request game change)
      (if (and lobby (string? command))
        @(run-event! request game :game/action {:command command :args args})
        (push-user! request game)))
    (cond-> {:status 204}
      (:log-width options) (assoc :cookies (account/device-cookie request options)))))

(defn card-handler
  "A click on a :card, as its keys from card-for-click. It's found in the game that the user sees,
  and card-menus/card-click decides what it does."
  [request]
  (when-let [game (live-game request)]
    (let [{:keys [card shift]} (ds/data request)
          {:keys [gs page]} (board/board-data request game)
          card (board/find-card gs card)]
      (when (and card (board/player? gs))
        (let [{:keys [menu commands]} (card-menus/card-click gs (:menu page) card (true? shift))]
          (board/change-page! request game {:menu menu})
          (if (seq commands)
            (doseq [[command args] commands]
              @(run-event! request game :game/action {:command command :args args}))
            (push-user! request game))))))
  {:status 204})

(defn say-handler
  "Says :msg in the game's chat, and closes the chat completions."
  [request]
  (when-let [game (live-game request)]
    (board/change-page! request game {:completing nil})
    (if-let [message (not-empty (:msg (ds/data request)))]
      (run-event! request game :game/say {:msg message})
      (push-user! request game)))
  {:status 204})

(def ^:private status-events
  {:concede :game/concede :leave-game :game/leave :mute-spectators :game/mute-spectators})

(defn status-handler
  "A top bar button's :event. Without its game, the board goes to the lobby. The page of a replay has
  only the one that leaves it."
  [{{:keys [username]} :user :as request}]
  (let [id (status-events (:event (ds/data request)))
        {:keys [lobby replay] :as game} (user-game request)]
    (when (and id lobby)
      @(run-event! request game id nil))
    (when (= :game/leave id)
      (ds/push! :status [username])
      (ds/push! :game [username]))
    (if replay
      (ds/respond request {:redirect "/next/play"})
      {:status 204})))

(defn zoom-handler
  "The card zoom, see web.pages.next.board/zoomed-card."
  [request]
  (if-let [game (user-game request)]
    (ds/respond request {:patch (board/zoomed-card (board/board-data request game) (ds/data request))
                         :selector ".card-zoom"
                         :mode :inner})
    {:status 204}))

(defn save-options-handler
  "Saves the options that the user sees as theirs."
  [{user :user :as request}]
  (if-let [game (user-game request)]
    (let [options (board/viewer-options user @(board/page-state request game))]
      (auth/update-profile-handler (assoc request :body options))
      {:status 204 :cookies (account/device-cookie request options)})
    {:status 204}))

(defn replay-act-handler
  "A replay :action, see replay/act!."
  [{{:keys [username]} :user :as request}]
  (some-> (replay/session request) (replay/act! (ds/data request)))
  (ds/push! :game [username])
  {:status 204})

(defn open-replay-handler
  "Opens the request's replay, then goes to the page that shows it. Else the lobby says why not, or
  asks a signed-out visitor to log in."
  [{:keys [user] :as request}]
  (let [{:keys [id toast]} (when user (replay/open! request))]
    (if id
      {:status 302 :headers {"Location" (str "/next/play?replay=" id)}}
      (layout/document request "/play" (page request) toast))))
