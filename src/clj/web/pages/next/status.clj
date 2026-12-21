(ns web.pages.next.status
  "The top bar of every /next page, as the SPA's: zoom, the lobby's game count, and the buttons of
  the user's started game or replay. Every page of a signed-in user has the status stream, which
  keeps the top bar up to date, and shows the toasts and plays the lobby sounds of events. A
  page's own stream leaves those alone."
  (:require
   [jinteki.i18n :refer [in-language tr]]
   [jinteki.settings :as settings]
   [taoensso.timbre :as timbre]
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
         (when-let [js (case element
                         :zoom-out "@pageZoomOut()"
                         :zoom-reset "@pageZoomReset()"
                         :zoom-in "@pageZoomIn()"
                         (:concede :leave-game :mute-spectators) (ds/post "/next/game/status" {:event element})
                         :replay-side (ds/post "/next/game/replay/act" {:action :side :side side})
                         (ds/unhandled :status element))]
           {:data-on:click js}))})

(defn- game-count-of
  "The lobby games the top bar counts for user, in the formats they show."
  [user]
  (count (filter-games user
                       (lobby/filter-lobby-list (lobby/sorted-lobbies (app-state/get-lobbies)) user)
                       (visible-formats user))))

(defn status-bar
  "The SPA's top bar, in the user's game, lobby, if any, or replay. The zoom is the device's, so the
  browser shows it and morphs skip it."
  ([viewer lobby] (status-bar viewer lobby (some? (replay/session (:username viewer)))))
  ([viewer lobby replay?]
   [:div#status
    [:div
     (let [[tag & children] (zoom-controls ctx settings/zoom-default)]
       (into [tag {:data-ignore-morph "" :data-init "@pageZoomControls()"}] children))
     (game-count ctx (game-count-of viewer) true)
     (in-game-buttons ctx viewer lobby nil)
     (when replay?
       (replay-buttons ctx "local-replay"))
     (when lobby
       (spectator-list (lobby/lobby-summary lobby true)))]]))

(defonce ^:private streams (atom {}))

(defn- send-status!
  "Sends the stream the viewer's top bar, unless it's the one the stream has."
  [sse {:keys [username] :as viewer}]
  (locking sse
    (in-language viewer
      (let [bar (status-bar viewer (app-state/uid->lobby username))
            sent (str (html bar))]
        (when (not= sent (get-in @streams [username sse :sent]))
          (swap! streams #(cond-> % (get-in % [username sse]) (assoc-in [username sse :sent] sent)))
          (ds/send! sse {:patch bar}))))))

(defn- push-to!
  "Sends the top bar to the status streams of usernames."
  [usernames]
  (doseq [[_ sses] (select-keys @streams usernames)
          [sse {:keys [viewer]}] sses]
    (try
      (send-status! sse viewer)
      (catch Exception e
        (timbre/error e "next status push failed")))))

(defn viewer-changed!
  "Gives the user's status streams their new record, and sends the top bar."
  [{:keys [username] :as user}]
  (swap! streams #(cond-> % (contains? % username) (update username update-vals (fn [stream] (assoc stream :viewer user)))))
  (push-to! [username]))

(defn- event-toast
  "The toast of an event the websocket sends a user, as the SPA shows it, if it has one: the args
  of ds/toast."
  [[id data]]
  (case id
    :lobby/toast [(:type data)
                  (let [{:keys [message]} data] (if (keyword? message) (tr [message]) message))
                  {:time-out 30000 :close-button true}]
    :lobby/timeout ["error" (tr [:lobby_closed-msg "Game lobby closed due to inactivity"])
                    {:time-out 0 :close-button true}]
    nil))

(defn- on-event!
  "What the user's status streams do with an event the websocket sends them: send the top bar
  when their lobby changed, else show its toast or play its lobby sound."
  [uid [id data :as event]]
  (if (= :lobby/state id)
    (push-to! [uid])
    (when-let [[[_ {:keys [viewer]}] :as sses] (seq (get @streams uid))]
      (in-language viewer
        (let [toast (event-toast event)
              sound (when (= :lobby/notification id) (ds/play-sounds [data] 1))]
          (when (or toast sound)
            (doseq [[sse {:keys [viewer]}] sses]
              (locking sse
                (ds/send! sse {:toast toast
                               ;; Each stream has the settings of its device.
                               :script (when (get-in viewer [:options :lobby-sounds] true) sound)})))))))))

(defonce ^:private stale? (atom false))

(swap! lobby/on-broadcast assoc ::streams #(reset! stale? true))

(defn push-stale!
  "Sends the top bar to every status stream, if the lobby list was broadcast since the last call.
  The system calls it every second: a busy lobby broadcasts many times a second, and a game count
  can be a second late."
  []
  (when (compare-and-set! stale? true false)
    (push-to! (keys @streams))))

(swap! ws/stream-uids assoc ::streams #(keys @streams))

(swap! ws/on-send assoc ::streams
       (fn [uid event]
         (try
           (on-event! uid event)
           (catch Exception e
             (timbre/error e "next status send failed")))))

(defn stream-handler
  "The status stream."
  [{viewer :user :as request}]
  (ds/stream request streams {:viewer viewer} {:on-open #(send-status! % viewer)}))
