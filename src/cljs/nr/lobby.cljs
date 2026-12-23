(ns nr.lobby
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
    [cljs.core.async :refer [<!] :as async]
    [clojure.set :refer [difference union]]
    [game.replay :as game-replay]
    [nr.ajax :refer [GET]]
    [nr.appstate :refer [app-state current-gameid]]
    [nr.auth :refer [authenticated] :as auth]
    [nr.game-row :refer [on-game-row]]
    [nr.local-storage :as ls]
    [nr.gameboard.actions :refer [leave-game!]]
    [nr.gameboard.state :refer [game-state]]
    [nr.new-game :refer [create-new-game]]
    [nr.path :refer [path]]
    [nr.password-game :refer [password-game]]
    [nr.pending-game :refer [pending-game]]
    [nr.replay-game :refer [start-replay-div]]
    [nr.sounds :refer [play-sound resume-sound]]
    [jinteki.i18n :refer [tr]]
    [nr.utils :refer [non-game-toast tr-non-game-toast]]
    [nr.ws :as ws]
    [reagent.core :as r]
    [taoensso.sente :as sente]
    [views.lobby :refer [button-bar game-list]]))

(defmethod ws/event-msg-handler :lobby/list [{data :?data}]
  (swap! app-state assoc :games data))

(defmethod ws/event-msg-handler :lobby/state [{data :?data}]
  (when-not (= "local-replay" (:gameid @app-state))
    (swap! app-state assoc :current-game data)
    (when (and (:started data) (not= (str (:gameid data)) (str (:gameid @game-state))))
      (ws/ws-send! [:game/resync {:gameid (:gameid data)}]))))

(defmethod ws/event-msg-handler :lobby/notification [{data :?data}]
  (play-sound data))

(defmethod ws/event-msg-handler :lobby/toast
  [{{:keys [message type]} :?data}]
  (let [msg (if (keyword? message) (tr message) message)]
    (non-game-toast msg type {:time-out 30000 :close-button true})))

(defmethod ws/event-msg-handler :lobby/block-game-creation
  lobby__pause-game-creation
  [{data :?data}]
  (swap! app-state assoc :block-game-creation data))

(defmethod ws/event-msg-handler :lobby/timeout
  [{{:keys [gameid]} :?data}]
  (when (= gameid (:gameid @app-state))
    (tr-non-game-toast [:lobby_closed-msg "Game lobby closed due to inactivity"] "error" {:time-out 0 :close-button true})
    (swap! app-state assoc :gameid nil)))

(defn replay-game [s]
  (authenticated
    (fn [_]
      (swap! s assoc :replay true))))

(defn start-shared-replay
  ([s gameid] (start-shared-replay s gameid nil))
  ([s gameid jump-to]
   (authenticated
     (fn [user]
       (swap! s assoc
              :title (str (:username user) "'s game")
              :side "Corp"
              :format "standard"
              :editing false
              :replay true
              :flash-message ""
              :protected false
              :password ""
              :allow-spectator true
              :spectatorhands true)
       (go (let [{:keys [status json]} (<! (GET (str "/profile/history/full/" gameid)))]
             (case status
               200
               (let [replay (js->clj json :keywordize-keys true)
                     init-state (game-replay/replay-init-state-from-history replay gameid)]
                 (ws/event-msg-handler-wrapper
                   {:id :game/start
                    :?data (if jump-to
                             (assoc init-state :replay-jump-to jump-to)
                             init-state)}))
               404
               (tr-non-game-toast [:lobby_replay-link-error "Replay link invalid."] "error" {:time-out 0 :close-button true}))))))))

(defn leave-game []
  (if (= "local-replay" (:gameid @app-state))
    (do
      (swap! app-state assoc :gameid nil)
      (leave-game!))
    (ws/ws-send! [:game/leave {:gameid (current-gameid app-state)}]
                 8000
                 #(when (sente/cb-success? %)
                    (leave-game!)))))

(defn- on-change-format-visibility
  "Handle change event for format-toggle input"
  [slug evt]
  (.stopPropagation evt)
  (if (contains? (:visible-formats @app-state) slug)
    (swap! app-state update-in [:visible-formats] difference #{slug})
    (swap! app-state update-in [:visible-formats] union #{slug}))
  (ls/save! "visible-formats" (:visible-formats @app-state)))

(defn- lobby-ctx
  "The handlers of views.lobby's elements."
  [s]
  {:on (fn [element & args]
         (case element
           (:filter :menu :game-row) nil
           :format-toggle {:on-change #(on-change-format-visibility (first args) %)}
           :format-label {:on-click #(.stopPropagation %)}
           :room {:on-click #(do (swap! s assoc :room (first args))
                                 (swap! s dissoc :editing :mod-menus))}
           :new-game {:on-click #(authenticated
                                   (fn [_]
                                     (ws/ws-send! [:lobby/block-game-creation])
                                     (swap! s assoc :editing true)
                                     (-> ".game-title" js/$ .select)
                                     (resume-sound)))}
           :reload {:on-click #(ws/ws-send! [:lobby/list])}
           :load-replay {:on-click #(do (replay-game s)
                                        (resume-sound))}
           (apply on-game-row s element args)))})

(defn games-list-panel [state games current-game user visible-formats]
  (let [ctx (lobby-ctx state)
        visibilitychange-fn
        (fn []
          (if (identical? (.-visibilityState js/document) "visible")
            (ws/lobby-updates-continue!)
            (ws/lobby-updates-pause!)))]
    (r/create-class
      {:display-name "games-list"
       :component-did-mount
       (fn []
         (.addEventListener js/document "visibilitychange" visibilitychange-fn)
         (ws/lobby-updates-continue!))
       :component-will-unmount
       (fn []
         (.removeEventListener js/document "visibilitychange" visibilitychange-fn)
         (ws/lobby-updates-pause!))

     :reagent-render
     (fn []
       (let [lobby {:user @user
                    :games @games
                    :room (:room @state)
                    :visible-formats @visible-formats
                    :current-game @current-game
                    :editing (:editing @state)
                    :mod-menus (:mod-menus @state)}]
         [:div.games
          [button-bar ctx lobby]
          (if @ws/lobby-updates-state
            [game-list ctx lobby]
            [:div
             "Lobby updates halted." ; this should never be visible
             [:button {:on-click #(ws/lobby-updates-continue!)} "Reenable lobby updates"]])]))})))

(defn right-panel
  [state current-game user]
  [:div.game-panel
   (cond
     (:replay @state)
     [start-replay-div state]
     (:editing @state)
     [create-new-game state user]
     (:password-game @state)
     [password-game state]
     (and @current-game (not (:started @current-game)))
     [pending-game current-game user])])

(defn load-replay-from-params [s params]
  (swap! app-state dissoc :replay-id)
  (let [bug-report? (re-find #"bug-report" params)
        id-match (re-find #"([0-9a-f\-]+)" params)
        n-match (re-find #"n=(\d+)" params)
        d-match (re-find #"d=(\d+)" params)
        b-match (re-find #"b=(\d+)" params)
        replay-id (nth id-match 1)
        n (when n-match (js/parseInt (nth n-match 1)))
        d (when d-match (js/parseInt (nth d-match 1)))
        b (when b-match (js/parseInt (nth b-match 1)))]
    (when replay-id
      ; remove query parameters from url
      (.replaceState (.-history js/window) {} "" (path "/play"))
      (if bug-report?
        (start-shared-replay s replay-id {:bug (or b 0)})
        (if (and n d)
          (start-shared-replay s replay-id {:n n :d d})
          (start-shared-replay s replay-id nil)))
      (resume-sound)
      nil)))

(defn game-lobby []
  (r/with-let [state (r/atom {:room "casual"})
               games (r/cursor app-state [:games])
               current-game (r/cursor app-state [:current-game])
               user (r/cursor app-state [:user])
               visible-formats (r/cursor app-state [:visible-formats])
               replay-id (r/cursor app-state [:replay-id])]
    [:div.container
     [:div.lobby-bg]
     (do (authenticated (fn [_] nil)) nil)
     ; TODO: make starting a game from deckbuilder work again
     ; (when (and (not (or @gameid (:editing @s)))
     ;            (some? (:create-game-deck @app-state)))
     ;   (new-game s))
     (if-let [params @replay-id]
       (load-replay-from-params state params)
       [:div.lobby.panel.blue-shade
        [games-list-panel state games current-game user visible-formats]
        [right-panel state current-game user]])]))
