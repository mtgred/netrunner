(ns nr.game-row
  (:require
   [nr.auth :refer [authenticated] :as auth]
   [nr.sounds :refer [resume-sound]]
   [nr.ws :as ws]))

(defn- reset-game-name
  [gameid]
  (authenticated
    (fn [_]
      (ws/ws-send! [:lobby/rename-game {:gameid gameid}]))))

(defn- delete-game
  [gameid]
  (authenticated
    (fn [_]
      (ws/ws-send! [:lobby/delete-game {:gameid gameid}]))))

(defn- shift-game
  [gameid room]
  (authenticated
    (fn [_]
      (ws/ws-send! [:lobby/shift-game {:gameid gameid :room room}]))))

(defn join-game
  ([lobby-state game action] (join-game lobby-state game action nil))
  ([lobby-state {:keys [gameid started]} action request-side]
   (authenticated
     (fn [_]
       (swap! lobby-state assoc :editing false)
       (ws/ws-send! [(case action
                       "join" :lobby/join
                       "watch" (if started :game/watch :lobby/watch)
                       "rejoin" :game/rejoin)
                     (cond-> {:gameid gameid}
                       request-side (conj {:request-side request-side}))])))))

(defn- join-or-ask-password
  "Joins as action, or asks for the password first."
  [lobby-state game action request-side]
  (if (:password game)
    (authenticated
      (fn [_]
        (swap! lobby-state assoc :password-game (cond-> {:game game :action action}
                                                  request-side (assoc :request-side request-side)))))
    (do (join-game lobby-state game action request-side)
        (resume-sound))))

(defn on-game-row
  "The handlers of views.lobby/game-row's elements. lobby-state's :mod-menus are the gameids whose
  mod menu is open."
  [lobby-state element game & args]
  (let [gameid (:gameid game)]
    {:on-click
     (case element
       :watch #(join-or-ask-password lobby-state game "watch" (first args))
       :join #(join-or-ask-password lobby-state game "join" (first args))
       :rejoin #(join-or-ask-password lobby-state game "rejoin" nil)
       :game-title #(swap! lobby-state update :mod-menus (fn [ids] (if (contains? ids gameid) (disj ids gameid) (conj (set ids) gameid))))
       :mod-action #(do (case (first args)
                          :reset (reset-game-name gameid)
                          :delete (delete-game gameid)
                          :shift (shift-game gameid (if (= "competitive" (:room game)) "casual" "competitive"))
                          :cancel nil)
                        (swap! lobby-state update :mod-menus disj gameid)))}))
