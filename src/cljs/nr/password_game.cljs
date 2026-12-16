(ns nr.password-game
  (:require
   [nr.auth :refer [authenticated]]
   [nr.utils :refer [focus-on-mount]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [taoensso.sente :as sente]
   [views.lobby :refer [password-prompt]]))

(defn join-game
  [lobby-state state game action request-side]
  (authenticated
    (fn [_]
      (ws/ws-send! [(case action
                      "join" :lobby/join
                      "watch" :lobby/watch
                      "rejoin" :game/rejoin)
                    (cond-> {:gameid (:gameid game)
                             :password (:password @state)}
                      request-side (conj {:request-side request-side}))]
                   8000
                   #(if (sente/cb-success? %)
                      (case %
                        403 (swap! state assoc :error-msg [:lobby_invalid-password "Invalid password"])
                        404 (swap! state assoc :error-msg [:lobby_not-allowed "Not allowed"])
                        200 (swap! lobby-state assoc :editing false :password-game nil))
                      (swap! state assoc :error-msg [:lobby_aborted "Connection aborted"]))))))

(defn password-game [lobby-state]
  (r/with-let [game (r/cursor lobby-state [:password-game :game])
               action (r/cursor lobby-state [:password-game :action])
               request-side (r/cursor lobby-state [:password-game :request-side])
               state (r/atom {:password nil
                              :error-msg nil})]
    (fn [lobby-state]
      (let [submit #(join-game lobby-state state @game @action @request-side)]
        [password-prompt
         {:on (fn [element]
                (case element
                  :password-input {:on-change #(swap! state assoc :password (.. % -target -value))
                                   :ref focus-on-mount
                                   :value (:password @state)
                                   :on-key-press (fn [e]
                                                   (when (= 13 (.. e -charCode))
                                                     (submit)))}
                  :password-submit {:on-click submit}
                  :password-cancel {:on-click #(do
                                                 (swap! lobby-state dissoc :password-game)
                                                 (reset! state {:error-msg nil :password nil}))}))}
         @game @action (:error-msg @state)]))))
