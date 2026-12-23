(ns nr.pending-game
  (:require
    [nr.appstate :refer [app-state current-gameid]]
    [nr.utils :refer [scroll-to-bottom! tr-non-game-toast]]
    [nr.ws :as ws]
    [reagent-modals.modals :as reagent-modals]
    [reagent.core :as r]
    [taoensso.sente :as sente]
    [views.pending-game :as view]))

(defn select-deck [deck]
  (ws/ws-send! [:lobby/deck {:gameid (current-gameid app-state)
                             :deck-id (:_id deck)}]
               1500
               #(when (sente/cb-error? %)
                  (tr-non-game-toast [:lobby_select-error "Cannot select that deck"] "error")))
  (reagent-modals/close-modal!))

(defn- room
  "The pending game as views.pending-game takes it."
  [current-game user]
  {:user @user
   :current-game @current-game
   :decks (:decks @app-state)
   :options (:options @app-state)})

(defn- select-deck-modal [ctx current-game user]
  [view/select-deck-modal ctx (room current-game user)])

(defn- send-message [chat current-game]
  (let [text (:msg @chat)]
    (when (and (string? text) (not-empty text))
      (ws/ws-send! [:lobby/say {:gameid (:gameid @current-game)
                                :text text}])
      (swap! chat assoc :should-scroll true)
      (swap! chat assoc :msg ""))))

(defn- scrolled-to-end?
  [el tolerance]
  (> tolerance (- (.-scrollHeight el) (.-scrollTop el) (.-clientHeight el))))

(defn pending-game [current-game user]
  (r/with-let [gameid (r/cursor current-game [:gameid])
               create-game-deck (r/cursor app-state [:create-game-deck])
               chat (r/atom {:msg ""
                             :should-scroll false})
               message-list (atom nil)
               message-list-ref #(reset! message-list %)
               ctx-ref (atom nil)
               ctx {:on (fn [element & [arg]]
                          (case element
                            :start {:on-click #(ws/ws-send! [:game/start {:gameid @gameid}])}
                            :leave {:on-click
                                    (fn [e]
                                      (.preventDefault e)
                                      (ws/ws-send! [:lobby/leave {:gameid @gameid}]
                                                   8000
                                                   #(when (sente/cb-success? %)
                                                      (swap! app-state assoc :editing false :current-game nil))))}
                            :swap {:on-click #(ws/ws-send! [:lobby/swap {:gameid @gameid}])}
                            :swap-side {:on-click #(ws/ws-send! [:lobby/swap {:gameid @gameid
                                                                              :side arg}])}
                            :menu nil
                            :select-deck-open {:on-click #(reagent-modals/modal! [select-deck-modal @ctx-ref current-game user])}
                            :select-deck {:on-click #(select-deck arg)}
                            :chat-list {:ref message-list-ref}
                            :chat-input {:value (:msg @chat)
                                         :on-change #(swap! chat assoc :msg (-> % .-target .-value))}
                            :chat-send {:on-submit #(do (.preventDefault %)
                                                        (send-message chat current-game))}))}
               _ (reset! ctx-ref ctx)]
    (when-let [cd @create-game-deck]
      (ws/ws-send! [:lobby/deck {:gameid (current-gameid app-state)
                                 :deck-id (:_id cd)}]
                   8000
                   #(when (sente/cb-error? %)
                      (tr-non-game-toast [:lobby_cannot-select-deck "Cannot select that deck"] "error")))
      (swap! app-state dissoc :create-game-deck))
    (r/create-class
      {:display-name "pending-game"
       :component-did-mount
       (fn []
         (scroll-to-bottom! @message-list))
       :component-did-update
       (fn []
         (when-let [el @message-list]
           (when (or (:should-scroll @chat)
                     (scrolled-to-end? el 15))
             (swap! chat assoc :should-scroll false)
             (scroll-to-bottom! el))))
       :reagent-render
       (fn [current-game user]
         ;; deref so the input re-renders as typed
         (:msg @chat)
         [view/pending-game ctx (room current-game user)])})))
