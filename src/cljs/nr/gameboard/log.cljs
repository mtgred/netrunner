(ns nr.gameboard.log
  (:require
   [clojure.string :as string]
   [jinteki.cards :refer [all-cards]]
   [nr.appstate :refer [app-state current-gameid]]
   [nr.gameboard.actions :refer [send-command]]
   [nr.gameboard.card-preview :refer [card-preview-mouse-out
                                      card-preview-mouse-over zoom-channel]]
   [nr.gameboard.state :refer [game-state not-spectator?]]
   [jinteki.i18n :refer [tr]]
   [nr.utils :refer [card-patterns scroll-to-bottom!]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [reagent.dom :as rdom]
   [views.gameboard.log :as log-view]))

(defn scrolled-to-end?
  [el tolerance]
  (> tolerance (- (.-scrollHeight el) (.-scrollTop el) (.-clientHeight el))))

(def pinned-to-bottom? (r/atom true))

(defn send-text [text]
  (when (and (not (:replay @game-state))
             (seq text))
    (reset! pinned-to-bottom? true)
    (ws/ws-send! [:game/say {:gameid (current-gameid app-state)
                             :msg text}])))

(defn send-msg [s]
  (let [text (:msg @s)]
    (when (seq text)
      (send-text text)
      (swap! s assoc :msg ""))))

(defn indicate-action []
  [log-view/indicate-action
   {:on (fn [_] {:on-click #(do (.preventDefault %)
                                (send-command "indicate-action"))})}
   (not-spectator?)])

(defn show-decklists []
  [log-view/show-decklists
   {:on (fn [_] {:on-click #(do (.preventDefault %)
                                (swap! app-state update-in [:display-decklists] not))})}
   (get-in @app-state [:current-game :open-decklists])])

(defn show-completions? [s]
  (seq (:completions s)))

(defn reset-completions
  "Resets the command menu state."
  [state]
  (swap! state assoc
         :completions nil
         :completion-highlight nil
         :completion-source nil))

(defn- set-completions!
  [state source completions]
  (swap! state assoc
         :completion-highlight nil
         :completion-source source
         :completions completions))

(defn fill-completion [state completion-text]
  (swap! state assoc :msg (str completion-text " "))
  (reset-completions state))

(defn completions-key-down-handler
  [state e]
  (when (show-completions? @state)
    (let [key (-> e .-key)
          completions (:completions @state)
          completions-count (count completions)]
      (case key
        ;; ArrowDown
        "ArrowDown" (do (.preventDefault e)
                        (swap! state update :completion-highlight #(if % (mod (inc %) completions-count) 0)))
        ;; ArrowUp
        "ArrowUp" (when (:completion-highlight @state)
                    (.preventDefault e)
                    (swap! state update :completion-highlight #(if % (mod (dec %) completions-count) 0)))
        ("Enter" " " "ArrowRight" "Tab")
        (when (or (= 1 completions-count) (:completion-highlight @state))
          (let [use-index (if (= 1 completions-count) 0 (:completion-highlight @state))
                {:keys [completion-text on-select]} (nth completions use-index)]
            (.preventDefault e)
            (if on-select
              ;; chat messages
              (when (= key "Enter")
                (on-select))
              ;; commands
              (do (fill-completion state completion-text)
                  ;; auto send when no args needed
                  (when (and (= key "Enter") (log-view/autosend? completion-text))
                    (send-msg state))))))
        ;; else
        nil))))

(defn complete-command [state input]
  (set-completions! state :commands (log-view/command-completions input)))

(defn complete-chat-messages
  [state]
  (set-completions! state :chat-messages
                    (mapv (fn [{:keys [message] :as completion}]
                            (assoc completion :on-select #(do (reset-completions state)
                                                              (send-text message))))
                          (log-view/message-completions (get-in @app-state [:options :chat-messages])))))

(defn log-input-change-handler
  [state e]
  (reset-completions state)
  (let [input (-> e .-target .-value)]
    (when-let [{:keys [source completions]} (log-view/input-completions input @all-cards (:side @game-state))]
      (set-completions! state source completions))
    (swap! state assoc :msg input)))

(defn completions [!input-ref state]
  [log-view/completions
   {:on (fn [element & args]
          (case element
            :completions {:on-mouse-leave #(swap! state dissoc :completion-highlight)}
            :completion-match nil
            :completion (let [[i {:keys [completion-text on-select]}] args]
                          {:on-mouse-over #(swap! state assoc :completion-highlight i)
                           :on-click #(if on-select
                                        ;; chat messages
                                        (on-select)
                                        ;; commands
                                        (do
                                          (fill-completion state completion-text)
                                          (if (log-view/autosend? completion-text)
                                            (send-msg state)
                                            (.focus @!input-ref))))})))}
   (:completions @state)
   (:completion-highlight @state)])

(defn- toggle-completions
  "Opens the completion menu with open-fn, or closes it if source is already shown."
  [state source open-fn]
  (if (= source (:completion-source @state))
    (reset-completions state)
    (open-fn)))

(defn command-menu-button
  [state]
  [log-view/command-menu-button
   {:on (fn [_] {:on-click #(do (.preventDefault %)
                                (toggle-completions state :commands (fn [] (complete-command state "/"))))})}
   (not-spectator?)])

(defn message-menu-button
  [state]
  [log-view/message-menu-button
   {:on (fn [_] {:on-click #(do (.preventDefault %)
                                (toggle-completions state :chat-messages (fn [] (complete-chat-messages state))))})}
   (not-spectator?)])

(defn log-input []
  (let [current-game (r/cursor app-state [:current-game])
        !input-ref (r/atom nil)
        state (r/atom {})]
    (fn []
      (when (or (not-spectator?)
                (not (:mutespectators @current-game)))
        [:div.log-text-input
         [:div.form-container
          [:form {:on-submit #(do (.preventDefault %)
                                  (reset-completions state)
                                  (send-msg state))}
           [:input#log-text-input
            {:placeholder (tr [:chat_placeholder "Say something..."])
             :data-i18n-key :chat_placeholder
             :type "text"
             :autoComplete "off"
             :ref #(reset! !input-ref %)
             :value (:msg @state)
             :on-key-down #(completions-key-down-handler state %)
             :on-change #(log-input-change-handler state %)}]]]
         [:div.log-actions
          [command-menu-button state]
          [message-menu-button state]
          [indicate-action]]
         [show-decklists]
         [completions !input-ref state]]))))

(defn- log-time [timestamp]
  (str "[" (string/replace (.toLocaleTimeString (js/Date. timestamp)) #"\s\w*" "") "]"))

(defn log-messages []
  (let [log (r/cursor game-state [:log])
        !node-ref (r/atom nil)
        !msg-count (atom 0)
        on (fn [element]
             (case element
               :log-messages {:ref #(reset! !node-ref %)
                              :on-scroll #(reset! pinned-to-bottom? (scrolled-to-end? (.-currentTarget %) 15))
                              :on-mouse-over #(card-preview-mouse-over % zoom-channel)
                              :on-mouse-out #(card-preview-mouse-out % zoom-channel)}))]
    (r/create-class
      {:display-name "log-messages"

       :component-did-mount
       (fn [_]
         (reset! pinned-to-bottom? true)
         (reset! !msg-count (count @log))
         (scroll-to-bottom! @!node-ref))

       :component-did-update
       (fn [_]
         (let [msg-count (count @log)]
           (when (and @pinned-to-bottom?
                      (not= msg-count @!msg-count))
             (scroll-to-bottom! @!node-ref))
           (reset! !msg-count msg-count)))

       :reagent-render
       (fn []
         [:div.log-scroll-to-bottom-wrapper
          (log-view/log-messages {:options (select-keys (:options @app-state) [:log-timestamps :log-player-highlight])
                                  :replay? (:replay @game-state)
                                  :users {:corp (get-in @game-state [:corp :user])
                                          :runner (get-in @game-state [:runner :user])}
                                  :card-patterns (card-patterns)
                                  :log-time log-time
                                  :on on}
                                 @log)
          (when-not @pinned-to-bottom?
            [:button.log-scroll-to-bottom
             {:on-click #(do (scroll-to-bottom! @!node-ref)
                             (reset! pinned-to-bottom? true))
              :title "Scroll to bottom"
              :aria-label "Scroll to bottom"}
             "↓"])])})))

(defn log-pane []
  (fn []
    [:div.log
     [log-messages]
     [log-input]]))
