(ns web.pages.next.game
  "The game board. Each viewer's board is rendered from their side's public state, and an SSE stream
  morphs it after every game update. The log is left out of the morph: new lines are appended.
  Only chat for now: games are played from the SPA."
  (:require
   [game.core.diffs :as diffs]
   [hiccup2.core :as h]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr tr-span]]
   [jinteki.settings :as settings]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.gameboard.board :refer [board]]
   [views.gameboard.log :refer [log-entries log-messages]]
   [views.utils :as utils]
   [web.app-state :as app-state]
   [web.ws :as ws]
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

(def ^:private card-patterns
  "One instance per card set, since render-fragment's cache compares patterns."
  (memoize (fn [all-cards] (utils/card-patterns (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn- log-time
  "The browser formats the time, in its time zone, as the SPA does."
  [timestamp]
  (when timestamp
    [:span {:data-text (str "'[' + new Date(" (inst-ms timestamp) ").toLocaleTimeString().replace(/\\s\\w*/g, '') + ']'")}]))

(defn- on [element & _]
  (case element
    :log-messages {:id "log-messages"
                   :data-on:scroll "$logPinned = el.scrollHeight - el.scrollTop - el.clientHeight < 15"
                   :data-init (str "el.scrollTop = el.scrollHeight;"
                                   " new MutationObserver(() => $logPinned && (el.scrollTop = el.scrollHeight))"
                                   ".observe(el, {childList: true, subtree: true})")}
    nil))

(defn- board-ctx
  "What the SPA's board-ctx and log read from its game-state and app-state."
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
     :on on
     :card-menus (constantly nil)
     :card-patterns (card-patterns @cards/all-cards)
     :log-time log-time
     :replay? false
     :replay-side :spectator
     :local-replay? false
     :hand-ordering {}
     :stats-tab :stats
     :viewer-id (:_id viewer)}))

(def ^:private csrf
  "{headers: {'X-CSRF-Token': document.getElementById('sente-csrf-token').dataset.csrfToken}}")

(defn- chat-input []
  [:div.log-text-input
   [:div.form-container
    [:form {:data-on:submit__prevent (str "$logPinned = true; @post('/next/game/say', " csrf "); $chat = ''")}
     [:input#log-text-input {:autocomplete "off"
                             :data-i18n-key :chat_placeholder
                             :placeholder (tr [:chat_placeholder "Say something..."])
                             :type "text"
                             :data-bind:chat ""}]]]])

(defn- right-pane
  "The SPA's right pane with only the log tab, sized as nr.gameboard.pane-size does."
  [{:keys [options not-spectator?] :as ctx} lobby log]
  (let [{:keys [log-width log-top]} options
        max-width (- log-width 5)
        max-height (- log-top 10)
        ratio (/ 418 300)
        [zoom-width zoom-height] (if (> (/ max-height max-width) ratio)
                                   [max-width (int (* max-width ratio))]
                                   [(int (/ max-height ratio)) max-height])]
    [:div.right-pane {:style {:width log-width}}
     [:div.card-zoom {:style {:width zoom-width :height zoom-height}}]
     [:div.content-pane {:style {:left 0 :top log-top :height "auto" :width log-width}}
      [:div.panel.panel-top.blue-shade.selector
       [:a [tr-span [:log_game-log "Game Log"]]]]
      [:div.panel.blue-shade.panel-bottom.content
       [:div.log
        [:div.log-scroll-to-bottom-wrapper {:data-ignore-morph "" :data-signals:log-pinned "true"}
         (log-messages ctx log)
         [:button.log-scroll-to-bottom {:style {:display "none"}
                                        :data-show "!$logPinned"
                                        :data-on:click "document.getElementById('log-messages').scrollTop = 1e9; $logPinned = true"
                                        :title "Scroll to bottom"
                                        :aria-label "Scroll to bottom"}
          "↓"]]
        (when (or not-spectator? (not (:mutespectators lobby)))
          (chat-input))]]]]))

(defn- game-view
  "What the viewer's board is drawn from."
  [viewer {:keys [lobby state-key]} states]
  (let [gs (get states state-key)
        side (cond
               (= (:_id viewer) (get-in gs [:runner :user :_id])) :runner
               (= (:_id viewer) (get-in gs [:corp :user :_id])) :corp
               :else :spectator)
        gs (assoc gs :side side)]
    {:ctx (board-ctx viewer gs)
     :gs gs
     :lobby lobby
     :me-side (case state-key
                :runner-state :runner
                :runner-spect-state :runner
                :corp)}))

(defn- render
  "The viewer's board, with these log lines."
  [{:keys [ctx gs lobby me-side]} log]
  (board ctx gs me-side {:right-pane (right-pane ctx lobby log)}))

(defn- html [x] (str (h/html (layout/expand x))))

(defonce ^:private streams (atom {}))

(defn- send-board!
  "Morphs the board, then sends the log lines this stream hasn't seen: all of them when log-count is
  nil. Returns the log size sent."
  [sse viewer game states log-count]
  (let [{:keys [ctx gs] :as view} (game-view viewer game states)
        log (vec (:log gs))]
    (d*/patch-elements! sse (html (render view nil)) {d*/selector "#main .gameview"})
    (cond
      (or (nil? log-count) (< (count log) log-count))
      (d*/patch-elements! sse (html [:<> (log-entries ctx log)]) {d*/selector "#log-messages" d*/patch-mode d*/pm-inner})
      (< log-count (count log))
      (d*/patch-elements! sse (html [:<> (log-entries ctx (subvec log log-count))]) {d*/selector "#log-messages" d*/patch-mode d*/pm-append}))
    (count log)))

(defn- send-stream!
  "Sends the stream its board. Locked, since pushes and the stream's open run on different threads,
  and a lost update to the log count would lose log lines."
  [username sse game states]
  (locking sse
    (when-let [{:keys [viewer log-count]} (get-in @streams [username sse])]
      (let [n (send-board! sse viewer game states log-count)]
        (swap! streams #(cond-> % (get-in % [username sse]) (assoc-in [username sse :log-count] n)))))))

(defn push!
  "Sends every MPA viewer in the lobby their new board. Called after each game update."
  [{:keys [players spectators state]}]
  (try
    (let [uids (keep :uid (concat players spectators))
          subscribed (select-keys @streams uids)]
      (when (and (seq subscribed) state @state)
        (let [states (diffs/public-states state)]
          (doseq [[username sses] subscribed
                  [sse {:keys [viewer]}] sses
                  :let [game (user-game viewer)]
                  :when game]
            (send-stream! username sse game states)))))
    (catch Exception e
      (timbre/error e "next game push failed"))))

(defn stream-handler
  "A long-lived SSE stream of the user's board."
  [{viewer :user :as request}]
  (layout/sse-response
    request
    {hk-gen/on-open (fn [sse]
                      (swap! streams assoc-in [(:username viewer) sse] {:viewer viewer})
                      (when-let [game (user-game viewer)]
                        (send-stream! (:username viewer) sse game (diffs/public-states (get-in game [:lobby :state])))))
     hk-gen/on-close (fn [sse _]
                       (swap! streams (fn [s]
                                        (let [s (update s (:username viewer) dissoc sse)]
                                          (cond-> s (empty? (get s (:username viewer))) (dissoc (:username viewer)))))))}))

(defn say-handler
  "Chat, through the websocket's handler."
  [{{:keys [username] :as user} :user {:keys [chat]} :body}]
  (when-let [{:keys [lobby]} (user-game user)]
    (when (seq chat)
      (ws/event-msg-handler {:id :game/say :uid username :ring-req {:user user}
                             :?data {:gameid (:gameid lobby) :msg chat}})))
  {:status 204})

(defn content
  "The /play page: the user's game, which then follows the game over SSE."
  [{viewer :user}]
  (if-let [game (user-game viewer)]
    [:<>
     (let [states (diffs/public-states (get-in game [:lobby :state]))
           view (game-view viewer game states)]
       (render view (get-in view [:gs :log])))
     [:div {:data-init "@get('/next/game/stream', {retry: 'always', retryMaxCount: Infinity})"}]]
    [:div.page-container
     [:div.panel.content-page.blue-shade
      [:h3 "No game in progress"]
      [:p "Start or join one from the " [:a {:href "/play"} "lobby"] "."]]]))
