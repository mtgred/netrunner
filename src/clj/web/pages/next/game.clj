(ns web.pages.next.game
  "The game board. Each viewer's board is rendered from their side's public state, and an SSE stream
  morphs it after every game update. The log is left out of the morph: new lines are appended.
  Commands go to the websocket's handlers through POSTs. Card clicks and menus are SPA only for now."
  (:require
   [clojure.edn :as edn]
   [game.core.diffs :as diffs]
   [hiccup2.core :as h]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr tr-span]]
   [jinteki.settings :as settings]
   [jinteki.utils :refer [str->int]]
   [ring.util.codec :refer [url-encode]]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.gameboard.board :refer [board]]
   [views.gameboard.button-pane :refer [button-pane]]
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

(def ^:private csrf
  "{headers: {'X-CSRF-Token': document.getElementById('sente-csrf-token').dataset.csrfToken}}")

(defn- card-for-click
  "The keys the server finds a card by, as the SPA's send-command sends them."
  [card]
  (cond-> (select-keys card [:cid :zone :side :host :type])
    (:host card) (update :host card-for-click)))

(defn- post-action
  "JS that sends a game command, like the SPA's send-command. Args go as EDN so keywords survive.
  With shift?, the event's shift key goes as :shift-key-held."
  ([command args] (post-action command args false))
  ([command args shift?]
   (let [args (cond-> args (:card args) (update :card card-for-click))]
     (str "@post('/next/game/action?" (when shift? "shift=' + evt.shiftKey + '&")
          "a=" (url-encode (pr-str {:command command :args args})) "', " csrf ")"))))

(defn- post-choice
  "JS that answers the prompt with the value of the value-js expression, a number unless text?."
  [eid value-js text?]
  (str "@post('/next/game/choice?eid=" (url-encode (pr-str eid)) (when text? "&text=true")
       "&v=' + encodeURIComponent(" value-js "), " csrf ")"))

(defn- activate
  "Handler attrs for an element that clicks, Enter and Space activate."
  [js]
  {:data-on:click js
   :data-on:keydown (str "evt.key === 'Enter' && " js)
   :data-on:keyup (str "evt.key === ' ' && " js)})

(defn- on-fn
  "Handler attrs for the elements of the shared views. Only players get commands."
  [gs]
  (let [player? (not= :spectator (:side gs))
        eid (get-in gs [(:side gs) :prompt-state :eid])]
    (fn [element & args]
      (case element
        :log-messages {:id "log-messages"
                       :data-on:scroll "$logPinned = el.scrollHeight - el.scrollTop - el.clientHeight < 15"
                       :data-init (str "el.scrollTop = el.scrollHeight;"
                                       " new MutationObserver(() => $logPinned && (el.scrollTop = el.scrollHeight))"
                                       ".observe(el, {childList: true, subtree: true})")}
        (when player?
          (case element
            :command (let [[command command-args] args]
                       {:data-on:click (post-action command command-args)})
            :end-turn {:data-on:click (post-action "end-turn" nil)}
            :start-turn {:data-on:click (post-action "start-turn" nil)}
            :run-menu {:data-on:click (post-action "generate-runnable-zones" nil)}
            :run (let [[server] args]
                   (activate (post-action "run" {:server server})))
            :fire-subroutine (let [[ice i] args]
                               (when (= :corp (:side gs))
                                 (activate (post-action "subroutine" {:card ice :subroutine i}))))
            :choice (let [[uuid] args]
                      {:data-on:click (post-action "choice" {:eid eid :choice {:uuid uuid}})})
            :submit-number {:data-on:click (post-choice eid "document.getElementById('credit').value" false)}
            :submit-on-enter (let [[selector] args]
                               {:data-on:keyup (str "evt.key === 'Enter' && document.querySelector('" selector "').click()")})
            :select-card (let [[card] args]
                           {:data-on:click (post-action "select" {:card card :eid eid} true)})
            :bad-pub {:data-on:click (post-action "bad-pub-choice" {:eid eid} true)}
            :trace-beat (let [[n] args]
                          {:data-on:click (str "document.getElementById('credit').value = '" n "'")})
            nil))))))

(defn- card-title-prompt
  "The SPA's card title prompt, without its completions."
  [gs]
  (let [eid (get-in gs [(:side gs) :prompt-state :eid])
        player? (not= :spectator (:side gs))]
    (fn [_choices]
      [:div
       [:div.card-title-select
        [:input#card-title {:placeholder "Enter a card title"
                            :autocomplete "off"
                            :data-init "el.focus()"
                            :data-on:keydown "evt.key === 'Enter' && document.getElementById('card-submit').click()"}]]
       [:button#card-submit (when player? {:data-on:click (post-choice eid "document.getElementById('card-title').value" true)})
        [tr-span [:game_ok "OK"]]]])))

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
     :on (on-fn gs)
     :card-menus (constantly nil)
     :menu-source nil
     :card-title-prompt (card-title-prompt gs)
     :card-patterns (card-patterns @cards/all-cards)
     :log-time log-time
     :replay? false
     :replay-side :spectator
     :local-replay? false
     :hand-ordering {}
     :stats-tab :stats
     :viewer-id (:_id viewer)}))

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
                :corp)
     :spectate-side? (contains? #{:corp-spect-state :runner-spect-state} state-key)}))

(defn- render
  "The viewer's board, with these log lines."
  [{:keys [ctx gs lobby me-side spectate-side?]} log]
  (board ctx gs me-side {:right-pane (right-pane ctx lobby log)
                         :button-pane (when (or (:not-spectator? ctx)
                                                (and (:spectator-view-hidden? ctx) spectate-side?))
                                        [button-pane ctx gs me-side])}))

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

(defn- action!
  "Runs a game command through the websocket's handler, which only takes it from a player."
  [{:keys [username] :as user} command args]
  (when-let [{:keys [lobby]} (user-game user)]
    (ws/event-msg-handler {:id :game/action :uid username :ring-req {:user user}
                           :?data {:gameid (:gameid lobby) :command command :args args}})))

(defn action-handler
  "A game command, as EDN in a, see post-action."
  [{user :user {:keys [a shift]} :params}]
  (let [{:keys [command args]} (edn/read-string a)]
    (when (string? command)
      (action! user command (cond-> args (some? shift) (assoc :shift-key-held (= "true" shift))))))
  {:status 204})

(defn choice-handler
  "A prompt's answer from an input, see post-choice."
  [{user :user {:keys [eid v text]} :params}]
  (action! user "choice" {:eid (edn/read-string eid) :choice (if text v (str->int v))})
  {:status 204})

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
