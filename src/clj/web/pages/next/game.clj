(ns web.pages.next.game
  "The game board. Each viewer's board is rendered from their side's public state, and an SSE stream
  morphs it after every game update. The log is left out of the morph: new lines are appended.
  Commands go to the websocket's handlers through POSTs. Each viewer's page state, like their open
  card menu, is kept here.
  An open stream keeps the user in the game, as the websocket does: they leave when neither is
  back within leave-after-ms."
  (:require
   [cheshire.core :as json]
   [clojure.core.async :as async]
   [clojure.string :as str]
   [game.core.card :refer [get-card identity?]]
   [game.core.diffs :as diffs]
   [game.core.initializing :refer [card-implemented]]
   [hiccup2.core :as h]
   [jinteki.cards :as cards]
   [jinteki.i18n :as i18n :refer [in-language tr tr-element tr-span]]
   [jinteki.settings :as settings]
   [jinteki.sounds :refer [new-sounds pick-sound]]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.gameboard.board :refer [board]]
   [views.gameboard.boxes :refer [decks-box start-box win-box]]
   [views.gameboard.button-pane :refer [button-pane]]
   [views.gameboard.diagrams :refer [run-timing-pane turn-timing-pane]]
   [views.gameboard.settings :refer [settings-pane]]
   [views.gameboard.zoom :refer [card-implementation card-zoom-display]]
   [views.gameboard.card-menus :as card-menus]
   [views.gameboard.replay :refer [notes-pane notes-shared-pane replay-panel]]
   [views.gameboard.log :refer [autosend? command-completions command-menu-button completions find-matches indicate-action input-completions
                                log-entries log-messages message-completions message-menu-button show-decklists]]
   [views.utils :as utils]
   [web.app-state :as app-state]
   [web.auth :as auth]
   [web.ws :as ws]
   [web.lobby :as lobby]
   [web.pages.next.account :as account]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.pages.next.lobby :as next-lobby]
   [web.pages.next.replay :as replay]
   [web.pages.next.status :as status]
   [web.stats :as stats]))

(defn- user-game
  "The started game the user is in, and the public state they see. Or the :replay they watch,
  which the user sees instead."
  [{:keys [username]}]
  (if-let [session (replay/session username)]
    {:replay session}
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
                        :else :spect-state))}))))

(def ^:private card-patterns
  "One instance per card set and card language, since render-fragment's cache compares patterns."
  (memoize (fn [all-cards _card-language] (utils/card-patterns (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn- log-time
  "The browser formats the time, in its time zone, as the SPA does. A replay has it as text."
  [timestamp]
  (when timestamp
    [:span {:data-text (str "@logTime(" (inst-ms (cond-> timestamp (string? timestamp) java.time.Instant/parse)) ")")}]))

(defonce ^:private page-states (atom {}))

(defn- page-state
  "The user's page state in the game: :menu, their open card menu, :popups, the ids of their open
  popups, the boxes' :start-shown, :op-quote?, :display-decklists and :win-shown, as in
  views.gameboard.boxes, the right pane's selected :tab, the :stats-tab, the :hand-ordering by
  side, the hovered :icon-hovered and :button-card, :options they changed and may not have saved,
  the chat's :completions and the card title prompt's :title-completions."
  [states username gameid]
  (let [state (get states username)]
    (if (= gameid (:gameid state)) state {:gameid gameid :menu {}})))

(defn- update-page-state! [username gameid f & args]
  (swap! page-states (fn [states] (assoc states username (apply f (page-state states username gameid) args)))))

(defn- menu-of [username gameid] (:menu (page-state @page-states username gameid)))

(defn- set-menu! [username gameid menu] (update-page-state! username gameid assoc :menu menu))

(defn- command-card
  "The keys the server finds a card by, as the SPA's send-command sends them."
  [card]
  (cond-> (select-keys card [:cid :zone :side :host :type])
    (:host card) (update :host command-card)))

(defn- command-args [args]
  (cond-> args (map? (:card args)) (update :card command-card)))

(defn- post-action
  "JS that sends a game command, like the SPA's send-command."
  [command args]
  (ds/post "/next/game/action" {:command command :args (command-args args)}))

(def ^:private shift-key (ds/js-edn "evt.shiftKey"))

(defn- post-menu
  "JS that changes the open card menu, then sends command, if any. The menu closes, unless keep,
  the condition that keeps it open, or toggle, a menu source to open or close."
  [change]
  (ds/post "/next/game/menu" (cond-> change (:args change) (update :args command-args))))

(defn- post-page
  "JS that changes the viewer's page state, then sends command, if any. change has the box keys to
  set, and popups to :open, :close and :toggle."
  [change]
  (ds/post "/next/game/page" change))

(defn- close-popup
  "The SPA's close-popup: the command that goes with closing it."
  [id msg shuffle? deck?]
  (merge {:close [id]}
         (cond
           shuffle? {:command "shuffle" :args {:close "true"}}
           deck? {:command "close-deck"}
           msg {:command "system-msg" :args {:msg msg}})))

(def ^:private zoom-clear "@zoomClear()")

(defn- card-data
  "Attrs with the keys the server finds the card by, for the element's handlers to send."
  [card]
  {:data-card (ds/edn (card-menus/card-for-click card))})

(defn- zoom-data
  "Attrs with what the server finds the card to zoom by, for @zoomCard()."
  [card]
  (assoc (card-data card) :data-title (or (:title card) (:printed-title card) "")))

(defn- card-zoom-attrs
  "Hover zoom attrs, as the SPA's put-game-card-in-channel on enter and a false zoom on leave."
  [card zoom? pin-zoom?]
  (merge (when zoom? (assoc (zoom-data card) :data-on:mouseenter "@zoomCard()"))
         (when-not pin-zoom? {:data-on:mouseleave zoom-clear})))

(defn- pane-action
  "JS of the mpa.js action name, which takes the right pane's default size."
  [action]
  (let [{:keys [log-width log-top]} (settings/defaults)]
    (str "@" action "(" log-width ", " log-top ")")))

(defn- resize-handle
  "The SPA's right pane resize handle for dir, :w, :n or :nw. Dragging shows the runner-id card in
  the zoom, and a double press resets the size."
  [dir runner-id]
  [:div (merge {:class ["resize-handle" (str "resize-handle-" (name dir))]
                :data-on:pointerdown (pane-action "paneDown")
                :data-on:pointermove (str "@paneMove('" (name dir) "')")
                :data-on:pointerup "@paneUp()"
                :data-on:pointercancel "@paneCancel()"}
               (when runner-id (zoom-data runner-id)))])

(defn- title-zoom-attrs
  "Hover zoom attrs for the card titles in an element, as the SPA's card-preview-mouse-over and out."
  [pin-zoom?]
  (merge {:data-on:mouseover "@zoomTitle()"}
         (when-not pin-zoom? {:data-on:mouseout "@zoomTitleOut()"})))

(def ^:private say
  "JS that sends the chat input's text. It's a browser-only signal, so it goes as the payload."
  (str "$_logPinned = true, " (ds/post "/next/game/say" nil {:payload "{chat: $_chat}"}) ", $_chat = ''"))

(defn- choose-completion
  "JS that chooses the completion in the li element, as the SPA's completion click and keys do.
  send? is a JS expression of whether a command completion is sent too."
  [li send? focus?]
  (str li " && (" li ".dataset.message != null"
       " ? ($_logPinned = true, $_chatHi = -1, " (ds/post "/next/game/say" {:msg (ds/js (str li ".dataset.message"))}) ")"
       " : ($_chat = " li ".dataset.completion + ' ', $_chatHi = -1, (" send? ") ? (" say ") : ("
       (post-page {:clear-completions true})
       (when focus? ", document.getElementById('log-text-input').focus()") ")))"))

(defn- activate
  "Handler attrs for an element that clicks, Enter and Space activate."
  [js]
  {:data-on:click js
   :data-on:keydown "@keyClick()"
   :data-on:keyup "@keyClick()"})

(def ^:private ^:dynamic *missing*
  "Called with a view element that has no handler here, and so renders without one. Logs it, once.
  Tests bind it to throw."
  (memoize (fn [element] (timbre/warn "No MPA handler for view element" element))))

(defn- on-fn
  "Handler attrs for the elements of the shared views. Only players get commands. page is the
  viewer's page state, pin-zoom? their :pin-zoom option."
  [gs {:keys [popups display-decklists]} pin-zoom?]
  (let [player? (and (not (:replay gs)) (not= :spectator (:side gs)))
        eid (get-in gs [(:side gs) :prompt-state :eid])]
    (fn [element & args]
      (case element
        :log-messages (merge {:id "log-messages"
                              :data-on:scroll "$_logPinned = el.scrollHeight - el.scrollTop - el.clientHeight < 15"
                              :data-init (str "el.scrollTop = el.scrollHeight;"
                                              " new MutationObserver(() => $_logPinned && (el.scrollTop = el.scrollHeight))"
                                              ".observe(el, {childList: true, subtree: true})")}
                             (title-zoom-attrs pin-zoom?))
        :button-pane (title-zoom-attrs pin-zoom?)
        :card (let [[card {:keys [disable-click draggable? zoom?]}] args
                    click? (and player? (not disable-click))
                    drag? (and player? draggable?)]
                (merge (when (or click? drag?) (card-data card))
                       (card-zoom-attrs card zoom? pin-zoom?)
                       (when click? (activate "@cardClick()"))
                       (when drag?
                         {:draggable true
                          :data-on:dragstart (if (identity? card) "@cardDragStart(false)" "@cardDragStart()")
                          :data-on:dragend "@cardDragEnd()"})))
        :drop-area {:data-on:drop "@dropCard()"
                    :data-on:dragenter "@dropEnter()"
                    :data-on:dragleave "@dropLeave()"
                    :data-on:dragover "@dropOver()"}
        :card-zoom (let [[card] args]
                     (card-zoom-attrs card true pin-zoom?))
        :decklist-card (title-zoom-attrs pin-zoom?)
        :command-menu {:data-on:click (str "$_chatHi = -1, " (post-page {:completion-menu :commands}))}
        :message-menu {:data-on:click (str "$_chatHi = -1, " (post-page {:completion-menu :chat-messages}))}
        :completions {:data-on:mouseleave "$_chatHi = -1"}
        :completion-match (let [[i {:keys [completion-text message]}] args]
                            {:data-class:highlight (str "$_chatHi === " i)
                             :data-completion completion-text
                             :data-message message
                             :data-autosend (when (autosend? completion-text) "")})
        :completion (let [[i] args]
                      {:data-on:mouseover (str "$_chatHi = " i)
                       :data-on:click (choose-completion "el.parentElement" "el.parentElement.dataset.autosend != null" true)})
        :set-option (let [[k from] args]
                      {:data-on:change (post-page {:options {k (case from
                                                                 :checked (ds/js-edn "el.checked")
                                                                 :value (ds/js "el.value")
                                                                 :high-res (ds/js "el.checked ? 'high' : 'default'"))}})})
        :save-options {:data-on:click (post-page {:save-options true})}
        :reset-pane-size {:data-on:click (pane-action "paneReset")}
        :show-decklists {:data-on:click (post-page {:display-decklists (not display-decklists)})}
        :start-ident (let [[op?] args]
                       {:data-on:click (post-page {:op-quote? op?})})
        :start-card-flip nil
        :close-start-box {:data-on:click (post-page {:start-shown true})}
        :close-win-box {:data-on:click (post-page {:win-shown true})}
        :popup (let [[id] args]
                 (when (contains? popups id)
                   {:style {:display "block"}}))
        :popup-toggle (let [[id] args]
                        {:data-on:click (post-page {:toggle id})})
        :popup-close (let [[id msg shuffle? deck?] args]
                       {:data-on:click__stop (post-page (close-popup id msg shuffle? deck?))})
        :card-img {:data-preserve-attr "style"
                   :data-init "@cardImg()"}
        :card-icon (let [[source-cid] args]
                     {:data-on:mouseenter (post-page {:icon-hovered source-cid})
                      :data-on:mouseleave (post-page {:icon-hovered nil})})
        :card-highlight (let [[card] args]
                          (when (:cid card)
                            {:data-on:mouseenter (post-page {:button-card (select-keys card [:cid])})
                             :data-on:mouseleave (post-page {:button-card nil})}))
        :hand-sort (let [[side] args]
                     {:data-on:click (post-page {:hand-sort side})})
        :stats-tab (let [[tab] args]
                     {:data-on:click (post-page {:stats-tab tab})})
        (when player?
          (case element
            :command (let [[command command-args] args]
                       {:data-on:click (post-action command command-args)})
            :menu-command (let [[command command-args keep-menu-open] args]
                            (activate (post-menu {:command command :args command-args :keep keep-menu-open})))
            :menu-close {:data-on:click (post-menu nil)}
            :end-turn {:data-on:click (post-menu {:command "end-turn"})}
            :start-turn {:data-on:click (post-action "start-turn" nil)}
            :indicate-action {:data-on:click (post-action "indicate-action" nil)}
            :deck (let [[side] args]
                    {:data-on:click (post-page (if (contains? popups [:deck side])
                                                 (close-popup [:deck side] "stops looking at their deck" false true)
                                                 {:toggle [:deck-menu side]}))})
            :deck-shuffle (let [[side] args]
                            {:data-on:click (post-page {:close [[:deck-menu side]] :command "shuffle"})})
            :deck-show (let [[side] args]
                         {:data-on:click (post-page {:open [[:deck side]] :close [[:deck-menu side]] :command "view-deck"})})
            :stat-change (let [[k delta] args]
                           {:data-on:click (post-action "change" {:key k :delta delta})})
            :gameplay-option (let [[k] args]
                               {:data-on:change (post-action "set-property" {:key k :value (ds/js-edn "el.checked")})})
            :start-choice (let [[eid uuid] args]
                            {:data-on:click (post-action "choice" {:eid eid :choice {:uuid uuid}})})
            :say (let [[message] args]
                   {:data-on:click (ds/post "/next/game/say" {:msg message})})
            :run-menu {:data-on:click (post-menu {:command "generate-runnable-zones" :toggle :run-button})}
            :run (let [[server] args]
                   (activate (post-menu {:command "run" :args {:server server}})))
            :fire-subroutine (let [[ice i] args]
                               (when (= :corp (:side gs))
                                 (activate (post-menu {:command "subroutine" :args {:card ice :subroutine i}}))))
            :choice (let [[uuid] args]
                      {:data-on:click (post-action "choice" {:eid eid :choice {:uuid uuid}})})
            :submit-number {:data-on:click (post-action "choice" {:eid eid :choice (ds/js "parseInt(document.getElementById('credit').value, 10)")})}
            :submit-on-enter (let [[selector] args]
                               {:data-on:keyup (str "if (evt.key === 'Enter') document.querySelector('" selector "').click()")})
            :select-card (let [[card] args]
                           {:data-on:click (post-action "select" {:card card :eid eid :shift-key-held shift-key})})
            :bad-pub {:data-on:click (post-action "bad-pub-choice" {:eid eid :shift-key-held shift-key})}
            :trace-beat (let [[n] args]
                          {:data-on:click (str "document.getElementById('credit').value = '" n "'")})
            (*missing* element)))))))

(defn- card-title-prompt
  "The SPA's card title prompt. The completions are page state, for the prompt's eid, and the
  highlighted one is the $_titleHi signal."
  [gs page]
  (let [eid (get-in gs [(:side gs) :prompt-state :eid])
        player? (not= :spectator (:side gs))
        {completions-eid :eid items :completions} (:title-completions page)
        input "document.getElementById('card-title')"
        items-js "document.querySelectorAll('.card-title-select .command-match')"
        fill (fn [li] (str input ".value = " li ".dataset.completion, $_titleHi = -1, "
                           (post-page {:title-complete nil}) ", " input ".focus()"))
        submit (post-action "choice" {:eid eid :choice (ds/js (str input ".value"))})
        ctx {:on (fn [element & [i]]
                   (case element
                     :completions {:data-on:mouseleave "$_titleHi = -1"}
                     :completion-match {:data-class:highlight (str "$_titleHi === " i)
                                        :data-completion (:display-text (nth items i))}
                     :completion {:data-on:mouseover (str "$_titleHi = " i)
                                  :data-on:click (fill "el.parentElement")}))}]
    (fn [_choices]
      [:div {:data-signals:_title-hi "-1"}
       [:div.card-title-select
        [:input#card-title {:placeholder "Enter a card title"
                            :autocomplete "off"
                            :data-init "el.focus()"
                            :data-on:input (str "$_titleHi = -1, " (post-page {:title-complete (ds/js "el.value")}))
                            :data-on:keydown
                            (str "const n = " items-js ".length, hi = $_titleHi; "
                                 "evt.key === 'ArrowDown' && n && (evt.preventDefault(), $_titleHi = hi < 0 ? 0 : (hi + 1) % n); "
                                 "evt.key === 'ArrowUp' && n && (evt.preventDefault(), $_titleHi = hi < 0 ? n - 1 : (hi + n - 1) % n); "
                                 "const li = hi >= 0 ? " items-js "[hi] : n === 1 ? " items-js "[0] : null; "
                                 "['Tab', 'ArrowRight'].includes(evt.key) && li && (evt.preventDefault(), " (fill "li") "); "
                                 "evt.key === 'Enter' && (evt.preventDefault(), evt.stopPropagation(), li && (" (fill "li") ")"
                                 (when player? (str ", hi < 0 && " submit)) "); "
                                 "evt.key === 'Escape' && (" (post-page {:title-complete nil}) ")")}]
        (completions ctx (when (= completions-eid (:eid eid)) items) nil)]
       [:button#card-submit (when player? {:data-on:click submit})
        [tr-span [:game_ok "OK"]]]])))

(defn- viewer-options
  "The viewer's options, with the changes in their page state that aren't saved."
  [viewer page]
  (merge (settings/defaults) (settings/filter-valid-settings (:options viewer)) (:options page)))

(defn- board-ctx
  "What the SPA's board-ctx and log read from its game-state and app-state. menu is the viewer's
  open card menu, close-menu! closes it."
  [viewer gs {:keys [menu] :as page} close-menu!]
  (let [spectator? (= :spectator (:side gs))
        options (viewer-options viewer page)]
    {:side (:side gs)
     :not-spectator? (not spectator?)
     :spectator-view-hidden? (boolean (and (get-in gs [:options :spectatorhands]) spectator?))
     :prompt-states {:corp (get-in gs [:corp :prompt-state]) :runner (get-in gs [:runner :prompt-state])}
     :encounter-ice (get-in gs [:encounters :ice])
     :button-card (:button-card page)
     :icon-hovered (:icon-hovered page)
     :options options
     :users {:corp (get-in gs [:corp :user]) :runner (get-in gs [:runner :user])}
     :on (on-fn gs page (:pin-zoom options))
     :card-menus (fn [ctx card]
                   (when (= (:cid card) (:source menu))
                     (if (card-menus/menu-expired? gs menu card)
                       (do (close-menu!) nil)
                       [card-menus/card-menu ctx gs menu card])))
     :menu-source (:source menu)
     :card-title-prompt (card-title-prompt gs page)
     :card-patterns (card-patterns @cards/all-cards i18n/*card-language*)
     :log-time log-time
     :replay? false
     :replay-side :spectator
     :local-replay? false
     :hand-ordering (:hand-ordering page {})
     :stats-tab (:stats-tab page :stats)
     :viewer-id (:_id viewer)}))

(def ^:private completion-keys
  "The SPA's completions-key-down-handler."
  (let [items "document.querySelectorAll('.log-text-input .command-match')"]
    (str "const n = " items ".length; "
         "n && evt.key === 'ArrowDown' && (evt.preventDefault(), $_chatHi = $_chatHi < 0 ? 0 : ($_chatHi + 1) % n); "
         "n && evt.key === 'ArrowUp' && $_chatHi >= 0 && (evt.preventDefault(), $_chatHi = ($_chatHi + n - 1) % n); "
         "let li = n && ['Enter', ' ', 'ArrowRight', 'Tab'].includes(evt.key) && (n === 1 || $_chatHi >= 0)"
         " ? " items "[n === 1 ? 0 : $_chatHi] : null; "
         "li && evt.preventDefault(); "
         "li && li.dataset.message != null && evt.key !== 'Enter' && (li = null); "
         (choose-completion "li" "evt.key === 'Enter' && li.dataset.autosend != null" false))))

(def ^:private complete-input
  "The SPA's log-input-change-handler: completions for the input, or none."
  (str "$_chatHi = -1; "
       "(el.value.startsWith('/') || document.querySelector('.log-text-input .command-matches-container')) && "
       (post-page {:complete (ds/js "el.value")})))

(defn- chat-input
  "The SPA's log-input. The completions are page state, the highlighted one the $_chatHi signal."
  [{:keys [not-spectator?] :as ctx} lobby page]
  [:div.log-text-input {:data-signals:_chat-hi "-1"}
   [:div.form-container
    [:form {:data-on:submit__prevent say}
     [:input#log-text-input {:autocomplete "off"
                             :data-i18n-key :chat_placeholder
                             :placeholder (tr [:chat_placeholder "Say something..."])
                             :type "text"
                             :data-bind:_chat ""
                             :data-on:keydown completion-keys
                             :data-on:input complete-input}]]]
   [:div.log-actions
    (command-menu-button ctx not-spectator?)
    (message-menu-button ctx not-spectator?)
    (indicate-action ctx not-spectator?)]
   (show-decklists ctx (:open-decklists lobby))
   (completions ctx (get-in page [:completions :completions]) nil)])

(def ^:private tabs
  [[:log [:log_game-log "Game Log"]]
   [:settings [:log_settings "Settings"]]
   [:run-timing [:log_run-timing "Run Timing"]]
   [:turn-timing [:log_turn-timing "Turn Timing"]]])

(def ^:private replay-tabs
  [[:log [:log_game-log "Game Log"]]
   [:settings [:log_settings "Settings"]]
   [:notes [:log_annotating "Annotating"]]
   [:notes-shared [:log_shared "Shared Annotations"]]])

(defn- tab-root
  "A tab's root element, hidden unless it's the selected tab."
  [[tag & body] tab selected]
  (into [tag (when (not= tab selected) {:style {:display "none"}})] body))

(defn- right-pane
  "The SPA's right pane, sized as nr.gameboard.pane-size does. runner-id is the card the resize
  handles show. Every tab is in the page, so the log keeps its lines, and the one selected in the
  viewer's page state shows. replay is the replay's view, in one."
  [{:keys [options not-spectator?] :as ctx} lobby log page runner-id replay]
  (let [{:keys [log-width log-top]} options
        selected-tab (:tab page :log)
        max-width (- log-width 5)
        max-height (- log-top 10)
        ratio (/ 418 300)
        [zoom-width zoom-height] (if (> (/ max-height max-width) ratio)
                                   [max-width (int (* max-width ratio))]
                                   [(int (/ max-height ratio)) max-height])]
    [:div.right-pane {:style {:width log-width}}
     [:div.card-zoom {:style {:width zoom-width :height zoom-height} :data-ignore-morph ""}]
     [:div.content-pane {:style {:left 0 :top log-top :height "auto" :width log-width}}
      (for [dir [:w :n :nw]]
        (resize-handle dir runner-id))
      [:div.panel.panel-top.blue-shade.selector
       (for [[tab label] (if replay replay-tabs tabs)]
         [:a {:data-on:click (post-page {:tab tab})} [tr-span label]])]
      [:div.panel.blue-shade.panel-bottom.content
       (tab-root
        [:div.log
         [:div.log-scroll-to-bottom-wrapper {:data-ignore-morph "" :data-signals:_log-pinned "true"}
          (log-messages ctx log)
          [:button.log-scroll-to-bottom {:style {:display "none"}
                                         :data-show "!$_logPinned"
                                         :data-on:click "document.getElementById('log-messages').scrollTop = 1e9; $_logPinned = true"
                                         :title "Scroll to bottom"
                                         :aria-label "Scroll to bottom"}
           "↓"]]
         (when (or not-spectator? (not (:mutespectators lobby)))
           (chat-input ctx lobby page))]
        :log selected-tab)
       (tab-root (settings-pane ctx) :settings selected-tab)
       (if replay
         [:<>
          (tab-root (notes-pane ctx (get-in replay [:status :selected-note-type])) :notes selected-tab)
          (tab-root (notes-shared-pane ctx (= "local-replay" (get-in replay [:gs :gameid])) (get-in replay [:status :remote-annotations]))
                    :notes-shared selected-tab)]
         [:<>
          (tab-root ((run-timing-pane)) :run-timing selected-tab)
          (tab-root ((turn-timing-pane)) :turn-timing selected-tab)])]]
     (when (:menu-source ctx)
       [:div {:data-on:click__window (str "evt.target.closest('.menu-container') || " (post-menu nil))}])]))

(defn- space-command
  "What the SPA's space key sends, as handle-key-up decides it."
  [gs]
  (let [side (:side gs)
        {:keys [click prompt-state]} (get gs side)
        {:keys [run encounters active-player end-turn]} gs
        phase-12 (or (:runner-phase-12 gs) (:corp-phase-12 gs))]
    (when (and (not= :spectator side) (not (:replay gs)))
      (cond
        (or run encounters) (when (and (or (not prompt-state) (= :run (:prompt-type prompt-state)))
                                       (not= side (or (:no-action run) (:no-action encounters))))
                              (post-action "continue" nil))
        prompt-state nil
        (pos? click) (post-action "credit" nil)
        (and (= active-player side) (not phase-12) (zero? click) (not end-turn)) (post-menu {:command "end-turn"})
        (and (= active-player side) phase-12) (post-action "end-phase-12" nil)
        (and (not= active-player side) end-turn) (post-action "start-turn" nil)))))

(defn- key-handlers
  "The SPA's handle-key-down and handle-key-up. menu? is whether a card menu is open, so number
  keys pick its items instead of the button pane's."
  [gs menu?]
  (let [focusable "(document.activeElement.type != null || document.activeElement.getAttribute('tabindex') != null)"
        text-input "document.activeElement.type === 'text'"
        num-key "/^[0-9]$/.test(evt.key)"
        num-el (str "[...((document.querySelector('.active-menu') || document.querySelector('.button-pane'))"
                    "?.getElementsByTagName('" (if menu? "li" "button") "') ?? [])][(+evt.key + 9) % 10]")]
    [:div {:data-on:keydown__window
           (str "evt.key === 'Escape' && (document.activeElement.blur()" (when menu? (str ", " (post-menu nil))) "); "
                "evt.key === 'Enter' && !" focusable " && (document.getElementById('log-text-input')?.focus(), evt.preventDefault()); "
                "evt.key === '/' && !(" text-input ") && document.getElementById('log-text-input') && "
                "(document.getElementById('log-text-input').focus(), document.getElementById('log-text-input').value = '', $_chat = ''); "
                num-key " && !(" text-input ") && " num-el "?.focus()")
           :data-on:keyup__window
           (str (when-let [command (space-command gs)]
                  (str "evt.key === ' ' && !(" text-input ") && !" focusable " && " command "; "))
                "evt.key === 'Alt' && !(" text-input ") && evt.preventDefault(); "
                num-key " && !(" text-input ") && " num-el " === document.activeElement"
                " && (document.activeElement.click(), document.activeElement.blur())")}]))

(defn- post-replay
  "JS that runs a replay action, see replay/act!, with the text of the JS expression text, which
  can be long, in the body."
  ([args] (ds/post "/next/game/replay/act" args))
  ([args text] (ds/post "/next/game/replay/act" args {:payload (str "{text: " text "}")})))

(def ^:private replay-keys
  "The SPA's replay handle-keydown."
  (let [act #(post-replay {:action %})]
    [:div {:data-on:keydown__window
           (str "document.activeElement.type !== 'textarea' && ("
                "evt.key === ' ' ? " (act :play-pause)
                " : evt.key === '+' ? " (post-replay {:action :speed :delta 200})
                " : evt.key === '-' ? " (post-replay {:action :speed :delta -200})
                " : evt.key === 'ArrowLeft' ? (evt.ctrlKey ? " (act :step-backward) " : evt.shiftKey ? " (act :backward) " : " (act :log-backward) ")"
                " : evt.key === 'ArrowRight' ? (evt.ctrlKey ? " (act :step-forward) " : evt.shiftKey ? " (act :forward) " : " (act :log-forward) ")"
                " : null)")}]))

(defn- replay-on
  "Handler attrs for the replay's elements, else the board's on. A signed-out viewer is asked to
  log in to start a game, as the SPA's authenticated does."
  [on {:keys [notes-at]} viewer]
  (fn [element & args]
    (let [[arg] args]
      (case (if (and (:anonymous viewer) (= :start-new-game element)) :login element)
        :login {:data-on:click "@login()"}
        :timeline {:data-init "@timeline()"}
        :jump {:data-on:click (post-replay {:action :jump :n arg})}
        :speed {:data-on:click (post-replay {:action :speed :delta arg})}
        (:step-backward :log-backward :play-pause :log-forward :step-forward :share-timestamp
         :refresh-annotations :publish-annotations :clear-annotations)
        {:data-on:click (post-replay {:action element})}
        :start-new-game {:data-on:click (ds/post "/next/game/replay/new-game")}
        ;; the notes typed are in signals, which the stream sets when the step changes
        :notes-turn {:data-bind:_notes-turn ""
                     :data-on:input__debounce.300ms (post-replay {:action :notes :at notes-at :field :turn} "$_notesTurn")}
        :notes-click {:data-bind:_notes-click ""
                      :data-on:input__debounce.300ms (post-replay {:action :notes :at notes-at :field :click} "$_notesClick")}
        :note-type {:data-on:click (post-replay {:action :notes :type arg})}
        (:load-annotations :delete-annotations) {:data-on:click (post-replay {:action element :i arg})}
        :annotations-file {:data-on:change "el.files[0]?.text().then(text => $_annotationsFile = text)"}
        :load-annotations-file {:data-on:click (post-replay {:action :load-annotations-file} "$_annotationsFile")}
        :save-annotations-file {:data-on:click "location.href = '/next/game/replay/annotations'"}
        (apply on element args)))))

(defn- local-time
  "A translated span with the instant t as its :timestamp, shown as the browser's local time."
  [resource t]
  (update (tr-element :span.float-center resource {:timestamp (str t)}) 1 assoc
          :data-ignore-morph ""
          :data-init "@localTime()"))

(defn- game-timer
  "The SPA's time-remaining when there's a timer of minutes, else its match-duration, ticking in the
  browser."
  [start-date minutes]
  (let [start-ms (inst-ms start-date)
        tick (str "@timerTick("
                  (json/generate-string
                    (if minutes
                      {:end (+ start-ms (* minutes 60000))
                       :minutes (layout/html [tr-span [:game_minutes "m:"]])
                       :seconds (layout/html [tr-span [:game_seconds-remaining "s remaining"]])}
                      {:start start-ms
                       :minutes (layout/html [tr-span [:game_minutes "m:"]])
                       :seconds (layout/html [tr-span [:game_seconds "s"]])}))
                  ")")
        toggle "@timerToggle()"]
    [:<>
     [:span.pm {:data-on:click toggle :data-ignore-morph ""} "-"]
     [:span {:data-on:click toggle :data-ignore-morph "" :data-on-interval tick}
      (when-not minutes
        [:span.float-center.timer [tr-span [:game_minutes "m:"]] [tr-span [:game_seconds "s"]]])]]))

(defn- timestamp
  "The SPA's starting-timestamp: the round end in a tournament round, else the game start and timer."
  [gs lobby]
  (let [round-end (when (and (lobby/maybe-round-end-time lobby) (not (:excluded? lobby)))
                    (java.time.Instant/ofEpochMilli (+ (inst-ms (lobby/maybe-round-end-time lobby))
                                                       (* 60000 (or (:time-extension lobby) 0)))))
        extension (or (:time-extension lobby) 0)]
    (if round-end
      [:div.panel.blue-shade.timestamp
       (assoc-in (local-time [:game_round-end "Round end"] round-end) [1 :id] (str "round-end-" (inst-ms round-end)))
       (when (pos? extension)
         [tr-element :span.float-center
          [:game_round-extension (str "(includes " extension "m time extension)")]
          {:extension extension}])]
      [:div.panel.blue-shade.timestamp
       (local-time [:game_game-start "Game start"] (:start-date gs))
       (game-timer (:start-date gs) (get-in gs [:options :timer]))])))

(defn- viewer-gs
  "The game state the viewer sees, with their :side, as the SPA's game-state."
  [viewer {:keys [state-key]} states]
  (let [gs (get states state-key)]
    (assoc gs :side (cond
                      (= (:_id viewer) (get-in gs [:runner :user :_id])) :runner
                      (= (:_id viewer) (get-in gs [:corp :user :_id])) :corp
                      :else :spectator))))

(defn- replay-game-view
  "What the viewer's board is drawn from in a replay, as the SPA's board does it."
  [{:keys [username] :as viewer} session]
  (let [{:keys [gs side] :as replay} (replay/view session)
        gameid (:gameid gs)
        page (assoc (page-state @page-states username gameid) :start-shown true)
        ctx (board-ctx viewer gs page #(set-menu! username gameid (card-menus/close-menu (menu-of username gameid))))]
    {:ctx (assoc ctx
                 :on (replay-on (:on ctx) replay viewer)
                 :local-date (fn [ms] [:span {:data-text (str "new Date(" ms ").toLocaleDateString()")}])
                 :replay? true
                 :replay-side side
                 :local-replay? true
                 :viewer-id (get-in gs [side :user :_id]))
     :page page
     :gs gs
     :me-side (if (= :spectator side) :corp side)
     :spectate-side? false
     :replay replay}))

(defn- live-game-view
  "What the viewer's board is drawn from in their game."
  [{:keys [username] :as viewer} {:keys [lobby state-key] :as game} states]
  (let [gs (viewer-gs viewer game states)
        gameid (:gameid lobby)
        page (page-state @page-states username gameid)]
    {:ctx (board-ctx viewer gs page #(set-menu! username gameid (card-menus/close-menu (menu-of username gameid))))
     :page page
     :gs gs
     :lobby lobby
     :me-side (case state-key
                :runner-state :runner
                :runner-spect-state :runner
                :corp)
     :spectate-side? (contains? #{:corp-spect-state :runner-spect-state} state-key)}))

(defn- game-view
  "What the viewer's board is drawn from."
  [viewer {:keys [replay] :as game} states]
  (if replay
    (replay-game-view viewer replay)
    (live-game-view viewer game states)))

(defn- render
  "The viewer's board, with these log lines."
  [{:keys [ctx gs lobby me-side spectate-side? page replay]} log]
  (board ctx gs me-side {:overlays [:<>
                                    [start-box (merge ctx (select-keys page [:start-shown :op-quote?]) {:flip-start-cards? true})
                                     gs me-side]
                                    [decks-box (merge ctx (select-keys page [:display-decklists])) gs (:precon lobby)]
                                    [win-box (merge ctx (select-keys page [:win-shown])) gs]
                                    (key-handlers gs (boolean (:menu-source ctx)))
                                    (when replay replay-keys)]
                         :right-pane (right-pane ctx lobby log page (get-in gs [:runner :identity]) replay)
                         :timestamp (when-not replay (timestamp gs lobby))
                         :button-pane (when (or (:not-spectator? ctx)
                                                (and (:spectator-view-hidden? ctx) spectate-side?))
                                        [button-pane ctx gs me-side])
                         :bottom (when replay
                                   [:div.bottompane
                                    (replay-panel ctx (:timeline replay) (:status replay)
                                                  {:link (:link replay) :show-link? (get-in replay [:status :show-link?])})])}))

(defonce ^:private streams (atom {}))

(def ^:private report-url
  "The SPA's link to report a game error. The stack trace it holds is always empty there."
  (str "https://github.com/mtgred/netrunner/issues/new?body="
       (str/replace (java.net.URLEncoder/encode "Please describe the circumstances of your error here.\n\n\nStack Trace:\n```clojure\n\n```" "UTF-8")
                    "+" "%20")))

(defn- game-toast
  "A toast of the game state, as the SPA's toast shows it."
  [{:keys [msg type options]}]
  (let [msg (if (vector? msg) [tr-span msg] (h/raw msg))]
    (if (= "exception" type)
      (layout/toast "error" [:div msg [:br]
                             [:a.button {:type "button" :href report-url :target "_blank" :class "reportbtn"
                                         :style {:margin-top "5px"}}
                              [tr-span [:game_report-on-github "Report on Github"]]]]
                    options)
      (layout/toast type msg options))))

(defn- send-board!
  "Morphs the board, plays the sounds queued after sfx-id, then sends the log lines this stream
  hasn't seen: all of them when log-count is nil. In a replay, it sets the notes typed when they
  are of another step than notes-at. It shows the viewer's toasts not in toast-ids. Returns the log
  size, last sfx id, notes-at and toast ids sent."
  [sse viewer {:keys [lobby] :as game} states {:keys [log-count sfx-id notes-at toast-ids]}]
  (let [{:keys [ctx gs replay] :as view} (game-view viewer game states)
        {:keys [sounds sounds-volume] :as options} (:options ctx)
        log (vec (:log gs))]
    (d*/patch-elements! sse (layout/html (render view nil)) {d*/selector "#main .gameview"})
    (d*/patch-elements! sse (layout/html (status/status-bar viewer lobby (some? (:replay game)))))
    (when-let [picked (and sounds (seq (take-while some? (map #(pick-sound options % nil) (new-sounds sfx-id (:sfx gs))))))]
      (d*/execute-script! sse (str "nr.sounds.play(" (json/generate-string picked) ", " (/ (double sounds-volume) 100) ")")))
    (cond
      (or (nil? log-count) (< (count log) log-count))
      (d*/patch-elements! sse (layout/html (log-messages ctx log)) {d*/selector "#log-messages" d*/patch-mode d*/pm-replace})
      (< log-count (count log))
      (d*/patch-elements! sse (layout/html [:<> (log-entries ctx (subvec log log-count))]) {d*/selector "#log-messages" d*/patch-mode d*/pm-append}))
    (when (and replay (not= notes-at (:notes-at replay)))
      (d*/patch-signals! sse (json/generate-string {:_notesTurn (get-in replay [:notes :turn])
                                                    :_notesClick (get-in replay [:notes :click])})))
    (let [toasts (get-in gs [(:side gs) :toast])]
      (doseq [t toasts :when (not (contains? toast-ids (:id t)))]
        (d*/patch-elements! sse (layout/html (game-toast t)) {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))
      {:log-count (count log)
       :sfx-id (or (:sfx-current-id gs) sfx-id)
       :notes-at (:notes-at replay)
       :toast-ids (set (map :id toasts))})))

(defn- live-game
  "The user's game, not a replay."
  [user]
  (let [game (user-game user)]
    (when (:lobby game) game)))

(defn- action!
  "Runs a game command through the websocket's handler, which only takes it from a player."
  [{:keys [username] :as user} command args]
  (when-let [{:keys [lobby]} (live-game user)]
    (ws/event-msg-handler {:id :game/action :uid username :ring-req {:user user}
                           :?data {:gameid (:gameid lobby) :command command :args args}})))

(defn- send-stream!
  "Sends the stream its board. Locked, since pushes and the stream's open run on different threads,
  and a lost update to the log count would lose log lines."
  [username sse game states]
  (locking sse
    (when-let [{:keys [viewer] :as stream} (get-in @streams [username sse])]
      (let [sent (in-language viewer (send-board! sse viewer game states stream))]
        (swap! streams #(cond-> % (get-in % [username sse]) (update-in [username sse] merge sent)))
        ;; The game drops a toast the player saw, as the SPA's ack-toast does.
        (doseq [id (remove (set (:toast-ids stream)) (:toast-ids sent))]
          (action! viewer "toast" {:id id}))))))

(defn- push-user!
  "Sends the user's streams their replay's board."
  [username]
  (doseq [[sse {:keys [viewer]}] (get @streams username)
          :let [game (user-game viewer)]
          :when (:replay game)]
    (send-stream! username sse game nil)))

(defn- resend-log!
  "Makes the user's streams send the whole log with their next board, as options change how it
  renders."
  [username]
  (doseq [sse (keys (get @streams username))]
    (locking sse
      (swap! streams #(cond-> % (get-in % [username sse]) (assoc-in [username sse :log-count] nil))))))

(defn- push-to!
  "Sends the lobby's MPA viewers in uids their new board."
  [{:keys [state]} uids]
  (try
    (let [subscribed (select-keys @streams uids)]
      (when (and (seq subscribed) state @state)
        (let [states (diffs/public-states state)]
          (doseq [[username sses] subscribed
                  [sse {:keys [viewer]}] sses
                  :let [game (user-game viewer)]
                  :when game]
            (send-stream! username sse game states)))))
    (catch Exception e
      (timbre/error e "next game push failed"))))

(defn push!
  "Sends every MPA viewer in the lobby their new board. Called after each game update."
  [{:keys [players spectators] :as lobby}]
  (push-to! lobby (keep :uid (concat players spectators))))

(def ^:private leave-after-ms 60000)

(defonce ^:private gone (atom {}))

(defn streaming?
  "Whether the user has their game open in an MPA page."
  [username]
  (boolean (seq (get @streams username))))

(defn- leave-later!
  "Leaves the user's game as the websocket's close does, unless they have a stream or the websocket
  again in leave-after-ms. Without a stream, their replay ends too."
  [request username]
  (let [token (Object.)]
    (swap! gone assoc username token)
    (async/go
      (async/<! (async/timeout leave-after-ms))
      (when (and (identical? token (get @gone username))
                 (not (streaming? username)))
        (replay/end! username)
        (when-not (contains? (set (ws/connected-uids)) username)
          (swap! gone dissoc username)
          (ws/event-msg-handler {:id :chsk/uidport-close :uid username :ring-req request}))))))

(swap! ws/stream-uids assoc ::streams #(keys @streams))

(swap! ws/on-send assoc ::streams
       (fn [uid event]
         (try
           (next-lobby/on-send! (get @streams uid) event)
           (catch Exception e
             (timbre/error e "next game send failed")))))

(defn stream-handler
  "A long-lived SSE stream of the user's board."
  [{viewer :user :as request}]
  (layout/sse-response
    request
    {hk-gen/on-open (fn [sse]
                      (swap! gone dissoc (:username viewer))
                      (swap! streams assoc-in [(:username viewer) sse] {:viewer viewer})
                      (when-let [{:keys [lobby] :as game} (user-game viewer)]
                        (let [send #(try
                                      (send-stream! (:username viewer) sse game (some-> (:state lobby) diffs/public-states))
                                      (catch Exception e
                                        (timbre/error e "next game stream open failed")))]
                          (if lobby
                            (lobby/game-thread lobby (send))
                            (send)))))
     hk-gen/on-close (fn [sse _]
                       (swap! streams (fn [s]
                                        (let [s (update s (:username viewer) dissoc sse)]
                                          (cond-> s (empty? (get s (:username viewer))) (dissoc (:username viewer))))))
                       (when-not (streaming? (:username viewer))
                         (leave-later! request (:username viewer))))}))

(defn action-handler
  "A game command, as EDN in a, see post-action."
  [{{:keys [username] :as user} :user :as request}]
  (let [{:keys [command args]} (ds/data request)]
    (when-let [{:keys [lobby]} (and (= "start-turn" command) (live-game user))]
      (update-page-state! username (:gameid lobby) assoc :start-shown true))
    (when (string? command)
      (action! user command args)))
  {:status 204})

(defn- push-later!
  "Sends username their new board after a change to their page only. From the game thread, so it
  lands after the pushes of commands already sent."
  [lobby username]
  (lobby/game-thread lobby (push-to! lobby [username])))

(defn- find-card
  "The card in the game state gs from its keys, see card-for-click."
  [gs clicked]
  (some-> (get-card (atom gs) clicked)
          (merge (select-keys clicked [:ghost :flashback-fake-in-hand]))))

(defn card-handler
  "A click on a card, as its keys from card-for-click. It's found in the game the user sees, and
  card-menus/card-click decides what it does, as in the SPA."
  [{user :user :as request}]
  (when-let [{:keys [lobby] :as game} (live-game user)]
    (let [{:keys [card shift]} (ds/data request)
          gs (viewer-gs user game (diffs/public-states (:state lobby)))
          card (find-card gs card)]
      (when (and card (not= :spectator (:side gs)))
        (let [{:keys [username]} user
              gameid (:gameid lobby)
              {:keys [menu commands]} (card-menus/card-click gs (menu-of username gameid) card (true? shift))]
          (set-menu! username gameid menu)
          (if (seq commands)
            (doseq [[command args] commands]
              (action! user command args))
            (push-later! lobby username))))))
  {:status 204})

(defn menu-handler
  "A change to the open card menu, and a command to send, see post-menu."
  [{{:keys [username] :as user} :user :as request}]
  (when-let [{:keys [lobby]} (live-game user)]
    (when (lobby/player? username lobby)
      (let [{:keys [command args keep toggle]} (ds/data request)
            gameid (:gameid lobby)
            menu (menu-of username gameid)]
        (set-menu! username gameid (cond
                                     (and toggle (= toggle (:source menu))) (card-menus/close-menu menu)
                                     toggle (card-menus/open-menu menu toggle nil)
                                     keep (assoc menu :keep-menu-open keep)
                                     :else (card-menus/close-menu menu)))
        (if (string? command)
          (action! user command args)
          (push-later! lobby username)))))
  {:status 204})

(def ^:private status-events
  {:concede :game/concede :leave-game :game/leave :mute-spectators :game/mute-spectators})

(defn status-handler
  "A top bar button's :event, through the websocket's handler. Leaving then goes to /next/play.
  Leaving a replay ends it."
  [{{:keys [username] :as user} :user :as request}]
  (let [id (status-events (:event (ds/data request)))
        {:keys [lobby replay]} (user-game user)]
    (when (and replay (= :game/leave id))
      (replay/end! username))
    (when (and id lobby)
      (let [ret (ws/event-msg-handler {:id id :uid username :ring-req (select-keys request [:user :system/db])
                                       :?data {:gameid (:gameid lobby)}})]
        (when (future? ret) @ret)))
    (if (= :game/leave id)
      (layout/sse-once request #(d*/redirect! % "/next/play"))
      {:status 204})))

(defn- completions-after
  "The viewer's chat completions after the page change, as the SPA's log-input sets them."
  [{:keys [completions]} {:keys [complete completion-menu clear-completions]} side chat-messages]
  (cond
    clear-completions nil
    (string? complete) (try (input-completions complete @cards/all-cards side)
                            ;; a spectator's card completions throw, as in the SPA, which then shows none
                            (catch IllegalArgumentException _ nil))
    completion-menu (when-not (= completion-menu (:source completions))
                      {:source completion-menu
                       :completions (case completion-menu
                                      :commands (command-completions "/")
                                      :chat-messages (message-completions chat-messages))})
    :else completions))

(defn page-handler
  "A change to the user's page state, and a command to send, see post-page. :save-options saves the
  options the viewer sees as theirs, as the SPA's settings tab does."
  [{{:keys [username] :as user} :user :as request}]
  (if-let [{:keys [lobby state-key replay]} (user-game user)]
    (let [{:keys [open close toggle command args] :as change} (ds/data request)
          toggle-in (fn [ids id] (if (contains? ids id) (disj ids id) (conj ids id)))
          side (case state-key :corp-state :corp :runner-state :runner :spectator)
          gameid (if replay (:gameid replay) (:gameid lobby))
          states (update-page-state! username gameid
                                   (fn [state]
                                     (-> state
                                         (assoc :completions (completions-after state change side
                                                                                (:chat-messages (viewer-options user state))))
                                         (cond-> (and lobby (contains? change :title-complete))
                                           (assoc :title-completions
                                                  (let [{:keys [eid choices]} (get-in @(:state lobby) [side :prompt-state])
                                                        value (:title-complete change)]
                                                    {:eid (:eid eid)
                                                     :completions (when-not (str/blank? value)
                                                                    (mapv #(hash-map :display-text %)
                                                                          (find-matches (:autocomplete choices) value)))})))
                                         (merge (select-keys change [:start-shown :op-quote? :win-shown :display-decklists :tab :stats-tab :icon-hovered :button-card]))
                                         (cond-> (:hand-sort change)
                                           (update-in [:hand-ordering (:hand-sort change)] #(case % :title :type :type :natural :title)))
                                         (update :options merge (settings/filter-valid-settings (:options change)))
                                         (update :popups #(cond-> (into (apply disj (set %) close) open)
                                                            toggle (toggle-in toggle))))))]
      (when (seq (dissoc (:options change) :log-width :log-top))
        (resend-log! username))
      (cond
        replay (push-user! username)
        (string? command) (action! user command args)
        :else (push-later! lobby username))
      (cond-> {:status 204}
        (:save-options change)
        (assoc :cookies (let [options (viewer-options user (page-state states username gameid))]
                          (auth/update-profile-handler (assoc (select-keys request [:user :system/db]) :body options))
                          (account/device-cookie request options)))))
    {:status 204}))

(def ^:private cards-and-flips
  "The SPA's :all-cards-and-flips: the cards as /data/cards sends them, and their flip sides."
  (memoize (fn [all-cards]
             (let [all-cards (update-vals all-cards #(assoc % :implementation (card-implemented %)))]
               (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn zoom-handler
  "The zoomed card, as the SPA's zoom-channel gets it: the card with keys :card in the game the user
  sees, merged into the card titled :title, or only that card. An :img-side of false shows it as
  the other one of image and text than the :card-zoom option."
  [{user :user :as request}]
  (if-let [{:keys [lobby] :as game} (user-game user)]
    (let [{:keys [ctx gs]} (game-view user game (some-> (:state lobby) diffs/public-states))
          all-cards (cards-and-flips @cards/all-cards)
          {:keys [title img-side] :as data} (ds/data request)
          card (some->> (:card data) (find-card gs))
          card (if card
                 (merge (get all-cards (or (:title card) (:printed-title card))) card)
                 (get all-cards title))
          img-side? (not (false? img-side))
          {:keys [options]} ctx
          zoom-ctx (assoc ctx
                          :all-cards @cards/all-cards
                          :on (fn [element & _]
                                (case element
                                  :zoom-flip {:data-on:click (str "@zoom(" (ds/template (assoc (select-keys data [:card :title]) :img-side (not img-side?))) ")")}
                                  :zoom-unpin {:data-on:click zoom-clear}
                                  :zoom-img nil
                                  (*missing* element))))]
      (layout/sse-once
        request
        (fn [sse]
          (when card
            (d*/patch-elements! sse (layout/html [:<> (card-zoom-display zoom-ctx card {:img-side? img-side?
                                                                                        :zoom-type (:card-zoom options)
                                                                                        :pin? (:pin-zoom options)})])
                                {d*/selector ".card-zoom" d*/patch-mode d*/pm-inner})
            (when-let [implementation (card-implementation card (:log-width options))]
              (d*/patch-elements! sse (layout/html implementation) {d*/selector ".card-zoom" d*/patch-mode d*/pm-after}))))))
    {:status 204}))

(defn say-handler
  "Chat, through the websocket's handler: the :msg sent, or the chat input's signal. Closes the
  chat completions, as the SPA's send does."
  [{{:keys [username] :as user} :user {:keys [chat]} :body :as request}]
  (when-let [{:keys [lobby]} (live-game user)]
    (update-page-state! username (:gameid lobby) assoc :completions nil)
    (if-let [message (not-empty (or (:msg (ds/data request)) chat))]
      (ws/event-msg-handler {:id :game/say :uid username :ring-req {:user user}
                             :?data {:gameid (:gameid lobby) :msg message}})
      (push-later! lobby username)))
  {:status 204})

(defn open-replay!
  "Starts the user's replay of :gameid, at the shared position :n and :d, or of the bug report
  :bugid, at its bug :b, as the SPA's load-replay-from-params does. Returns the toast that says why
  not, else nil."
  [{db :system/db user :user {:keys [gameid bugid]} :path-params {:strs [n d b]} :query-params
    :keys [scheme headers]}]
  (let [id (or gameid bugid)
        record (stats/replay-for db (:username user) id)
        [n d b] (map #(some-> % parse-long) [n d b])]
    (if (:error record)
      (layout/toast "error" [tr-span [:lobby_replay-link-error "Replay link invalid."]])
      (do (replay/start! db user record id {:jump-to (cond bugid {:bug (or b 0)}
                                                           (and n d) {:n n :d d})
                                            :origin (str (name scheme) "://" (get headers "host"))})
          nil))))

(defn replay-act-handler
  "A replay :action, see replay/act!."
  [{{:keys [username]} :user :as request}]
  (when-let [session (replay/session username)]
    (replay/act! username session (assoc (ds/data request) :text (get-in request [:body :text])) #(push-user! username))
    (push-user! username))
  {:status 204})

(defn replay-annotations-handler
  "The replay's annotations, as a file to save."
  [{{:keys [username]} :user}]
  (if-let [session (replay/session username)]
    {:status 200
     :headers {"Content-Type" "application/json"
               "Content-Disposition" "attachment; filename=\"Annotations.json\""}
     :body (replay/annotations-json session)}
    {:status 404}))

(defn replay-new-game-handler
  "Leaves the replay for a new game that starts where it is, as the SPA's start-replay-game does."
  [{{:keys [username anonymous]} :user :as request}]
  (when-let [session (and (not anonymous) (replay/session username))]
    (replay/end! username session)
    (let [ret (ws/event-msg-handler {:id :lobby/create :uid username :ring-req (select-keys request [:user :system/db])
                                     :?data {:allow-spectator true
                                             :api-access false
                                             :format "casual"
                                             :gateway-type "Beginner"
                                             :open-decklists false
                                             :password ""
                                             :precon "worlds-2012-a"
                                             :replay-id (:gameid session)
                                             :replay-timestamp (replay/timestamp session)
                                             :room "casual"
                                             :save-replay false
                                             :side "Any Side"
                                             :singleton false
                                             :spectatorhands false
                                             :timer nil
                                             :title "Replay game"}})]
      (when (future? ret) @ret)))
  (layout/sse-once request #(d*/redirect! % "/next/play")))

(defn content
  "The /play page: the user's game, which then follows the game over SSE, else the lobby."
  [{viewer :user :as request}]
  (if-let [game (user-game viewer)]
    [:<>
     (let [states (some-> (get-in game [:lobby :state]) diffs/public-states)
           view (game-view viewer game states)]
       (render view (get-in view [:gs :log])))
     [:div {:data-init "@get('/next/game/stream', {retry: 'always', retryMaxCount: Infinity, openWhenHidden: true})"}]]
    (next-lobby/content (cond-> request (:anonymous viewer) (dissoc :user)))))
