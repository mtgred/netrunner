(ns web.pages.next.board
  "The board as one viewer sees it: their page state, what each element does, and the hiccup.
  web.pages.next.game has the requests that these elements send, and the stream."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [game.core.card :refer [get-card identity?]]
   [game.core.diffs :as diffs]
   [hiccup2.core :as h]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr tr-element tr-span]]
   [jinteki.settings :as settings]
   [jinteki.sounds :refer [pick-sound]]
   [views.gameboard.board :as view]
   [views.gameboard.boxes :refer [decks-box start-box win-box]]
   [views.gameboard.button-pane :refer [button-pane]]
   [views.gameboard.card-menus :as card-menus]
   [views.gameboard.diagrams :refer [run-timing-pane turn-timing-pane]]
   [views.gameboard.log :refer [autosend? command-completions command-menu-button completions find-matches indicate-action input-completions
                                log-messages message-completions message-menu-button show-decklists]]
   [views.gameboard.replay :refer [notes-pane notes-shared-pane replay-panel]]
   [views.gameboard.settings :refer [settings-pane]]
   [views.gameboard.zoom :refer [card-implementation card-zoom-display]]
   [web.data :as data]
   [web.lobby :as lobby]
   [web.pages.next.ds :as ds]
   [web.pages.next.replay :as replay]))

;;; Page state

(def ^:private page-keys
  "The page state that a request can set, see post-page. It can also change a part of :popups, whether
  a popup is open, by popup-key, of :hand-ordering, by side, and of :options, the changes that aren't
  saved."
  [:menu                                                 ; the open card menu, see views.gameboard.card-menus
   :start-shown :op-quote? :display-decklists :win-shown ; see views.gameboard.boxes
   :tab                                                  ; the right pane's
   :stats-tab
   :icon-hovered :button-card                            ; what is under the mouse
   :completing                                           ; what the chat completes: text, :commands or :chat-messages
   :title-typed])                                        ; the :text in the card title prompt, and the prompt's :eid

(defn page-state
  "The page's state in game, see web.pages.next.game/user-game: an atom, see page-keys. The start box
  shows when the page loads before the first turn."
  [request {:keys [gameid lobby]}]
  (let [before-first-turn? (some-> lobby :state deref :turn zero?)]
    (ds/page-state request [:board gameid] {:start-shown (not before-first-turn?)})))

(defn- page-after
  "The page state after change, a map of new values, see page-keys."
  [page change]
  (-> page
      (merge (select-keys change page-keys))
      (update :popups merge (:popups change))
      (update :hand-ordering merge (:hand-ordering change))
      (update :options merge (settings/filter-valid-settings (:options change)))))

(defn change-page!
  "Makes change to the page's state, see page-after."
  [request game change]
  (swap! (page-state request game) page-after change))

(defn viewer-options
  "The viewer's options, with the changes in their page state that aren't saved."
  [viewer page]
  (merge (settings/with-defaults (:options viewer)) (:options page)))

;;; Requests

(defn- post-page
  "JS that changes the viewer's page state, see page-keys, then sends the game :command with its
  :args, if any, by mpa.js's @command: one at a time."
  [{:keys [command args] :as change}]
  (if command
    (str "@command(" (ds/template (cond-> change (:card args) (update-in [:args :card] card-menus/card-for-click))) ")")
    (ds/post "/next/game/page" change)))

(defn- send-command
  "JS that sends a game command, one of game.core.process-actions."
  ([command] (post-page {:command command}))
  ([command args] (post-page {:command command :args args})))

(def ^:private shift-key (ds/js "evt.shiftKey"))

(defn- say
  "JS that says text in the game's chat."
  [text]
  (ds/post "/next/game/say" {:msg text}))

;;; Attributes

(defn- activate
  "Handler attrs for an element that clicks, Enter and Space activate."
  [js]
  {:data-on:click js
   :data-on:keydown "@keyClick()"
   :data-on:keyup "@keyClick()"})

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
  "Attrs that show card in the card zoom while the mouse is on the element, when zoom?. With
  pin-zoom? it stays there."
  [card zoom? pin-zoom?]
  (merge (when zoom? (assoc (zoom-data card) :data-on:mouseenter "@zoomCard()"))
         (when-not pin-zoom? {:data-on:mouseleave zoom-clear})))

(defn- title-zoom-attrs
  "The same for the card titles in an element."
  [pin-zoom?]
  (merge {:data-on:mouseover "@zoomTitle()"}
         (when-not pin-zoom? {:data-on:mouseout "@zoomTitleOut()"})))

(def ^:private default-pane-size
  "The right pane's default size, as the args of mpa.js's @setPaneSize."
  (let [{:keys [log-width log-top]} (settings/defaults)]
    (str log-width ", " log-top)))

;;; What the elements do

(defn player?
  "Whether the viewer who sees gs can send commands: a player, and not in a replay."
  [gs]
  (and (not (:replay gs)) (not= :spectator (:side gs))))

(defn- on-player-fn
  "Handler attrs for the elements that only players get: those that send commands."
  [gs {:keys [popups menu]}]
  (let [eid (get-in gs [(:side gs) :prompt-state :eid])]
    (fn [element & [arg :as args]]
      (case element
        :command (let [[command command-args] args]
                   {:data-on:click (send-command command command-args)})
        ;; The id keeps the focus on it in a menu that stays open.
        :menu-command (let [[command command-args keep-open] args]
                        (assoc (activate (post-page {:menu (when keep-open (assoc menu :keep-menu-open keep-open))
                                                     :command command :args command-args}))
                               :id (str "menu-" command "-" (hash (dissoc command-args :card)))))
        :menu-close {:data-on:click (post-page {:menu nil})}
        :run-menu {:data-on:click (post-page {:menu (when (not= :run-button (:source menu)) {:source :run-button})
                                              :command "generate-runnable-zones"})}
        :run (activate (post-page {:menu nil :command "run" :args {:server arg}}))
        :fire-subroutine (let [[ice i] args]
                           (when (= :corp (:side gs))
                             (activate (post-page {:menu nil :command "subroutine" :args {:card ice :subroutine i}}))))
        ;; When it shows, the button of the last click loses the focus, so that Space ends the turn.
        :end-turn {:data-init "document.querySelector('.button-pane :focus')?.blur()"
                   :data-on:click (post-page {:menu nil :command "end-turn"})}
        :start-turn {:data-on:click (post-page {:start-shown true :command "start-turn"})}
        :indicate-action {:data-on:click (send-command "indicate-action")}
        :deck {:data-on:click (post-page (if (get popups [:deck arg])
                                           {:popups {[:deck arg] false} :command "close-deck"}
                                           {:popups {[:deck-menu arg] (not (get popups [:deck-menu arg]))}}))}
        :deck-shuffle {:data-on:click (post-page {:popups {[:deck-menu arg] false} :command "shuffle"})}
        :deck-show {:data-on:click (post-page {:popups {[:deck arg] true [:deck-menu arg] false} :command "view-deck"})}
        :stat-change (let [[k delta] args]
                       {:data-on:click (send-command "change" {:key k :delta delta})})
        :gameplay-option {:data-on:change (send-command "set-property" {:key arg :value (ds/js "el.checked")})}
        :start-choice (let [[eid uuid] args]
                        {:data-on:click (send-command "choice" {:eid eid :choice {:uuid uuid}})})
        :choice {:data-on:click (send-command "choice" {:eid eid :choice {:uuid arg}})}
        :submit-number {:data-on:click (send-command "choice" {:eid eid :choice (ds/js "parseInt(document.getElementById('credit').value, 10)")})}
        :submit-on-enter {:data-on:keyup (ds/by-key {"Enter" (str "document.querySelector('" arg "').click()")})}
        :select-card {:data-on:click (send-command "select" {:card arg :eid eid :shift-key-held shift-key})}
        :bad-pub {:data-on:click (send-command "bad-pub-choice" {:eid eid :shift-key-held shift-key})}
        :trace-beat {:data-on:click (str "document.getElementById('credit').value = '" arg "'")}
        :say {:data-on:click (say arg)}
        (ds/unhandled :game element)))))

(defn- popup-key
  "The key of popup id in :popups, and whether it's open when that has none. A prompt for a card in a
  discard pile opens it, with a key of its own: closing it is for that prompt."
  [gs pane-side [popup side :as id]]
  (let [{:keys [eid show-discard show-opponent-discard]} (get-in gs [pane-side :prompt-state])]
    (if (and (= :discard popup) (if (= side pane-side) show-discard show-opponent-discard))
      [(conj id eid) true]
      [id false])))

(defn- on-fn
  "Handler attrs for the elements of the shared views. pane-side is the side of the viewer's button
  pane, page their page state, and pin-zoom? their :pin-zoom option."
  [gs pane-side {:keys [popups display-decklists hand-ordering completing] :as page} pin-zoom?]
  (let [player? (player? gs)
        popup (partial popup-key gs pane-side)
        popup-open? #(let [[k default] (popup %)] (get popups k default))
        on-player (on-player-fn gs page)
        ;; A typed / opens the commands too.
        open-menu (if (string? completing) (:source (input-completions completing nil nil)) completing)
        ;; A toggle does something else after a click. By its id it keeps the focus, see focusGuard in mpa.js.
        toggle-completions (fn [menu]
                             {:id (name menu)
                              :data-on:click (str "$_chatHi = -1; " (post-page {:completing (when (not= menu open-menu) menu)}))})]
    (fn [element & [arg :as args]]
      (case element
        :log-messages (merge {:id "log-messages"}
                             (ds/follow "_logPinned")
                             (title-zoom-attrs pin-zoom?))
        (:button-pane :decklist-card) (title-zoom-attrs pin-zoom?)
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
        :card-zoom (card-zoom-attrs arg true pin-zoom?)
        :card-img {:data-preserve-attr "style"
                   :data-init "@cardImg()"}
        :card-icon {:data-on:mouseenter (post-page {:icon-hovered arg})
                    :data-on:mouseleave (post-page {:icon-hovered nil})}
        :card-highlight (when (:cid arg)
                          {:data-on:mouseenter (post-page {:button-card (select-keys arg [:cid])})
                           :data-on:mouseleave (post-page {:button-card nil})})
        :drop-area {:data-on:drop "@dropCard()"
                    :data-on:dragenter "@dropEnter()"
                    :data-on:dragleave "@dropLeave()"
                    :data-on:dragover "@dropOver()"}
        :popup (when (popup-open? arg)
                 {:style {:display "block"}})
        :popup-toggle {:data-on:click (post-page {:popups {(first (popup arg)) (not (popup-open? arg))}})}
        :popup-close (let [[id msg shuffle? deck?] args]
                       {:data-on:click__stop (post-page (merge {:popups {(first (popup id)) false}}
                                                               (cond
                                                                 shuffle? {:command "shuffle" :args {:close "true"}}
                                                                 deck? {:command "close-deck"}
                                                                 msg {:command "system-msg" :args {:msg msg}})))})
        :hand-sort {:data-on:click (post-page {:hand-ordering {arg (case (get hand-ordering arg) :title :type :type :natural :title)}})}
        :stats-tab {:data-on:click (post-page {:stats-tab arg})}
        :start-ident {:data-on:click (post-page {:op-quote? arg})}
        ;; An element. A new card has a new id, so it turns over too.
        :start-card-flip [:template {:id (str "flip-" (get-in gs [(:side gs) :hand arg :cid]))
                                     :data-init (str "@flipCard(" (+ 1000 (* 300 arg)) ")")}]
        :close-start-box {:data-on:click (post-page {:start-shown true})}
        :close-win-box {:data-on:click (post-page {:win-shown true})}
        :show-decklists {:id "show-decklists"
                         :data-on:click (post-page {:display-decklists (not display-decklists)})}
        :command-menu (toggle-completions :commands)
        :message-menu (toggle-completions :chat-messages)
        :completions {:data-on:mouseleave "$_chatHi = -1"}
        :completion-match (let [[i {:keys [completion-text message]}] args]
                            {:data-class:highlight (str "$_chatHi === " i)
                             :data-completion completion-text
                             :data-message message
                             :data-autosend (when (autosend? completion-text) "")})
        :completion {:data-on:mouseover (str "$_chatHi = " arg)
                     :data-on:click "@completionPick()"}
        :set-option (let [[k from] args]
                      {:data-on:change (str (when (= :pin-zoom k) (str "if (!el.checked) " zoom-clear "; "))
                                            (post-page {:options {k (case from
                                                                      :checked (ds/js "el.checked")
                                                                      :value (ds/js "el.value")
                                                                      :high-res (ds/js "el.checked ? 'high' : 'default'"))}})
                                            (when (#{:card-zoom :pin-zoom :pin-base-art} k) ".then(() => @zoomAgain())"))})
        :save-options {:data-on:click (ds/post "/next/game/save-options")}
        :reset-pane-size {:data-on:click (str "@setPaneSize(" default-pane-size ")")}
        ;; Runs for others too, to report an element without a case.
        (let [attrs (apply on-player element args)]
          (when player? attrs))))))

(defn- card-title-prompt
  "The prompt that asks for a card title. What is typed is page state, and the highlighted completion
  is the $_titleHi signal."
  [gs {:keys [title-typed]}]
  (let [eid (get-in gs [(:side gs) :prompt-state :eid])
        submit (when (player? gs)
                 (send-command "choice" {:eid eid :choice (ds/js "document.getElementById('card-title').value")}))
        ctx {:on (fn [element & [i {:keys [display-text]}]]
                   (case element
                     :completions {:data-on:mouseleave "$_titleHi = -1"}
                     :completion-match {:data-class:highlight (str "$_titleHi === " i)
                                        :data-completion display-text}
                     :completion {:data-on:mouseover (str "$_titleHi = " i)
                                  :data-on:click "@titlePick()"}
                     (ds/unhandled :game element)))}]
    (fn [{:keys [autocomplete]}]
      [:div {:data-signals {:_titleHi -1}}
       [:div.card-title-select
        [:input#card-title {:placeholder "Enter a card title"
                            :autocomplete "off"
                            :data-init "el.focus()"
                            :data-on:input (str "$_titleHi = -1; " (post-page {:title-typed {:eid eid :text (ds/js "el.value")}}))
                            :data-on:keydown "@titleKeys()"}]
        (when (and (= eid (:eid title-typed)) (not (str/blank? (:text title-typed))))
          (completions ctx (map #(hash-map :display-text %) (find-matches autocomplete (:text title-typed))) nil))]
       [:button#card-submit (when submit {:data-on:click submit})
        [tr-span [:game_ok "OK"]]]])))

;;; What the views read

(defn- log-time
  "The timestamp of a log line, which the browser shows in its time zone. A replay has it as text."
  [timestamp]
  (when timestamp
    [:span {:data-text (str "@logTime(" (inst-ms (cond-> timestamp (string? timestamp) java.time.Instant/parse)) ")")}]))

(defn- board-ctx
  "The ctx of the views in views.gameboard, whose ns docstrings say what they read from it. Calls
  close-menu! for an open card menu that has expired."
  [viewer gs pane-side {:keys [menu] :as page} close-menu!]
  (let [spectator? (= :spectator (:side gs))
        options (viewer-options viewer page)]
    {:side (:side gs)
     :not-spectator? (not spectator?)
     :spectator-view-hidden? (boolean (and (get-in gs [:options :spectatorhands]) spectator?))
     :prompt-states {:corp (get-in gs [:corp :prompt-state]) :runner (get-in gs [:runner :prompt-state])}
     :encounter-ice (get-in gs [:encounters :ice])
     :button-card (:button-card page)
     ;; Not nil, which is the :cid of a hidden card.
     :icon-hovered (or (:icon-hovered page) {})
     :options options
     :users {:corp (get-in gs [:corp :user]) :runner (get-in gs [:runner :user])}
     :on (on-fn gs pane-side page (:pin-zoom options))
     :card-menus (fn [ctx card]
                   (when (= (:cid card) (:source menu))
                     (if (card-menus/menu-expired? gs menu card)
                       (do (close-menu!) nil)
                       [card-menus/card-menu ctx gs menu card])))
     :menu-source (:source menu)
     :card-title-prompt (card-title-prompt gs page)
     :card-patterns (data/card-patterns)
     :log-time log-time
     :start-shown (:start-shown page)
     :op-quote? (:op-quote? page)
     :flip-start-cards? true
     :display-decklists (:display-decklists page)
     :win-shown (:win-shown page)
     :hand-ordering (:hand-ordering page {})
     :stats-tab (:stats-tab page :stats)
     :viewer-id (:_id viewer)}))

(defn- replay-board-data
  [viewer page {session :replay}]
  (let [{:keys [gs side] :as replay} (replay/view session)
        pane-side (when (not= :spectator side) side)
        ;; Its cards have no menus.
        ctx (board-ctx viewer gs pane-side page (constantly nil))]
    {:ctx (assoc ctx
                 :on (replay/on-fn (:on ctx) replay)
                 :notes (:notes replay)
                 :local-date (fn [ms] [:span {:data-text (str "new Date(" ms ").toLocaleDateString()")}])
                 :replay? true
                 :replay-side side
                 :local-replay? true
                 :viewer-id (get-in gs [side :user :_id]))
     :page page
     :gs gs
     :me-side (or pane-side :corp)
     :pane-side pane-side
     :replay replay}))

(defn- game-board-data
  [viewer page {:keys [lobby state-key side me-side pane-side]} close-menu!]
  (let [gs (assoc (get (diffs/public-states (:state lobby)) state-key) :side side)]
    {:ctx (board-ctx viewer gs pane-side page close-menu!)
     :page page
     :gs gs
     :lobby lobby
     :me-side me-side
     :pane-side pane-side}))

(defn board-data
  "What the request's page draws the board of game from, see web.pages.next.game/user-game. For a
  replay, :replay is what replay/view gives."
  [{viewer :user :as request} game]
  (let [page @(page-state request game)]
    (if (:replay game)
      (replay-board-data viewer page game)
      (game-board-data viewer page game #(change-page! request game {:menu nil})))))

;;; The right pane

(defn- chat-completions
  "What the chat input completes completing with. Only players get card titles."
  [{:keys [options side not-spectator?]} completing]
  (case completing
    nil nil
    :commands (command-completions "/")
    :chat-messages (message-completions (:chat-messages options))
    (:completions (input-completions completing (when not-spectator? @cards/all-cards) side))))

(defn- chat-input
  "The chat input, its buttons and its completions. The highlighted completion is the $_chatHi
  signal."
  [{:keys [not-spectator?] :as ctx} lobby page]
  [:div.log-text-input {:data-signals {:_chatHi -1}}
   [:div.form-container
    [:form {:data-on:submit__prevent (str "if ($_chat) $_logPinned = true; " (say (ds/js "$_chat")) "; $_chat = ''")}
     [:input#log-text-input {:autocomplete "off"
                             :data-i18n-key :chat_placeholder
                             :placeholder (tr [:chat_placeholder "Say something..."])
                             :type "text"
                             :data-bind "_chat"
                             :data-on:keydown "@completionKeys()"
                             ;; Only a command has completions, and the text after one closes them.
                             :data-on:input (str "$_chatHi = -1; "
                                                 "if (el.value.startsWith('/') || el.command || document.querySelector('.log-text-input .command-matches-container')) "
                                                 (post-page {:completing (ds/js "el.value")})
                                                 "; el.command = el.value.startsWith('/')")}]]]
   [:div.log-actions
    (command-menu-button ctx not-spectator?)
    (message-menu-button ctx not-spectator?)
    (indicate-action ctx not-spectator?)]
   (show-decklists ctx (:open-decklists lobby))
   (completions ctx (chat-completions ctx (:completing page)) nil)])

(defn- log-tab
  [{:keys [not-spectator?] :as ctx} {:keys [gs lobby page]}]
  [:div.log
   [:div.log-scroll-to-bottom-wrapper
    (log-messages ctx (:log gs))
    [:button.log-scroll-to-bottom {:style {:display "none"}
                                   :data-show "!$_logPinned"
                                   :data-on:click "$_logPinned = true"
                                   :title "Scroll to bottom"
                                   :aria-label "Scroll to bottom"}
     "↓"]]
   (when (or not-spectator? (not (:mutespectators lobby)))
     (chat-input ctx lobby page))])

(defn- tabs
  "The right pane's tabs, each its id, label and content, an element without attributes."
  [{:keys [ctx gs replay] :as board}]
  (concat [[:log [:log_game-log "Game Log"] (log-tab ctx board)]
           [:settings [:log_settings "Settings"] (settings-pane ctx)]]
          (if replay
            [[:notes [:log_annotating "Annotating"] (notes-pane ctx (get-in replay [:notes :type]))]
             [:notes-shared [:log_shared "Shared Annotations"] (notes-shared-pane ctx (= "local-replay" (:gameid gs)) (get-in replay [:status :remote-annotations]))]]
            [[:run-timing [:log_run-timing "Run Timing"] ((run-timing-pane))]
             [:turn-timing [:log_turn-timing "Turn Timing"] ((turn-timing-pane))]])))

(defn- resize-handle
  "The handle that resizes the right pane in dir, :w, :n or :nw. Dragging shows the runner-id card in
  the card zoom, and a double press resets the size."
  [dir runner-id]
  [:div (merge {:class ["resize-handle" (str "resize-handle-" (name dir))]
                :data-on:pointerdown (str "@paneDown(" default-pane-size ")")
                :data-on:pointermove (str "@paneMove('" (name dir) "')")
                :data-on:pointerup "@paneUp()"
                :data-on:pointercancel "@paneCancel()"}
               (when runner-id (zoom-data runner-id)))])

(defn- right-pane
  "The card zoom and the tabs, which gameboard.styl sizes by the two CSS variables. Every tab is in
  the page, so that the log keeps its place, and the one in the viewer's page state shows."
  [{:keys [ctx page gs] :as board}]
  (let [{:keys [log-width log-top]} (:options ctx)
        selected (:tab page :log)
        tabs (tabs board)]
    [:div.right-pane {:style {:--log-width (str log-width "px") :--log-top (str log-top "px")}}
     [:div.card-zoom {:data-ignore-morph ""}]
     [:div.content-pane
      (for [dir [:w :n :nw]]
        (resize-handle dir (get-in gs [:runner :identity])))
      [:div.panel.panel-top.blue-shade.selector
       (for [[id label] tabs]
         [:a {:data-on:click (post-page {:tab id})} [tr-span label]])]
      [:div.panel.blue-shade.panel-bottom.content
       (for [[id _ [tag & body]] tabs]
         (into [tag (when (not= id selected) {:style {:display "none"}})] body))]]
     (when (:menu-source ctx)
       [:div {:data-on:click__window (str "evt.target.closest('.menu-container') || " (post-page {:menu nil}))}])]))

;;; Keys

(defn- space-command
  "What Space does now: continues the run, takes a credit, or starts or ends the turn or its first
  phase. nil for nothing."
  [{:keys [side run encounters active-player end-turn] :as gs}]
  (let [{:keys [click prompt-state]} (get gs side)
        phase-12 (or (:runner-phase-12 gs) (:corp-phase-12 gs))]
    (cond
      (or run encounters) (when (and (or (not prompt-state) (= :run (:prompt-type prompt-state)))
                                     (not= side (or (:no-action run) (:no-action encounters))))
                            (send-command "continue"))
      prompt-state nil
      (pos? click) (send-command "credit")
      (and (= active-player side) (not phase-12) (zero? click) (not end-turn)) (post-page {:menu nil :command "end-turn"})
      (and (= active-player side) phase-12) (send-command "end-phase-12")
      (and (not= active-player side) end-turn) (send-command "start-turn"))))

(def ^:private number-keys
  (into {} (for [n (range 10)] [(str n) "@numberKey()"])))

(defn- key-handlers
  "What the keys do on the board. menu? is whether a card menu is open. A command goes when its key
  is up, so that a held key sends one."
  [gs menu? replay?]
  (let [focus-chat "document.getElementById('log-text-input')?.focus()"]
    [:div {:data-on:keydown__window
           (ds/by-key (merge number-keys
                             {"Escape" (str "document.activeElement.blur(); " (when menu? (post-page {:menu nil})))
                              "Enter" (str "evt.preventDefault(); " focus-chat)
                              "/" (str "$_chat = ''; " focus-chat)}
                             (when replay? replay/key-handlers)))
           :data-on:keyup__window
           (ds/by-key (merge number-keys
                             {"Alt" "evt.preventDefault()"}
                             (when (player? gs)
                               {" " (space-command gs)})))}]))

;;; The timer

(defn- local-time
  "A translated span with the instant t as its :timestamp, shown as the browser's local time."
  [resource t]
  (update (tr-element :span.float-center resource {:timestamp (str t)}) 1 assoc
          :data-ignore-morph ""
          :data-init "@localTime()"))

(defn- game-timer
  "The time left of a timer of minutes, or without one the time since start-date, ticking in the
  browser. A click hides or shows it."
  [start-date minutes]
  (let [start (inst-ms start-date)
        times (if minutes {:end (+ start (* minutes 60000))} {:start start})
        toggle {:data-on:click "$_timerHidden = !$_timerHidden"}]
    [:<>
     [:span.pm (assoc toggle :data-text "$_timerHidden ? '+' : '-'") "-"]
     [:span (assoc toggle :data-show "!$_timerHidden")
      [:span.float-center.timer {:data-ignore-morph ""
                                 :data-on-interval__duration.1s.leading (str "@timerTick(" (json/generate-string times) ")")}
       [:span] [tr-span [:game_minutes "m:"]]
       [:span] [tr-span (if minutes [:game_seconds-remaining "s remaining"] [:game_seconds "s"])]]]]))

(defn- timestamp
  "The time box: the end of the round in a tournament round, else the game's start and timer."
  [gs {:keys [excluded? time-extension] :as lobby}]
  (let [round-end (when-not excluded? (lobby/maybe-round-end-time lobby))
        extension (or time-extension 0)]
    (if round-end
      (let [end-ms (+ (inst-ms round-end) (* 60000 extension))]
        [:div.panel.blue-shade.timestamp
         (assoc-in (local-time [:game_round-end "Round end"] (java.time.Instant/ofEpochMilli end-ms)) [1 :id] (str "round-end-" end-ms))
         (when (pos? extension)
           [tr-element :span.float-center
            [:game_round-extension (str "(includes " extension "m time extension)")]
            {:extension extension}])])
      [:div.panel.blue-shade.timestamp
       (local-time [:game_game-start "Game start"] (:start-date gs))
       (game-timer (:start-date gs) (get-in gs [:options :timer]))])))

;;; Toasts and sounds

(def ^:private report-url
  "GitHub's form for a new issue, to report a game error."
  (str "https://github.com/mtgred/netrunner/issues/new?body="
       (str/replace (java.net.URLEncoder/encode "Please describe the circumstances of your error here.\n\n\nStack Trace:\n```clojure\n\n```" "UTF-8")
                    "+" "%20")))

(defn- game-toast
  "The args of ds/toast for a toast of the game state."
  [{:keys [msg type options]}]
  (let [msg (if (vector? msg) [tr-span msg] (h/raw msg))]
    (if (= "exception" type)
      ["error" [:div msg [:br]
                [:a.button {:type "button" :href report-url :target "_blank" :class "reportbtn"
                            :style {:margin-top "5px"}}
                 [tr-span [:game_report-on-github "Report on Github"]]]]
       options]
      [type msg options])))

(defn- game-toasts
  "The toasts the game has for the viewer. One shows when it comes into the page, by mpa.js's
  @toastFrom, and tells the game, which then drops it. Not by send-command, which sends nothing while
  another command runs."
  [gs]
  (for [{:keys [id] :as t} (get-in gs [(:side gs) :toast])]
    [:template {:id (str "game-toast-" id) :data-init (str "@toastFrom(); " (ds/post "/next/game/page" {:command "toast" :args {:id id}}))}
     (apply ds/toast (game-toast t))]))

(defn- game-sounds
  "Plays the sounds of the update that made the state, when it comes into an open page. An update
  with sounds gives it a new id. As in the SPA, a sound that the viewer's options have none for stops
  the ones after it."
  [{:keys [sounds sounds-volume] :as options} {:keys [sfx-new sfx-current-id]}]
  (when-let [picked (and sounds (seq (take-while some? (map #(pick-sound options % nil) sfx-new))))]
    [:div {:id (str "sfx-" sfx-current-id) :data-init (str "@isNew() && " (ds/play-sounds picked sounds-volume))}]))

(defn- last-played
  "Zooms the card that was last played or rezzed, when it comes into an open page."
  [{:keys [zoom-last-played-or-rezzed]} {{:keys [card eid]} :last-played-or-rezzed}]
  (when (and card zoom-last-played-or-rezzed)
    [:div {:id (str "last-played-" eid)
           :data-init (str "@isNew() && @zoom(" (ds/template {:title (or (:title card) (:printed-title card))}) ")")}]))

;;; The board

(defn- cursor
  "The mouse's cursor: a crosshair while the viewer's prompt asks for cards."
  [gs pane-side]
  [:style (str "body { cursor: "
               (if (= :select (get-in gs [pane-side :prompt-state :prompt-type]))
                 "url(/img/gold_crosshair.png) 12 12, crosshair"
                 "default")
               " }")])

(defn render
  "The hiccup of what board-data gives."
  [{:keys [ctx gs lobby me-side pane-side replay] :as board}]
  (view/board ctx gs me-side
              {:overlays [:<>
                          [start-box ctx gs me-side]
                          [decks-box ctx gs (:precon lobby)]
                          [win-box ctx gs]
                          (key-handlers gs (boolean (:menu-source ctx)) (some? replay))
                          (when replay (replay/autoplay-timer replay))
                          (game-toasts gs)
                          (game-sounds (:options ctx) gs)
                          (when-not replay (last-played (:options ctx) gs))
                          (cursor gs pane-side)]
               :right-pane (right-pane board)
               :timestamp (when-not replay (timestamp gs lobby))
               :button-pane (when pane-side
                              [button-pane ctx gs pane-side])
               :bottom (when replay
                         [:div.bottompane
                          (replay-panel ctx (:timeline replay) (:status replay)
                                        {:link (:link replay) :show-link? (get-in replay [:status :show-link?])})])}))

;;; The card zoom

(defn find-card
  "The card in the game state gs from its keys, see card-for-click."
  [gs clicked]
  (some-> (get-card (atom gs) clicked)
          (merge (select-keys clicked [:ghost :flashback-fake-in-hand]))))

(defn zoomed-card
  "The hiccup of the zoomed card, and of what its implementation lacks. It's the card with keys :card
  in the game that the viewer sees, else the one titled :title, or nil. :img-side false shows it as
  text to a viewer whose :card-zoom option is image, and the other way around."
  [{:keys [ctx gs]} {:keys [card title img-side] :as data}]
  (let [all-cards (data/cards-and-flips)
        found (some->> card (find-card gs))
        found (if found
                (merge (get all-cards (or (:title found) (:printed-title found))) found)
                (get all-cards title))
        img-side? (not (false? img-side))
        {:keys [options]} ctx
        flip (ds/template (assoc (select-keys data [:card :title]) :img-side (not img-side?)))
        ctx (assoc ctx
                   :all-cards @cards/all-cards
                   :on (fn [element & _]
                         (case element
                           :zoom-flip {:data-on:click (str "@zoom(" flip ")")}
                           :zoom-unpin {:data-on:click zoom-clear}
                           :zoom-img nil
                           (ds/unhandled :game element))))]
    (when found
      [:<>
       (card-zoom-display ctx found {:img-side? img-side?
                                     :zoom-type (:card-zoom options)
                                     :pin? (:pin-zoom options)})
       (card-implementation found "100%")])))
