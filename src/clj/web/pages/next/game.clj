(ns web.pages.next.game
  "The game board. Each viewer's board is rendered from their side's public state, and an SSE stream
  morphs it after every game update. The log is left out of the morph: new lines are appended.
  Commands go to the websocket's handlers through POSTs. Each viewer's page state, like their open
  card menu, is kept here.
  An open stream keeps the user in the game, as the websocket does: they leave when neither is
  back within leave-after-ms."
  (:require
   [clojure.core.async :as async]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [game.core.card :refer [get-card identity?]]
   [game.core.diffs :as diffs]
   [game.core.initializing :refer [card-implemented]]
   [hiccup2.core :as h]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr tr-element tr-span]]
   [jinteki.settings :as settings]
   [jinteki.sounds :refer [new-sounds pick-sound]]
   [jinteki.utils :refer [str->int]]
   [ring.util.codec :refer [url-encode]]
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
   [views.gameboard.log :refer [autosend? command-completions command-menu-button completions find-matches indicate-action input-completions
                                log-entries log-messages message-completions message-menu-button show-decklists]]
   [views.status-bar :refer [game-count in-game-buttons spectator-list zoom-controls]]
   [views.utils :as utils]
   [web.app-state :as app-state]
   [web.auth :as auth]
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

(defn- post-action
  "JS that sends a game command, like the SPA's send-command. Args go as EDN so keywords survive.
  With shift?, the event's shift key goes as :shift-key-held."
  ([command args] (post-action command args false))
  ([command args shift?]
   (let [args (cond-> args (:card args) (update :card command-card))]
     (str "@post('/next/game/action?" (when shift? "shift=' + evt.shiftKey + '&")
          "a=" (url-encode (pr-str {:command command :args args})) "', " csrf ")"))))

(defn- post-choice
  "JS that answers the prompt with the value of the value-js expression, a number unless text?."
  [eid value-js text?]
  (str "@post('/next/game/choice?eid=" (url-encode (pr-str eid)) (when text? "&text=true")
       "&v=' + encodeURIComponent(" value-js "), " csrf ")"))

(defn- post-menu
  "JS that changes the open card menu, then sends command, if any. The menu closes, unless keep,
  the condition that keeps it open, or toggle, a menu source to open or close."
  [{:keys [args] :as change}]
  (let [change (cond-> change (:card args) (update-in [:args :card] command-card))]
    (str "@post('/next/game/menu" (when change (str "?a=" (url-encode (pr-str change)))) "', " csrf ")")))

(defn- post-page
  "JS that changes the viewer's page state, then sends command, if any. change has the box keys to
  set, and popups to :open, :close and :toggle."
  [change]
  (str "@post('/next/game/page?a=" (url-encode (pr-str change)) "', " csrf ")"))

(defn- post-option
  "JS that sets the option k in the viewer's page state from the input's checked or value, as the
  shared settings tab's :set-option."
  [k from]
  (str "@post('/next/game/page?a=' + encodeURIComponent('{:options {" k " ' + "
       (case from
         :checked "el.checked"
         :value "JSON.stringify(el.value)"
         :high-res "(el.checked ? '\"high\"' : '\"default\"')")
       " + '}}'), " csrf ")"))

(defn- close-popup
  "The SPA's close-popup: the command that goes with closing it."
  [id msg shuffle? deck?]
  (merge {:close [id]}
         (cond
           shuffle? {:command "shuffle" :args {:close "true"}}
           deck? {:command "close-deck"}
           msg {:command "system-msg" :args {:msg msg}})))

(def ^:private zoom-el "document.querySelector('.card-zoom')")

(defn- zoom-get
  "JS that shows the zoom the server renders for query-js, a JS expression of the query string.
  Only the last zoom asked for shows."
  [query-js]
  (str "(window.nrZoom?.abort(), window.nrZoom = new AbortController(), " zoom-el ".classList.add('fade'), "
       "document.querySelector('.right-pane > .implementation')?.remove(), "
       "@get('/next/game/zoom?' + " query-js ", {requestCancellation: window.nrZoom, retry: 'never'}))"))

(def ^:private zoom-clear
  (str "(window.nrZoom?.abort(), " zoom-el ".classList.remove('fade'), " zoom-el ".replaceChildren(), "
       "document.querySelector('.right-pane > .implementation')?.remove())"))

(defn- card-query
  "The zoom-handler query of a card."
  [card]
  (str "c=" (url-encode (pr-str (card-menus/card-for-click card)))
       "&title=" (url-encode (or (:title card) (:printed-title card) ""))))

(defn- card-zoom-attrs
  "Hover zoom attrs, as the SPA's put-game-card-in-channel on enter and a false zoom on leave."
  [card zoom? pin-zoom?]
  (merge (when zoom? {:data-on:mouseenter (zoom-get (str "'" (card-query card) "'"))})
         (when-not pin-zoom? {:data-on:mouseleave zoom-clear})))

(def ^:private pane-size-js
  "Defines nrPaneSize(width, top), which sizes the right pane as nr.gameboard.pane-size's
  resize-card-zoom does. The card zoom ignores morphs, so a size change has to go through it."
  (str "window.nrPaneSize = (w, t, mw = w - 5, mh = t - 10, z = mh / mw > 418 / 300"
       " ? [mw, Math.trunc(mw * 418 / 300)] : [Math.trunc(mh * 300 / 418), mh]) => ("
       "Object.assign(document.querySelector('.card-zoom').style, {width: z[0] + 'px', height: z[1] + 'px'}), "
       "document.querySelector('.right-pane').style.width = w + 'px', "
       "Object.assign(document.querySelector('.content-pane').style, {left: '0', top: t + 'px', height: 'auto', width: w + 'px'}))"))

(defn- post-pane-size
  "JS that sizes the pane to the JS expressions width and top, and saves it in page state."
  [width top]
  (str "(nrPaneSize(" width ", " top "), "
       "@post('/next/game/page?a=' + encodeURIComponent('{:options {:log-width ' + " width " + ' :log-top ' + " top " + '}}'), " csrf "))"))

(def ^:private reset-pane-size
  (let [{:keys [log-width log-top]} (settings/defaults)]
    (post-pane-size log-width log-top)))

(defn- resize-handle
  "The SPA's right pane resize handle for dir, :w, :n or :nw. Dragging shows the runner-id card in
  the zoom, and a double press resets the size."
  [dir runner-id]
  (let [w? (#{:w :nw} dir)
        n? (#{:n :nw} dir)
        r "window.nrResize"]
    [:div {:class ["resize-handle" (str "resize-handle-" (name dir))]
           :data-on:pointerdown
           (str "evt.preventDefault(); "
                "window.nrResizeDouble = evt.timeStamp - (window.nrResizeDown ?? -1e9) < 350; "
                "window.nrResizeDown = evt.timeStamp; "
                "window.nrResizeDouble && " reset-pane-size "; "
                "!window.nrResizeDouble && (el.setPointerCapture(evt.pointerId), "
                r " = {x: evt.clientX, y: evt.clientY, "
                "w: parseFloat(document.querySelector('.content-pane').style.width), "
                "t: parseFloat(document.querySelector('.content-pane').style.top)}"
                (when runner-id (str ", " (zoom-get (str "'" (card-query runner-id) "'"))))
                ")")
           :data-on:pointermove
           (str r " && (" r ".last = ["
                (if w? (str "Math.max(100, Math.min(window.innerWidth - 300, " r ".w - (evt.clientX - " r ".x)))") (str r ".w"))
                ", "
                (if n? (str "Math.max(0, Math.min(window.innerHeight - 100, " r ".t + (evt.clientY - " r ".y)))") (str r ".t"))
                "], nrPaneSize(..." r ".last))")
           :data-on:pointerup (str r " && (" r ".last && " (post-pane-size (str r ".last[0]") (str r ".last[1]")) ", " zoom-clear ", " r " = null)")
           :data-on:pointercancel (str r " && (" zoom-clear ", " r " = null)")}]))

(def ^:private hovered-title
  "The card title under the mouse, as the SPA's card-preview-mouse-over finds it."
  "(evt.target.dataset?.cardTitle || (evt.target.tagName === 'BUTTON' && evt.target.firstChild?.dataset?.cardTitle))")

(defn- title-zoom-attrs
  "Hover zoom attrs for the card titles in an element, as the SPA's card-preview-mouse-over and out."
  [pin-zoom?]
  (merge {:data-on:mouseover (str hovered-title " && " (zoom-get (str "'title=' + encodeURIComponent(" hovered-title ")")))}
         (when-not pin-zoom? {:data-on:mouseout (str hovered-title " && " zoom-clear)})))

(def ^:private say
  (str "$logPinned = true, @post('/next/game/say', " csrf "), $chat = ''"))

(defn- choose-completion
  "JS that chooses the completion in the li element, as the SPA's completion click and keys do.
  send? is a JS expression of whether a command completion is sent too."
  [li send? focus?]
  (str li " && " li ".dataset.message != null && ($logPinned = true, $chatHi = -1, "
       "@post('/next/game/say?msg=' + encodeURIComponent(" li ".dataset.message), " csrf ")); "
       li " && " li ".dataset.message == null && ($chat = " li ".dataset.completion + ' ', $chatHi = -1, (" send? ") ? (" say ") : ("
       (post-page {:clear-completions true})
       (when focus? ", document.getElementById('log-text-input').focus()") "))"))

(defn- activate
  "Handler attrs for an element that clicks, Enter and Space activate."
  [js]
  {:data-on:click js
   :data-on:keydown (str "evt.key === 'Enter' && " js)
   :data-on:keyup (str "evt.key === ' ' && " js)})

(def ^:private ^:dynamic *missing*
  "Called with a view element that has no handler here, and so renders without one. Logs it, once.
  Tests bind it to throw."
  (memoize (fn [element] (timbre/warn "No MPA handler for view element" element))))

(defn- on-fn
  "Handler attrs for the elements of the shared views. Only players get commands. page is the
  viewer's page state, pin-zoom? their :pin-zoom option."
  [gs {:keys [popups display-decklists]} pin-zoom?]
  (let [player? (not= :spectator (:side gs))
        eid (get-in gs [(:side gs) :prompt-state :eid])]
    (fn [element & args]
      (case element
        :log-messages (merge {:id "log-messages"
                              :data-on:scroll "$logPinned = el.scrollHeight - el.scrollTop - el.clientHeight < 15"
                              :data-init (str "el.scrollTop = el.scrollHeight;"
                                              " new MutationObserver(() => $logPinned && (el.scrollTop = el.scrollHeight))"
                                              ".observe(el, {childList: true, subtree: true})")}
                             (title-zoom-attrs pin-zoom?))
        :button-pane (title-zoom-attrs pin-zoom?)
        :card (let [[card {:keys [disable-click draggable? zoom?]}] args]
                (merge (card-zoom-attrs card zoom? pin-zoom?)
                       (when (and player? (not disable-click))
                         (activate (str "@post('/next/game/card?c=" (url-encode (pr-str (card-menus/card-for-click card)))
                                        "&shift=' + evt.shiftKey, " csrf ")")))
                       (when (and player? draggable?)
                         {:draggable true
                          :data-on:dragstart (str "evt.target.classList.add('dragged')"
                                                  (when-not (identity? card)
                                                    (str "; evt.dataTransfer.setData('card', '" (url-encode (pr-str (command-card card))) "')")))
                          :data-on:dragend "evt.target.classList.remove('dragged')"})))
        :drop-area (let [[server] args]
                     {:data-on:drop (str "evt.target.classList.remove('dragover'); "
                                         "evt.dataTransfer.getData('card') && @post('/next/game/action?a="
                                         (url-encode (str "{:command \"move\" :args {:server " (pr-str server) " :card "))
                                         "' + evt.dataTransfer.getData('card') + '" (url-encode "}}") "', " csrf ")")
                      :data-on:dragenter "evt.target.classList.add('dragover')"
                      :data-on:dragleave "evt.target.classList.remove('dragover')"
                      :data-on:dragover "evt.preventDefault()"})
        :card-zoom (let [[card] args]
                     (card-zoom-attrs card true pin-zoom?))
        :decklist-card (title-zoom-attrs pin-zoom?)
        :command-menu {:data-on:click (str "$chatHi = -1, " (post-page {:completion-menu :commands}))}
        :message-menu {:data-on:click (str "$chatHi = -1, " (post-page {:completion-menu :chat-messages}))}
        :completions {:data-on:mouseleave "$chatHi = -1"}
        :completion-match (let [[i {:keys [completion-text message]}] args]
                            {:data-class:highlight (str "$chatHi === " i)
                             :data-completion completion-text
                             :data-message message
                             :data-autosend (when (autosend? completion-text) "")})
        :completion (let [[i] args]
                      {:data-on:mouseover (str "$chatHi = " i)
                       :data-on:click (choose-completion "el.parentElement" "el.parentElement.dataset.autosend != null" true)})
        :set-option (let [[k from] args]
                      {:data-on:change (post-option k from)})
        :save-options {:data-on:click (post-page {:save-options true})}
        :reset-pane-size {:data-on:click reset-pane-size}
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
                   :data-init "el.complete && !el.naturalWidth && (el.style.display = 'none')"
                   :data-on:error "el.style.display = 'none'"
                   :data-on:load "el.style.display === 'none' && el.removeAttribute('style')"}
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
                               {:data-on:change (str "@post('/next/game/action?a=' + encodeURIComponent('{:command \"set-property\" "
                                                     ":args {:key " k " :value ' + el.checked + '}}'), " csrf ")")})
            :start-choice (let [[eid uuid] args]
                            {:data-on:click (post-action "choice" {:eid eid :choice {:uuid uuid}})})
            :say (let [[message] args]
                   {:data-on:click (str "@post('/next/game/say?msg=" (url-encode message) "', " csrf ")")})
            :run-menu {:data-on:click (post-menu {:command "generate-runnable-zones" :toggle :run-button})}
            :run (let [[server] args]
                   (activate (post-menu {:command "run" :args {:server server}})))
            :fire-subroutine (let [[ice i] args]
                               (when (= :corp (:side gs))
                                 (activate (post-menu {:command "subroutine" :args {:card ice :subroutine i}}))))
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
            (*missing* element)))))))

(defn- card-title-prompt
  "The SPA's card title prompt. The completions are page state, for the prompt's eid, and the
  highlighted one is the $titleHi signal."
  [gs page]
  (let [eid (get-in gs [(:side gs) :prompt-state :eid])
        player? (not= :spectator (:side gs))
        {completions-eid :eid items :completions} (:title-completions page)
        input "document.getElementById('card-title')"
        items-js "document.querySelectorAll('.card-title-select .command-match')"
        fill (fn [li] (str input ".value = " li ".dataset.completion, $titleHi = -1, "
                           (post-page {:title-complete nil}) ", " input ".focus()"))
        submit (post-choice eid (str input ".value") true)
        ctx {:on (fn [element & [i]]
                   (case element
                     :completions {:data-on:mouseleave "$titleHi = -1"}
                     :completion-match {:data-class:highlight (str "$titleHi === " i)
                                        :data-completion (:display-text (nth items i))}
                     :completion {:data-on:mouseover (str "$titleHi = " i)
                                  :data-on:click (fill "el.parentElement")}))}]
    (fn [_choices]
      [:div {:data-signals:title-hi "-1"}
       [:div.card-title-select
        [:input#card-title {:placeholder "Enter a card title"
                            :autocomplete "off"
                            :data-init "el.focus()"
                            :data-on:input (str "$titleHi = -1, @post('/next/game/page?a=' + encodeURIComponent("
                                                "'{:title-complete ' + JSON.stringify(el.value) + '}'), " csrf ")")
                            :data-on:keydown
                            (str "window.nrN = " items-js ".length; window.nrHi = $titleHi; "
                                 "evt.key === 'ArrowDown' && nrN && (evt.preventDefault(), $titleHi = nrHi < 0 ? 0 : (nrHi + 1) % nrN); "
                                 "evt.key === 'ArrowUp' && nrN && (evt.preventDefault(), $titleHi = nrHi < 0 ? nrN - 1 : (nrHi + nrN - 1) % nrN); "
                                 "window.nrLi = nrHi >= 0 ? " items-js "[nrHi] : nrN === 1 ? " items-js "[0] : null; "
                                 "['Tab', 'ArrowRight'].includes(evt.key) && nrLi && (evt.preventDefault(), " (fill "nrLi") "); "
                                 "evt.key === 'Enter' && (evt.preventDefault(), evt.stopPropagation(), nrLi && (" (fill "nrLi") ")"
                                 (when player? (str ", nrHi < 0 && " submit)) "); "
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
     :card-patterns (card-patterns @cards/all-cards)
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
    (str "window.nrN = " items ".length; "
         "nrN && evt.key === 'ArrowDown' && (evt.preventDefault(), $chatHi = $chatHi < 0 ? 0 : ($chatHi + 1) % nrN); "
         "nrN && evt.key === 'ArrowUp' && $chatHi >= 0 && (evt.preventDefault(), $chatHi = ($chatHi + nrN - 1) % nrN); "
         "window.nrLi = nrN && ['Enter', ' ', 'ArrowRight', 'Tab'].includes(evt.key) && (nrN === 1 || $chatHi >= 0)"
         " ? " items "[nrN === 1 ? 0 : $chatHi] : null; "
         "nrLi && evt.preventDefault(); "
         "nrLi && nrLi.dataset.message != null && evt.key !== 'Enter' && (window.nrLi = null); "
         (choose-completion "nrLi" "evt.key === 'Enter' && nrLi.dataset.autosend != null" false))))

(def ^:private complete-input
  "The SPA's log-input-change-handler: completions for the input, or none."
  (str "$chatHi = -1; "
       "(el.value.startsWith('/') || document.querySelector('.log-text-input .command-matches-container')) && "
       "@post('/next/game/page?a=' + encodeURIComponent('{:complete ' + JSON.stringify(el.value) + '}'), " csrf ")"))

(defn- chat-input
  "The SPA's log-input. The completions are page state, the highlighted one the $chatHi signal."
  [{:keys [not-spectator?] :as ctx} lobby page]
  [:div.log-text-input {:data-signals:chat-hi "-1"}
   [:div.form-container
    [:form {:data-on:submit__prevent say}
     [:input#log-text-input {:autocomplete "off"
                             :data-i18n-key :chat_placeholder
                             :placeholder (tr [:chat_placeholder "Say something..."])
                             :type "text"
                             :data-bind:chat ""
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

(defn- tab-root
  "A tab's root element, hidden unless it's the selected tab."
  [[tag & body] tab selected]
  (into [tag (when (not= tab selected) {:style {:display "none"}})] body))

(defn- right-pane
  "The SPA's right pane, sized as nr.gameboard.pane-size does. runner-id is the card the resize
  handles show. Every tab is in the page, so the log keeps its lines, and the one selected in the
  viewer's page state shows."
  [{:keys [options not-spectator?] :as ctx} lobby log page runner-id]
  (let [{:keys [log-width log-top]} options
        selected-tab (:tab page :log)
        max-width (- log-width 5)
        max-height (- log-top 10)
        ratio (/ 418 300)
        [zoom-width zoom-height] (if (> (/ max-height max-width) ratio)
                                   [max-width (int (* max-width ratio))]
                                   [(int (/ max-height ratio)) max-height])]
    [:div.right-pane {:style {:width log-width} :data-init pane-size-js}
     [:div.card-zoom {:style {:width zoom-width :height zoom-height} :data-ignore-morph ""}]
     [:div.content-pane {:style {:left 0 :top log-top :height "auto" :width log-width}}
      (for [dir [:w :n :nw]]
        (resize-handle dir runner-id))
      [:div.panel.panel-top.blue-shade.selector
       (for [[tab label] tabs]
         [:a {:data-on:click (post-page {:tab tab})} [tr-span label]])]
      [:div.panel.blue-shade.panel-bottom.content
       (tab-root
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
           (chat-input ctx lobby page))]
        :log selected-tab)
       (tab-root (settings-pane ctx) :settings selected-tab)
       (tab-root ((run-timing-pane)) :run-timing selected-tab)
       (tab-root ((turn-timing-pane)) :turn-timing selected-tab)]]
     (when (:menu-source ctx)
       [:div {:data-on:click__window (str "evt.target.closest('.menu-container') || @post('/next/game/menu', " csrf ")")}])]))

(defn- space-command
  "What the SPA's space key sends, as handle-key-up decides it."
  [gs]
  (let [side (:side gs)
        {:keys [click prompt-state]} (get gs side)
        {:keys [run encounters active-player end-turn]} gs
        phase-12 (or (:runner-phase-12 gs) (:corp-phase-12 gs))]
    (when (not= :spectator side)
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
                "(document.getElementById('log-text-input').focus(), document.getElementById('log-text-input').value = '', $chat = ''); "
                num-key " && !(" text-input ") && " num-el "?.focus()")
           :data-on:keyup__window
           (str (when-let [command (space-command gs)]
                  (str "evt.key === ' ' && !(" text-input ") && !" focusable " && " command "; "))
                "evt.key === 'Alt' && !(" text-input ") && evt.preventDefault(); "
                num-key " && !(" text-input ") && " num-el " === document.activeElement"
                " && (document.activeElement.click(), document.activeElement.blur())")}]))

(defn- local-time
  "A translated span with the instant t as its :timestamp, shown as the browser's local time."
  [resource t]
  (update (tr-element :span.float-center resource {:timestamp (str t)}) 1 assoc
          :data-ignore-morph ""
          :data-init (str "const t = new Date(el.dataset.i18nParamTimestamp).toLocaleTimeString(); "
                          "el.textContent = el.textContent.replace(el.dataset.i18nParamTimestamp, t); "
                          "el.dataset.i18nParamTimestamp = t")))

(defn- html-str [x] (pr-str (str (h/html (layout/expand x)))))

(defn- game-timer
  "The SPA's time-remaining when there's a timer of minutes, else its match-duration, ticking in the
  browser."
  [start-date minutes]
  (let [start-ms (inst-ms start-date)
        tick (if minutes
               (str "const t = Math.floor((" (+ start-ms (* minutes 60000)) " - Date.now()) / 1000), "
                    "m = Math.abs(Math.trunc(t / 60)), s = Math.abs(t) % 60, "
                    "c = t > 0 ? (m <= 2 ? ' red' : m <= 5 ? ' yellow' : '') : ' danger'; "
                    "el.nrTimer = '<span class=\"float-center timer' + c + '\">' + (t > 0 ? '' : '-') + m + "
                    (html-str [tr-span [:game_minutes "m:"]]) " + s + "
                    (html-str [tr-span [:game_seconds-remaining "s remaining"]]) " + '</span>'; ")
               (str "const t = Math.floor((Date.now() - " start-ms ") / 1000), "
                    "m = Math.abs(Math.trunc(t / 60)), s = Math.abs(t) % 60; "
                    "el.nrTimer = '<span class=\"float-center timer\">' + m + "
                    (html-str [tr-span [:game_minutes "m:"]]) " + s + "
                    (html-str [tr-span [:game_seconds "s"]]) " + '</span>'; "))
        toggle (str "window.nrHideTimer = !window.nrHideTimer; "
                    "el.closest('.timestamp').querySelector('.pm').textContent = window.nrHideTimer ? '+' : '-'; "
                    "const w = el.closest('.timestamp').querySelector('.pm + span'); "
                    "w.innerHTML = window.nrHideTimer ? '' : w.nrTimer")]
    [:<>
     [:span.pm {:data-on:click toggle :data-ignore-morph ""} "-"]
     [:span {:data-on:click toggle :data-ignore-morph ""
             :data-init "el.nrTimer = el.innerHTML"
             :data-on-interval (str tick "el.innerHTML = window.nrHideTimer ? '' : el.nrTimer")}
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

(defn- game-view
  "What the viewer's board is drawn from."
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

(defn- render
  "The viewer's board, with these log lines."
  [{:keys [ctx gs lobby me-side spectate-side? page]} log]
  (board ctx gs me-side {:overlays [:<>
                                    [start-box (merge ctx (select-keys page [:start-shown :op-quote?]) {:flip-start-cards? true})
                                     gs me-side]
                                    [decks-box (merge ctx (select-keys page [:display-decklists])) gs (:precon lobby)]
                                    [win-box (merge ctx (select-keys page [:win-shown])) gs]
                                    (key-handlers gs (boolean (:menu-source ctx)))]
                         :right-pane (right-pane ctx lobby log page (get-in gs [:runner :identity]))
                         :timestamp (timestamp gs lobby)
                         :button-pane (when (or (:not-spectator? ctx)
                                                (and (:spectator-view-hidden? ctx) spectate-side?))
                                        [button-pane ctx gs me-side])}))

(defn- html [x] (str (h/html (layout/expand x))))

(def ^:private status-ctx
  {:on (fn [element]
         (when-let [js (case element
                         :zoom-out "!el.classList.contains('disabled') && nrSetZoom(nrZoomOf() - nrZoomStep)"
                         :zoom-reset (str "nrSetZoom(" settings/zoom-default ")")
                         :zoom-in "!el.classList.contains('disabled') && nrSetZoom(nrZoomOf() + nrZoomStep)"
                         (:concede :leave-game :mute-spectators) (str "@post('/next/game/status?e=" (name element) "', " csrf ")")
                         (*missing* element))]
           {:data-on:click js}))})

(defn- game-count-of
  "The lobby games the SPA's top bar counts for user. The SPA hides the formats the user hid on
  that device, the MPA only those hidden by default."
  [user]
  (let [games (lobby/filter-lobby-list (lobby/sorted-lobbies (app-state/get-lobbies)) user)]
    (count (if (= "tournament" (:room (first games)))
             games
             (filter #(or (contains? (:players %) (:username user))
                          (contains? settings/default-visible-formats (:format %)))
                     games)))))

(defn- status-bar
  "The SPA's top bar in a game. The zoom is the device's, so the browser shows it and morphs skip it."
  [viewer lobby]
  [:div#status
   [:div
    (let [[tag & children] (zoom-controls status-ctx settings/zoom-default)]
      (into [tag {:data-ignore-morph "" :data-init "nrZoomControls()"}] children))
    (game-count status-ctx (game-count-of viewer) true)
    (in-game-buttons status-ctx viewer lobby nil)
    (spectator-list (lobby/lobby-summary lobby true))]])

(defonce ^:private streams (atom {}))

(defn- play-sounds-js
  "JS that plays sounds as nr.sounds' play-sfx does, at volume, 0 to 100."
  [sounds volume]
  (str "{ const ext = new Audio().canPlayType('audio/ogg') ? '.ogg' : '.mp3'; "
       "[" (str/join ", " (map pr-str sounds)) "].forEach(s => { const a = new Audio('/sound/' + s + ext); "
       "a.volume = " (/ (double volume) 100) "; a.play().catch(() => {}) }) }"))

(defn- send-board!
  "Morphs the board, plays the sounds queued after sfx-id, then sends the log lines this stream
  hasn't seen: all of them when log-count is nil. Returns the log size and last sfx id sent."
  [sse viewer {:keys [lobby] :as game} states {:keys [log-count sfx-id]}]
  (let [{:keys [ctx gs] :as view} (game-view viewer game states)
        {:keys [sounds sounds-volume] :as options} (:options ctx)
        log (vec (:log gs))]
    (d*/patch-elements! sse (html (render view nil)) {d*/selector "#main .gameview"})
    (d*/patch-elements! sse (html (status-bar viewer lobby)))
    (when-let [picked (and sounds (seq (take-while some? (map #(pick-sound options % nil) (new-sounds sfx-id (:sfx gs))))))]
      (d*/execute-script! sse (play-sounds-js picked sounds-volume)))
    (cond
      (or (nil? log-count) (< (count log) log-count))
      (d*/patch-elements! sse (html (log-messages ctx log)) {d*/selector "#log-messages" d*/patch-mode d*/pm-replace})
      (< log-count (count log))
      (d*/patch-elements! sse (html [:<> (log-entries ctx (subvec log log-count))]) {d*/selector "#log-messages" d*/patch-mode d*/pm-append}))
    {:log-count (count log)
     :sfx-id (or (:sfx-current-id gs) sfx-id)}))

(defn- send-stream!
  "Sends the stream its board. Locked, since pushes and the stream's open run on different threads,
  and a lost update to the log count would lose log lines."
  [username sse game states]
  (locking sse
    (when-let [{:keys [viewer] :as stream} (get-in @streams [username sse])]
      (let [sent (send-board! sse viewer game states stream)]
        (swap! streams #(cond-> % (get-in % [username sse]) (update-in [username sse] merge sent)))))))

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
  again in leave-after-ms."
  [request username]
  (let [token (Object.)]
    (swap! gone assoc username token)
    (async/go
      (async/<! (async/timeout leave-after-ms))
      (when (and (identical? token (get @gone username))
                 (not (streaming? username))
                 (not (contains? (set (ws/connected-uids)) username)))
        (swap! gone dissoc username)
        (ws/event-msg-handler {:id :chsk/uidport-close :uid username :ring-req request})))))

(defn stream-handler
  "A long-lived SSE stream of the user's board."
  [{viewer :user :as request}]
  (layout/sse-response
    request
    {hk-gen/on-open (fn [sse]
                      (swap! gone dissoc (:username viewer))
                      (swap! streams assoc-in [(:username viewer) sse] {:viewer viewer})
                      (when-let [{:keys [lobby] :as game} (user-game viewer)]
                        (lobby/game-thread
                          lobby
                          (try
                            (send-stream! (:username viewer) sse game (diffs/public-states (:state lobby)))
                            (catch Exception e
                              (timbre/error e "next game stream open failed"))))))
     hk-gen/on-close (fn [sse _]
                       (swap! streams (fn [s]
                                        (let [s (update s (:username viewer) dissoc sse)]
                                          (cond-> s (empty? (get s (:username viewer))) (dissoc (:username viewer))))))
                       (when-not (streaming? (:username viewer))
                         (leave-later! request (:username viewer))))}))

(defn- action!
  "Runs a game command through the websocket's handler, which only takes it from a player."
  [{:keys [username] :as user} command args]
  (when-let [{:keys [lobby]} (user-game user)]
    (ws/event-msg-handler {:id :game/action :uid username :ring-req {:user user}
                           :?data {:gameid (:gameid lobby) :command command :args args}})))

(defn action-handler
  "A game command, as EDN in a, see post-action."
  [{{:keys [username] :as user} :user {:keys [a shift]} :params}]
  (let [{:keys [command args]} (edn/read-string a)]
    (when-let [{:keys [lobby]} (and (= "start-turn" command) (user-game user))]
      (update-page-state! username (:gameid lobby) assoc :start-shown true))
    (when (string? command)
      (action! user command (cond-> args (some? shift) (assoc :shift-key-held (= "true" shift))))))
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
  "A click on a card, as its keys from card-for-click in c. It's found in the game the user sees,
  and card-menus/card-click decides what it does, as in the SPA."
  [{user :user {:keys [c shift]} :params}]
  (when-let [{:keys [lobby] :as game} (user-game user)]
    (let [gs (viewer-gs user game (diffs/public-states (:state lobby)))
          card (find-card gs (edn/read-string c))]
      (when (and card (not= :spectator (:side gs)))
        (let [{:keys [username]} user
              gameid (:gameid lobby)
              {:keys [menu commands]} (card-menus/card-click gs (menu-of username gameid) card (= "true" shift))]
          (set-menu! username gameid menu)
          (if (seq commands)
            (doseq [[command args] commands]
              (action! user command args))
            (push-later! lobby username))))))
  {:status 204})

(defn menu-handler
  "A change to the open card menu, and a command to send, see post-menu."
  [{{:keys [username] :as user} :user {:keys [a]} :params}]
  (when-let [{:keys [lobby]} (user-game user)]
    (when (lobby/player? username lobby)
      (let [{:keys [command args keep toggle]} (some-> a edn/read-string)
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
  {"concede" :game/concede "leave-game" :game/leave "mute-spectators" :game/mute-spectators})

(defn status-handler
  "A top bar button, e, through the websocket's handler. Leaving then goes to /next/play."
  [{{:keys [username] :as user} :user {:keys [e]} :params :as request}]
  (let [id (status-events e)
        {:keys [lobby]} (user-game user)]
    (when (and id lobby)
      (let [ret (ws/event-msg-handler {:id id :uid username :ring-req (select-keys request [:user :system/db])
                                       :?data {:gameid (:gameid lobby)}})]
        (when (future? ret) @ret)))
    (if (= :game/leave id)
      (layout/sse-response request {hk-gen/on-open (fn [sse]
                                                     (d*/redirect! sse "/next/play")
                                                     (d*/close-sse! sse))})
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
  [{{:keys [username] :as user} :user {:keys [a]} :params :as request}]
  (when-let [{:keys [lobby state-key]} (user-game user)]
    (let [{:keys [open close toggle command args] :as change} (edn/read-string a)
          toggle-in (fn [ids id] (if (contains? ids id) (disj ids id) (conj ids id)))
          side (case state-key :corp-state :corp :runner-state :runner :spectator)
          states (update-page-state! username (:gameid lobby)
                                   (fn [state]
                                     (-> state
                                         (assoc :completions (completions-after state change side
                                                                                (:chat-messages (viewer-options user state))))
                                         (cond-> (contains? change :title-complete)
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
      (when (:save-options change)
        (auth/update-profile-handler (assoc (select-keys request [:user :system/db])
                                            :body (viewer-options user (page-state states username (:gameid lobby))))))
      (if (string? command)
        (action! user command args)
        (push-later! lobby username))))
  {:status 204})

(def ^:private cards-and-flips
  "The SPA's :all-cards-and-flips: the cards as /data/cards sends them, and their flip sides."
  (memoize (fn [all-cards]
             (let [all-cards (update-vals all-cards #(assoc % :implementation (card-implemented %)))]
               (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn zoom-handler
  "The zoomed card, as the SPA's zoom-channel gets it: the card with keys c in the game the user
  sees, merged into the card titled title, or only that card. img-side=false shows it as the
  other one of image and text than the :card-zoom option."
  [{user :user {:keys [c title img-side]} :params :as request}]
  (if-let [{:keys [lobby] :as game} (user-game user)]
    (let [{:keys [ctx gs]} (game-view user game (diffs/public-states (:state lobby)))
          all-cards (cards-and-flips @cards/all-cards)
          card (some->> c edn/read-string (find-card gs))
          card (if card
                 (merge (get all-cards (or (:title card) (:printed-title card))) card)
                 (get all-cards title))
          img-side? (not= "false" img-side)
          query (str "c=" (url-encode (or c "")) "&title=" (url-encode (or title "")))
          {:keys [options]} ctx
          zoom-ctx (assoc ctx
                          :all-cards @cards/all-cards
                          :on (fn [element & _]
                                (case element
                                  :zoom-flip {:data-on:click (zoom-get (str "'" query "&img-side=" (not img-side?) "'"))}
                                  :zoom-unpin {:data-on:click zoom-clear}
                                  :zoom-img nil
                                  (*missing* element))))]
      (layout/sse-response
        request
        {hk-gen/on-open
         (fn [sse]
           (when card
             (d*/patch-elements! sse (html [:<> (card-zoom-display zoom-ctx card {:img-side? img-side?
                                                                                  :zoom-type (:card-zoom options)
                                                                                  :pin? (:pin-zoom options)})])
                                 {d*/selector ".card-zoom" d*/patch-mode d*/pm-inner})
             (when-let [implementation (card-implementation card (:log-width options))]
               (d*/patch-elements! sse (html implementation) {d*/selector ".card-zoom" d*/patch-mode d*/pm-after})))
           (d*/close-sse! sse))}))
    {:status 204}))

(defn choice-handler
  "A prompt's answer from an input, see post-choice."
  [{user :user {:keys [eid v text]} :params}]
  (action! user "choice" {:eid (edn/read-string eid) :choice (if text v (str->int v))})
  {:status 204})

(defn say-handler
  "Chat, through the websocket's handler: msg, or the chat input's signal. Closes the chat
  completions, as the SPA's send does."
  [{{:keys [username] :as user} :user {:keys [chat]} :body {:keys [msg]} :params}]
  (when-let [{:keys [lobby]} (user-game user)]
    (update-page-state! username (:gameid lobby) assoc :completions nil)
    (if-let [message (not-empty (or msg chat))]
      (ws/event-msg-handler {:id :game/say :uid username :ring-req {:user user}
                             :?data {:gameid (:gameid lobby) :msg message}})
      (push-later! lobby username)))
  {:status 204})

(defn content
  "The /play page: the user's game, which then follows the game over SSE."
  [{viewer :user}]
  (if-let [game (user-game viewer)]
    [:<>
     (let [states (diffs/public-states (get-in game [:lobby :state]))
           view (game-view viewer game states)]
       (render view (get-in view [:gs :log])))
     [:div {:data-init "@get('/next/game/stream', {retry: 'always', retryMaxCount: Infinity, openWhenHidden: true})"}]]
    [:div.page-container
     [:div.panel.content-page.blue-shade
      [:h3 "No game in progress"]
      [:p "Start or join one from the " [:a {:href "/play"} "lobby"] "."]]]))
