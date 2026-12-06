(ns nr.gameboard.board
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljc.java-time.duration :as duration]
   [cljc.java-time.instant :as inst]
   [cljc.java-time.temporal.chrono-unit :as chrono]
   [cljs.core.async :refer [<! chan put!] :as async]
   [clojure.string :as s :refer [capitalize]]
   [game.core.card :refer [get-title identity?]]
   [jinteki.preconstructed :refer [matchup-by-key]]
   [jinteki.utils :refer [str->int] :as utils]
   [nr.appstate :refer [app-state current-gameid]]
   [nr.cardbrowser :refer [card-as-text]]
   [nr.gameboard.actions :refer [send-command]]
   [nr.gameboard.card-preview :refer [card-highlight-mouse-out
                                      card-highlight-mouse-over
                                      card-preview-mouse-out
                                      card-preview-mouse-over
                                      put-game-card-in-channel zoom-channel]]
   [nr.gameboard.log :as game-log :refer [find-matches reset-completions]]
   [nr.gameboard.replay :refer [replay-panel]]
   [nr.gameboard.right-pane :refer [content-pane]]
   [nr.gameboard.state :refer [game-state not-spectator? replay-side]]
   [nr.sounds :refer [update-audio]]
   [jinteki.i18n :refer [tr-side tr-element tr-span]]
   [nr.utils :refer [card-patterns cond-button
                     precon-decklist-links
                     render-message]]
   [views.gameboard.board :as board-view]
   [views.gameboard.button-pane :as button-pane-view]
   [views.gameboard.card-menus :as card-menus]
   [views.gameboard.card :as card-view :refer [card-side]]
   [views.gameboard.zones :refer [remote->num]]
   [views.end-of-game-stats :refer [build-game-stats]]
   [views.utils :refer [map-longest]]
   [nr.ws :as ws]
   [reagent.core :as r]))

(declare board-ctx)

(defonce board-dom (atom {}))
(defonce card-menu (r/atom {}))

(defonce corp-prompt-state (r/cursor game-state [:corp :prompt-state]))
(defonce runner-prompt-state (r/cursor game-state [:runner :prompt-state]))

(defonce icon-hovered (r/atom {}))
(defonce hand-ordering (r/atom {}))
(defonce stats-tab (r/atom :stats))

(defonce ^:private gs-side (r/cursor game-state [:side]))
(defonce ^:private encounter-ice (r/cursor game-state [:encounters :ice]))
(defonce ^:private corp-user (r/cursor game-state [:corp :user]))
(defonce ^:private runner-user (r/cursor game-state [:runner :user]))
(defonce ^:private button-card (r/cursor app-state [:button]))
(defonce ^:private options (r/cursor app-state [:options]))

(defn is-replay? [] (= "local-replay" (:gameid @app-state [:gameid])))

(defn- prompt-eid [side] (get-in @game-state [side :prompt-state :eid]))

(defonce button-channel (chan))

(defn open-card-menu
  ([source] (open-card-menu source nil))
  ([source ghost]
   (swap! card-menu card-menus/open-menu source ghost)))

(defn close-card-menu []
  (swap! card-menu card-menus/close-menu))

(defn handle-card-click [card shift-key-held]
  (when (not-spectator?)
    (let [{:keys [menu commands]} (card-menus/card-click @game-state @card-menu card shift-key-held)]
      (reset! card-menu menu)
      (doseq [[command args] commands]
        (send-command command args)))))

(defn spectate-side []
  (let [corp-specs (get-in @app-state [:current-game :corp-spectators])
        runner-specs (get-in @app-state [:current-game :runner-spectators])
        me (:user @app-state)]
    (cond
      (some #(= (-> % :user :username) (:username me)) corp-specs)
      :corp
      (some #(= (-> % :user :username) (:username me)) runner-specs)
      :runner
      :else
      nil)))

(defn spectator-view-hidden?
  "Checks if spectators are allowed to see hidden information, such as hands and face-down cards"
  []
  (and (get-in @game-state [:options :spectatorhands])
       (not (not-spectator?))))

(defn handle-dragstart [e card]
  (-> e .-target js/$ (.addClass "dragged"))
  (-> e .-dataTransfer (.setData "card" (.stringify js/JSON (clj->js card)))))

(defn handle-drop [e server]
  (-> e .-target js/$ (.removeClass "dragover"))
  (let [card (-> e .-dataTransfer (.getData "card") ((.-parse js/JSON)) (js->clj :keywordize-keys true))]
    (when-not (identity? card)
      (send-command "move" {:card card :server server}))))

(defn close-popup [event ref msg shuffle? deck?]
  (-> ref js/$ .fadeOut)
  (cond
    shuffle? (send-command "shuffle" {:close "true"})
    deck? (send-command "close-deck")
    msg (send-command "system-msg" {:msg msg}))
  (.stopPropagation event))

(defn- activate
  "Handler attrs for an element that clicks, Enter and Space activate."
  [f]
  {:on-click #(f)
   :on-key-down #(when (= "Enter" (.-key %))
                   (f))
   :on-key-up #(when (= " " (.-key %))
                 (f))})

(defn- on
  "Handler attrs for the elements of the shared game board views."
  [element & args]
  (case element
    :card (let [[card {:keys [disable-click draggable? zoom?]}] args]
            {:draggable (when draggable? true)
             :on-drag-start #(handle-dragstart % card)
             :on-drag-end #(-> % .-target js/$ (.removeClass "dragged"))
             :on-mouse-enter #(when zoom? (put-game-card-in-channel card zoom-channel))
             :on-mouse-leave #(put! zoom-channel false)
             :on-click #(when (not disable-click)
                          (handle-card-click card (.-shiftKey %)))
             :on-key-down #(when (and (= "Enter" (.-key %))
                                      (not disable-click))
                             (handle-card-click card (.-shiftKey %)))
             :on-key-up #(when (and (= " " (.-key %))
                                    (not disable-click))
                           (handle-card-click card (.-shiftKey %)))})
    :card-icon (let [[source-cid] args]
                 {:on-mouse-enter #(reset! icon-hovered source-cid)
                  :on-mouse-leave #(reset! icon-hovered nil)})
    :card-img {:onLoad #(-> % .-target js/$ .show)
               :onError #(-> % .-target js/$ .hide)}
    :card-zoom (let [[card] args]
                 {:on-mouse-enter #(put-game-card-in-channel card zoom-channel)
                  :on-mouse-leave #(put! zoom-channel false)})
    :drop-area (let [[server] args]
                 {:on-drop #(handle-drop % server)
                  :on-drag-enter #(-> % .-target js/$ (.addClass "dragover"))
                  :on-drag-leave #(-> % .-target js/$ (.removeClass "dragover"))
                  :on-drag-over #(.preventDefault %)})
    :popup (let [[id] args]
             {:ref #(swap! board-dom assoc id %)})
    :popup-toggle (let [[id] args]
                    {:on-click #(-> (get @board-dom id) js/$ .fadeToggle)})
    :popup-close (let [[id msg shuffle? deck?] args]
                   {:on-click #(close-popup % (get @board-dom id) msg shuffle? deck?)})
    :deck (let [[side] args]
            {:on-click #(let [popup-display (-> (get @board-dom [:deck side]) .-style .-display)]
                          (if (or (empty? popup-display)
                                  (= "none" popup-display))
                            (-> (get @board-dom [:deck-menu side]) js/$ .toggle)
                            (close-popup % (get @board-dom [:deck side]) "stops looking at their deck" false true)))})
    :deck-shuffle (let [[side] args]
                    {:on-click #(do (send-command "shuffle")
                                    (-> (get @board-dom [:deck-menu side]) js/$ .fadeOut))})
    :deck-show (let [[side] args]
                 {:on-click #(do (-> (get @board-dom [:deck side]) js/$ .fadeIn)
                                 (-> (get @board-dom [:deck-menu side]) js/$ .fadeOut)
                                 (send-command "view-deck"))})
    :hand-sort (let [[side] args]
                 {:on-click (fn [] (swap! hand-ordering update side #(case % :title :type :type :natural :title)))})
    :stats-tab (let [[tab] args]
                 {:on-click #(reset! stats-tab tab)})
    :stat-change (let [[key delta] args]
                   {:on-click #(send-command "change" {:key key :delta delta})})
    :gameplay-option (let [[key] args]
                       {:on-change #(send-command "set-property" {:key key :value (.. % -target -checked)})})
    :menu-command (let [[command command-args keep-menu-open] args]
                    (activate #(do (send-command command command-args)
                                   (if keep-menu-open
                                     (swap! card-menu assoc :keep-menu-open keep-menu-open)
                                     (close-card-menu)))))
    :menu-close {:on-click #(close-card-menu)}
    :button-pane {:on-mouse-over #(card-preview-mouse-over % zoom-channel)
                  :on-mouse-out #(card-preview-mouse-out % zoom-channel)}
    :card-highlight (let [[card] args]
                      {:on-mouse-over #(card-highlight-mouse-over % card button-channel)
                       :on-mouse-out #(card-highlight-mouse-out % card button-channel)})
    :command (let [[command command-args] args]
               {:on-click #(send-command command command-args)})
    :end-turn {:on-click #(do (close-card-menu)
                              (send-command "end-turn"))}
    :start-turn {:on-click #(do (swap! app-state assoc :start-shown true)
                                (send-command "start-turn"))}
    :run-menu {:on-click #(do (send-command "generate-runnable-zones")
                              (if (= :run-button (:source @card-menu))
                                (close-card-menu)
                                (open-card-menu :run-button)))}
    :run (let [[server] args]
           (activate #(do (close-card-menu)
                          (send-command "run" {:server server}))))
    :fire-subroutine (let [[ice i] args]
                       (activate #(when (= :corp (:side @game-state))
                                    (send-command "subroutine" {:card ice
                                                                :subroutine i})
                                    (close-card-menu))))
    :choice (let [[uuid value] args]
              {:on-click #(do (send-command "choice" {:eid (prompt-eid (:side @game-state)) :choice {:uuid uuid}})
                              (card-highlight-mouse-out % value button-channel))
               :on-mouse-over #(card-highlight-mouse-over % value button-channel)
               :on-mouse-out #(card-highlight-mouse-out % value button-channel)})
    :submit-number {:on-click #(send-command "choice" {:eid (prompt-eid (:side @game-state))
                                                       :choice (-> "#credit" js/$ .val str->int)})}
    :submit-on-enter (let [[button] args]
                       {:onKeyUp #(when (= "Enter" (.-key %))
                                    (-> button js/$ .click)
                                    (.stopPropagation %))})
    :select-card (let [[card] args]
                   {:on-click #(send-command "select" {:card card
                                                       :eid (prompt-eid (:side @game-state))
                                                       :shift-key-held (.-shiftKey %)})})
    :bad-pub {:on-click #(send-command "bad-pub-choice" {:eid (prompt-eid (:side @game-state))
                                                         :shift-key-held (.-shiftKey %)})}
    :trace-beat (let [[n] args]
                  {:on-click #(-> "#credit" js/$ (.val n))})))

(defn remote->name [server]
  (let [num (remote->num server)]
    [tr-span [:game_server "Server"] {:num num}]))

(defn facedown-card
  "Image element of a facedown card"
  ([side] (facedown-card side [] nil))
  ([side class-list alt-alt-text]
   (card-view/facedown-card (board-ctx) side class-list alt-alt-text)))

(defn card-img
  "Build an image of the card (is always face-up). Only shows the zoomed card image, does not do any interaction."
  [card]
  (card-view/card-img (board-ctx) card))

(defn card-implementation [zoom-card]
  (r/with-let [log-width (r/cursor app-state [:options :log-width])]
    (when-let [card @zoom-card]
      (let [implemented (:implementation card)]
        (case implemented
          (:full "full") nil
          [:div.panel.blue-shade.implementation {:style {:right @log-width}}
           (if implemented
             [:span.impl-msg implemented]
             [tr-element :span.unimplemented [:game_unimplemented "Unimplemented"]])])))))

(defn card-zoom-display
  [zoom-card img-side]
  (r/with-let [pin (r/cursor app-state [:options :pin-zoom])
               card-zoom-type (r/cursor app-state [:options :card-zoom])]
    (when-let [card @zoom-card]
      [:<>
       [:div.card-preview.blue-shade
        {:on-click #(reset! img-side (not @img-side))}
        (let [url (card-view/image-url (board-ctx) card {:zoom? true})
              show-img (= "image" (or @card-zoom-type "image"))]
          (if (and url (if show-img @img-side (not @img-side)))
            [:img {:src url :alt (get-title card) :onLoad #(-> % .-target js/$ .show)}]
            [card-as-text card false]))]
       (when (or @pin false)
         [:button.win-right {:on-click #(reset! zoom-card false)
                             :type "button"}
          "✘"])])))

(defn card-zoom [zoom-card img-side]
  (if @zoom-card
    (do (-> ".card-zoom" js/$ (.addClass "fade"))
        [card-zoom-display zoom-card img-side])
    (do (-> ".card-zoom" js/$ (.removeClass "fade")) nil)))

(defn card-zoom-view [zoom-card]
  (r/with-let [zoomed-card (r/atom nil)
               img-side (r/atom true)
               pin (r/cursor app-state [:options :pin-zoom])]
    (let [pin (or @pin false)]
      (when (or @zoom-card
                (and (not @zoom-card) (not pin)))
        (reset! zoomed-card @zoom-card)
        (reset! img-side true))
      [:<>
       [:div.card-zoom
        [card-zoom zoomed-card img-side]]
       [card-implementation zoomed-card]])))

(defn- open-card-menu-view [ctx card]
  (let [menu @card-menu]
    (when (= (:cid card) (:source menu))
      (let [gs @game-state]
        (if (card-menus/menu-expired? gs menu card)
          (do (close-card-menu) nil)
          [card-menus/card-menu ctx gs menu card])))))

(defn- card-menus [ctx card]
  [open-card-menu-view ctx card])

(def ^:private board-ctx-options
  [:card-language :card-resolution :show-alt-art :pin-base-art :card-back-display :stacked-cards
   :archives-sorted :heap-sorted :sides-overlap :ghost-trojans :runner-board-order :player-stats-icons
   :background :custom-bg-url :card-colors :card-custom-colors :card-unplayable-fade-out
   :card-hover-movement :labeled-unrezzed-cards :labeled-cards :display-encounter-info :pass-on-rez])

(defn- board-ctx []
  {:side @gs-side
   :not-spectator? (not-spectator?)
   :spectator-view-hidden? (spectator-view-hidden?)
   :prompt-states {:corp @corp-prompt-state :runner @runner-prompt-state}
   :encounter-ice @encounter-ice
   :button-card @button-card
   :icon-hovered @icon-hovered
   :options (select-keys @options board-ctx-options)
   :users {:corp @corp-user :runner @runner-user}
   :on on
   :card-menus card-menus
   :card-patterns (card-patterns)
   :replay? (boolean (:replay @game-state))
   :replay-side @replay-side
   :local-replay? (is-replay?)
   :hand-ordering @hand-ordering
   :stats-tab @stats-tab
   :viewer-id (if (:replay @game-state)
                (get-in @game-state [@replay-side :user :_id])
                (-> @app-state :user :_id))})

(defn card-view [card flipped disable-click]
  (card-view/card-view (board-ctx) card flipped disable-click))

(defn build-win-box
  "Builds the end of game pop up game end"
  [game-state]
  (let [win-shown (r/atom false)
        corp-stats (r/cursor game-state [:stats :corp])
        runner-stats (r/cursor game-state [:stats :runner])]
    (fn [game-state]
      (when (and (:winner @game-state)
                 (not @win-shown))
        (let [winner (or (:winner @game-state) "-")
              winning-user (or (:winning-user @game-state) "-")
              turn (:turn @game-state)
              reason (capitalize (:reason @game-state))
              time (get-in @game-state [:stats :time :elapsed])
              args {:winner winning-user
                    :side winner
                    :reason reason
                    :turn turn}]
          [:div.win.centered.blue-shade
           [:div
            (case reason
              "Decked" [tr-span [:game_win-decked] args]
              "Flatline" [tr-span [:game_win-flatlined] args]
              "Concede" [tr-span [:game_win-conceded] args]
              "Claim" [tr-span [:game_win-claimed] args]
              "Agenda" [tr-span [:game_win-points] args]
              #_:else [tr-span [:game_win-other] args])]
           [tr-element :div [:game_time-taken] {:time time}]
           [:br]
           [build-game-stats @corp-stats @runner-stats]
           (when (not= :spectator (:side @game-state))
             [:<>
              [:br]
              [:div {:class "end-of-game-buttons"}
               (when (= :corp (:side @game-state))
                 [:button#rez-all
                  {:on-click #(ws/ws-send! [:game/say {:gameid (current-gameid app-state)
                                                       :msg "/rez-all"}])}
                  [tr-span [:game_rez-all "Rez All"]]])
               [:button#reveal-hand
                {:on-click #(ws/ws-send! [:game/say {:gameid (current-gameid app-state)
                                                     :msg "/show-hand"}])}
                [tr-span [:game_reveal-my-hand "Reveal My Hand"]]]]])
           [:button.win-right {:on-click #(reset! win-shown true) :type "button"} "✘"]])))))

(defn- build-in-game-decklists
  "Builds the in-game decklist display"
  [corp-list runner-list]
  (let [lists (map-longest list nil corp-list runner-list)
        is-divider? (fn [c] (= "divider" (second c)))
        card-qty (fn [c] (if (is-divider? c) "" (second c)))
        card-name (fn [c]
                    (if (is-divider? c)
                      [:div {:text-align "left"}
                       [:strong (render-message (first c))]]
                      [:div {:text-align "left"
                             :on-mouse-over #(card-preview-mouse-over % zoom-channel)
                             :on-mouse-out #(card-preview-mouse-out % zoom-channel)}
                       (render-message (first c))]))]
    [:div
     [:table.decklists.table
      [:tbody
       [:tr.win.th
        [:td.win.th [tr-side "Corp"]] [:td.win.th]
        [:td.win.th [tr-side "Runner"]] [:td.win.th]]
       (doall (map-indexed
                (fn [i [corp runner]]
                  [:tr {:key i}
                   [:td (card-qty corp)] [:td (card-name corp)]
                   [:td (card-qty runner)] [:td (card-name runner)]])
                lists))]]]))

(defn build-decks-box
  "Builds the decklist display box for open decklists"
  [game-state]
  (let [show-decklists (r/cursor app-state [:display-decklists])]
    (fn [game-state]
      (when (and @show-decklists
                 (get-in @game-state [:decklists]))
        (let [corp-list (or (get-in @game-state [:decklists :corp]) {:- 1})
              runner-list (or (get-in @game-state [:decklists :runner]) {:- 1})
              precon (get-in @app-state [:current-game :precon])]
          [:div.decklists.blue-shade
           [:br]
           (when-let [links (when precon (precon-decklist-links (matchup-by-key precon)))]
             [:p links])
           [build-in-game-decklists corp-list runner-list]])))))

(defn build-start-box
  "Builds the start-of-game pop up box"
  [my-ident my-user my-hand prompt-state my-keep op-ident op-user op-keep me-quote op-quote my-side]
  (let [visible-quote (r/atom true)
        mulliganed (r/atom false)
        start-shown (r/cursor app-state [:start-shown])
        card-back (get-in @app-state [:options :card-back])]
    (fn [my-ident my-user my-hand prompt-state my-keep op-ident op-user op-keep me-quote op-quote my-side]
      (when (and (not @start-shown)
                 (:username @op-user)
                 (pos? (count @my-hand)))
        (let [squeeze (< 5 (count @my-hand))]
          [:div.win.centered.blue-shade.start-game
           [:div.box
            [:div.start-game.ident.column
             {:class (case @my-keep :mulligan "mulligan-me" :keep "keep-me" "")}
             (when-let [url (card-view/image-url (board-ctx) @my-ident)]
               [:img {:src     url :alt (get-title @my-ident) :onLoad #(-> % .-target js/$ .show)
                      :class   (when @visible-quote "selected")
                      :onClick #(reset! visible-quote true)}])]
            [:div.column.contestants
             [:div (:username @my-user)]
             [:div.vs "VS"]
             [:div (:username @op-user)]
             [:div.intro-blurb
              (if @visible-quote
                (str "\"" @me-quote "\"")
                (str "\"" @op-quote "\""))]]
            [:div.start-game.ident.column
             {:class (case @op-keep :mulligan "mulligan-op" :keep "keep-op" "")}
             (when-let [url (card-view/image-url (board-ctx) @op-ident)]
               [:img {:src url
                      :alt (get-title @op-ident)
                      :onLoad #(-> % .-target js/$ .show)
                      :class (when-not @visible-quote "selected")
                      :onClick #(reset! visible-quote false)}])]]
           (when (not= :spectator @my-side)
             [:div.start-hand
              [:div {:class (when squeeze "squeeze")}
               (doall (map-indexed
                        (fn [i {:keys [title] :as card}]
                          [:div.start-card-frame {:style (when squeeze
                                                           {:left (* (/ 610 (dec (count @my-hand))) i)
                                                            :position "absolute"})
                                                  :id (str "startcard" i)
                                                  :key (str (:cid card) "-" i "-" @mulliganed)}
                           [:div.flipper
                            [:div.card-back
                             [:img.start-card {:src (card-view/facedown-card-url (board-ctx) (card-side @my-ident))}]]
                            [:div.card-front
                             (when-let [url (card-view/image-url (board-ctx) card)]
                               [:div {:on-mouse-enter #(put-game-card-in-channel card zoom-channel)
                                      :on-mouse-leave #(put! zoom-channel false)}
                                [:img.start-card {:src url :alt title
                                                  :onLoad #(-> % .-target js/$ .show)
                                                  :onError #(-> % .-target js/$ .hide)}]])]]
                           (when-let [elem (.querySelector js/document (str "#startcard" i))]
                             (js/setTimeout #(.add (.-classList elem) "flip") (+ 1000 (* i 300))))])
                        @my-hand))]])
           [:div.mulligan
            (if (or (= :spectator @my-side)
                  (and @my-keep @op-keep))
              [cond-button [tr-span (if (= :spectator @my-side)
                                      [:game_close "Close"]
                                      [:game_start "Start Game"])]
               true #(swap! app-state assoc :start-shown true)]
              [:<>
               ^{:key "keepbtn"} [cond-button [tr-span [:game_keep "Keep"]]
                                  (= :mulligan (:prompt-type @prompt-state))
                                  #(send-command "choice" {:eid (prompt-eid (:side @game-state))
                                                           :choice {:uuid (->> (:choices @prompt-state)
                                                                            (filter (fn [c] (= "Keep" (:value c))))
                                                                            first
                                                                            :uuid)}})]
               ^{:key "mullbtn"} [cond-button [tr-span [:game_mulligan "Mulligan"]]
                                  (= :mulligan (:prompt-type @prompt-state))
                                  #(do (send-command "choice" {:eid (prompt-eid (:side @game-state))
                                                               :choice {:uuid (->> (:choices @prompt-state)
                                                                                (filter (fn [c] (= "Mulligan" (:value c))))
                                                                                first
                                                                                :uuid)}})
                                     (reset! mulliganed true))]])]
           [:br]
           [:button.win-right {:on-click #(swap! app-state assoc :start-shown true) :type "button"} "✘"]])))))

(defn- card-title-prompt
  [choices]
  (let [state (r/atom {:value ""})
        !input-ref (atom nil)
        fill! (fn [match]
                (swap! state assoc :value match)
                (reset-completions state)
                (when-let [input @!input-ref] (.focus input)))
        submit! (fn []
                  (send-command "choice" {:eid (prompt-eid (:side @game-state))
                                          :choice (:value @state)}))]
    (fn [choices]
      (let [{:keys [value completions completion-highlight]} @state]
        [:div
         [:div.card-title-select
          [:input#card-title
           {:placeholder "Enter a card title"
            :autoComplete "off"
            :auto-focus true
            :value value
            :ref #(reset! !input-ref %)
            :on-change #(let [input-value (.. % -target -value)
                              matches (if (s/blank? input-value)
                                        []
                                        (find-matches (:autocomplete choices) input-value))]
                          (swap! state assoc
                                 :value input-value
                                 :completion-highlight nil
                                 :completions (mapv (fn [match]
                                                      {:display-text match
                                                       :on-select (fn [] (fill! match))})
                                                    matches)))
            :on-key-down
            (fn [e]
              (let [n (count completions)
                    chosen (cond
                             completion-highlight (nth completions completion-highlight)
                             (= 1 n) (first completions))]
                (case (.-key e)
                  "ArrowDown" (when (pos? n)
                                (.preventDefault e)
                                (swap! state update :completion-highlight #(if % (mod (inc %) n) 0)))
                  "ArrowUp" (when (pos? n)
                              (.preventDefault e)
                              (swap! state update :completion-highlight #(if % (mod (dec %) n) (dec n))))
                  ("Tab" "ArrowRight") (when chosen
                                         (.preventDefault e)
                                         ((:on-select chosen)))
                  "Enter" (do (.preventDefault e)
                              (.stopPropagation e)
                              (when chosen ((:on-select chosen)))
                              (when-not completion-highlight (submit!)))
                  "Escape" (reset-completions state)
                  nil)))}]
          [game-log/completions !input-ref state]]
         [:button#card-submit {:on-click #(submit!)}
          [tr-span [:game_ok "OK"]]]]))))

(defn button-pane [{:keys [side prompt-state]}]
  (let [show-discard? (r/track (fn [] (get-in @prompt-state [:show-discard])))
        prompt-type (r/track (fn [] (get-in @prompt-state [:prompt-type])))
        discard-opened-by-system (r/atom false)
        show-opponent-discard? (r/track (fn [] (get-in @prompt-state [:show-opponent-discard])))
        opponent-discard-opened-by-system (r/atom false)]
    (r/create-class
      {:display-name "button-pane"

       :component-did-update
       (fn []
         (cond @show-discard? (do (-> ".me .discard-container .popup" js/$ .fadeIn)
                                  (reset! discard-opened-by-system true))
               @discard-opened-by-system (do (-> ".me .discard-container .popup" js/$ .fadeOut)
                                             (reset! discard-opened-by-system false)))
         (cond @show-opponent-discard? (do (-> ".opponent .discard-container .popup" js/$ .fadeIn)
                                           (reset! opponent-discard-opened-by-system true))
               @opponent-discard-opened-by-system (do (-> ".opponent .discard-container .popup" js/$ .fadeOut)
                                                      (reset! opponent-discard-opened-by-system false)))

         (if (= :select @prompt-type)
           (set! (.-cursor (.-style (.-body js/document))) "url('/img/gold_crosshair.png') 12 12, crosshair")
           (set! (.-cursor (.-style (.-body js/document))) "default")))

       :reagent-render
       (fn [{:keys [side]}]
         [button-pane-view/button-pane
          (assoc (board-ctx) :menu-source (:source @card-menu) :card-title-prompt card-title-prompt)
          @game-state side])})))

(defn- time-until
  "Helper method for timer. Computes how much time is left until `end`"
  [end]
  (let [now (inst/now)
        diff (duration/between now end)
        total-seconds (duration/get diff chrono/seconds)
        minutes (abs (quot total-seconds 60))
        seconds (mod (abs total-seconds) 60)
        positive (pos? total-seconds)]
        {:minutes minutes :seconds seconds :pos positive}))

(defn- warning-class
  "Styling for the timer display."
  [{:keys [minutes pos]}]
  (if pos
    (condp >= minutes
      2 "red"
      5 "yellow"
      nil)
    "danger"))

(defn time-remaining
  "Component which displays a readout of the time remaining on the timer."
  [start-date timer hidden]
  (let [end-time (-> start-date
                     (inst/parse)
                     (inst/plus timer chrono/minutes))
        remaining (r/atom nil)
        interval (r/atom nil)]
    (r/create-class
      {:component-did-mount
       (fn []
         (reset! interval
                 ;; Update timer at most every 1 sec
                 (js/setInterval #(reset! remaining (time-until end-time)) 1000)))
       :component-will-unmount
       (fn []
         (js/clearInterval @interval)
         (reset! interval nil))
       :reagent-render
       (fn []
         (when (and @remaining (not @hidden))
           [:span.float-center.timer
            {:class (warning-class @remaining)}
            (when-not (:pos @remaining) "-")
            (:minutes @remaining) [tr-span [:game_minutes "m:"]]
            (:seconds @remaining) [tr-span [:game_seconds-remaining "s remaining"]]]))})))

(defn- time-since
  "Helper method for match duration. Computes how much time since game start"
  [start]
  (let [start-time (-> start
                       (inst/parse))
        now (inst/now)
        diff (duration/between start-time now)
        total-seconds (duration/get diff chrono/seconds)
        minutes (abs (quot total-seconds 60))
        seconds (mod (abs total-seconds) 60)]
    {:minutes minutes :seconds seconds}))

(defn- time-left-in-round
  "Helper method for match duration. Computes how much time since game start"
  [end]
  (let [end-time (-> end
                     (inst/parse))
        now (inst/now)
        diff (duration/between end-time now)
        total-seconds (duration/get diff chrono/seconds)
        minutes (abs (quot total-seconds 60))
        seconds (mod (abs total-seconds) 60)]
    {:minutes minutes :seconds seconds}))

(defn match-duration
  "Component which displays a readout of the time since the start of the match."
  [start-date hidden]
  (let [duration (r/atom nil)
        interval (r/atom nil)]
    (r/create-class
      {:component-did-mount
       (fn []
         (reset! interval
                 ;; Update timer at most every 1 sec
                 (js/setInterval #(reset! duration (time-since start-date)) 1000)))
       :component-will-unmount
       (fn []
         (js/clearInterval @interval)
         (reset! interval nil))
       :reagent-render
       (fn []
         (when (not @hidden)
           [:span.float-center.timer
            (:minutes @duration) [tr-span [:game_minutes "m:"]]
            (:seconds @duration) [tr-span [:game_seconds "s"]]]))})))

(defn- adjusted-round-end [app-state]
  (let [{:keys [room round-end-time excluded? time-extension]} (:current-game @app-state)]
    (when (and (= room "competitive")
               (not excluded?)
               round-end-time)
      (inst/plus round-end-time (duration/of-minutes (or time-extension 0))))))

(defn starting-timestamp [start-date timer]
  ;; I don't like using js/Date, but `toLocalTimeString`
  ;; is just too convenient
  (let [hide-timer (r/atom false)]
    (fn []
      (let [round-end (adjusted-round-end app-state)
            round-end-date (when round-end (js/Date. (inst/to-epoch-milli round-end)))
            extension (get-in @app-state [:current-game :time-extension] 0)]
        (if round-end
          [:div.panel.blue-shade.timestamp
           [tr-element :span.float-center
            [:game_round-end "Round end"] {:timestamp (.toLocaleTimeString round-end-date)}]
           (when (pos? extension)
             [tr-element :span.float-center
              [:game_round-extension (str "(includes " extension "m time extension)")]
              {:extension extension}])]

          [:div.panel.blue-shade.timestamp
           [tr-element :span.float-center
            [:game_game-start "Game start"] {:timestamp (.toLocaleTimeString (js/Date. start-date))}]
           [:<>
            [:span.pm {:on-click #(swap! hide-timer not)}
             (if @hide-timer "+" "-")]
            (if timer [:span {:on-click #(swap! hide-timer not)}
                       [time-remaining start-date timer hide-timer]]
                [:span {:on-click #(swap! hide-timer not)}
                 [match-duration start-date hide-timer]])]])))))

(defn- handle-click [{:keys [render-board?]} e]
  (when render-board?
    (when (-> e .-target (.closest ".menu-container") nil?)
      (close-card-menu))))

(defn- get-element-for-num
  [num]
  (when-let [container (or (-> js/document (.getElementsByClassName "active-menu") array-seq first)
                           (-> js/document (.getElementsByClassName "button-pane") array-seq first))]
    (let [index (if (zero? num)
                  9
                  (dec num))
          elements (if (:source @card-menu)
                     (-> container (.getElementsByTagName "li") array-seq)
                     (-> container (.getElementsByTagName "button") array-seq))]
      (nth elements index nil))))

(defn- handle-num-key-down
  [num]
  (when-let [element (get-element-for-num num)]
    (.focus element)))

(defn- handle-num-key-up
  [num]
  (when-let [element (get-element-for-num num)]
    (when (= element (.-activeElement js/document))
      (.click element)
      (.blur element))))

(defn- focus-log-input [clear-input?]
  (when-let [log-input (-> js/document (.getElementById "log-text-input"))]
    (.focus log-input)
    (when clear-input?
      (set! (.-value log-input) ""))))

(defn- handle-key-down [{:keys [render-board?]} e]
  (when render-board?
    (let [active-element-type (.-type (.-activeElement js/document))
          not-text-input? (not= "text" active-element-type)
          can-focus? (-> js/document .-activeElement js/$ (.attr "tabindex"))]
      (case (.-key e)
        "Escape" (do (-> js/document .-activeElement .blur)
                     (close-card-menu))
        "Enter" (when-not (or active-element-type
                              can-focus?)
                  (focus-log-input false)
                  (.preventDefault e))
        "/" (when not-text-input?
              (focus-log-input true))
        ("1" "2" "3" "4" "5" "6" "7" "8" "9" "0")
        (when not-text-input?
          (handle-num-key-down (str->int (.-key e))))
        ;; else
        nil))))

(defn- handle-key-up [{:keys [side active-player render-board?
                             corp-phase-12 runner-phase-12
                             end-turn run
                             encounters active-page]} e]
  (when (and render-board?
             (not= "text" (.-type (.-activeElement js/document))))
    (let [clicks (:click (@side @game-state))
          active-player-kw @active-player
          prompt-state (:prompt-state (@side @game-state))
          prompt-type (:prompt-type prompt-state)
          no-action (or (:no-action @run)
                        (:no-action @encounters))]
      (case (.-key e)
        " " (cond
              ;; keep default space behavior for focusable items
              (or (.-type (.-activeElement js/document))
                  (-> js/document .-activeElement js/$ (.attr "tabindex")))
              nil
              ;; continue run
              (or @run
                  @encounters)
              (when (and (or (not prompt-state)
                             (= :run prompt-type))
                         (not= @side no-action))
                (send-command "continue")
                (.stopPropagation e))
              ;; no action for prompt
              prompt-state
              nil
              ;; click for credits
              (pos? clicks)
              (do (send-command "credit")
                  (.stopPropagation e))
              ;; end turn
              (and (= active-player-kw @side)
                   (not (or @runner-phase-12 @corp-phase-12))
                   (zero? clicks)
                   (not @end-turn))
              (do (send-command "end-turn")
                  (close-card-menu)
                  (.stopPropagation e))
              ;; gain clicks/mandatory draw
              (and (= active-player-kw @side)
                   (or @runner-phase-12 @corp-phase-12))
              (do (send-command "end-phase-12")
                  (.stopPropagation e))
              ;; start turn
              (and (not= active-player-kw @side)
                   @end-turn)
              (do (send-command "start-turn")
                  (.stopPropagation e)))
        "Alt" (.preventDefault e)
        ("1" "2" "3" "4" "5" "6" "7" "8" "9" "0")
        (handle-num-key-up (str->int (.-key e)))
        ;; else
        nil))))

(defn gameboard []
  (let [active (r/cursor app-state [:active-page])
        start-date (r/cursor game-state [:start-date])
        timer (r/cursor game-state [:options :timer])
        run (r/cursor game-state [:run])
        encounters (r/cursor game-state [:encounters])
        side (r/cursor game-state [:side])
        turn (r/cursor game-state [:turn])
        end-turn (r/cursor game-state [:end-turn])
        corp-phase-12 (r/cursor game-state [:corp-phase-12])
        corp-post-discard (r/cursor game-state [:corp-post-discard])
        runner-phase-12 (r/cursor game-state [:runner-phase-12])
        runner-post-discard (r/cursor game-state [:runner-post-discard])
        corp (r/cursor game-state [:corp])
        runner (r/cursor game-state [:runner])
        active-player (r/cursor game-state [:active-player])
        zoom-card (r/cursor app-state [:zoom])]

    (go (while true
          (let [zoom (<! zoom-channel)]
            (swap! app-state assoc :zoom zoom))))

    (go (while true
          (let [button (<! button-channel)]
            (swap! app-state assoc :button button))))

    (r/create-class
      {:display-name "gameboard"

       :component-did-mount
       (fn [this]
         (-> js/document (.addEventListener
                           "keydown"
                           (partial handle-key-down {:render-board? (and @corp @runner @side true)})))
         (-> js/document (.addEventListener
                           "keyup"
                           (partial handle-key-up {:side side :active-player active-player :render-board? (and @corp @runner @side true)
                                                   :corp-phase-12 corp-phase-12 :runner-phase-12 runner-phase-12
                                                   :end-turn end-turn :run run
                                                   :encounters encounters})))
         (-> js/document (.addEventListener
                           "click"
                           (partial handle-click {:render-board? (and @corp @runner @side true)}))))

       :component-will-unmount
       (fn [this]
         (-> js/document (.addEventListener
                           "keydown"
                           (partial handle-key-down {:render-board? (and @corp @runner @side true)})))
         (-> js/document (.removeEventListener
                           "keyup"
                           (partial handle-key-up {:side side :active-player active-player :render-board? (and @corp @runner @side true)
                                                   :corp-phase-12 corp-phase-12 :runner-phase-12 runner-phase-12
                                                   :end-turn end-turn :run run
                                                   :encounters encounters})))
         (-> js/document (.addEventListener
                           "click"
                           (partial handle-click {:render-board? (and @corp @runner @side true)}))))

       :reagent-render
       (fn []
         (when (and @corp @runner @side true)
           (let [me-side (if (= :spectator @side)
                           (or (spectate-side) :corp)
                           @side)
                 op-side (utils/other-side me-side)
                 me (r/cursor game-state [me-side])
                 opponent (r/cursor game-state [op-side])
                 me-hand (r/cursor game-state [me-side :hand])
                 me-user (r/cursor game-state [me-side :user])
                 op-user (r/cursor game-state [op-side :user])
                 prompt-state (r/cursor game-state [me-side :prompt-state])
                 me-ident (r/cursor game-state [me-side :identity])
                 op-ident (r/cursor game-state [op-side :identity])
                 me-keep (r/cursor game-state [me-side :keep])
                 op-keep (r/cursor game-state [op-side :keep])
                 me-quote (r/cursor game-state [me-side :quote])
                 op-quote (r/cursor game-state [op-side :quote])]
             [board-view/board (board-ctx) @game-state me-side
              {:overlays [:<>
                          [build-start-box me-ident me-user me-hand prompt-state me-keep op-ident op-user op-keep me-quote op-quote side]
                          [build-decks-box game-state]
                          [build-win-box game-state]]
               :right-pane [:div.right-pane
                            [card-zoom-view zoom-card]
                            (if (:replay @game-state)
                              [content-pane :log :settings :notes :notes-shared]
                              [content-pane :log :settings :run-timing :turn-timing])]
               :timestamp (when-not (:replay @game-state)
                            [starting-timestamp @start-date @timer])
               :button-pane (when (or (not= @side :spectator)
                                      (and (spectator-view-hidden?) (spectate-side)))
                              [button-pane {:side me-side :active-player active-player :run run :encounters encounters
                                            :end-turn end-turn :runner-phase-12 runner-phase-12
                                            :corp-phase-12 corp-phase-12 :corp corp :runner runner
                                            :runner-post-discard runner-post-discard
                                            :corp-post-discard corp-post-discard
                                            :me me :opponent opponent :prompt-state prompt-state}])
               :bottom (when (:replay @game-state)
                         [:div.bottompane
                          [replay-panel]])}])))})))

(defonce sfx (r/track #(select-keys @game-state [:sfx :sfx-current-id])))
(defonce trigger-sfx (r/track! #(update-audio @sfx)))
