(ns nr.gameboard.board
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljc.java-time.duration :as duration]
   [cljc.java-time.instant :as inst]
   [cljc.java-time.temporal.chrono-unit :as chrono]
   [cljs.core.async :refer [<! chan put!] :as async]
   [clojure.string :as s :refer [capitalize ends-with? join
                                 starts-with?]]
   [game.core.card :refer [active? agenda? asset? basic-action?
                           can-be-advanced?
                           corp-installable-type? corp? faceup?
                           get-counters get-title ice? identity?
                           in-discard? in-hand? in-play-area? in-scored?
                           installed? operation? program? rezzed? runner?
                           upgrade?]]
   [jinteki.preconstructed :refer [matchup-by-key]]
   [jinteki.utils :refer [add-cost-to-label is-tagged? select-non-nil-keys
                          str->int] :as utils]
   [nr.appstate :refer [app-state current-gameid]]
   [nr.cardbrowser :refer [card-as-text]]
   [nr.end-of-game-stats :refer [build-game-stats]]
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
   [jinteki.i18n :refer [tr tr-game-prompt tr-side tr-element tr-span]]
   [nr.utils :refer [card-colors-class card-colors-custom-style
                     checkbox-button cond-button
                     map-longest precon-decklist-links
                     render-message]]
   [views.gameboard.card :as card-view :refer [card-side playable?]]
   [views.gameboard.stats :as stats]
   [views.gameboard.zones :as zones :refer [remote->num]]
   [views.utils :refer [banned-span render-icons]]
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

(defn- any-prompt-open?
  [side]
  (if (= side :corp)
    @corp-prompt-state
    @runner-prompt-state))

(defn- all-active-cards
  ([]
   (let [ids [(get-in @game-state [:corp :identity])
              (get-in @game-state [:runner :identity])]
         score-areas (concat (get-in @game-state [:corp :scored])
                             (get-in @game-state [:runner :scored]))
         servers (let [s (vals (get-in @game-state [:corp :servers]))]
                   (concat (mapcat :ices s) (mapcat :content s)))
         rig (concat (get-in @game-state [:runner :rig :program])
                     (get-in @game-state [:runner :rig :resource])
                     (get-in @game-state [:runner :rig :hardware])
                     (get-in @game-state [:runner :rig :facedown]))
         play-areas (concat (get-in @game-state [:corp :play-area])
                            (get-in @game-state [:runner :play-area]))
         currents (concat (get-in @game-state [:corp :current])
                          (get-in @game-state [:runner :current]))]
     (all-active-cards (concat ids score-areas servers rig play-areas currents))))
  ([candidates]
   (let [hosted-cards (apply concat (map :hosted candidates))]
     (if (seq hosted-cards)
       (concat candidates (all-active-cards hosted-cards))
       candidates))))

(defn- matching-cards [cids]
  (let [active-cards (all-active-cards)
        cids (into #{} cids)]
    (filterv #(cids (:cid %)) (all-active-cards))))

(defonce button-channel (chan))

(defn open-card-menu
  ([source] (open-card-menu source nil))
  ([source ghost]
   (swap! card-menu assoc :source source :ghost ghost)))

(defn close-card-menu []
  (swap! card-menu dissoc :source :keep-menu-open))

(defn action-list
  [{:keys [zone advancementcost current-advancement-requirement] :as card}]
  (r/with-let [active-player (r/cursor game-state [:active-player])
               side (r/cursor game-state [:side])]
    (cond->> []
      ;; advance
      (can-be-advanced? card)
      (cons "advance")
      ;; score
      (and (agenda? card)
           (#{:servers :onhost} (first zone))
           (= (keyword @active-player) @side)
           (>= (get-counters card :advancement)
               (or current-advancement-requirement advancementcost)))
      (cons "score")
      ;; trash
      (or (ice? card) (program? card))
      (cons "trash")
      ;; rez
      (and (or (asset? card) (ice? card) (upgrade? card))
           (not (rezzed? card)))
      (cons "rez")
      ;; derez
      (and (or (asset? card) (ice? card) (upgrade? card))
           (rezzed? card))
      (cons "derez"))))

(def click-card-keys
  [:cid :side :host :type :zone :ghost :flashback-fake-in-hand])

(defn card-for-click [card]
  (select-non-nil-keys
    (if (:host card) (update card :host card-for-click) card)
    click-card-keys))

(defn handle-abilities
  [side {:keys [abilities corp-abilities runner-abilities subroutines facedown] :as card}]
  (let [actions (action-list card)
        c (+ (count actions) (count abilities))
        card-side (card-side card)]
    (swap! card-menu dissoc :keep-menu-open)
    (when-not (and (= card-side :runner) facedown)
      (cond

        ;; Toggle abilities panel
        (or (< 1 c)
            (pos? (+ (count corp-abilities)
                     (count runner-abilities)
                     (count subroutines)))
            (some #{"rez" "derez" "advance" "trash"} actions)
            (and (corp? card)
                 (not (faceup? card))))
        (do (when (= side card-side)
              (if (and (= (:cid card) (:source @card-menu))
                       (= (:ghost card) (:ghost @card-menu)))
                (close-card-menu)
                (open-card-menu (:cid card) (:ghost card))))
            (when (and (= :runner card-side)
                       (= :corp side)
                       corp-abilities)
              (if (= (:cid card) (:source @card-menu))
                (close-card-menu)
                (open-card-menu (:cid card) (:ghost card))))
            (when (and (= :corp card-side)
                       (= :runner side)
                       (or subroutines runner-abilities))
              (if (= (:cid card) (:source @card-menu))
                (close-card-menu)
                (open-card-menu (:cid card) (:ghost card)))))

        ;; Trigger first (and only) ability / action
        (and (= c 1)
             (= side card-side))
        (if (= (count abilities) 1)
          (when (playable? (first abilities))
            (send-command "ability" {:card (card-for-click card) :ability 0}))
          (send-command (first actions) {:card (card-for-click card)}))))))

(defn- prompt-button-from-card?
  [clicked-card {:keys [card msg prompt-type choices] :as prompt-state}]
  (when-not (or (some #{:counter :card-title :number} choices)
                (= :credit choices)
                (= :trace prompt-type))
    (some (fn [{:keys [_ uuid value]}]
            (when (= (:cid value) (:cid clicked-card)) uuid))
          choices)))

(defn send-play-command [{:keys [zone] :as card} shift-key-held]
  (if (and (in-discard? card) (:flashback-fake-in-hand card))
    (send-command "flashback" {:card (card-for-click card) :shift-key-held shift-key-held})
    (send-command "play" {:card (card-for-click card) :shift-key-held shift-key-held})))

(defn handle-card-click [{:keys [zone] :as card} shift-key-held]
  (let [side (:side @game-state)]
    (when (not-spectator?)
      (cond
        ;; Selecting card
        (= :select (get-in @game-state [side :prompt-state :prompt-type]))
        (send-command "select" {:card (card-for-click card) :eid (prompt-eid side) :shift-key-held shift-key-held})

        ;; A selectable card is clicked outside of a select prompt (ie it's a button on a choices prompt)
        (contains? (into #{} (get-in @game-state [side :prompt-state :selectable])) (:cid card))
        (send-command "choice" {:eid (prompt-eid side) :choice {:uuid (prompt-button-from-card? card (get-in @game-state [side :prompt-state]))}})

        ;; Card is an identity of player's side
        (and (identity? card)
             (= side (card-side card)))
        (handle-abilities side card)

        ;; Runner clicking on a runner card
        (and (= side :runner)
             (runner? card)
             (not (any-prompt-open? side))
             (or (and (in-hand? card)
                      (playable? card))
                 (:playable-as-if-in-hand card)
                 (and (in-discard? card)
                      (:flashback-playable card))))
        (send-play-command (card-for-click card) shift-key-held)

        ;; Corp clicking on a corp card
        (and (= side :corp)
             (corp? card)
             (not (any-prompt-open? side))
             (or (and (in-hand? card)
                      (playable? card))
                 (and (in-discard? card)
                      (operation? card)
                      (:flashback-fake-in-hand card)
                      (:flashback-playable card))))
        (if (operation? card)
          (send-play-command (card-for-click card) shift-key-held)
          (if (= (:cid card) (:source @card-menu))
            (do (send-command "generate-install-list" nil)
                (close-card-menu))
            (do (send-command "generate-install-list" {:card (card-for-click card)
                                                       :shift-key-held shift-key-held})
                (open-card-menu (:cid card)))))

        :else
        (case (first zone)
          (:current :onhost :play-area :scored :servers :rig)
          (handle-abilities side card)
          ; else
          nil)))))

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
                       {:on-change #(send-command "set-property" {:key key :value (.. % -target -checked)})})))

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

(defn- card-menu-item
  "Creates a li item for a card menu using the given id and key.
   Performs the function provided on click or pressing the Enter or Space keys"
  ([label func] (card-menu-item label func true))
  ([label func enabled]
   (if enabled
     [:li {:tab-index 0
           :on-click func
           :on-key-down #(when (= "Enter" (.-key %))
                           (func))
           :on-key-up #(when (= " " (.-key %))
                         (func))}
      label]
     [:li.disabled label])))

(defn server-menu
  "The pop-up on a card in hand when clicked"
  [card]
  (r/with-let [install-list (r/cursor game-state [:corp :install-list])]
    (let [active-menu? (= (:cid card) (:source @card-menu))]
      (when (and @install-list active-menu?)
        [:div.panel.blue-shade.servers-menu {:class "active-menu"
                                             :style {:display "inline"}}
         [:ul (doall
               (map-indexed
                (fn [_ label]
                  ^{:key label}
                  [card-menu-item (if (:cid label)
                                    (:title label)
                                    (tr-game-prompt label))
                   #(do (close-card-menu)
                        (if (= "Expend" label)
                          (send-command "expend" {:card card :server label})
                          (send-command "play" {:card card :server label})))])
                @install-list))]]))))

(defn list-abilities
  [ab-type card abilities]
  (doall
    (map-indexed
      (fn [i ab]
        (let [command (case ab-type
                        :runner "runner-ability"
                        :corp "corp-ability"
                        :ability (if (:dynamic ab) "dynamic-ability" "ability"))
              args (merge {:card card}
                          (if (:dynamic ab)
                            (select-keys ab [:dynamic :source :index])
                            {:ability i}))]
          ^{:key i}
          [card-menu-item (render-icons (add-cost-to-label ab))
           #(do (send-command command args)
                (if (:keep-menu-open ab)
                  (swap! card-menu assoc :keep-menu-open (keyword (:keep-menu-open ab)))
                  (close-card-menu)))
           (:playable ab)]))
      abilities)))

(defn check-keep-menu-open
  [card player keep-menu-open]
  (let [{:keys [credit click hand]} @player
        keep-menu-open (case @keep-menu-open
                        :while-credits-left
                        (pos? credit)

                        :while-clicks-left
                        (pos? click)

                        :while-2-clicks-left
                        (>= click 2)

                        :while-3-clicks-left
                        (>= click 3)

                        :while-4-clicks-left
                        (>= click 4)

                        :while-cards-in-hand
                        (not-empty hand)

                        :while-power-tokens-left
                        (pos? (get-counters card :power))

                        :while-2-power-tokens-left
                        (>= (get-counters card :power) 2)

                        :while-3-power-tokens-left
                        (>= (get-counters card :power) 3)

                        :while-5-power-tokens-left
                        (>= (get-counters card :power) 5)

                        :while-advancement-tokens-left
                        (pos? (get-counters card :advancement))

                        :while-agenda-tokens-left
                        (pos? (get-counters card :agenda))

                        :while-virus-tokens-left
                        (pos? (get-counters card :virus))

                        :while-2-virus-tokens-left
                        (>= (get-counters card :virus) 2)

                        :if-abilities-available
                        (pos? (+ (count (:corp-abilities card))
                                 (count (:runner-abilities card))
                                 (count (remove #(or (starts-with? (:label % "") "Toggle auto-resolve on")
                                                     (ends-with? (:label % "") "(start of turn)"))
                                                (:abilities card)))))

                        :for-agendas
                        (or (some #(= "score" %) (action-list card))          ; can score
                            (not (zero? click))) ; clicks left

                        :forever true

                         #_:else
                        false)]
    (when-not keep-menu-open (close-card-menu))
    keep-menu-open))

(defn runner-abs [card runner-abilities subroutines title]
  (when (= (:cid card) (:source @card-menu))
    [:div.panel.blue-shade.runner-abilities.active-menu {:style {:display "inline"}}
     [:button.win-right {:on-click #(close-card-menu) :type "button"} "✘"]
     (when (or (seq runner-abilities)
               (seq subroutines))
       [:span.float-center [tr-span [:game_abilities "Abilities"]] ":"])
     [:ul
      (list-abilities :runner card runner-abilities)
      (when (seq subroutines)
        [card-menu-item [tr-span [:game_let-subs-fire "Let unbroken subroutines fire"]]
         #(do (send-command "system-msg"
                            {:msg (str "indicates to fire all unbroken subroutines on " title)})
              (close-card-menu))])]
     (when (seq subroutines)
       [:span.float-center [tr-span [:game_subs "Subroutines"]] ":"])
     (doall
       (map-indexed
         (fn [i sub]
           [:span {:style {:display "block"}
                   :key i}
            [:span (cond (:broken sub)
                         {:class :disabled
                          :style {:font-style :italic}}
                         (false? (:resolve sub))
                         {:class :dont-resolve
                          :style {:text-decoration :line-through}})
             (render-icons (str " [Subroutine]" " " (:label sub)))]
            [:span.float-right
             (cond (:broken sub) [banned-span]
                   (:fired sub) "✅")]])
         subroutines))]))

(defn corp-abs [card corp-abilities]
  (when (= (:cid card) (:source @card-menu))
    [:div.panel.blue-shade.corp-abilities.active-menu {:style {:display "inline"}}
     [:button.win-right {:on-click #(close-card-menu) :type "button"} "✘"]
     (when (seq corp-abilities)
       [:span.float-center [tr-span [:game_abilities "Abilities"]] ":"])
     [:ul (list-abilities :corp card corp-abilities)]]))

(defn encounter-info-div
  "Displays encounter information including current ice strength and subroutines"
  [ice]
  (let [subtypes (sort-by #(case %
                             "Mythic" 1
                             ("Barrier" "Code Gate" "Sentry") 2
                             ("Bioroid" "Trap") 3
                             4) (:subtypes ice))
        current-strength (or (:current-strength ice)
                             (:strength ice)
                             0)
        subroutines (:subroutines ice)]
    [:div.panel.blue-shade.encounter-info {:style {:display "inline"}}
     [:span.active.float-center (get-title ice)]
     [:span.info {:style {:display "block"}} (join " - " subtypes)]
     [tr-element :span.float-center [:card-browser_strength "Strength"] {:strength current-strength}]
     [:hr]
     (when (seq subroutines)
       [:span.float-center [tr-span [:game_subs "Subroutines"]] ":"])
     (doall
       (map-indexed
         (fn [i sub]
           (let [fire-sub #(when (= :corp (:side @game-state))
                             (send-command "subroutine" {:card ice
                                                         :subroutine i})
                             (close-card-menu))]
             [:div {:key i
                    :tab-index 0
                    :on-click fire-sub
                    :on-key-down #(when (= "Enter" (.-key %))
                                    (fire-sub))
                    :on-key-up #(when (= " " (.-key %))
                                  (fire-sub))}
              [:span (cond (:broken sub)
                           {:class :disabled
                            :style {:font-style :italic}}
                           (false? (:resolve sub))
                           {:class :dont-resolve
                            :style {:text-decoration :line-through}})
               (render-icons (str " [Subroutine] " (:label sub)))]
              [:span.float-right
               (cond (:broken sub) [banned-span]
                     (:fired sub) "✅")]]))
         subroutines))]))

(defn card-abilities [card abilities subroutines]
  (r/with-let [gs-side (r/cursor game-state [:side])
               gs-player (r/cursor game-state [@gs-side])
               keep-menu-open (r/cursor card-menu [:keep-menu-open])]
    (let [actions (action-list card)]
      (when (and (= (:cid card) (:source @card-menu))
                 (= (:ghost card) (:ghost @card-menu))
                 (or (nil? (:keep-menu-open @card-menu))
                     (check-keep-menu-open card gs-player keep-menu-open))
                 (or (pos? (+ (count actions)
                              (count abilities)
                              (count subroutines)))
                     (some #{"derez" "rez" "advance" "trash"} actions)
                     (= type "ICE")))
        [:div.panel.blue-shade.abilities.active-menu {:style {:display "inline"}}
         [:button.win-right {:on-click #(close-card-menu) :type "button"} "✘"]
         (when (seq actions)
           [:span.float-center [tr-span [:game_actions "Actions"]] ":"])
         (when (seq actions)
           [:ul
            (doall
             (map-indexed
              (fn [_ action]
                (let [keep-menu-open (case action
                                       "derez" false
                                       "rez" :if-abilities-available
                                       "trash" false
                                       "advance" :for-agendas
                                       "score" false
                                       false)]
                  ^{:key action}
                  [card-menu-item (tr-game-prompt action)
                   #(do (send-command action {:card card})
                        (if keep-menu-open
                          (swap! card-menu assoc :keep-menu-open keep-menu-open)
                          (close-card-menu)))]))
              actions))])
         (when (or (seq abilities)
                   (and (active? card)
                        (seq (remove #(or (:fired %) (:broken %)) subroutines))))
           [:span.float-center [tr-span [:game_abilities "Abilities"]] ":"])
         [:ul
          (when (seq abilities)
            (list-abilities :ability card abilities))
          (when (and (active? card)
                     (seq (remove #(or (:fired %) (:broken %)) subroutines)))
            [card-menu-item [tr-span [:game_fire-unbroken "Fire unbroken subroutines"]]
             #(do (send-command "unbroken-subroutines" {:card card})
                  (close-card-menu))])]
         (when (seq subroutines)
           [:span.float-center [tr-span [:game_subs "Subroutines"]] ":"])
         (when (seq subroutines)
           [:ul
            (doall
             (map-indexed
              (fn [i sub]
                (let [fire-sub #(do (send-command "subroutine" {:card card
                                                                :subroutine i})
                                    (close-card-menu))]
                  [:li {:key i
                        :tab-index 0
                        :on-click fire-sub
                        :on-key-down #(when (= "Enter" (.-key %))
                                        (fire-sub))
                        :on-key-up #(when (= " " (.-key %))
                                      (fire-sub))}
                   [:span (cond (:broken sub)
                                {:class :disabled
                                 :style {:font-style :italic}}
                                (false? (:resolve sub))
                                {:class :dont-resolve
                                 :style {:text-decoration :line-through}})
                    (render-icons (str " [Subroutine] " (:label sub)))]
                   [:span.float-right
                    (cond (:broken sub) [banned-span]
                          (:fired sub) "✅")]]))
              subroutines))])]))))

(defn- card-menus [{:keys [side]} {:keys [abilities runner-abilities subroutines corp-abilities] :as card}]
  (let [title (get-title card)]
    (cond
      ;; install list
      (and (in-hand? card)
           (corp-installable-type? card))
      [server-menu card]
      ;; subroutines and runner abilities
      (and (= :runner side)
           (pos? (+ (count runner-abilities) (count subroutines))))
      [runner-abs card runner-abilities subroutines title]
      ;; corp abilities
      (and (= :corp side)
           (pos? (count corp-abilities)))
      [corp-abs card corp-abilities]
      ;; regular card abilities
      (= (card-side card) side)
      [card-abilities card abilities subroutines])))

(def ^:private board-ctx-options
  [:card-language :card-resolution :show-alt-art :pin-base-art :card-back-display :stacked-cards
   :archives-sorted :heap-sorted :sides-overlap :ghost-trojans :runner-board-order :player-stats-icons])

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

(defn get-run-ices [gs]
  (let [server (-> (:run gs)
                   :server
                   first
                   keyword)]
    (get-in gs [:corp :servers server :ices])))

(defn get-current-ice [gs]
  (let [run-ice (get-run-ices gs)
        pos (get-in gs [:run :position])
        phase (get-in gs [:run :phase])
        encounter-ice (-> gs :encounters :ice)
        get-ice-from-pos? (or (= :movement phase)
                              (get-in gs [:run :approached-ice-in-position?]))]
    (or encounter-ice
        (when (and get-ice-from-pos?
                   pos
                   (pos? pos)
                   (<= pos (count run-ice)))
          (nth run-ice (dec pos))))))

(defn phase->title
  [phase]
  (case phase
    :initiation      [:game_initiation "Initiation"]
    :approach-ice    [:game_approach-ice "Approach ice"]
    :approach-server [:game_approach-server "Approach server"]
    :encounter-ice   [:game_encounter-ice "Encounter ice"]
    :movement        [:game_movement "Movement"]
    :success         [:game_success "Success"]
    [:game_unknown-phase "Unknown phase"]))

(defn phase->next-phase-title
  ([run] (phase->next-phase-title (:phase @run) (:position @run)))
  ([phase position]
   (case phase
     :initiation (tr [:game_approach-ice "Approach ice"])
     :approach-ice (if (rezzed? (get-current-ice @game-state))
                     (tr [:game_encounter-ice "Encounter ice"])
                     (tr [:game_movement "Movement"]))
     :encounter-ice (tr [:game_movement "Movement"])
     :movement (if (zero? position)
                  (tr [:game_success "Success"])
                  (tr [:game_approach-ice "Approach ice"]))
     :success (tr [:game_run-ends "Run ends"])
     ;; Error
     (tr [:game_no-current-run "No current run"]))))

(defn corp-run-div
  [run encounters]
  (r/with-let [phase (r/cursor run [:phase])
               active-button (r/cursor app-state [:button])
               display-encounter-info (r/cursor app-state [:options :display-encounter-info])
               pass-on-rez (r/cursor app-state [:options :pass-on-rez])]
    (let [ice (get-current-ice @game-state)]
      [:div.panel.blue-shade
       (when (and @encounters
                  ice)
         [:<>
          [:div {:style {:text-align "center"}
                 :on-mouse-over #(card-highlight-mouse-over % ice button-channel)
                 :on-mouse-out #(card-highlight-mouse-out % ice button-channel)}
           [tr-span [:game_encounter-ice "Encounter ice"]] ": " (render-message (get-title ice))]
          [:hr]
          (when (or @active-button @display-encounter-info)
            [encounter-info-div ice])])
       (when @run
         [:h4 [tr-span [:game_current-phase "Current phase"]] ":" [:br] [tr-span (phase->title @phase)]])

       (cond
         (and (= :approach-ice @phase)
              ice)
         [cond-button
          [:span [tr-span [:game_rez "Rez"]] " " (get-title ice)]
          (not (rezzed? ice))
          #(send-command "rez" {:card ice
                                :press-continue @pass-on-rez})]

         (or (= :encounter-ice @phase)
             @encounters)
         [cond-button
          [tr-span [:game_fire-unbroken "Fire unbroken subroutines"]]
          (and (seq (:subroutines ice))
               (some #(and (not (:broken %))
                           (not (:fired %))
                           (:resolve % true))
                     (:subroutines ice)))
          #(send-command "unbroken-subroutines" {:card ice})])

       (cond
         @encounters
         ;;Encounter continue button
         (let [pass-ice? (and (= :encounter-ice @phase)
                              (= 1 (:encounter-count @encounters)))]
           [cond-button
            (if pass-ice?
              [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title run)}]
              [tr-span [:game_continue "Continue"]])
            (not= :corp (:no-action @encounters))
            #(send-command "continue")])

         ;; initiation
         (= :initiation @phase)
         ;; TODO - should these trs be refactored to not double-process?
         [cond-button
          [tr-span [:game_continue-to "Continue to"]
           {:phase (if (zero? (:position @run))
                     (tr [:game_approach-server "Approach server"])
                     (tr [:game_approach-ice "Approach ice"]))}]
          (not= :corp (:no-action @run))
          #(send-command "continue")]

         ;;Non-encounter continue button
         :else
         [cond-button
          (if (or (:next-phase @run)
                  (zero? (:position @run)))
            [tr-span [:game_no-further "No further actions"]]
            [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title run)}])
          (and (not= :initiation @phase)
               (not= :success @phase)
               (not= :corp (:no-action @run)))
          #(send-command "continue")])

       (when (and @run
                  (<= (:encounter-count @encounters) 1)
                  (not= :success @phase))
         [checkbox-button
          [tr-span [:game_stop-auto-pass "Stop auto-passing priority"]]
          [tr-span [:game_auto-pass "Auto-pass priority"]]
          (:corp-auto-no-action @run)
          #(send-command "toggle-auto-no-action")])])))

(defn runner-run-div
  [run encounters]
  (r/with-let [phase (r/cursor run [:phase])
               next-phase (r/cursor run [:next-phase])]
    (let [ice (get-current-ice @game-state)
          pass-ice? (and (= :encounter-ice @phase)
                         (= 1 (:encounter-count @encounters)))]
      [:div.panel.blue-shade
       (when (and @encounters
                  ice)
         [:<>
          [:div {:style {:text-align "center"}
                 :on-mouse-over #(card-highlight-mouse-over % ice button-channel)
                 :on-mouse-out #(card-highlight-mouse-out % ice button-channel)}
           [tr-span [:game_encounter-ice "Encounter ice"]] ": " (render-message (get-title ice))]
          [:hr]
          (when (or (:button @app-state)  (get-in @app-state [:options :display-encounter-info]))
            [encounter-info-div ice])])
       (when @run
         [:h4 [tr-span [:game_current-phase "Current phase"]] ":" [:br] [tr-span (phase->title @phase)]])

       (cond
         (and (:next-phase @run)
              (not= :initiation @phase))
         [cond-button
          [tr-span (phase->title @next-phase)]
          (and @next-phase
               (not (:no-action @run)))
          #(send-command "start-next-phase")]

         (= :initiation @phase)
         [cond-button
          [tr-span [:game_continue-to "Continue to"] {:phase (if (zero? (:position @run))
                                                               (tr [:game_approach-server "Approach server"])
                                                               (tr [:game_approach-ice "Approach ice"]))}]
          (not= :runner (:no-action @run))
          #(send-command "continue")]

         (and (not @next-phase)
              (not (zero? (:position @run)))
              (not @encounters))
         [cond-button
          [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title run)}]
          (not= :runner (:no-action @run))
          #(send-command "continue")]

         (and (zero? (:position @run))
              (not @encounters)
              (= :movement @phase))
         [cond-button [tr-span [:game_breach-server "Breach server"]]
          (not= :runner (:no-action @run))
          #(send-command "continue")])

       (when @encounters
         [cond-button
          [tr-span [:game_let-subs-fire "Let unbroken subroutines fire"]]
          (and (seq (:subroutines ice))
               (some #(and (not (:broken %))
                           (not (:fired %))
                           (:resolve % true))
                     (:subroutines ice)))
          #(send-command "system-msg"
                         {:msg (str "indicates to fire all unbroken subroutines on " (get-title ice))})])

       (when @encounters
         [cond-button
          (if pass-ice?
            [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title run)}]
            [tr-span [:game_continue "Continue"]])
          (not= :runner (:no-action @encounters))
          #(send-command "continue")])

       (when (and @run
                  (not (:forced-encounter @game-state))
                  (not= :success @phase))
         [cond-button
          [tr-span [:game_jack-out "Jack Out"]]
          (and (= :movement @phase)
               (not (:cannot-jack-out @run))
               (not= :runner (:no-action @run)))
          #(send-command "jack-out")])])))

(defn run-div
  [side run encounters]
  (if (= side :corp)
    [corp-run-div run encounters]
    [runner-run-div run encounters]))

(defn trace-div
  [{:keys [base strength player link bonus choices corp-credits runner-credits unbeatable beat-trace] :as prompt-state}]
  (r/with-let [!value (r/atom 0)]
    [:div
     (when base
       ;; This is the initial trace prompt
       (if (nil? strength)
         (if (= :corp player)
           ;; This is a trace prompt for the corp, show runner link + credits
           [:div.info [tr-side "Runner"] ": " link [:span {:class "anr-icon link"}]
            " + " runner-credits [:span {:class "anr-icon credit"}]]
           ;; Trace in which the runner pays first, showing base trace strength and corp credits
           [:div.info [tr-span [:game_trace "Trace"]] ": " (if bonus (+ base bonus) base)
            " + " corp-credits [:span {:class "anr-icon credit"}]])
         ;; This is a trace prompt for the responder to the trace, show strength
         (if (= :corp player)
           [:div.info "vs Trace: " strength]
           [:div.info "vs Runner: " strength [:span {:class "anr-icon link"}]])))
     [:div.credit-select
      ;; Inform user of base trace / link and any bonuses
      (when base
        (if (nil? strength)
          (if (= :corp player)
            (let [strength (if bonus (+ base bonus) base)]
              [:span (str strength " + ")])
            [:span link " " [:span {:class "anr-icon link"}] " + " ])
          (if (= :corp player)
            [:span link " " [:span {:class "anr-icon link"}] " + " ]
            (let [strength (if bonus (+ base bonus) base)]
              [:span strength " + "]))))
      [:select#credit {:value @!value
                       :on-change #(reset! !value (.. % -target -value))
                       :onKeyUp #(when (= "Enter" (.-key %))
                                   (-> "#trace-submit" js/$ .click)
                                   (.stopPropagation %))}
       (doall (for [i (range (inc choices))]
                [:option {:value i :key i} i]))]
      [tr-span [:game_credits "credits"]]]
     (when (or unbeatable beat-trace)
       (let [beat-vec (if unbeatable
                        [:game_unbeatable "Make Unbeatable"]
                        [:game_beat-trace "Beat Trace"])]
         [:button#trace-unbeatable
          {:on-click #(reset! !value (or unbeatable beat-trace))}
          [:div [tr-span beat-vec] " (" (or unbeatable beat-trace) [:span {:class "anr-icon credit"}] ")"]]))
     [:button#trace-submit {:on-click #(send-command "choice" {:eid (prompt-eid (:side @game-state)) :choice (-> "#credit" js/$ .val str->int)})}
      [tr-span [:game_ok "OK"]]]]))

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

(defn prompt-div
  [{:keys [card msg prompt-type choices offer-bad-pub? selectable] :as prompt-state}]
  (let [id (atom 0)]
    [:div.panel.blue-shade.prompt
     (when (and card (not (basic-action? card)))
       [:<>
        (if (or (nil? (:side card))
                (installed? card)
                (in-scored? card)
                (in-play-area? card))
          [:div {:style {:text-align "center"}
                 :on-mouse-over #(card-highlight-mouse-over % card button-channel)
                 :on-mouse-out #(card-highlight-mouse-out % card button-channel)}
           [tr-span [:game_card "Card"]] ": " (render-message (get-title card))]
          [:div.prompt-card-preview [card-view card false]])
        [:hr]])
     [:h4 (render-message msg)]
     (cond
       ;; number prompt
       (:number choices)
       (let [n (:number choices)]
         [:div
          [:div.credit-select
           [:select#credit {:default-value (:default choices 0)
                            :onKeyUp #(when (= "Enter" (.-key %))
                                        (-> "#number-submit" js/$ .click)
                                        (.stopPropagation %))}
            (doall (for [i (range (:minimum choices 0) (inc n))]
                     [:option {:key i :value i} i]))]]
          [:button#number-submit {:on-click #(send-command "choice"
                                                           {:eid (prompt-eid (:side @game-state))
                                                            :choice (-> "#credit" js/$ .val str->int)})}
           [tr-span [:game_ok "OK"]]]])

       ;; trace prompts require their own logic
       (= :trace prompt-type)
       [trace-div prompt-state]

       ;; choice of number of credits
       (= :credit choices)
       (let [n (get-in @game-state [(:side @game-state) :credit])]
         [:div
          [:div.credit-select
           [:select#credit {:default-value (:default choices 0)
                            :onKeyUp #(when (= "Enter" (.-key %))
                                        (-> "#credit-submit" js/$ .click)
                                        (.stopPropagation %))}
            (doall (for [i (range (inc n))]
                     [:option {:key i :value i} i]))]]
          [:button#credit-submit {:on-click #(send-command "choice"
                                             {:eid (prompt-eid (:side @game-state)) :choice (-> "#credit" js/$ .val str->int)})}
           [tr-span [:game_ok "OK"]]]])

       ;; auto-complete text box
       (:card-title choices)
       [card-title-prompt choices]

       ;; choice of specified counters on card
       (:counter choices)
       (let [counter-type (:counter choices)
             num-counters (get-in prompt-state [:card :counter counter-type] 0)]
         [:div
          [:div.credit-select
           [:select#credit {:onKeyUp #(when (= "Enter" (.-key %))
                                        (-> "#counter-submit" js/$ .click)
                                        (.stopPropagation %))}
            (doall (for [i (range (inc num-counters))]
                     [:option {:key i :value i :data-i18n-key :game_credits} i]))]
           [tr-span [:game_credits "credits"]]]
          [:button#counter-submit {:on-click #(send-command "choice"
                                             {:eid (prompt-eid (:side @game-state)) :choice (-> "#credit" js/$ .val str->int)})}
           [tr-span [:game_ok "OK"]]]])

       ;; otherwise choice of all present choices
       :else
       (concat [(when (and (string? msg) (s/starts-with? msg "Choose a credit providing card"))
                  (doall (for [{:keys [cid title zone side]} (matching-cards selectable)]
                           [:button {:on-click #(send-command "select"
                                                              {:card {:cid cid :zone zone :side side}
                                                               :eid (prompt-eid (:side @game-state))
                                                               :shift-key-held (.-shiftKey %)})
                                     :key cid}
                            (render-message title)])))

                (when offer-bad-pub?
                  ;; TODO - translate this
                  [:button {:key "Bad Pub"
                            :on-click #(send-command "bad-pub-choice" {:eid (prompt-eid (:side @game-state))
                                                                       :shift-key-held (.-shiftKey %)})}
                   (str "Bad Publicity (" offer-bad-pub? " available)")])]
               (doall (for [{:keys [idx uuid value]} choices
                            :when (not= value "Hide")]
                        [:button {:key idx
                                  :on-click #(do (send-command "choice" {:eid (prompt-eid (:side @game-state)) :choice {:uuid uuid}})
                                                 (card-highlight-mouse-out % value button-channel))
                                  :on-mouse-over
                                  #(card-highlight-mouse-over % value button-channel)
                                  :on-mouse-out
                                  #(card-highlight-mouse-out % value button-channel)}
                         (render-message (or (not-empty (get-title value)) value))]))))]))

(defn basic-actions [{:keys [side active-player end-turn runner-phase-12 corp-phase-12 me runner-post-discard corp-post-discard]}]
  (let [phase-12 (or @runner-phase-12 @corp-phase-12)
        post-discard (or @corp-post-discard @runner-post-discard)
        phase-locked (or phase-12 post-discard)]
    [:div.panel.blue-shade
     (if (= @active-player side)
       (when (and (not phase-locked) (zero? (:click @me)) (not @end-turn))
         [:button {:on-click #(do (close-card-menu)
                                  (send-command "end-turn"))}
          [tr-span [:game_end-turn "End Turn"]]])
       (when (and @end-turn (not post-discard))
         [:button {:on-click #(do
                                (swap! app-state assoc :start-shown true)
                                (send-command "start-turn"))}
          [tr-span [:game_start-turn "Start Turn"]]]))
     ;; POST-DISCARD PHASE
     (when (and (= @active-player side) post-discard)
       [cond-button
        [tr-span [:game_continue-end-turn "Continue End Turn"]]
        (if (:requires-consent post-discard)
          (not (side post-discard))
          true)
        #(send-command (if (:requires-consent post-discard)
                         "post-discard-pass-priority"
                         "end-post-discard"))])
     (when (and (not= (keyword @active-player) side) (:requires-consent post-discard))
       [cond-button
        [tr-span [:game_allow-turn-end "Allow Turn End"]]
        (not (side post-discard))
        #(send-command "post-discard-pass-priority")])
     ;; PHASE 1.2
     (when (and (= @active-player side) phase-12)
       [cond-button
        (if (= side :corp) [tr-span [:game_mandatory-draw "Mandatory Draw"]] [tr-span [:game_take-clicks "Take Clicks"]])
        (if (:requires-consent phase-12)
          (not (side phase-12))
          true)
        #(send-command (if (:requires-consent phase-12)
                         "phase-12-pass-priority"
                         "end-phase-12"))])
     (when (and (not= @active-player side) (:requires-consent phase-12))
       [cond-button
        (if (= side :runner) [tr-span [:game_allow-mandatory-draw "Allow Mandatory Draw"]] [tr-span [:game_allow-take-clicks "Allow Take Clicks"]])
        (not (side phase-12))
        #(send-command "phase-12-pass-priority")])
     ;; BASIC ACTIONS
     (when (= side :runner)
       [:div
        [cond-button [tr-span [:game_remove-tag "Remove Tag"]]
         (and (not phase-locked)
              (playable? (get-in @me [:basic-action-card :abilities 5]))
              (pos? (get-in @me [:tag :base])))
         #(send-command "remove-tag")]
        [:div.run-button.menu-container
         [cond-button [tr-span [:game_run "Run"]]
          (and (not phase-locked) (pos? (:click @me)))
          #(do (send-command "generate-runnable-zones")
               (if (= :run-button (:source @card-menu))
                 (close-card-menu)
                 (open-card-menu :run-button)))]
         [:div.panel.blue-shade.servers-menu (when (= :run-button (:source @card-menu))
                                               {:class "active-menu"
                                                :style {:display "inline"}})
          [:ul
           (let [servers (get-in @game-state [:runner :runnable-list])]
             (doall
               (map-indexed (fn [_ label]
                              ^{:key label}
                              [card-menu-item (tr-game-prompt label)
                               #(do (close-card-menu)
                                    (send-command "run" {:server label}))])
                            servers)))]]]])
     (when (= side :corp)
       [cond-button [tr-span [:game_purge "Purge"]]
        (and (not phase-locked) (playable? (get-in @me [:basic-action-card :abilities 6])))
        #(send-command "purge")])
     (when (= side :corp)
       [cond-button [tr-span [:game_trash-resource "Trash Resource"]]
        (and (not phase-locked)
             (playable? (get-in @me [:basic-action-card :abilities 5]))
             (is-tagged? game-state))
        #(send-command "trash-resource")])
     [cond-button [tr-span [:game_draw "Draw"]]
      (and (not phase-locked)
           (playable? (get-in @me [:basic-action-card :abilities 1]))
           (pos? (:deck-count @me)))
      #(send-command "draw")]
     [cond-button [tr-span [:game_gain-credit "Gain Credit"]]
      (and (not phase-locked) (playable? (get-in @me [:basic-action-card :abilities 0])))
      #(send-command "credit")]]))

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
       (fn [{:keys [side run encounters prompt-state] :as button-pane-args}]
         [:div.button-pane {:on-mouse-over #(card-preview-mouse-over % zoom-channel)
                            :on-mouse-out  #(card-preview-mouse-out % zoom-channel)}
          (cond
            (and @prompt-state (not= :run (:prompt-type @prompt-state)))
            [prompt-div @prompt-state]
            (or @run @encounters)
            [run-div side run encounters]
            :else
            [basic-actions button-pane-args])])})))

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
        zoom-card (r/cursor app-state [:zoom])
        background (r/cursor app-state [:options :background])
        custom-bg-url (r/cursor app-state [:options :custom-bg-url])
        card-colors (r/cursor app-state [:options :card-colors])
        card-custom-colors (r/cursor app-state [:options :card-custom-colors])
        labeled-unrezzed-cards (r/cursor app-state [:options :labeled-unrezzed-cards])
        labeled-cards (r/cursor app-state [:options :labeled-cards])
        card-unplayable-fade-out (r/cursor app-state [:options :card-unplayable-fade-out])
        card-hover-movement (r/cursor app-state [:options :card-hover-movement])]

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
                 ;; hands
                 me-hand (r/cursor game-state [me-side :hand])
                 me-hand-count (r/cursor game-state [me-side :hand-count])
                 op-hand (r/cursor game-state [op-side :hand])
                 op-hand-count (r/cursor game-state [op-side :hand-count])
                 me-hand-size (r/cursor game-state [me-side :hand-size])
                 op-hand-size (r/cursor game-state [op-side :hand-size])
                 ;; decks
                 me-deck (r/cursor game-state [me-side :deck])
                 me-deck-count (r/cursor game-state [me-side :deck-count])
                 op-deck (r/cursor game-state [op-side :deck])
                 op-deck-count (r/cursor game-state [op-side :deck-count])
                 ;; discards
                 me-discard (r/cursor game-state [me-side :discard])
                 op-discard (r/cursor game-state [op-side :discard])
                 ;; user settings
                 me-user (r/cursor game-state [me-side :user])
                 op-user (r/cursor game-state [op-side :user])
                 ;; prompts
                 me-prompt (r/cursor game-state [me-side :prompt])
                 prompt-state (r/cursor game-state [me-side :prompt-state])
                 ;; identity cards
                 me-ident (r/cursor game-state [me-side :identity])
                 op-ident (r/cursor game-state [op-side :identity])
                 ;; score areas
                 me-scored (r/cursor game-state [me-side :scored])
                 op-scored (r/cursor game-state [op-side :scored])
                 me-agenda-point (r/cursor game-state [me-side :agenda-point])
                 op-agenda-point (r/cursor game-state [op-side :agenda-point])
                 me-agenda-point-req (r/cursor game-state [me-side :agenda-point-req])
                 op-agenda-point-req (r/cursor game-state [op-side :agenda-point-req])
                 ;; servers
                 corp-servers (r/cursor game-state [:corp :servers])
                 runner-rig (r/cursor game-state [:runner :rig])
                 sfx (r/cursor game-state [:sfx])
                 ctx (board-ctx)]
             [:div.gameview
              [:div {:class [:gameboard
                             (card-colors-class @card-colors)
                             (when (and (not= @side :spectator) @card-unplayable-fade-out) :card-unplayable-fade-out)
                             (when (and (not= @side :spectator) @card-hover-movement) :card-hover-movement)
                             (when @labeled-unrezzed-cards :show-unrezzed-card-labels)
                             (when @labeled-cards :show-card-labels)]
                     :style (card-colors-custom-style {:card-colors @card-colors
                                                       :card-custom-colors @card-custom-colors})}
               (let [me-keep (r/cursor game-state [me-side :keep])
                     op-keep (r/cursor game-state [op-side :keep])
                     me-quote (r/cursor game-state [me-side :quote])
                     op-quote (r/cursor game-state [op-side :quote])]
                 [build-start-box me-ident me-user me-hand prompt-state me-keep op-ident op-user op-keep me-quote op-quote side])

               [build-decks-box game-state]
               [build-win-box game-state]

               [:div {:class (if (:replay @game-state)
                               (case @replay-side
                                 :runner (get-in @game-state [:runner :user :options :background] "lobby-bg")
                                 :corp (get-in @game-state [:corp :user :options :background] "lobby-bg")
                                 :spectator @background)
                               @background)
                         :style (if (= @background "custom-bg")
                                  {:background (str "url(\"" @custom-bg-url "\")")
                                   :background-size "cover"}
                                  {})}]

               [:div.right-pane
                [card-zoom-view zoom-card]

                (if (:replay @game-state)
                  [content-pane :log :settings :notes :notes-shared]
                  [content-pane :log :settings :run-timing :turn-timing])]

               [:div.centralpane
                (if (= op-side :corp)
                  [zones/board-view-corp ctx me-side @op-ident @op-deck @op-deck-count @op-hand @op-hand-count @op-discard @corp-servers @run]
                  [zones/board-view-runner ctx me-side @op-ident @op-deck @op-deck-count @op-hand @op-hand-count @op-discard @runner-rig @run @corp-servers])
                (if (= me-side :corp)
                  [zones/board-view-corp ctx me-side @me-ident @me-deck @me-deck-count @me-hand @me-hand-count @me-discard @corp-servers @run]
                  [zones/board-view-runner ctx me-side @me-ident @me-deck @me-deck-count @me-hand @me-hand-count @me-discard @runner-rig @run @corp-servers])]

               [:div.leftpane
                [:div.opponent
                 [zones/hand-view ctx op-side @op-hand @op-hand-size @op-hand-count true (= @side :spectator) nil]]

                [:div.inner-leftpane
                 [:div.left-inner-leftpane
                  [:div
                   ^{:key [:opponent op-side]} [stats/stats-view ctx @opponent]
                   [zones/scored-view ctx @op-scored @op-agenda-point @op-agenda-point-req false]]
                  [:div
                   [zones/scored-view ctx @me-scored @me-agenda-point @me-agenda-point-req true]
                   ^{:key [:me me-side]} [stats/stats-view ctx @me]]]

                 [:div.right-inner-leftpane
                  (let [op-rfg (r/cursor game-state [op-side :rfg])
                        op-set-aside (r/cursor game-state [op-side :set-aside])
                        op-destroyed (r/cursor game-state [op-side :destroyed])
                        op-current (r/cursor game-state [op-side :current])
                        op-play-area (r/cursor game-state [op-side :play-area])
                        last-revealed (r/cursor game-state [:last-revealed])
                        me-rfg (r/cursor game-state [me-side :rfg])
                        me-set-aside (r/cursor game-state [me-side :set-aside])
                        me-destroyed (r/cursor game-state [me-side :destroyed])
                        me-current (r/cursor game-state [me-side :current])
                        me-play-area (r/cursor game-state [me-side :play-area])]
                    [:div
                     (when-not (:replay @game-state)
                       [starting-timestamp @start-date @timer])
                     [zones/rfg-view ctx @op-rfg [:game_rfg "Removed from the game"] [:rfg op-side]]
                     [zones/rfg-view ctx @me-rfg [:game_rfg "Removed from the game"] [:rfg me-side]]
                     [zones/rfg-view ctx @op-set-aside [:game_set-aside "Set aside"] nil]
                     [zones/rfg-view ctx @me-set-aside [:game_set-aside "Set aside"] nil]
                     [zones/rfg-view ctx @op-destroyed [:game_destroyed "Destroyed"] nil]
                     [zones/rfg-view ctx @me-destroyed [:game_destroyed "Destroyed"] nil]
                     [zones/play-area-view ctx @op-user [:game_play-area "Play Area"] @op-play-area]
                     [zones/play-area-view ctx @me-user [:game_play-area "Play Area"] @me-play-area]
                     [zones/rfg-view ctx @op-current [:game_current "Current"] nil]
                     [zones/rfg-view ctx @me-current [:game_current "Current"] nil]
                     [zones/rfg-view ctx @last-revealed [:game_last-revealed "Last Revealed"] nil true]])
                  (when (or (not= @side :spectator)
                            (and (spectator-view-hidden?) (spectate-side)))
                    [button-pane {:side me-side :active-player active-player :run run :encounters encounters
                                  :end-turn end-turn :runner-phase-12 runner-phase-12
                                  :corp-phase-12 corp-phase-12 :corp corp :runner runner
                                  :runner-post-discard runner-post-discard
                                  :corp-post-discard corp-post-discard
                                  :me me :opponent opponent :prompt-state prompt-state}])]]

                [:div.me
                 [zones/hand-view ctx me-side @me-hand @me-hand-size @me-hand-count true true @me-discard]]]]
              (when (:replay @game-state)
                [:div.bottompane
                 [replay-panel]])])))})))

(defonce sfx (r/track #(select-keys @game-state [:sfx :sfx-current-id])))
(defonce trigger-sfx (r/track! #(update-audio @sfx)))
