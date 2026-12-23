(ns views.gameboard.button-pane
  "The button pane: the viewer's prompt, the run, or the basic actions. ctx is the board's, see
  views.gameboard.card, plus :card-patterns, :menu-source, the source of the open card menu, and
  :card-title-prompt, a component of a prompt's choices that asks for a card title. :on also
  handles :button-pane, :card-highlight card, :command name args, :end-turn, :start-turn,
  :run-menu, :run server, :fire-subroutine ice index, :choice uuid value, :submit-number (the
  #credit select), :submit-on-enter button-selector, :select-card card, :bad-pub and :trace-beat
  credits."
  (:require
   [clojure.string :as s :refer [join]]
   [game.core.card :refer [basic-action? get-title in-play-area? in-scored? installed? rezzed?]]
   [jinteki.i18n :refer [tr tr-element tr-game-prompt tr-side tr-span]]
   [views.gameboard.card :refer [card-view playable?]]
   [views.gameboard.card-menus :refer [menu-item]]
   [views.utils :refer [banned-span on render-icons] :as utils]))

(defn- render-message [ctx input] (utils/render-message (:card-patterns ctx) input))

(defn- text-id
  "The id of the button with text, whatever is filled in there. /next keeps the focus on a button by
  its :id, as the SPA does by its :key. In an encounter the buttons are others than before and
  after it, so that Enter doesn't pass it."
  [ctx text]
  (str "button-" (hash [(:encounter ctx) (remove map? text)])))

(defn- cond-button
  "A button that is disabled, without handlers, unless enabled."
  [ctx text enabled & on-args]
  (if enabled
    [:button (merge {:key text :id (text-id ctx text)} (apply on ctx on-args)) text]
    [:button.disabled {:key text :id (text-id ctx text)} text]))

(defn- checkbox-button [ctx on-text off-text on-cond & on-args]
  (if on-cond
    [:button.on (merge {:key on-text :id (text-id ctx on-text)} (apply on ctx on-args)) on-text]
    [:button.off (merge {:key off-text :id (text-id ctx off-text)} (apply on ctx on-args)) off-text]))

(defn- get-run-ices [gs]
  (let [server (-> (:run gs)
                   :server
                   first
                   keyword)]
    (get-in gs [:corp :servers server :ices])))

(defn- get-current-ice [gs]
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

(defn- phase->title
  [phase]
  (case phase
    :initiation      [:game_initiation "Initiation"]
    :approach-ice    [:game_approach-ice "Approach ice"]
    :approach-server [:game_approach-server "Approach server"]
    :encounter-ice   [:game_encounter-ice "Encounter ice"]
    :movement        [:game_movement "Movement"]
    :success         [:game_success "Success"]
    [:game_unknown-phase "Unknown phase"]))

(defn- phase->next-phase-title
  [gs]
  (let [{:keys [phase position]} (:run gs)]
    (case phase
      :initiation (tr [:game_approach-ice "Approach ice"])
      :approach-ice (if (rezzed? (get-current-ice gs))
                      (tr [:game_encounter-ice "Encounter ice"])
                      (tr [:game_movement "Movement"]))
      :encounter-ice (tr [:game_movement "Movement"])
      :movement (if (zero? position)
                  (tr [:game_success "Success"])
                  (tr [:game_approach-ice "Approach ice"]))
      :success (tr [:game_run-ends "Run ends"])
      ;; Error
      (tr [:game_no-current-run "No current run"]))))

(defn- encounter-info-div
  "Displays encounter information including current ice strength and subroutines"
  [ctx ice]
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
           [:div (merge {:key i
                         :tab-index 0}
                        (on ctx :fire-subroutine ice i))
            [:span (cond (:broken sub)
                         {:class :disabled
                          :style {:font-style :italic}}
                         (false? (:resolve sub))
                         {:class :dont-resolve
                          :style {:text-decoration :line-through}})
             (render-icons (str " [Subroutine] " (:label sub)))]
            [:span.float-right
             (cond (:broken sub) [banned-span]
                   (:fired sub) "✅")]])
         subroutines))]))

(defn- encounter-ice [ctx encounters ice]
  (when (and encounters ice)
    [:<>
     [:div (merge {:style {:text-align "center"}} (on ctx :card-highlight ice))
      [tr-span [:game_encounter-ice "Encounter ice"]] ": " (render-message ctx (get-title ice))]
     [:hr]
     (when (or (:button-card ctx) (get-in ctx [:options :display-encounter-info]))
       [encounter-info-div ctx ice])]))

(defn- current-phase [run phase]
  (when run
    [:h4 [tr-span [:game_current-phase "Current phase"]] ":" [:br] [tr-span (phase->title phase)]]))

(defn- corp-run-div
  [ctx gs]
  (let [{:keys [run encounters]} gs
        phase (:phase run)
        ice (get-current-ice gs)]
    [:div.panel.blue-shade
     [encounter-ice ctx encounters ice]
     [current-phase run phase]

     (cond
       (and (= :approach-ice phase)
            ice)
       [cond-button ctx
        [:span [tr-span [:game_rez "Rez"]] " " (get-title ice)]
        (not (rezzed? ice))
        :command "rez" {:card ice
                        :press-continue (get-in ctx [:options :pass-on-rez])}]

       (or (= :encounter-ice phase)
           encounters)
       [cond-button ctx
        [tr-span [:game_fire-unbroken "Fire unbroken subroutines"]]
        (and (seq (:subroutines ice))
             (some #(and (not (:broken %))
                         (not (:fired %))
                         (:resolve % true))
                   (:subroutines ice)))
        :command "unbroken-subroutines" {:card ice}])

     (cond
       encounters
       ;;Encounter continue button
       (let [pass-ice? (and (= :encounter-ice phase)
                            (= 1 (:encounter-count encounters)))]
         [cond-button ctx
          (if pass-ice?
            [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title gs)}]
            [tr-span [:game_continue "Continue"]])
          (not= :corp (:no-action encounters))
          :command "continue"])

       ;; initiation
       (= :initiation phase)
       ;; TODO - should these trs be refactored to not double-process?
       [cond-button ctx
        [tr-span [:game_continue-to "Continue to"]
         {:phase (if (zero? (:position run))
                   (tr [:game_approach-server "Approach server"])
                   (tr [:game_approach-ice "Approach ice"]))}]
        (not= :corp (:no-action run))
        :command "continue"]

       ;;Non-encounter continue button
       :else
       [cond-button ctx
        (if (or (:next-phase run)
                (zero? (:position run)))
          [tr-span [:game_no-further "No further actions"]]
          [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title gs)}])
        (and (not= :initiation phase)
             (not= :success phase)
             (not= :corp (:no-action run)))
        :command "continue"])

     (when (and run
                (<= (or (:encounter-count encounters) 0) 1)
                (not= :success phase))
       [checkbox-button ctx
        [tr-span [:game_stop-auto-pass "Stop auto-passing priority"]]
        [tr-span [:game_auto-pass "Auto-pass priority"]]
        (:corp-auto-no-action run)
        :command "toggle-auto-no-action"])]))

(defn- runner-run-div
  [ctx gs]
  (let [{:keys [run encounters]} gs
        {:keys [phase next-phase]} run
        ice (get-current-ice gs)
        pass-ice? (and (= :encounter-ice phase)
                       (= 1 (:encounter-count encounters)))]
    [:div.panel.blue-shade
     [encounter-ice ctx encounters ice]
     [current-phase run phase]

     (cond
       (and next-phase
            (not= :initiation phase))
       [cond-button ctx
        [tr-span (phase->title next-phase)]
        (and next-phase
             (not (:no-action run)))
        :command "start-next-phase"]

       (= :initiation phase)
       [cond-button ctx
        [tr-span [:game_continue-to "Continue to"] {:phase (if (zero? (:position run))
                                                             (tr [:game_approach-server "Approach server"])
                                                             (tr [:game_approach-ice "Approach ice"]))}]
        (not= :runner (:no-action run))
        :command "continue"]

       (and (not next-phase)
            (not (zero? (:position run)))
            (not encounters))
       [cond-button ctx
        [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title gs)}]
        (not= :runner (:no-action run))
        :command "continue"]

       (and (zero? (:position run))
            (not encounters)
            (= :movement phase))
       [cond-button ctx [tr-span [:game_breach-server "Breach server"]]
        (not= :runner (:no-action run))
        :command "continue"])

     (when encounters
       [cond-button ctx
        [tr-span [:game_let-subs-fire "Let unbroken subroutines fire"]]
        (and (seq (:subroutines ice))
             (some #(and (not (:broken %))
                         (not (:fired %))
                         (:resolve % true))
                   (:subroutines ice)))
        :command "system-msg" {:msg (str "indicates to fire all unbroken subroutines on " (get-title ice))}])

     (when encounters
       [cond-button ctx
        (if pass-ice?
          [tr-span [:game_continue-to "Continue to"] {:phase (phase->next-phase-title gs)}]
          [tr-span [:game_continue "Continue"]])
        (not= :runner (:no-action encounters))
        :command "continue"])

     (when (and run
                (not (:forced-encounter gs))
                (not= :success phase))
       [cond-button ctx
        [tr-span [:game_jack-out "Jack Out"]]
        (and (= :movement phase)
             (not (:cannot-jack-out run))
             (not= :runner (:no-action run)))
        :command "jack-out"])]))

(defn- run-div
  [ctx gs side]
  (let [ctx (assoc ctx :encounter (some? (:encounters gs)))]
    (if (= side :corp)
      [corp-run-div ctx gs]
      [runner-run-div ctx gs])))

(defn- trace-div
  [ctx {:keys [base strength player link bonus choices corp-credits runner-credits unbeatable beat-trace]}]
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
    [:select#credit (on ctx :submit-on-enter "#trace-submit")
     (doall (for [i (range (inc choices))]
              [:option {:value i :key i} i]))]
    [tr-span [:game_credits "credits"]]]
   (when (or unbeatable beat-trace)
     (let [beat-vec (if unbeatable
                      [:game_unbeatable "Make Unbeatable"]
                      [:game_beat-trace "Beat Trace"])]
       [:button#trace-unbeatable
        (on ctx :trace-beat (or unbeatable beat-trace))
        [:div [tr-span beat-vec] " (" (or unbeatable beat-trace) [:span {:class "anr-icon credit"}] ")"]]))
   [:button#trace-submit (on ctx :submit-number)
    [tr-span [:game_ok "OK"]]]])

(defn- all-active-cards
  ([gs]
   (let [ids [(get-in gs [:corp :identity])
              (get-in gs [:runner :identity])]
         score-areas (concat (get-in gs [:corp :scored])
                             (get-in gs [:runner :scored]))
         servers (let [s (vals (get-in gs [:corp :servers]))]
                   (concat (mapcat :ices s) (mapcat :content s)))
         rig (concat (get-in gs [:runner :rig :program])
                     (get-in gs [:runner :rig :resource])
                     (get-in gs [:runner :rig :hardware])
                     (get-in gs [:runner :rig :facedown]))
         play-areas (concat (get-in gs [:corp :play-area])
                            (get-in gs [:runner :play-area]))
         currents (concat (get-in gs [:corp :current])
                          (get-in gs [:runner :current]))]
     (all-active-cards gs (concat ids score-areas servers rig play-areas currents))))
  ([gs candidates]
   (let [hosted-cards (apply concat (map :hosted candidates))]
     (if (seq hosted-cards)
       (concat candidates (all-active-cards gs hosted-cards))
       candidates))))

(defn- matching-cards [gs cids]
  (let [cids (into #{} cids)]
    (filterv #(cids (:cid %)) (all-active-cards gs))))

(defn- select-prompt [ctx submit-id choices]
  [:div.credit-select
   [:select#credit (merge {:default-value (:default choices 0)}
                          (on ctx :submit-on-enter (str "#" submit-id)))
    (doall (for [i (range (:minimum choices 0) (inc (:number choices)))]
             [:option {:key i :value i} i]))]])

(defn- prompt-div
  [ctx gs {:keys [card msg prompt-type choices offer-bad-pub? selectable] :as prompt-state}]
  [:div.panel.blue-shade.prompt
   (when (and card (not (basic-action? card)))
     [:<>
      (if (or (nil? (:side card))
              (installed? card)
              (in-scored? card)
              (in-play-area? card))
        [:div (merge {:style {:text-align "center"}} (on ctx :card-highlight card))
         [tr-span [:game_card "Card"]] ": " (render-message ctx (get-title card))]
        [:div.prompt-card-preview [card-view ctx card false]])
      [:hr]])
   [:h4 (render-message ctx msg)]
   (cond
     ;; number prompt
     (:number choices)
     [:div
      [select-prompt ctx "number-submit" choices]
      [:button#number-submit (on ctx :submit-number)
       [tr-span [:game_ok "OK"]]]]

     ;; trace prompts require their own logic
     (= :trace prompt-type)
     [trace-div ctx prompt-state]

     ;; choice of number of credits
     (= :credit choices)
     [:div
      [select-prompt ctx "credit-submit" {:number (get-in gs [(:side ctx) :credit])}]
      [:button#credit-submit (on ctx :submit-number)
       [tr-span [:game_ok "OK"]]]]

     ;; auto-complete text box
     (:card-title choices)
     [(:card-title-prompt ctx) choices]

     ;; choice of specified counters on card
     (:counter choices)
     (let [counter-type (:counter choices)
           num-counters (get-in prompt-state [:card :counter counter-type] 0)]
       [:div
        [:div.credit-select
         [:select#credit (on ctx :submit-on-enter "#counter-submit")
          (doall (for [i (range (inc num-counters))]
                   [:option {:key i :value i :data-i18n-key :game_credits} i]))]
         [tr-span [:game_credits "credits"]]]
        [:button#counter-submit (on ctx :submit-number)
         [tr-span [:game_ok "OK"]]]])

     ;; otherwise choice of all present choices
     :else
     (concat [(when (and (string? msg) (s/starts-with? msg "Choose a credit providing card"))
                (doall (for [{:keys [cid title zone side]} (matching-cards gs selectable)]
                         [:button (merge {:key cid :id (str "select-" cid)} (on ctx :select-card {:cid cid :zone zone :side side}))
                          (render-message ctx title)])))

              (when offer-bad-pub?
                ;; TODO - translate this
                [:button (merge {:key "Bad Pub" :id "bad-pub"} (on ctx :bad-pub))
                 (str "Bad Publicity (" offer-bad-pub? " available)")])]
             (doall (for [{:keys [idx uuid value]} choices
                          :when (not= value "Hide")]
                      ;; As in the SPA, the focus stays in its place from one access to the next, and
                      ;; goes when a prompt with a card follows one without, or the other way around.
                      [:button (merge {:key idx :id (str "choice-" idx (when card "-card"))} (on ctx :choice uuid value))
                       (render-message ctx (or (not-empty (get-title value)) value))]))))])

(defn- basic-actions [ctx gs side]
  (let [{:keys [active-player end-turn runner-phase-12 corp-phase-12 runner-post-discard corp-post-discard]} gs
        me (get gs side)
        phase-12 (or runner-phase-12 corp-phase-12)
        post-discard (or corp-post-discard runner-post-discard)
        phase-locked (or phase-12 post-discard)]
    [:div.panel.blue-shade
     (if (= active-player side)
       (when (and (not phase-locked) (zero? (:click me)) (not end-turn))
         [:button (merge {:id "end-turn"} (on ctx :end-turn))
          [tr-span [:game_end-turn "End Turn"]]])
       (when (and end-turn (not post-discard))
         [:button (merge {:id "start-turn"} (on ctx :start-turn))
          [tr-span [:game_start-turn "Start Turn"]]]))
     ;; POST-DISCARD PHASE
     (when (and (= active-player side) post-discard)
       [cond-button ctx
        [tr-span [:game_continue-end-turn "Continue End Turn"]]
        (if (:requires-consent post-discard)
          (not (side post-discard))
          true)
        :command (if (:requires-consent post-discard)
                   "post-discard-pass-priority"
                   "end-post-discard")])
     (when (and (not= (keyword active-player) side) (:requires-consent post-discard))
       [cond-button ctx
        [tr-span [:game_allow-turn-end "Allow Turn End"]]
        (not (side post-discard))
        :command "post-discard-pass-priority"])
     ;; PHASE 1.2
     (when (and (= active-player side) phase-12)
       [cond-button ctx
        (if (= side :corp) [tr-span [:game_mandatory-draw "Mandatory Draw"]] [tr-span [:game_take-clicks "Take Clicks"]])
        (if (:requires-consent phase-12)
          (not (side phase-12))
          true)
        :command (if (:requires-consent phase-12)
                   "phase-12-pass-priority"
                   "end-phase-12")])
     (when (and (not= active-player side) (:requires-consent phase-12))
       [cond-button ctx
        (if (= side :runner) [tr-span [:game_allow-mandatory-draw "Allow Mandatory Draw"]] [tr-span [:game_allow-take-clicks "Allow Take Clicks"]])
        (not (side phase-12))
        :command "phase-12-pass-priority"])
     ;; BASIC ACTIONS
     (when (= side :runner)
       [:div
        [cond-button ctx [tr-span [:game_remove-tag "Remove Tag"]]
         (and (not phase-locked)
              (playable? (get-in me [:basic-action-card :abilities 5]))
              (pos? (get-in me [:tag :base])))
         :command "remove-tag"]
        [:div.run-button.menu-container
         [cond-button ctx [tr-span [:game_run "Run"]]
          (and (not phase-locked) (pos? (:click me)))
          :run-menu]
         [:div.panel.blue-shade.servers-menu (when (= :run-button (:menu-source ctx))
                                               {:class "active-menu"
                                                :style {:display "inline"}})
          [:ul
           (let [servers (get-in gs [:runner :runnable-list])]
             (doall
               (map-indexed (fn [_ label]
                              ^{:key label}
                              [menu-item ctx (tr-game-prompt label) :run label])
                            servers)))]]]])
     (when (= side :corp)
       [cond-button ctx [tr-span [:game_purge "Purge"]]
        (and (not phase-locked) (playable? (get-in me [:basic-action-card :abilities 6])))
        :command "purge"])
     (when (= side :corp)
       [cond-button ctx [tr-span [:game_trash-resource "Trash Resource"]]
        (and (not phase-locked)
             (playable? (get-in me [:basic-action-card :abilities 5]))
             (or (get-in gs [:runner :tag :is-tagged])
                 (pos? (or (get-in gs [:runner :tag :base]) 0))))
        :command "trash-resource"])
     [cond-button ctx [tr-span [:game_draw "Draw"]]
      (and (not phase-locked)
           (playable? (get-in me [:basic-action-card :abilities 1]))
           (pos? (:deck-count me)))
      :command "draw"]
     [cond-button ctx [tr-span [:game_gain-credit "Gain Credit"]]
      (and (not phase-locked) (playable? (get-in me [:basic-action-card :abilities 0])))
      :command "credit"]]))

(defn button-pane
  "side is the side whose prompt and actions show."
  [ctx gs side]
  (let [prompt-state (get-in gs [side :prompt-state])]
    [:div.button-pane (on ctx :button-pane)
     (cond
       (and prompt-state (not= :run (:prompt-type prompt-state)))
       [prompt-div ctx gs prompt-state]
       (or (:run gs) (:encounters gs))
       [run-div ctx gs side]
       :else
       [basic-actions ctx gs side])]))
