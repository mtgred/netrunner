(ns views.gameboard.card-menus
  "What clicking a card does, and the menu it opens. The open menu is a map: :source, the cid of
  the card it's on (or :run-button), :ghost, and :keep-menu-open, the condition that keeps it open
  after an item is used. ctx :on handles :menu-command (command, args and keep, the condition to
  keep the menu open after, or nil to close it) and :menu-close."
  (:require
   [clojure.string :refer [ends-with? starts-with?]]
   [game.core.card :refer [active? agenda? asset? can-be-advanced? corp-installable-type? corp?
                           faceup? get-counters get-title ice? identity? in-discard? in-hand?
                           operation? program? rezzed? runner? upgrade?]]
   [jinteki.i18n :refer [tr-game-prompt tr-span]]
   [jinteki.utils :refer [add-cost-to-label select-non-nil-keys]]
   [views.gameboard.card :refer [card-side playable?]]
   [views.utils :refer [banned-span render-icons]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn action-list
  [gs {:keys [zone advancementcost current-advancement-requirement] :as card}]
  (cond->> []
    ;; advance
    (can-be-advanced? card)
    (cons "advance")
    ;; score
    (and (agenda? card)
         (#{:servers :onhost} (first zone))
         (= (keyword (:active-player gs)) (:side gs))
         (>= (get-counters card :advancement)
             (or current-advancement-requirement advancementcost 0)))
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
    (cons "derez")))

(def ^:private click-card-keys
  [:cid :side :host :type :zone :ghost :flashback-fake-in-hand])

(defn card-for-click [card]
  (select-non-nil-keys
    (if (:host card) (update card :host card-for-click) card)
    click-card-keys))

(defn open-menu [menu source ghost]
  (assoc menu :source source :ghost ghost))

(defn close-menu [menu]
  (dissoc menu :source :keep-menu-open))

(defn- abilities-click
  [gs menu {:keys [abilities corp-abilities runner-abilities subroutines facedown] :as card}]
  (let [side (:side gs)
        actions (action-list gs card)
        c (+ (count actions) (count abilities))
        card-side (card-side card)
        menu (dissoc menu :keep-menu-open)
        toggle (fn [menu same?]
                 (if same? (close-menu menu) (open-menu menu (:cid card) (:ghost card))))]
    (cond
      (and (= card-side :runner) facedown)
      {:menu menu}

      ;; Toggle abilities panel
      (or (< 1 c)
          (pos? (+ (count corp-abilities)
                   (count runner-abilities)
                   (count subroutines)))
          (some #{"rez" "derez" "advance" "trash"} actions)
          (and (corp? card)
               (not (faceup? card))))
      {:menu (cond
               (= side card-side)
               (toggle menu (and (= (:cid card) (:source menu))
                                 (= (:ghost card) (:ghost menu))))
               (or (and (= :runner card-side) (= :corp side) corp-abilities)
                   (and (= :corp card-side) (= :runner side) (or subroutines runner-abilities)))
               (toggle menu (= (:cid card) (:source menu)))
               :else menu)}

      ;; Trigger first (and only) ability / action
      (and (= c 1)
           (= side card-side))
      {:menu menu
       :commands (if (= (count abilities) 1)
                   (when (playable? (first abilities))
                     [["ability" {:card (card-for-click card) :ability 0}]])
                   [[(first actions) {:card (card-for-click card)}]])}

      :else
      {:menu menu})))

(defn- prompt-button-from-card?
  [clicked-card {:keys [choices prompt-type]}]
  (when-not (or (some #{:counter :card-title :number} choices)
                (= :credit choices)
                (= :trace prompt-type))
    (some (fn [{:keys [_ uuid value]}]
            (when (= (:cid value) (:cid clicked-card)) uuid))
          choices)))

(defn- play-command [card shift-key-held]
  (let [card (card-for-click card)]
    [(if (and (in-discard? card) (:flashback-fake-in-hand card)) "flashback" "play")
     {:card card :shift-key-held shift-key-held}]))

(defn card-click
  "What a player's click on card does, given the game state they see and their open menu: returns
  {:menu, the open menu after, :commands, [command args] pairs to send}."
  [gs menu {:keys [zone] :as card} shift-key-held]
  (let [side (:side gs)
        prompt-state (get-in gs [side :prompt-state])
        eid (:eid prompt-state)]
    (cond
      ;; Selecting card
      (= :select (:prompt-type prompt-state))
      {:menu menu :commands [["select" {:card (card-for-click card) :eid eid :shift-key-held shift-key-held}]]}

      ;; A selectable card is clicked outside of a select prompt (ie it's a button on a choices prompt)
      (contains? (into #{} (:selectable prompt-state)) (:cid card))
      {:menu menu :commands [["choice" {:eid eid :choice {:uuid (prompt-button-from-card? card prompt-state)}}]]}

      ;; Card is an identity of player's side
      (and (identity? card)
           (= side (card-side card)))
      (abilities-click gs menu card)

      ;; Runner clicking on a runner card
      (and (= side :runner)
           (runner? card)
           (not prompt-state)
           (or (and (in-hand? card)
                    (playable? card))
               (:playable-as-if-in-hand card)
               (and (in-discard? card)
                    (:flashback-playable card))))
      {:menu menu :commands [(play-command card shift-key-held)]}

      ;; Corp clicking on a corp card
      (and (= side :corp)
           (corp? card)
           (not prompt-state)
           (or (and (in-hand? card)
                    (playable? card))
               (and (in-discard? card)
                    (operation? card)
                    (:flashback-fake-in-hand card)
                    (:flashback-playable card))))
      (cond
        (operation? card)
        {:menu menu :commands [(play-command card shift-key-held)]}
        (= (:cid card) (:source menu))
        {:menu (close-menu menu) :commands [["generate-install-list" nil]]}
        :else
        {:menu (open-menu menu (:cid card) nil)
         :commands [["generate-install-list" {:card (card-for-click card) :shift-key-held shift-key-held}]]})

      :else
      (case (first zone)
        (:current :onhost :play-area :scored :servers :rig)
        (abilities-click gs menu card)
        {:menu menu}))))

(defn- keep-menu-open?
  [gs card keep-menu-open]
  (let [{:keys [credit click hand]} (get gs (:side gs))]
    (case keep-menu-open
      :while-credits-left (pos? credit)
      :while-clicks-left (pos? click)
      :while-2-clicks-left (>= click 2)
      :while-3-clicks-left (>= click 3)
      :while-4-clicks-left (>= click 4)
      :while-cards-in-hand (not-empty hand)
      :while-power-tokens-left (pos? (get-counters card :power))
      :while-2-power-tokens-left (>= (get-counters card :power) 2)
      :while-3-power-tokens-left (>= (get-counters card :power) 3)
      :while-5-power-tokens-left (>= (get-counters card :power) 5)
      :while-advancement-tokens-left (pos? (get-counters card :advancement))
      :while-agenda-tokens-left (pos? (get-counters card :agenda))
      :while-virus-tokens-left (pos? (get-counters card :virus))
      :while-2-virus-tokens-left (>= (get-counters card :virus) 2)
      :if-abilities-available (pos? (+ (count (:corp-abilities card))
                                       (count (:runner-abilities card))
                                       (count (remove #(or (starts-with? (:label % "") "Toggle auto-resolve on")
                                                           (ends-with? (:label % "") "(start of turn)"))
                                                      (:abilities card)))))
      :for-agendas (or (some #(= "score" %) (action-list gs card)) ; can score
                       (not (zero? click))) ; clicks left
      :forever true
      false)))

(defn- menu-kind [side {:keys [runner-abilities subroutines corp-abilities] :as card}]
  (cond
    (and (in-hand? card)
         (corp-installable-type? card))
    :install
    (and (= :runner side)
         (pos? (+ (count runner-abilities) (count subroutines))))
    :runner
    (and (= :corp side)
         (pos? (count corp-abilities)))
    :corp
    (= (card-side card) side)
    :abilities))

(defn menu-expired?
  "Whether the open menu, on card, must close because what kept it open after an item was used is
  gone. Callers close it and don't draw it."
  [gs {:keys [source ghost keep-menu-open]} card]
  (boolean
    (and (= :abilities (menu-kind (:side gs) card))
         (= (:cid card) source)
         (= (:ghost card) ghost)
         (some? keep-menu-open)
         (not (keep-menu-open? gs card keep-menu-open)))))

(defn menu-item
  "An item of a card menu."
  [ctx label & on-args]
  [:li (merge {:tab-index 0} (apply on ctx on-args)) label])

(defn- ability-item [ctx label enabled & on-args]
  (if enabled
    (apply menu-item ctx label on-args)
    [:li.disabled label]))

(defn- close-button [ctx]
  [:button.win-right (merge (on ctx :menu-close) {:type "button"}) "✘"])

(defn- subroutine-label [sub label]
  [:<>
   [:span (cond (:broken sub)
                {:class :disabled
                 :style {:font-style :italic}}
                (false? (:resolve sub))
                {:class :dont-resolve
                 :style {:text-decoration :line-through}})
    (render-icons label)]
   [:span.float-right
    (cond (:broken sub) [banned-span]
          (:fired sub) "✅")]])

(defn- server-menu [ctx install-list card]
  (when install-list
    [:div.panel.blue-shade.servers-menu {:class "active-menu"
                                         :style {:display "inline"}}
     [:ul (doall
            (map-indexed
              (fn [_ label]
                ^{:key label}
                [menu-item ctx (if (:cid label)
                                 (:title label)
                                 (tr-game-prompt label))
                 :menu-command (if (= "Expend" label) "expend" "play") {:card card :server label} nil])
              install-list))]]))

(defn- list-abilities
  [ctx ab-type card abilities]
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
          [ability-item ctx (render-icons (add-cost-to-label ab)) (:playable ab)
           :menu-command command args (when-let [keep (:keep-menu-open ab)] (keyword keep))]))
      abilities)))

(defn- runner-abs [ctx card runner-abilities subroutines title]
  [:div.panel.blue-shade.runner-abilities.active-menu {:style {:display "inline"}}
   [close-button ctx]
   (when (or (seq runner-abilities)
             (seq subroutines))
     [:span.float-center [tr-span [:game_abilities "Abilities"]] ":"])
   [:ul
    (list-abilities ctx :runner card runner-abilities)
    (when (seq subroutines)
      [menu-item ctx [tr-span [:game_let-subs-fire "Let unbroken subroutines fire"]]
       :menu-command "system-msg" {:msg (str "indicates to fire all unbroken subroutines on " title)} nil])]
   (when (seq subroutines)
     [:span.float-center [tr-span [:game_subs "Subroutines"]] ":"])
   (doall
     (map-indexed
       (fn [i sub]
         [:span {:style {:display "block"}
                 :key i}
          [subroutine-label sub (str " [Subroutine]" " " (:label sub))]])
       subroutines))])

(defn- corp-abs [ctx card corp-abilities]
  [:div.panel.blue-shade.corp-abilities.active-menu {:style {:display "inline"}}
   [close-button ctx]
   (when (seq corp-abilities)
     [:span.float-center [tr-span [:game_abilities "Abilities"]] ":"])
   [:ul (list-abilities ctx :corp card corp-abilities)]])

(defn- card-abilities [ctx gs card abilities subroutines]
  (let [actions (action-list gs card)]
    (when (or (pos? (+ (count actions)
                       (count abilities)
                       (count subroutines)))
              (some #{"derez" "rez" "advance" "trash"} actions)
              (= type "ICE"))
      [:div.panel.blue-shade.abilities.active-menu {:style {:display "inline"}}
       [close-button ctx]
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
                  [menu-item ctx (tr-game-prompt action) :menu-command action {:card card} keep-menu-open]))
              actions))])
       (when (or (seq abilities)
                 (and (active? card)
                      (seq (remove #(or (:fired %) (:broken %)) subroutines))))
         [:span.float-center [tr-span [:game_abilities "Abilities"]] ":"])
       [:ul
        (when (seq abilities)
          (list-abilities ctx :ability card abilities))
        (when (and (active? card)
                   (seq (remove #(or (:fired %) (:broken %)) subroutines)))
          [menu-item ctx [tr-span [:game_fire-unbroken "Fire unbroken subroutines"]]
           :menu-command "unbroken-subroutines" {:card card} nil])]
       (when (seq subroutines)
         [:span.float-center [tr-span [:game_subs "Subroutines"]] ":"])
       (when (seq subroutines)
         [:ul
          (doall
            (map-indexed
              (fn [i sub]
                [:li (merge {:key i :tab-index 0}
                            (on ctx :menu-command "subroutine" {:card card :subroutine i} nil))
                 [subroutine-label sub (str " [Subroutine] " (:label sub))]])
              subroutines))])])))

(defn card-menu
  "The open menu on card, if it's there. gs is the game state the viewer sees, menu the open menu,
  after menu-expired?."
  [ctx gs menu {:keys [abilities runner-abilities subroutines corp-abilities] :as card}]
  (when (= (:cid card) (:source menu))
    (case (menu-kind (:side gs) card)
      :install [server-menu ctx (get-in gs [:corp :install-list]) card]
      :runner [runner-abs ctx card runner-abilities subroutines (get-title card)]
      :corp [corp-abs ctx card corp-abilities]
      :abilities (when (= (:ghost card) (:ghost menu))
                   [card-abilities ctx gs card abilities subroutines])
      nil)))
