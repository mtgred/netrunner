(ns game.cards.ice
  (:require
   [clojure.string :as str]
   [game.core.access :refer [access-bonus access-card breach-server max-access]]
   [game.core.bad-publicity :refer [gain-bad-publicity]]
   [game.core.board :refer [all-active-installed all-installed all-installed-runner
                            all-installed-runner-type installable-servers card->server
                            get-all-cards get-all-installed server->zone]]
   [game.core.card :refer [active? agenda? asset? card-index can-be-advanced?
                           corp? corp-installable-type? faceup?
                           get-card get-counters get-zone hardware?
                           has-any-subtype? has-subtype? ice? in-discard? in-hand? installed? is-type? operation?
                           program? protecting-a-central? protecting-archives? protecting-hq? protecting-rd?
                           resource? rezzed? runner?]]
   [game.core.card-defs :refer [card-def]]
   [game.core.choose-one :refer [cost-option choose-one-helper]]
   [game.core.costs :refer [total-available-credits]]
   [game.core.damage :refer [damage]]
   [game.core.def-helpers :refer [combine-abilities corp-recur defcard
                                  do-brain-damage do-net-damage draw-abi give-tags make-icon move-card-to-top-or-bottom offer-jack-out place-advancement-counter
                                  reorder-choice get-x-fn with-revealed-hand]]
   [game.core.drawing :refer [draw maybe-draw draw-up-to]]
   [game.core.effects :refer [any-effects get-effects is-disabled? is-disabled-reg? register-lingering-effect unregister-effects-for-card unregister-effect-by-uuid unregister-static-abilities update-disabled-cards]]
   [game.core.eid :refer [complete-with-result effect-completed make-eid make-result]]
   [game.core.engine :refer [checkpoint gather-events pay queue-event register-default-events register-events
                             resolve-ability trigger-event trigger-event-simult unregister-events
                             ]]
   [game.core.events :refer [first-event? run-events]]
   [game.core.finding :refer [find-cid]]
   [game.core.flags :refer [can-rez? card-flag? in-corp-scored? prevent-draw
                            register-run-flag! register-turn-flag! run-flag? zone-locked?]]
   [game.core.gaining :refer [gain-credits lose-clicks lose-credits]]
   [game.core.hand-size :refer [hand-size]]
   [game.core.hosting :refer [host]]
   [game.core.ice :refer [any-subs-broken? break-sub get-current-ice ice-strength-bonus
                          resolve-subroutine
                          set-current-ice unbroken-subroutines-choice update-all-ice update-all-icebreakers
                          update-ice-strength]]
   [game.core.identities :refer [disable-card enable-card]]
   [game.core.initializing :refer [card-init]]
   [game.core.installing :refer [corp-install corp-install-msg swap-cards-async]]
   [game.core.memory :refer [available-mu init-mu-cost]]
   [game.core.moving :refer [as-agenda forfeit mill move swap-cards
                             swap-ice swap-installed trash
                             trash-cards]]
   [game.core.optional :refer [get-autoresolve set-autoresolve]]
   [game.core.payment :refer [can-pay? build-cost-label ->c]]
   [game.core.prompts :refer [cancellable clear-wait-prompt]]
   [game.core.props :refer [add-counter add-prop]]
   [game.core.purging :refer [purge]]
   [game.core.revealing :refer [reveal reveal-loud]]
   [game.core.rezzing :refer [can-pay-to-rez? derez get-rez-cost rez]]
   [game.core.runs :refer [bypass-ice encounter-ends end-run
                           force-ice-encounter get-current-encounter jack-out prevent-access
                           redirect-run set-next-phase]]
   [game.core.say :refer [play-sfx system-msg]]
   [game.core.servers :refer [central->name protecting-same-server?
                              target-server zone->name]]
   [game.core.shuffling :refer [shuffle! shuffle-my-deck!]]
   [game.core.subtypes :refer [update-all-subtypes]]
   [game.core.tags :refer [gain-tags lose-tags sum-tag-effects]]
   [game.core.threat :refer [threat threat-level]]
   [game.core.to-string :refer [card-str]]
   [game.core.toasts :refer [toast]]
   [game.core.update :refer [update!]]
   [game.macros :refer [continue-ability effect msg req wait-for]]
   [game.utils :refer :all]
   [jinteki.i18n :refer [->msg-map msg-type? simple-msg]]
   [jinteki.utils :refer :all]))

;;;; Helper functions specific for ice
(defn all-subroutines-not-broken-by
  ([state side card type context]
   (let [ice (:ice context)
         subs (:subroutines ice)]
     (and (= ice card)
          ;; printed and (not broken or not containing the subtype)
          (some #(and (:printed %)
                    (or (not (:broken %))
                        (not (has-subtype? (find-cid (:breaker %) (all-installed state :runner))type))))
                subs)))))

;;; Checks if the runner has active events that would force them to avoid/prevent a tag
(defn forced-to-avoid-tags?
  [state side]
  (any-effects state side :forced-to-avoid-tag))

;;; Break abilities on ice should only occur when encountering that ice
(defn currently-encountering-card
  [card state]
  (same-card? (:ice (get-current-encounter state)) card))

;;; Runner abilites for breaking subs
(defn bioroid-break
  ([cost qty] (bioroid-break cost qty nil))
  ([cost qty args]
   (break-sub [(->c :lose-click cost)] qty nil
              (assoc args :req (effect (and (not (is-disabled-reg? state card))
                                         (currently-encountering-card card state)))))))

;;; General subroutines
(def end-the-run
  "Basic ETR subroutine"
  {:label "End the run"
   :msg (simple-msg {:effect/type :end-run})
   :async true
   :effect (effect (end-run state :corp eid card))})

(def end-the-run-if-tagged
  "ETR subroutine if tagged"
  {:label "End the run if the Runner is tagged"
   :change-in-game-state {:req (req tagged) :silent true}
   :msg "end the run"
   :async true
   :effect (effect (end-run state :corp eid card))})

(def prevent-runs-this-turn
  {:label "The Runner cannot make another run this turn"
   :msg "prevent the Runner from making another run"
   :effect (effect (register-turn-flag! state side card :can-run nil))})

(defn- faceup-archives-types
  "helper for the faceup-archives-count cards"
  [corp]
  (count (distinct (map :type (filter faceup? (:discard corp))))))

(defn maybe-draw-sub
  "Ability to (maybe) draw a set number of cards"
  [qty]
  {:async true
   :label (str "You may draw " (quantify qty "card"))
   :effect (effect (maybe-draw state side eid card qty))})

(defn draw-up-to-sub
  "Ability to draw between 0 and n cards"
  ([qty] (draw-up-to-sub qty nil))
  ([qty args]
   {:async true
    :label (str "Draw up to " (quantify qty "card"))
    :effect (effect (draw-up-to state side eid card qty args))}))

(defn runner-pays
  "Ability to pay to avoid a subroutine by paying a resource"
  [cost]
  {:display-side :runner
   :cost cost
   :msg :cost})

(defn end-the-run-unless-runner-pays
  [cost]
  (choose-one-helper
    {:player :runner
     :label (str "End the run unless the Runner pays " (build-cost-label cost))}
    [{:option (->msg-map :choice_end-the-run)
      :ability end-the-run}
     (cost-option cost :runner)]))

(defn end-the-run-unless-corp-pays
  [cost]
  (choose-one-helper
    {:label (str "End the run unless the Corp pays " (build-cost-label cost))}
    [{:option (->msg-map :choice_end-the-run)
      :ability end-the-run}
     (cost-option cost :corp)]))

(defn end-the-run-unless-runner
  [label prompt ability]
  (choose-one-helper
    {:player :runner
     :label (str "End the run unless the Runner " label)}
    [{:option (->msg-map :choice_end-the-run)
      :ability end-the-run}
     {:option (capitalize prompt)
      :ability ability}]))

(def gain-power-counter
  "Places 1 power counter on a card."
  {:label "Place 1 power counter"
   :msg "place 1 power counter on itself"
   :change-in-game-state {:silent true :req (req (installed? card))}
   :async true
   :effect (effect (add-counter state side eid card :power 1 {:placed true}))})

(defn rez-an-ice
  ([] (rez-an-ice nil))
  ([{:keys [cost-bonus] :as args}]
   (let [tag-str (str "Rez an ice" (cond
                                     (or (not cost-bonus) (zero? cost-bonus))  nil
                                     (pos? cost-bonus) (str ", paying " cost-bonus " more")
                                     (neg? cost-bonus) (str ", paying " (- cost-bonus) " less")))]
     {:label tag-str
      :prompt tag-str
      :async true
      :change-in-game-state {:silent true :req (req (some #(and (ice? %) (not (rezzed? %))) (all-installed state :corp)))}
      :choices {:req (req (installed? target)
                               (ice? target)
                               (not (rezzed? target))
                               (can-pay-to-rez? state side eid target args))}
      :effect (effect (rez state side eid target args))})))

(defn trace-ability
  "Run a trace with specified base strength.
  If successful trigger specified ability"
  ([base {:keys [label] :as ability}]
   {:label (str "Trace " base " - " label)
    :trace {:base base
            :label label
            :successful ability}})
  ([base ability un-ability]
   (let [label (str (:label ability) " / " (:label un-ability))]
     {:label (str "Trace " base " - " label)
      :trace {:base base
              :label label
              :successful ability
              :unsuccessful un-ability}})))

(defn tag-trace
  "Trace ability for giving a tag, at specified base strength"
  ([base] (tag-trace base 1))
  ([base n] (trace-ability base (give-tags n))))

(defn tag-or-pay-credits
  "Give the runner a tag unless they pay X credits"
  [x]
  {:label (str "Give the Runner 1 tag unless they pay " x " [Credits]")
   :async true
   :effect (effect (continue-ability
                  state side
                  (if (can-pay? state :runner eid card nil [(->c :credit x)])
                    (choose-one-helper
                      {:player :runner}
                      [{:option {:msg/type :choice_take-tags
                                 :msg/count 1}
                        :ability (give-tags 1)}
                       (cost-option [(->c :credit x)] :runner)])
                    {:msg "give the Runner 1 tag"
                     :effect (effect (gain-tags state side eid 1))
                     :async true})
                  card nil))})

(defn gain-credits-sub
  "Gain specified amount of credits"
  [credits]
  {:label (str "Gain " credits " [Credits]")
   :msg (simple-msg {:effect/type :gain-credits
                     :effect/count credits})
   :async true
   :effect (effect (gain-credits state side eid credits))})

(defn corps-gains-and-runner-loses-credits
  [gain loss]
  {:label (str "Gain " gain " [Credits], Runner loses " loss " [Credits]")
   :msg (str "gain " gain " [Credits] and force the Runner to lose " loss " [Credits]")
   :async true
   :effect (effect (wait-for (gain-credits state :corp (make-eid state eid) gain)
                          (lose-credits state :runner eid loss)))})

(defn power-counter-ability
  "Does specified ability using a power counter."
  [ability]
  (assoc ability :cost [(->c :power 1)]))

(defn do-psi
  "Start a psi game, if not equal do ability"
  ([{:keys [label] :as ability}]
   {:label (str "Psi Game - " label)
    :msg (str "start a psi game (" label ")")
    :psi {:not-equal ability}})
  ([{:keys [label-neq] :as neq-ability} {:keys [label-eq] :as eq-ability}]
   {:label (str "Psi Game - " label-neq " / " label-eq)
    :msg (str "start a psi game (" label-neq " / " label-eq ")")
    :psi {:not-equal neq-ability
          :equal eq-ability}}))

(def runner-loses-click
  ; Runner loses a click effect
  {:label "Force the Runner to lose [Click]"
   :change-in-game-state {:silent true :req (req (pos? (:click runner)))}
   :msg "force the Runner to lose [Click], if able"
   :effect (effect (lose-clicks state :runner 1))})

(defn runner-loses-credits
  "Runner loses credits effect"
  [credits]
  {:label (str "Make the Runner lose " credits " [Credits]")
   :msg (simple-msg {:effect/type :force-runner-lose-credits
                     :effect/credits credits})
   :change-in-game-state {:silent true :req (req (pos? (:credit runner)))}
   :async true
   :effect (effect (lose-credits state :runner eid credits))})

(def add-runner-card-to-grip
  "Add 1 installed Runner card to the grip"
  {:label "Add an installed Runner card to the grip"
   :change-in-game-state {:silent true :req (req (seq (all-installed state :runner)))}
   :waiting-prompt true
   :prompt (->msg-map :prompt_choose-a-card)
   :choices {:card #(and (installed? %)
                         (runner? %))}
   :msg "add 1 installed card to the grip"
   :effect (effect (move state :runner target :hand true)
                   (system-msg state side (str "adds " (:title target)
                                    " to the grip")))})

(def add-program-to-top-of-stack
  {:prompt "Add a program to the top of the stack"
   :waiting-prompt true
   :choices {:card #(and (installed? %)
                         (program? %))}
   :change-in-game-state {:silent true
                          :req (req (some program? (all-installed state :runner)))}
   :label "Add installed program to the top of the stack"
   :msg (msg "add " (:title target) " to the top of the stack")
   :effect (effect (move state :runner target :deck {:front true}))})

(def trash-program-sub
  {:prompt (->msg-map :prompt_choose-a-program-to-trash)
   :label "Trash a program"
   :msg (simple-msg {:effect/type :trash-card
                     :effect/card-str target})
   :waiting-prompt true
   :change-in-game-state {:silent true :req (req (seq (filter program? (all-installed state :runner))))}
   :choices {:card #(and (installed? %)
                         (program? %))}
   :async true
   :effect (effect (trash state side eid target {:cause :subroutine}))})

(def runner-trash-program-sub
  {:prompt (->msg-map :prompt_choose-a-program-to-trash)
   :player :runner
   :label "Force the Runner to trash a program"
   :msg (msg "force the runner to trash " (:title target))
   :display-side :corp
   :waiting-prompt true
   :change-in-game-state {:silent true :req (req (seq (filter program? (all-installed state :runner))))}
   :choices {:card #(and (installed? %)
                         (program? %))}
   :async true
   :effect (effect (trash state side eid target {:cause :subroutine}))})


(def trash-hardware-sub
  {:prompt (->msg-map :prompt_choose-a-piece-of-hardware-to-trash)
   :label "Trash a piece of hardware"
   :msg (msg "trash " (:title target))
   :choices {:card #(and (installed? %)
                         (hardware? %))}
   :waiting-prompt true
   :change-in-game-state {:silent true :req (req (seq (filter hardware? (all-installed state :runner))))}
   :async true
   :effect (effect (trash state side eid target {:cause :subroutine}))})

(def trash-resource-sub
  {:prompt (->msg-map :prompt_choose-a-resource-to-trash)
   :label "Trash a resource"
   :msg (msg "trash " (:title target))
   :choices {:card #(and (installed? %)
                         (resource? %))}
   :waiting-prompt true
   :change-in-game-state {:silent true :req (req (seq (filter resource? (all-installed state :runner))))}
   :async true
   :effect (effect (trash state side eid target {:cause :subroutine}))})

(def trash-installed-sub
  {:async true
   :prompt (->msg-map :prompt_choose-an-installed-card-to-trash)
   :label "Trash an installed Runner card"
   :msg (simple-msg {:effect/type :trash-card
                     :effect/card-str target})
   :waiting-prompt true
   :change-in-game-state {:silent true :req (req (seq (all-installed state :runner)))}
   :choices {:card #(and (installed? %)
                         (runner? %))}
   :effect (effect (trash state side eid target {:cause :subroutine}))})

(def runner-trash-installed-sub
  (assoc trash-installed-sub
         :player :runner
         :label "Force the Runner to trash an installed card"
         :msg (msg "force the Runner to trash " (:title target))))

(defn install-from-hq-sub
  ([] (install-from-hq-sub nil))
  ([args]
   {:label "Install a card from HQ"
    :prompt (->msg-map :prompt_choose-a-card-to-install-from-hq)
    :waiting-prompt true
    :choices {:card #(and (corp-installable-type? %)
                          (in-hand? %))}
    :async true
    :effect (effect (corp-install state side eid target nil (assoc args :msg-keys {:install-source card})))}))

(defn install-from-archives-sub
  ([] (install-from-archives-sub nil))
  ([args]
   {:label "Install a card from Archives"
    :prompt (->msg-map :prompt_choose-a-card-to-install-from-archives)
    :show-discard true
    :waiting-prompt true
    :choices {:card #(and (corp-installable-type? %)
                          (in-discard? %))}
    :async true
    :effect (effect (corp-install state side eid target nil (assoc args :msg-keys {:install-source card
                                                                        :display-origin true})))}))

(defn install-from-hq-or-archives-sub
  ([] (install-from-hq-or-archives-sub nil))
  ([args]
   {:label "Install a card from HQ or Archives"
    :prompt "Choose a card to install from HQ or Archives"
    :show-discard true
    :waiting-prompt true
    :choices {:card #(and (corp-installable-type? %)
                          (or (in-hand? %)
                              (in-discard? %)))}
    :async true
    :effect (effect (corp-install state side eid target nil (assoc args :msg-keys {:install-source card
                                                                        :display-origin true})))}))

(def cannot-steal-or-trash-sub
  {:label "The Runner cannot steal or trash Corp cards for the remainder of this run"
   :msg "prevent the Runner from stealing or trashing Corp cards for the remainder of the run"
   :effect (effect (register-run-flag!
                     state side card :can-steal
                     (fn [state _side _card]
                       ((constantly false)
                        (toast state :runner "Cannot steal due to subroutine." "warning"))))
                   (register-run-flag!
                     state side card :can-trash
                     (fn [state _side card]
                       ((constantly (not (corp? card)))
                        (toast state :runner "Cannot trash due to subroutine." "warning")))))})

;;; For Advanceable ice
(defn wall-ice
  [subroutines]
  {:advanceable :always
   :subroutines subroutines
   :static-abilities [(ice-strength-bonus (effect (get-counters card :advancement)))]})

(defn space-ice
  "Creates data for Space ice with specified abilities."
  [& abilities]
  {:advanceable :always
   :subroutines (vec abilities)
   :rez-cost-bonus (effect (* -3 (get-counters card :advancement)))})

;;; For Zed 1.0 and 2.0
(defn spent-click-to-break-sub
  "Checks if the runner has spent(lost) a click to break a subroutine this run"
  [state run]
  (let [all-cards (get-all-cards state)
        events (run-events state :runner :subroutines-broken)
        breakers (map #(let [context (first %)]
                         (:breaker context))
                      events)
        ;; this is the list of every breaker the runner used to
        ;; break a subroutine this run. If we check that it has a
        ;; 'lose-click' break ability, we should be safe most of the
        ;; time. This can only be: adjusted matrix, ABR, and corp cards
        ;; If Adjusted Matrix ever gets correctly implemented, there will be
        ;; a minor edge case here if the runner uses a non-click break ab on a
        ;; card hosting adjusted matrix -nbkelly, 2022
        actual-breakers (map #(find-cid (:cid %) all-cards) breakers)
        abs (mapcat #(if (= (:side %) "Runner") (:abilities %) (:runner-abilities %)) actual-breakers)
        costs (map :break-cost abs)
        clicks (filter #(= :lose-click (:cost/type %)) (flatten costs))]
    (not-empty clicks)))

;;; For Grail ice
(defn grail-in-hand
  "Req that specified card is a Grail card in the Corp's hand."
  [card]
  (and (corp? card)
       (in-hand? card)
       (has-subtype? card "Grail")))

(defn add-grail-subs
  [cards]
  (when (seq cards)
    (let [t (first cards)
          s (:subroutines (card-def t))]
      {:prompt (str "Add " (:label (first s)) " subroutine where?")
       :choices ["Front" "End"]
       :async true
       :effect (effect (let [is-front? (when (= target "Front") :front)]
                      (register-lingering-effect
                        state side card
                        {:type :additional-subroutines
                         :duration :end-of-run
                         :req (req (same-card? card target))
                         :value {:position is-front?
                                 :subroutines (vec s)}})
                      (continue-ability state side (add-grail-subs (rest cards)) card nil)))})))

(def reveal-grail
  {:prompt "Reveal up to 2 pieces of Grail ice from HQ (first ice chosen will be first sub)"
   :interactive (effect true)
   :choices {:max 2
             :card grail-in-hand}
   :async true
   :waiting-prompt true
   :effect (effect (wait-for (reveal-loud state side (make-eid state eid) card nil targets)
                          (continue-ability state side (add-grail-subs targets) card nil)))})

(defn grail-ice
  "Creates data for grail ice"
  [ability]
  {:on-encounter reveal-grail
   :subroutines [ability]})

(defn trash-type-or-end-the-run
  [type-name type-fn sub]
  (letfn [(any-installed? [state] (seq (filter type-fn (all-active-installed state :runner))))]
    (choose-one-helper
      {:label (str "Trash 1 " type-name " or end the run")}
      [{:option (str "Trash a " type-name)
        :req (req (any-installed? state))
        :ability sub}
       {:option "Do nothing"
        :req (req (not (any-installed? state)))}
       {:option (->msg-map :choice_end-the-run)
        :ability end-the-run}])))

;;; For NEXT ice and Tour Guide
(defn variable-subs-ice
  [subs-count sub]
  {:static-abilities [{:type :additional-subroutines
                       :req (req (same-card? card target))
                       :value (effect {:subroutines (vec (repeat (subs-count state) sub))})}]})

(defn subtype-ice-count
  "Counts number of rezzed pieces of ice with the given subtype"
  [corp subtype]
  (->> (:servers corp)
       (vals)
       (mapcat :ices)
       (filter #(and (rezzed? %) (has-subtype? % subtype)))
       (count)))

(defn next-ice-count
  "Counts number of rezzed pieces of NEXT ice - for use with NEXT Bronze and NEXT Gold"
  [corp]
  (subtype-ice-count corp "NEXT"))

(defn next-ice-variable-subs [sub]
  (variable-subs-ice
    (fn [state] (next-ice-count (:corp @state)))
    sub))

;;; For Harmonic ice
(defn harmonic-ice-count
  "Counts the number of rezzed pieces of Harmonic ice - for use with Wave and others"
  [corp]
  (subtype-ice-count corp "Harmonic"))

;;; For Morph ice
(defn morph-ice
  "Creates the data for morph ice with specified types and ability."
  [base other ability]
  {:advanceable :always
   :static-abilities [{:type :lose-subtype
                       :req (req (same-card? card target)
                                      (odd? (get-counters (get-card state card) :advancement)))
                       :value base}
                      {:type :gain-subtype
                       :req (req (same-card? card target)
                                      (odd? (get-counters (get-card state card) :advancement)))
                       :value other}]
   :subroutines [ability]})

;;; For Constellation ice
(defn constellation-ice
  "Generates map for Constellation ice with specified effect."
  [ability]
  {:subroutines [(-> (trace-ability 2 ability)
                     (assoc-in [:trace :kicker] ability)
                     (assoc-in [:trace :kicker-min] 5))]})

;; For advance-only-while-rezzed, sub-growing ice
(defn zero-to-hero
  "Salvage, Tyrant, Woodcutter"
  [sub]
  {:advanceable :while-rezzed
   :static-abilities [{:type :additional-subroutines
                       :req (req (same-card? card target)
                                      (pos? (get-counters card :advancement)))
                       :value (effect {:position :front
                                    :subroutines (vec (repeat (get-counters card :advancement) sub))})}]})

;; For normally advanceable sub-growing ice
(defn hero-to-hero
  "Salvage, Tyrant, Woodcutter"
  [sub]
  {:advanceable :always
   :static-abilities [{:type :additional-subroutines
                       :req (req (same-card? card target)
                                      (pos? (get-counters card :advancement)))
                       :value (effect {:position :front
                                    :subroutines (vec (repeat (get-counters card :advancement) sub))})}]})

;; For 7 Wonders ice
(defn wonder-sub
  "Checks total number of advancement counters on a piece of ice against number"
  [card number]
  (<= number (get-counters card :advancement)))

(defn resolve-another-subroutine
  "For cards like Orion or Upayoga."
  ([] (resolve-another-subroutine (constantly true) "Resolve a subroutine on another ice"))
  ([pred] (resolve-another-subroutine pred "Resolve a subroutine on another ice"))
  ([pred label] (resolve-another-subroutine pred label nil))
  ([pred label allow-same-card?]
   (let [pred (fn [card target]
                (and (ice? target)
                     (rezzed? target)
                     (>= (count (:subroutines target)) 1)
                     (or allow-same-card? (not (same-card? card target)))
                     (pred target)))]
     {:async true
      :label label
      :change-in-game-state {:silent true :req (req (some #(pred card %)
                                                                (all-installed state :corp)))}
      :effect
      (effect
        (continue-ability
          state side {:async true
           :prompt label
           :choices {:req (req (pred card target))
                     :all true}
           :effect (effect
                     (continue-ability
                       state side (let [ice target]
                         {:async true
                          :prompt "Choose the subroutine"
                          :choices (effect (unbroken-subroutines-choice ice))
                          :msg (msg "resolve the subroutine (\"[subroutine] "
                                    target "\") from " (:title ice))
                          :effect (effect (let [sub (first (filter #(= target (make-label (:sub-effect %))) (:subroutines ice)))]
                                         (continue-ability state side (:sub-effect sub) ice nil)))})
                       card nil))}
          card nil))})))

;;; Helper function for adding implementation notes to ice defined with functions
(defn- implementation-note
  "Adds an implementation note to the ice-definition"
  [note ice-def]
  (assoc ice-def :implementation note))

(def take-bad-pub
  ; Bad pub on rez effect
  {:async true
   :effect (effect (system-msg state side (str "takes 1 bad publicity from " (:title card)))
                   (gain-bad-publicity state :corp eid 1))})

;; Card definitions

(defcard "Ablative Barrier"
  {:subroutines [end-the-run]
   :on-rez {:req (req (threat-level 3 state)
                           run
                           this-server)
            :prompt "Choose a non-agenda card to install from Archives or HQ in another server"
            :waiting-prompt true
            :show-discard true
            :choices {:card #(and (corp? %)
                                  (corp-installable-type? %)
                                  (not (agenda? %))
                                  (or (in-hand? %)
                                      (in-discard? %)))}
            :async true
            :effect (effect (let [this (zone->name (second (get-zone card)))
                               nice target]
                           (continue-ability state side
                                             {:prompt (->msg-map :prompt_choose-a-server)
                                              :waiting-prompt true
                                              :choices (effect (remove #(= this %) (installable-servers state nice)))
                                              :async true
                                              :effect (effect (corp-install state side eid nice target {:msg-keys {:install-source card
                                                                                                        :display-origin true}}))}
                                             card nil)))}})

(defcard "Anemone"
  {:on-rez {:optional {:prompt "Trash a card from HQ to do 2 net damage?"
                       :req (req (< 0 (count (:hand corp)))
                                      run
                                      this-server)
                       :waiting-prompt true
                       :yes-ability {:msg "do 2 net damage"
                                     :cost [(->c :trash-from-hand 1)]
                                     :async true
                                     :effect (effect (damage state side eid :net 2 {:card card}))}
                       :no-ability {:effect (effect (system-msg state :corp (str "declines to use " (:title card))))}}}
   :subroutines [(do-net-damage 1)]})

(defcard "Ansel 1.0"
  {:subroutines [trash-installed-sub
                 (install-from-hq-or-archives-sub)
                 cannot-steal-or-trash-sub]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Ansel 2.0"
  {:runner-abilities [(bioroid-break 2 2)]
   :subroutines [trash-installed-sub
                 {:label  "Remove 1 card in the Heap from the game"
                  :change-in-game-state {:silent true
                                         :req (req (seq (:discard runner))
                                                        (not (zone-locked? state :runner :discard)))}
                  :prompt  "Choose a card in the heap to remove from the game"
                  :show-opponent-discard true
                  :waiting-prompt true
                  :choices {:card (every-pred runner? in-discard?)}
                  :msg     (msg "remove " (:title target) " from the game")
                  :effect  (effect (move state :runner target :rfg))}
                 (install-from-hq-or-archives-sub)
                 end-the-run]})

(defcard "Anvil"
  (letfn [(encounter-ab []
            {:optional {:prompt "Trash another card?"
                        :waiting-prompt true
                        :req (req (can-pay? state side (assoc eid :source card :source-type :ability)
                                            card nil
                                            [(->c :trash-other-installed 1)]))
                        :yes-ability {:prompt "Select another installed card to trash"
                                      :cost [(->c :trash-other-installed 1)]
                                      :msg "prevent its printed subroutines being broken this encounter"
                                      :effect (effect (register-lingering-effect
                                                        state side card {:type :cannot-break-subs-on-ice
                                                              :req (req (same-card? card (:ice context)))
                                                              :value true
                                                              :duration :end-of-encounter}))}}})]
    {:on-encounter (encounter-ab)
     :subroutines [(corps-gains-and-runner-loses-credits 1 1)
                   runner-trash-installed-sub]}))

(defcard "Afshar"
  (let [breakable-fn (effect (if (and (= :hq (second (get-zone card)))
                                   (= (:title card) "Afshar") ;;loki protection
                                   (not (is-disabled-reg? state card)))
                            (empty? (filter #(and (:broken %) (:printed %)) (:subroutines card)))
                            :unrestricted))]
    {:subroutines [(assoc (runner-loses-credits 2) :breakable breakable-fn)
                   (assoc end-the-run :breakable breakable-fn)]}))

(defcard "Aiki"
  {:subroutines [(do-psi {:label "Runner draws 2 cards"
                          :msg "make the Runner draw 2 cards"
                          :async true
                          :effect (effect (draw state :runner eid 2))})
                 (do-net-damage 1)
                 (do-net-damage 1)]})

(defcard "Aimor"
  {:subroutines [{:async true
                  :label "Trash the top 3 cards of the stack"
                  :effect (effect (when-let [top3 (seq (take 3 (:deck runner)))]
                                    (system-msg
                                     state :corp
                                     (str "uses " (:title card) " to trash "
                                          (enumerate-cards top3)
                                          " from the top of the stack and trash itself")))
                                  (wait-for
                                    (mill state :corp (make-eid state eid) :runner 3)
                                    (wait-for (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                      (encounter-ends state side eid))))}]})

(defcard "Akhet"
  (let [breakable-fn (effect (if (and (<= 3 (get-counters card :advancement))
                                   (= (:title card) "Akhet") ;; loki protection
                                   (not (is-disabled-reg? state card)))
                            (empty? (filter #(and (:broken %) (:printed %)) (:subroutines card)))
                            :unrestricted))]
    {:advanceable :always
     :subroutines [{:label "Gain 1 [Credit]. Place 1 advancement counter"
                    :breakable breakable-fn
                    :msg {:public (msg "gain 1 [Credit] and place 1 advancement counter on " (card-str state target))
                          :corp (msg "gain 1 [Credit] and place 1 advancement counter on " (card-str state target {:maybe-visible true}))}
                    :prompt (->msg-map :prompt_choose-an-installed-card)
                    :choices {:card installed?}
                    :async true
                    :effect (effect (wait-for (add-prop state side (make-eid state eid) target :advance-counter 1 {:placed true})
                                           (gain-credits state side eid 1)))}
                   (assoc end-the-run :breakable breakable-fn)]
     :static-abilities [(ice-strength-bonus
                          (effect (<= 3 (get-counters card :advancement)))
                          3)]}))

(defcard "Anansi"
  (let [runner-draw {:player :runner
                     :optional
                     {:waiting-prompt true
                      :prompt "Pay 2 [Credits] to draw 1 card?"
                      :yes-ability
                      {:async true
                       :cost [(->c :credit 2)]
                       :msg "draw 1 card"
                       :effect (effect (draw state :runner eid 1))}
                      :no-ability {:msg "does not draw 1 card"}}}]
    {:subroutines [{:msg "rearrange the top 5 cards of R&D"
                    :change-in-game-state {:silent true :req (req (seq (:deck corp)))}
                    :async true
                    :waiting-prompt true
                    :effect (effect (let [from (take 5 (:deck corp))]
                                   (continue-ability
                                     state side
                                     (when (pos? (count from))
                                       (reorder-choice :corp :runner from '() (count from) from))
                                     card nil)))}
                   {:label "Draw 1 card, runner draws 1 card"
                    :async true
                    :effect (effect (wait-for
                                   (maybe-draw state side (make-eid state eid) card 1)
                                   (continue-ability state :runner runner-draw card nil)))}
                   (do-net-damage 1)]
     :events [(assoc (do-net-damage 3)
                     :event :end-of-encounter
                     :req (effect (and (= (:ice context) card)
                                    (seq (remove :broken (:subroutines (:ice context)))))))]}))

(defcard "Archangel"
  {:flags {:rd-reveal (effect true)}
   :on-access
   {:optional
    {:req (req (not (in-discard? card)))
     :waiting-prompt true
     :prompt (msg "Pay 3 [Credits] to force Runner to encounter " (:title card) "?")
     :yes-ability
     {:cost [(->c :credit 3)]
      :async true
      :msg "force the Runner to encounter it"
      :effect (effect (force-ice-encounter state side eid card))}
     :no-ability {:effect (effect (system-msg state :corp (str "declines to use " (:title card))))}}}
   :subroutines [(trace-ability 6 add-runner-card-to-grip)]})

(defcard "Archer"
  {:additional-cost [(->c :forfeit)]
   :rez-sound "archer"
   :subroutines [(gain-credits-sub 2)
                 trash-program-sub
                 trash-program-sub
                 end-the-run]})

(defcard "Architect"
  {:static-abilities [{:type :cannot-be-trashed
                       :req (req (same-card? card target))
                       :value true}]
   :subroutines [{:async true
                  :change-in-game-state {:silent true :req (effect (seq (:deck corp)))}
                  :label "Look at the top 5 cards of R&D"
                  :msg "look at the top 5 cards of R&D"
                  :prompt (msg "The top cards of R&D are (top->bottom) " (enumerate-cards (take 5 (:deck corp))))
                  :waiting-prompt true
                  :choices [(->msg-map :choice_ok)]
                  :req (req (not-empty (:deck corp)))
                  :effect
                  (effect (continue-ability
                            state side {:prompt (->msg-map :prompt_choose-a-card-to-install)
                             :choices (cancellable (filter corp-installable-type? (take 5 (:deck corp))))
                             :async true
                             :waiting-prompt true
                             :effect (effect (corp-install state side eid target nil {:ignore-all-cost true
                                                                           :msg-keys {:install-source card
                                                                                      :origin-index (first (positions #{target} (take 5 (:deck corp))))
                                                                                      :display-origin true}}))}
                            card nil))}
                 (install-from-hq-or-archives-sub)]})

(defcard "Ashigaru"
  (variable-subs-ice
    (fn [state] (count (get-in @state [:corp :hand])))
    end-the-run))

(defcard "Assassin"
  {:subroutines [(trace-ability 5 (do-net-damage 3))
                 (trace-ability 4 trash-program-sub)]})

(defcard "Asteroid Belt"
  (space-ice end-the-run))

(defcard "Attini"
  (let [sub {:label "Do 1 net damage unless the Runner pays 2 [Credits]"
             :async true
             :effect (effect (if (and (threat-level 3 state)
                                   (not (is-disabled-reg? state card)))
                            (damage state side eid :net 1 {:card card})
                            (continue-ability
                              state side
                              (choose-one-helper
                                {:player :runner}
                                [{:option {:msg/type :choice_suffer-net-damage
                                           :msg/count 1}
                                  :ability {:msg "do 1 net damage"
                                            :async true
                                            :effect (effect (damage state :corp eid :net 1 {:card card}))}}
                                 {:option {:msg/type :choice_pay-credits
                                           :msg/credits 2}
                                  :req (req (can-pay? state :runner (assoc eid :source card :source-type :ability) card nil [(->c :credit 2)]))
                                  :ability {:msg "force the runner to pay 2 [Credits]"
                                            :async true
                                            :effect (effect (pay state :runner eid card (->c :credit 2)))}}])
                              card nil)))}]
    {:events [{:event :pre-resolve-subroutine
               :req (req (threat-level 3 state)
                              (same-card? (:ice context) card))
               :silent true
               :effect (effect (register-lingering-effect
                              state side card
                              {:type :cannot-pay-credit
                               :req (req (= :runner side))
                               :value true
                               :duration :subroutine-currently-resolving}))}]
     :subroutines [sub
                   sub
                   sub]}))

(defcard "Authenticator"
  {:on-encounter {:optional
                  {:req (req (not (:bypass run))
                                  (not (forced-to-avoid-tags? state side)))
                   :player :runner
                   :prompt "Take 1 tag to bypass Authenticator?"
                   :yes-ability
                   {:async true
                    :effect (effect (system-msg state :runner "takes 1 tag on encountering Authenticator to bypass it")
                                 (bypass-ice state)
                                 (gain-tags state :runner eid 1 {:unpreventable true}))}}}
   :subroutines [(gain-credits-sub 2)
                 end-the-run]})

(defcard "Bailiff"
  (letfn [(bailiff-gain-credits [state side eid n]
            (if (pos? n)
              (wait-for (gain-credits state :corp (make-eid state eid) 1)
                        (bailiff-gain-credits state side eid (dec n)))
              (effect-completed state side eid)))]
    {:on-break-subs {:msg (msg (let [n-subs (count (:broken-subs context))]
                                 (str "gain " n-subs " [Credits] from the runner breaking subs")))
                     :async true
                     :effect (effect (bailiff-gain-credits state side eid (count (:broken-subs context))))}
     :subroutines [end-the-run]}))

(defcard "Ballista"
  {:subroutines [(trash-type-or-end-the-run "program" program? trash-program-sub)]})

(defcard "Bandwidth"
  {:subroutines [{:msg "give the Runner 1 tag"
                  :async true
                  :effect (effect (wait-for (gain-tags state :corp (make-eid state eid) 1)
                                         (register-events
                                           state side card
                                           [{:event :successful-run
                                             :automatic :corp-lose-tag
                                             :duration :end-of-run
                                             :unregister-once-resolved true
                                             :async true
                                             :msg "make the Runner lose 1 tag"
                                             :effect (effect (lose-tags state :corp eid 1))}])
                                         (effect-completed state side eid)))}]})

(defcard "Bastion"
  {:subroutines [end-the-run]})

(defcard "Bathynomus"
  {:subroutines [(do-net-damage 3)]
   :static-abilities [(ice-strength-bonus (effect (protecting-archives? card)) 3)]})

(defcard "Battlement"
  {:subroutines [end-the-run
                 end-the-run]})

(defcard "Blockchain"
  (let [sub-count (fn [state]
                    (quot (count (filter #(and (operation? %)
                                               (has-subtype? % "Transaction")
                                               (faceup? %))
                                         (get-in @state [:corp :discard])))
                          2))
        sub (corps-gains-and-runner-loses-credits 1 1)]
    {:static-abilities [{:type :additional-subroutines
                         :req (req (same-card? card target))
                         :value (effect {:position :front
                                      :subroutines (vec (repeat (sub-count state) sub))})}]
     :subroutines [sub
                   end-the-run]}))

(defcard "Bloodletter"
  {:subroutines [{:async true
                  :label "Runner trashes 1 program or top 2 cards of the stack"
                  :effect (effect (if (empty? (filter program? (all-active-installed state :runner)))
                                 (do (system-msg state :runner "trashes the top 2 cards of the stack")
                                     (mill state :runner eid :runner 2))
                                 (continue-ability
                                   state :runner
                                   {:waiting-prompt true
                                    :prompt (->msg-map :prompt_choose-one)
                                    :choices (effect [(when (seq (filter program? (all-active-installed state :runner)))
                                                     "Trash 1 program")
                                                   (when (<= 1 (count (:deck runner)))
                                                     "Trash the top 2 cards of the stack")])
                                    :async true
                                    :effect (effect (if (= target "Trash 1 program")
                                                   (continue-ability state :runner trash-program-sub card nil)
                                                   (do (system-msg state :runner "trashes the top 2 cards of the stack")
                                                       (mill state :runner eid :runner 2))))}
                                   card nil)))}]})

(defcard "Bloom"
  {:subroutines
   [{:label "Install a piece of ice from HQ protecting another server, ignoring all costs"
     :change-in-game-state {:silent true :req (req (seq (:hand corp)))}
     :prompt "Choose a piece of ice to install from HQ in another server"
     :async true
     :choices {:card #(and (ice? %)
                           (in-hand? %))}
     :effect (effect (let [this (zone->name (second (get-zone card)))
                        nice target]
                    (continue-ability state side
                                      {:prompt {:msg/type :prompt_choose-a-location-to-install
                                                :msg/title target}
                                       :choices (effect (remove #(= this %) (installable-servers state nice)))
                                       :async true
                                       :effect (effect (corp-install state side eid nice target {:ignore-all-cost true
                                                                                      :msg-keys {:install-source card
                                                                                                 :display-origin true}}))}
                                      card nil)))}
    {:label "Install a piece of ice from HQ in the next innermost position, protecting this server, ignoring all costs"
     :change-in-game-state {:silent true :req (req (seq (:hand corp)))}
     :prompt "Choose a piece of ice to install from HQ in this server"
     :async true
     :choices {:card #(and (ice? %)
                           (in-hand? %))}
     :effect (effect (corp-install state side eid
                                target (zone->name (target-server run))
                                {:ignore-all-cost true
                                 :msg-keys {:install-source card
                                            :display-origin true}
                                 :index (max (dec run-position) 0)}))}]})

(defcard "Bloop"
  {:additional-cost [(->c :derez-other-harmonic)]
   :rez-sound "bloop"
   :subroutines [(do-brain-damage 1)
                 trash-program-sub
                 trash-program-sub]})

(defcard "Border Control"
  {:abilities [{:label "End the run"
                :msg "end the run"
                :async true
                :req (req this-server run)
                :cost [(->c :trash-can)]
                :effect (effect (end-run state side eid card))}]
   :subroutines [{:label "Gain 1 [Credits] for each ice protecting this server"
                  :msg (msg "gain "
                            (count (:ices (card->server state card)))
                            " [Credits]")
                  :async true
                  :effect (effect (let [num-ice (count (:ices (card->server state card)))]
                                 (gain-credits state :corp eid num-ice)))}
                 end-the-run]})

(defcard "Boto"
  (let [discard-card-to-end-the-run-sub
        {:label "Trash 1 card from HQ to end the run"
         :change-in-game-state {:silent true :req (req (seq (:hand corp)))}
         :optional {:prompt "Trash 1 card from HQ to end the run?"
                    :yes-ability {:cost [(->c :trash-from-hand 1)]
                                  :msg "end the run"
                                  :async true
                                  :effect (effect (end-run state side eid card))}}}]
    {:static-abilities [(ice-strength-bonus (effect (if (threat-level 4 state) 2 0)))]
     :subroutines [(do-net-damage 2)
                   discard-card-to-end-the-run-sub
                   discard-card-to-end-the-run-sub]}))

(defcard "Brainstorm"
    {:on-encounter {:interactive (effect true)
                    :effect (effect (let [sub-count (count (:hand runner))]
                                   (register-lingering-effect
                                     state side card
                                     {:type :additional-subroutines
                                      :req (req (same-card? card target))
                                      :duration :end-of-run
                                      :value (effect {:subroutines (vec (repeat sub-count (do-brain-damage 1)))})})))}})

(defcard "Builder"
  (let [sub {:label "Place 1 advancement counter on a piece of ice that can be advanced protecting this server"
             :msg (msg "place 1 advancement counter on " (card-str state target))
             :choices {:req (req (ice? target)
                                      (can-be-advanced? state target))}
             :async true
             :effect (effect (add-prop state side eid target :advance-counter 1 {:placed true}))}]
    {:abilities [{:action true
                  :label "Move this ice to the outermost position of any server"
                  :cost [(->c :click 1)]
                  :prompt (->msg-map :prompt_choose-a-server)
                  :choices (effect servers)
                  :msg (msg "move itself to the outermost position of " target)
                  :effect (effect (move state side card (conj (server->zone state target) :ices)))}]
     :subroutines [sub
                   sub]}))

(defcard "Bumi 1.0"
  {:subroutines [trash-program-sub
                 (do-brain-damage 1)]
   :runner-abilities [(bioroid-break 1 1)]
   :on-rez {:prompt "Trash a trojan program"
            :choices {:card #(and (installed? %)
                                  (program? %)
                                  (has-subtype? % "Trojan"))}
            :req (req run this-server
                           (some #(has-subtype? % "Trojan") (all-installed state :runner)))
            :msg (msg "trash " (:title target))
            :async true
            :effect (effect (trash state side eid target {:cause-card card}))}})

(defcard "Brân 1.0"
  {:subroutines [{:async true
                  :label "Install an ice from HQ or Archives"
                  :prompt "Choose an ice to install from Archives or HQ"
                  :show-discard true
                  :waiting-prompt true
                  :choices {:card #(and (ice? %)
                                        (or (in-hand? %)
                                            (in-discard? %)))}
                  :effect (effect (wait-for (corp-install state :corp (make-eid state eid) target
                                                       (zone->name (second (get-zone card)))
                                                       {:ignore-install-cost true
                                                        :msg-keys {:install-source card
                                                                   :display-origin true}
                                                        :index (:index card)})
                                         (effect-completed state side eid)))}
                 end-the-run
                 end-the-run]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Bullfrog"
  {:subroutines [(do-psi {:label "Move this ice to another server"
                          :prompt (->msg-map :prompt_choose-a-server)
                          :choices (effect servers)
                          :change-in-game-state {:silent true :req (req (installed? card))}
                          :msg (msg "move itself to the outermost position of " target)
                          :async true
                          :effect (effect (move state side card (conj (server->zone state target) :ices))
                                          (redirect-run state side target)
                                          (effect-completed state side eid))})]})

(defcard "Bulwark"
  (let [sub {:msg "gain 2 [Credits] and end the run"
             :async true
             :effect (effect (wait-for (gain-credits state side (make-eid state eid) 2)
                                    (end-run state side eid card)))}]
    {:on-rez take-bad-pub
     :on-encounter {:req (req (some #(has-subtype? % "AI") (all-active-installed state :runner)))
                    :msg "gain 2 [Credits] if there is an installed AI"
                    :async true
                    :effect (effect (gain-credits state side eid 2))}
     :subroutines [runner-trash-program-sub
                   sub
                   sub]}))

(defcard "Burke Bugs"
  {:subroutines [(trace-ability 0 runner-trash-program-sub)]})

(defcard "Caduceus"
  {:subroutines [(trace-ability 3 (gain-credits-sub 3))
                 (trace-ability 2 end-the-run)]})

(defcard "Capacitor"
  {:static-abilities [(ice-strength-bonus (effect (if (is-tagged? state) 2 0)))]
   :subroutines [{:label "Gain 1 [Credits] for each tag the Runner has"
                  :async true
                  :change-in-game-state {:silent true :req (req tagged)}
                  :msg (msg "gain " (count-tags state) " [Credits]")
                  :effect (effect (gain-credits state :corp eid (count-tags state)))}
                 end-the-run]})

(defcard "Cell Portal"
  {:subroutines [{:async true
                  :msg "make the Runner approach the outermost piece of ice"
                  :effect (effect (let [server (zone->name (target-server run))]
                                 (redirect-run state side server :approach-ice)
                                 (wait-for (resolve-ability state :runner
                                                            (make-eid state eid)
                                                            (offer-jack-out) card nil)
                                           (wait-for
                                             (derez state side (make-eid state eid) card)
                                             (encounter-ends state side eid)))))}]})

(defcard "Changeling"
  (morph-ice "Barrier" "Sentry" end-the-run))

(defcard "Checkpoint"
  {:on-rez take-bad-pub
   :subroutines [(trace-ability 5 {:label "Do 3 meat damage when this run is successful"
                                   :msg "do 3 meat damage when this run is successful"
                                   :effect (effect (register-events
                                                     state side card
                                                     [{:event :successful-run
                                                       :automatic :corp-damage
                                                       :duration :end-of-run
                                                       :async true
                                                       :msg "do 3 meat damage"
                                                       :effect (effect (damage state side eid :meat 3 {:card card}))}]))})]})

(defcard "Chetana"
  {:subroutines [{:msg "make each player gain 2 [Credits]"
                  :async true
                  :effect (effect (wait-for (gain-credits state :runner (make-eid state eid) 2)
                                         (gain-credits state :corp eid 2)))}
                 (do-psi {:label "Do 1 net damage for each card in the grip"
                          :async true
                          :msg (msg "do " (count (get-in @state [:runner :hand])) " net damage")
                          :effect (effect (damage state side eid :net (count (get-in @state [:runner :hand])) {:card card}))})]})

(defcard "Chimera"
  {:on-rez {:prompt "Choose one subtype"
            :choices ["Barrier" "Code Gate" "Sentry"]
            :msg (msg "make itself gain " target)
            :effect (effect (update! state side (assoc card :subtype-target target)))}
   :static-abilities [{:type :gain-subtype
                       :req (req (same-card? card target) (:subtype-target card))
                       :value (effect (:subtype-target card))}]
   :events [{:event :runner-turn-ends
             :req (req (rezzed? card))
             :async true
             :effect (effect (derez state side eid card))}
            {:event :corp-turn-ends
             :req (req (rezzed? card))
             :async true
             :effect (effect (derez state side eid card))}]
   :subroutines [end-the-run]})

(defcard "Chiyashi"
  (letfn [(chiyashi-auto-trash [state side eid n]
            (if (pos? n)
              (wait-for (mill state :corp (make-eid state eid) :runner 2)
                        (system-msg state side "uses Chiyashi to trash the top 2 cards of the Stack")
                        (chiyashi-auto-trash state side eid (dec n)))
              (effect-completed state side eid)))]
    {:events [{:event :subroutines-broken
               :req (req (same-card? card (:ice context))
                              (seq (filter #(has-subtype? % "AI") (all-active-installed state :runner))))
               :async true
               :effect (effect (chiyashi-auto-trash state :corp eid (count (:broken-subs context))))}]
     :subroutines [(do-net-damage 2)
                   (do-net-damage 2)
                   end-the-run]}))

(defcard "Chrysalis"
  {:flags {:rd-reveal (effect true)}
   :subroutines [(do-net-damage 2)]
   :on-access {:async true
               :req (req (not (in-discard? card)))
               :msg "force the Runner to encounter Chrysalis"
               :effect (effect (force-ice-encounter state side eid card))}})

(defcard "Chum"
  {:subroutines
   [{:label "Give +2 strength to next piece of ice Runner encounters"
     :req (req this-server)
     :msg (msg "give +2 strength to the next piece of ice the Runner encounters")
     :effect
     (effect (register-events
               state side card
               [{:event :encounter-ice
                 :duration :end-of-run
                 :unregister-once-resolved true
                 :effect
                 (effect (let [target-ice (:ice context)]
                        (register-lingering-effect
                          state side card
                          {:type :ice-strength
                           :duration :end-of-encounter
                           :value 2
                           :req (req (same-card? target target-ice))})
                        (register-events
                          state side card
                          [(assoc (do-net-damage 3)
                                  :event :end-of-encounter
                                  :duration :end-of-run
                                  :unregister-once-resolved true
                                  :req (effect (and (same-card? (:ice context) target-ice)
                                                 (seq (remove :broken (:subroutines (:ice context)))))))])))}]))}]})

(defcard "Clairvoyant Monitor"
  {:subroutines [(do-psi {:label "Place 1 advancement counter and end the run"
                          :async true
                          :prompt "Choose an installed card to place 1 advancement counter on"
                          :msg (msg "place 1 advancement counter on "
                                    (card-str state target) " and end the run")
                          :choices {:card installed?}
                          :effect (effect (wait-for
                                         (add-prop state side (make-eid state eid) target :advance-counter 1 {:placed true})
                                         (end-run state side eid card)))})]})

(defcard "Cloud Eater"
  {:subroutines [trash-installed-sub
                 (give-tags 2)
                 (do-net-damage 3)]
   :events [{:event :end-of-encounter
             :req (req (= :this-turn (:rezzed card))
                            (same-card? (:ice context) card))
             :async true
             :effect (effect (continue-ability
                               state side
                               (choose-one-helper
                                 {:player :runner}
                                 [{:option "Corp trashes 1 Runner card"
                                   :player :corp
                                   :ability trash-installed-sub}
                                  {:option {:msg/type :choice_take-tags
                                            :msg/count 2}
                                   :player :runner
                                   :req (req (not (forced-to-avoid-tags? state side)))
                                   :ability {:msg "force the Runner to take 2 tags"
                                             :async true
                                             :effect (effect (gain-tags state :runner eid 2 {:unpreventable true}))}}
                                  {:option {:msg/type :choice_suffer-net-damage
                                            :msg/count 3}
                                   :player :runner
                                   :req (req (can-pay? state :runner eid card nil (->c :net 3)))
                                   :ability {:msg "force the Runner to suffer 3 net damage"
                                             :async true
                                             :effect (effect (pay state :runner eid card [(->c :net 3)]))}}])
                               card nil))}]})

(defcard "Cobra"
  {:subroutines [trash-program-sub (do-net-damage 2)]})

(defcard "Colossus"
  (wall-ice [{:label "Give the Runner 1 tag (Give the Runner 2 tags)"
              :async true
              :msg (msg "give the Runner " (if (wonder-sub card 3) "2 tags" "1 tag"))
              :effect (effect (gain-tags state :corp eid (if (wonder-sub card 3) 2 1)))}
             {:label "Trash 1 program (Trash 1 program and 1 resource)"
              :async true
              :msg (msg "trash 1 program" (when (wonder-sub card 3) " and 1 resource"))
              :change-in-game-state {:silent true
                                     :req (req (or (some program? (all-installed state :runner))
                                                   (and
                                                     (wonder-sub card 3)
                                                     (some resource? (all-installed state :runner)))))}
              :effect (effect (wait-for (resolve-ability state side (make-eid state eid) trash-program-sub card nil)
                                     (if (wonder-sub card 3)
                                       (continue-ability
                                         state side
                                         {:prompt (->msg-map :prompt_choose-a-resource-to-trash)
                                          :msg (msg "trash " (:title target))
                                          :choices {:card #(and (installed? %)
                                                                (resource? %))}
                                          :async true
                                          :effect (effect (trash state side eid target {:cause :subroutine}))}
                                         card nil)
                                       (effect-completed state side eid))))}]))

(defcard "Congratulations!"
  {:events [{:event :pass-ice
             :req (req (same-card? (:ice context) card))
             :msg "gain 1 [Credits]"
             :async true
             :effect (effect (gain-credits state :corp eid 1))}]
   :subroutines [{:label "Gain 2 [Credits]. The Runner gains 1 [Credits]"
                  :msg "gain 2 [Credits]. The Runner gains 1 [Credits]"
                  :async true
                  :effect (effect (wait-for (gain-credits state :corp (make-eid state eid) 2)
                                         (gain-credits state :runner eid 1)))}]})

(defcard "Conundrum"
  {:subroutines [runner-trash-program-sub
                 runner-loses-click
                 end-the-run]
   :static-abilities [(ice-strength-bonus
                        (effect (some #(has-subtype? % "AI") (all-active-installed state :runner)))
                        3)]})

(defcard "Cortex Lock"
  {:subroutines [{:label "Do 1 net damage for each unused memory unit the Runner has"
                  :msg (msg "do " (available-mu state) " net damage")
                  :change-in-game-state {:silent true
                                         :req (req (pos? (available-mu state)))}
                  :async true
                  :effect (effect (damage state side eid :net (available-mu state) {:card card}))}]})

(defcard "Crick"
  {:subroutines [(install-from-archives-sub)]
   :static-abilities [(ice-strength-bonus (effect (protecting-archives? card)) 3)]})

(defcard "Curtain Wall"
  {:subroutines [end-the-run
                 end-the-run
                 end-the-run]
   :static-abilities [(ice-strength-bonus
                        (effect (let [ices (:ices (card->server state card))]
                               (same-card? card (last ices))))
                        4)]
   :events [{:event :trash
             :req (req (not (same-card? card target))
                            (= (card->server state card) (card->server state target)))
             :effect (effect (update-ice-strength state side card))}
            {:event :corp-install
             :req (req (not (same-card? card (:card context)))
                            (= (card->server state card) (card->server state (:card context))))
             :effect (effect (update-ice-strength state side card))}]})

(defcard "Data Hound"
  (letfn [(dh-trash [cards]
            {:prompt (->msg-map :prompt_choose-a-card-to-trash)
             :choices cards
             :async true
             :msg (msg "trash " (:title target))
             :effect (effect (wait-for (trash state side (make-eid state eid) target {:unpreventable true
                                                              :cause :subroutine})
                                    (continue-ability
                                      state side
                                      (reorder-choice
                                        :runner :runner (remove-once #(= % target) cards)
                                        '() (count (remove-once #(= % target) cards))
                                        (remove-once #(= % target) cards))
                                      card nil)))})]
    {:subroutines [(trace-ability
                     2
                     {:async true
                      :label "Look at the top cards of the stack"
                      :change-in-game-state {:req (req (seq (:deck runner))) :silent true}
                      :msg (msg "look at " (quantify (min (- target (second targets))
                                                              (count (:deck runner)))
                                                         "card")
                                " from the top of the stack")
                      :waiting-prompt true
                      :effect (effect (let [c (- target (second targets))
                                         from (take c (:deck runner))]
                                     (if (< 1 c)
                                       (continue-ability state side (dh-trash from) card nil)
                                       (wait-for (trash state side (make-eid state eid) (first from) {:unpreventable true
                                                                                 :cause :subroutine})
                                                 (system-msg state :corp (str "trashes " (:title (first from))))
                                                 (effect-completed state side eid)))))})]}))

(defcard "Data Loop"
  {:on-encounter {:req (req (pos? (count (:hand runner))))
                  :async true
                  :effect (effect
                            (continue-ability
                              state :runner
                              (let [n (min 2 (count (:hand runner)))]
                                {:prompt (str "Choose " (quantify n "card") " in the grip to add to the top of the stack (second card targeted will be topmost)")
                                 :choices {:max n
                                           :all true
                                           :card #(and (in-hand? %)
                                                       (runner? %))}
                                 :msg (msg "add " (quantify n "card") " from the grip to the top of the stack")
                                 :effect (effect (doseq [c targets]
                                                (move state :runner c :deck {:front true})))})
                              card nil))}
   :subroutines [end-the-run-if-tagged
                 end-the-run]})

(defcard "Data Mine"
  {:subroutines [{:msg "do 1 net damage and trash itself"
                  :async true
                  :effect (effect (wait-for (damage state :runner (make-eid state eid) :net 1 {:card card})
                                         (wait-for (trash state :corp (make-eid state eid)  card {:cause :subroutine})
                                                   (encounter-ends state side eid))))}]})

(defcard "Data Raven"
  {:abilities [(power-counter-ability (give-tags 1))]
   :on-encounter (choose-one-helper
                   {:player :runner}
                   [{:option {:msg/type :choice_take-tags
                              :msg/count 1}
                     :ability {:msg "force the runner to take 1 tag on encountering it"
                               :async true
                               :effect (effect (gain-tags state :runner eid 1))}}
                    {:option (->msg-map :choice_end-the-run)
                     :ability {:msg "end the run"
                               :async true
                               :effect (effect (end-run state :runner eid card))}}])
   :subroutines [(trace-ability 3 gain-power-counter)]})

(defcard "Data Ward"
  {:on-encounter (choose-one-helper
                   {:player :runner}
                   [{:option {:msg/type :choice_pay-credits
                              :msg/credits 3}
                     :req (req (can-pay? state :runner eid card nil (->c :credit 3)))
                     :ability {:msg "force the runner to pay 3 [Credits] on encountering it"
                               :async true
                               :effect (effect (wait-for (pay state :runner (make-eid state eid) card (->c :credit 3))
                                                         (system-msg state :runner (:msg async-result))
                                                         (effect-completed state side eid)))}}
                    {:option {:msg/type :choice_take-tags
                              :msg/count 1}
                     :ability {:msg "force the runner to take 1 tag on encountering it"
                               :async true
                               :effect (effect (gain-tags state :runner eid 1))}}])
   :subroutines [end-the-run-if-tagged
                 end-the-run-if-tagged
                 end-the-run-if-tagged
                 end-the-run-if-tagged]})

(defcard "Datapike"
  {:subroutines [{:async true
                  :label "Runner must pay 2 [Credits]. If they cannot, end the run"
                  :effect (effect (wait-for (pay state :runner (make-eid state eid) card (->c :credit 2))
                                         (if (:cost-paid async-result)
                                           (do (system-msg state :runner (:msg async-result))
                                               (effect-completed state side eid))
                                           (end-run state :corp eid card))))}
                 end-the-run]})

(defcard "Diviner"
  {:subroutines
   [{:label "Do 1 net damage"
     :async true
     :msg (simple-msg {:effect/type :do-net-damage
                       :effect/value 1})
     :effect (effect (wait-for
                    (damage state :corp (make-eid state eid) :net 1 {:card card})
                    (let [[trashed-card] async-result]
                      (cond
                        (nil? trashed-card) (effect-completed state side eid)
                        (odd? (:cost trashed-card))
                        (do (system-msg state :corp (str "uses " (:title card) " to end the run"))
                            (end-run state :corp eid card))
                        :else (effect-completed state side eid)))))}]})

(defcard "DNA Tracker"
  (let [sub {:msg "do 1 net damage and make the Runner lose 2 [Credits]"
             :async true
             :effect (effect (wait-for (damage state side (make-eid state eid) :net 1 {:card card})
                                    (lose-credits state :runner eid 2)))}]
    {:subroutines [sub
                   sub
                   sub]}))

(defcard "Doomscroll"
  {:subroutines [(give-tags 1)
                 (do-net-damage 1)
                 (assoc (do-net-damage 2)
                        :label "Do 2 net damage if the runner has 2 tags"
                        :change-in-game-state {:silent true
                                               :req (req (>= (count-tags state) 2))})]})

(defcard "Dracō"
  {:on-rez {:prompt (->msg-map :prompt_how-many-power-counters-do-you-want-to-place)
            :choices :credit
            :msg (msg "place " (quantify target "power counter"))
            :async true
            :effect (effect (wait-for (add-counter state side (make-eid state eid) card :power target nil)
                                   (update-ice-strength state side card)
                                   (effect-completed state side eid)))}
   :static-abilities [(ice-strength-bonus (effect (get-counters card :power)))]
   :subroutines [(trace-ability 2 {:label "Give the Runner 1 tag and end the run"
                                   :msg "give the Runner 1 tag and end the run"
                                   :async true
                                   :effect (effect (wait-for (gain-tags state :corp (make-eid state eid) 1)
                                                          (end-run state :corp eid card)))})]})

(defcard "Drafter"
  {:subroutines [(corp-recur)
                 (install-from-hq-or-archives-sub {:ignore-all-cost true})]})

(defcard "Echo"
  {:rez-sound "echo"
   :events [{:event :rez
             :req (req (has-subtype? (:card context) "Harmonic")
                            (ice? (:card context)))
             :async true
             :effect (effect (add-counter state side eid card :power 1 nil))}]
   :static-abilities [{:type :additional-subroutines
                       :req (req (same-card? card target))
                       :value (effect {:subroutines (vec (repeat (get-counters card :power) end-the-run))})}]})

(defcard "Eli 1.0"
  {:subroutines [end-the-run
                 end-the-run]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Eli 2.0"
  {:subroutines [(maybe-draw-sub 1)
                 end-the-run
                 end-the-run]
   :runner-abilities [(bioroid-break 2 2)]})

(defcard "Empiricist"
  {:subroutines [{:label "Draw 1 card. You may add 1 card from HQ to the top of R&D."
                  :msg "draw 1 card"
                  :async true
                  :waiting-prompt true
                  :effect (effect (wait-for (draw state side (make-eid state eid) 1)
                                         (continue-ability
                                           state side
                                           {:req (req (pos? (count (:hand corp))))
                                            :prompt "Place a card in HQ on the top of R&D?"
                                            :msg {:public "add 1 card in HQ to the top of R&D"
                                                  :corp (msg "add facedown " (:title target) " in HQ to the top of R&D")}
                                            :choices {:card #(and (in-hand? %)
                                                                  (corp? %))}
                                            :async true
                                            :effect (effect (move state side target :deck {:front true})
                                                            (effect-completed state side eid))}
                                           card nil)))}
                 {:label "Do 1 net damage and give the Runner 1 tag"
                  :msg "do 1 net damage and give the Runner 1 tag"
                  :async true
                  :effect (effect (wait-for
                                 (damage state side (make-eid state eid) :net 1 {:card card :suppress-checkpoint true})
                                 (gain-tags state :corp eid 1)))}
                 (do-net-damage 2)]})

(defcard "Endless EULA"
  (let [sub (end-the-run-unless-runner-pays (->c :credit 1))]
    (letfn [(break-fn [unbroken-subs total]
              {:async true
               :effect
               (effect (if (seq unbroken-subs)
                      (wait-for (pay state :runner (make-eid state (assoc eid :source-type :subroutine)) card [(->c :credit 1)])
                                (system-msg state :runner (:msg async-result))
                                (continue-ability
                                  state side
                                  (break-fn (rest unbroken-subs) (inc total))
                                  card nil))
                      (let [msgs (when (pos? total)
                                   (str "resolves " (quantify total "unbroken subroutine")
                                        " on Endless EULA"
                                        " (\"[subroutine] "
                                                          (:label sub) "\")"))]
                        (when (pos? total)
                          (system-msg state side msgs))
                        (effect-completed state side eid))))})]
      {:subroutines [sub sub
                     sub sub
                     sub sub]
       :runner-abilities [{:req (req (<= (count (remove #(or (:broken %) (= false (:resolve %))) (:subroutines card)))
                                         (total-available-credits state :runner eid card)))
                           :async true
                           :label "Pay for all unbroken subs"
                           :effect (effect (let [unbroken-subs (remove #(or (:broken %) (= false (:resolve %))) (:subroutines card))
                                              eid (assoc eid :source-type :subroutine)]
                                          (->> unbroken-subs
                                               (reduce resolve-subroutine card)
                                               (update! state side))
                                          (continue-ability
                                            state side
                                            (break-fn unbroken-subs 0)
                                            card nil)))}]})))

(defcard "Enforcer 1.0"
  {:additional-cost [(->c :forfeit)]
   :subroutines [trash-program-sub
                 (do-brain-damage 1)
                 {:label "Trash a console"
                  :prompt "Choose a console to trash"
                  :change-in-game-state {:silent true
                                         :req (req (some #(has-subtype? % "Console") (all-installed state :runner)))}
                  :choices {:card #(and (has-subtype? % "Console")
                                        (installed? %))}
                  :msg (msg "trash " (:title target))
                  :async true
                  :effect (effect (trash state side eid target {:cause :subroutine}))}
                 {:msg "trash all virtual resources"
                  :change-in-game-state {:silent true
                                         :req (req (some #(and (has-subtype? % "Virtual") (resource? %)) (all-installed state :runner)))}
                  :async true
                  :effect (effect (let [cards (filter #(has-subtype? % "Virtual") (all-active-installed state :runner))]
                                 (trash-cards state side eid cards {:cause :subroutine})))}]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Engram Flush"
  (let [sub {:async true
             :label "Reveal the grip"
             :change-in-game-state {:silent true
                                    :req (req (:hand runner))}
             :msg (msg "reveal " (enumerate-cards (:hand runner) :sorted) " from the grip")
             :effect (effect (reveal state side eid (:hand runner)))}]
    {:on-encounter {:prompt (->msg-map :prompt_choose-a-card-type)
                    :choices ["Event" "Hardware" "Program" "Resource"]
                    :msg (msg "name " target)
                    :effect (effect (let [cardtype target]
                                   (register-events
                                     state side card
                                     [{:event :corp-reveal
                                       :duration :end-of-encounter
                                       :req (req
                                              ; all revealed cards are in grip
                                                   (every? in-hand? (:cards context))
                                                   ; entire grip was revealed
                                                   (= (count (:cards context))
                                                      (count (:hand runner)))
                                                   ; there are cards with the named card type
                                                   (some #(is-type? % cardtype) (:cards context)))
                                       :async true
                                       :effect (effect (continue-ability
                                                      state side
                                                      (with-revealed-hand :runner {:skip-reveal true}
                                                        {:prompt "Choose revealed card to trash"
                                                         :choices {:card #(and (runner? %)
                                                                               (in-hand? %)
                                                                               (is-type? % cardtype))}
                                                         :msg (msg "trash " (:title target) " from the Grip")
                                                         :async true
                                                         :effect (effect (trash state side eid target {:cause :subroutine}))})
                                                      card nil))}])))}
     :subroutines [sub
                   sub]}))

(defcard "Enigma"
  {:subroutines [runner-loses-click
                 end-the-run]})

(defcard "Envelopment"
  {:on-rez {:async true
            :effect (effect (add-counter state side eid card :power 4 nil))}
   :events [{:event :corp-turn-begins
             :req (req (pos? (get-counters card :power)))
             :async true
             :effect (effect (add-counter state side eid card :power -1 nil))}]
   :subroutines [{:label "Trash this ice"
                  :async true
                  :msg (msg "trash " (:title card))
                  :effect (effect (trash state side eid card {:cause :subroutine}))}]
   :static-abilities [{:type :additional-subroutines
                       :req (req (same-card? card target))
                       :value (effect {:position :front
                                    :subroutines (vec (repeat (get-counters card :power) end-the-run))})}]})

(defcard "Envelope"
  {:subroutines [(do-net-damage 1)
                 end-the-run]})

(defcard "Errand Boy"
  (let [sub (choose-one-helper
              {:label "Draw a card or gain 1 [Credits]"}
              [{:option {:msg/type :choice_gain-credits
                         :msg/credits 1}
                :ability {:msg "gain 1 [Credits]"
                          :async true
                          :effect (effect (gain-credits state :corp eid 1))}}
               {:option {:msg/type :choice_draw-cards
                         :msg/count 1}
                :ability {:msg "draw 1 card"
                          :async true
                          :effect (effect (draw state :corp eid 1))}}])]
    {:subroutines [sub
                   sub
                   sub]}))

(defcard "Event Horizon"
  {:subroutines [(choose-one-helper
                   {:label "Trash 1 program unless runner pays 3 [Credits]"
                    :player :runner}
                   [{:option (->msg-map :choice_the-corp-trashes-a-program)
                     :ability {:async true
                               :effect (effect (continue-ability state :corp trash-program-sub card nil))}}
                    (cost-option [(->c :credit 3)] :runner)])
                 (end-the-run-unless-runner-pays (->c :credit 3))]
   :abilities [{:label "End the run"
                :msg "end the run"
                :async true
                :req (req this-server run)
                :cost [(->c :trash-can)]
                :effect (effect (end-run state side eid card))}]})

(defcard "Excalibur"
  {:subroutines [prevent-runs-this-turn]})

(defcard "Executive Functioning"
  {:subroutines [(trace-ability 4 (do-brain-damage 1))]})

(defcard "ezaM"
  {:subroutines [{:label "Look at the top card of R&D"
                  :change-in-game-state {:silent true :req (req (seq (:deck corp)))}
                  :waiting-prompt true
                  :prompt (effect {:msg/type :prompt_the-top-card-of-rd-is
                                   :msg/title (get-in @state [:corp :deck 0])})
                  :choices (effect [(when (not= (count (:deck corp)) 1)
                                   "Place it on the bottom of R&D")
                                 (->msg-map :choice_done)])
                  :msg (msg "look at the top card of R&D" (when-not (msg-type? target :choice_done) " and add it to the bottom of R&D"))
                  :effect (effect (when-not (msg-type? target :choice_done) (move state side (first (:deck corp)) :deck)))}
                 {:label "Each piece of ice gets +1 strength for the remainder of this run."
                  :msg "give +1 strength to all ice for the remainder of the run"
                  :effect (effect (register-lingering-effect
                                    state side card
                                    (let [c-ice card]
                                      {:type :ice-strength
                                       :duration :end-of-run
                                       :value 1}))
                                  (update-all-ice state side))}]
   :abilities [{:cost [(->c :click 1)]
                :action true
                :label "Swap this ice with another installed ice."
                :choices {:req (req (ice? target)
                                         (installed? target)
                                         (not (same-card? card target)))}
                :msg {:public (msg "swap itself with " (card-str state target))
                      :corp (msg "swap itself with " (card-str state target {:maybe-visible true}))}
                :effect (effect (swap-ice state side card target))}]})

(defcard "F2P"
  {:subroutines [add-runner-card-to-grip
                 (give-tags 1)]
   :runner-abilities [(break-sub [(->c :credit 2)] 1 nil
                                 {:req (req (not tagged)
                                                 (currently-encountering-card card state))})]})

(defcard "Fairchild"
  {:subroutines [(end-the-run-unless-runner-pays (->c :credit 4))
                 (end-the-run-unless-runner-pays (->c :credit 4))
                 (end-the-run-unless-runner-pays (->c :trash-installed 1))
                 (end-the-run-unless-runner-pays (->c :brain 1))]})

(defcard "Fairchild 1.0"
  (let [sub (choose-one-helper
              {:label "Force the Runner to pay 1 [Credits] or trash an installed card"
               :player :runner
               :change-in-game-state {:silent true
                                      :req (req (or (can-pay? state :runner eid card nil [(->c :credit 1)])
                                                    (can-pay? state :runner eid card nil [(->c :trash-installed 1)])))}}
              [{:option {:msg/type :choice_pay-credits
                         :msg/credits 1}
                :req (req (can-pay? state :runner eid card nil [(->c :credit 1)]))
                :ability {:msg "force the Runner to pay 1 [Credits]"
                          :async true
                          :effect (effect (wait-for (pay state side (make-eid state eid) card (->c :credit 1))
                                                    (system-msg state side (:msg async-result))
                                                    (effect-completed state side eid)))}}
               {:option (->msg-map :choice_trash-an-installed-card)
                :req (req (can-pay? state :runner eid card nil [(->c :trash-installed 1)]))
                :ability {:msg "force the Runner to trash an installed card"
                          :async true
                          :effect (effect (continue-ability state :runner runner-trash-installed-sub card nil))}}])]
    {:subroutines [sub
                   sub]
     :runner-abilities [(bioroid-break 1 1)]}))

(defcard "Fairchild 2.0"
  (let [sub (choose-one-helper
              {:label "Force the Runner to pay 2 [Credits] or trash an installed card"
               :player :runner
               :change-in-game-state {:silent true
                                      :req (req (or (can-pay? state :runner eid card nil [(->c :credit 2)])
                                                    (can-pay? state :runner eid card nil [(->c :trash-installed 1)])))}}
              [{:option {:msg/type :choice_pay-credits
                         :msg/credits 2}
                :req (req (can-pay? state :runner eid card nil [(->c :credit 2)]))
                :ability {:msg "force the Runner to pay 2 [Credits]"
                          :async true
                          :effect (effect (wait-for (pay state side (make-eid state eid) card (->c :credit 2))
                                                    (system-msg state side (:msg async-result))
                                                    (effect-completed state side eid)))}}
               {:option (->msg-map :choice_trash-an-installed-card)
                :req (req (can-pay? state :runner eid card nil [(->c :trash-installed 1)]))
                :ability {:msg "force the Runner to trash an installed card"
                          :async true
                          :effect (effect (continue-ability state :runner runner-trash-installed-sub card nil))}}])]
    {:subroutines [sub
                   sub
                   (do-brain-damage 1)]
     :runner-abilities [(bioroid-break 2 2)]}))

(defcard "Fairchild 3.0"
  (let [sub (choose-one-helper
              {:label "Force the Runner to pay 3 [Credits] or trash an installed card"
               :player :runner
               :change-in-game-state {:silent true
                                      :req (req (or (can-pay? state :runner eid card nil [(->c :credit 3)])
                                                    (can-pay? state :runner eid card nil [(->c :trash-installed 1)])))}}
              [{:option {:msg/type :choice_pay-credits
                         :msg/credits 3}
                :req (req (can-pay? state :runner eid card nil [(->c :credit 3)]))
                :ability {:msg "force the Runner to pay 3 [Credits]"
                          :async true
                          :effect (effect (wait-for (pay state side (make-eid state eid) card (->c :credit 3))
                                                    (system-msg state side (:msg async-result))
                                                    (effect-completed state side eid)))}}
               {:option (->msg-map :choice_trash-an-installed-card)
                :req (req (can-pay? state :runner eid card nil [(->c :trash-installed 1)]))
                :ability {:msg "force the Runner to trash an installed card"
                          :async true
                          :effect (effect (continue-ability state :runner runner-trash-installed-sub card nil))}}])]
    {:subroutines [sub
                   sub
                   (choose-one-helper
                     {:label "Do 1 core damage or end the run"}
                     [{:option "Do 1 core damage"
                       :ability {:msg "do 1 core damage"
                                 :async true
                                 :effect (effect (damage state side eid :brain 1 {:card card}))}}
                      {:option (->msg-map :choice_end-the-run)
                       :ability end-the-run}])]
     :runner-abilities [(bioroid-break 3 3)]}))

(defcard "Fenris"
  {:on-rez take-bad-pub
   :subroutines [(do-brain-damage 1)
                 end-the-run]})

(defcard "Fire Wall"
  (wall-ice [end-the-run]))

(defcard "Flare"
  {:subroutines [(trace-ability
                   6
                   {:label "Trash 1 piece of hardware, do 2 meat damage, and end the run"
                    :async true
                    :effect (effect (continue-ability
                                   state side
                                   (if (some hardware? (all-installed state :runner))
                                     {:prompt (->msg-map :prompt_choose-a-piece-of-hardware-to-trash)
                                      :label "Trash a piece of hardware"
                                      :choices {:card hardware?
                                                :all true}
                                      :msg (msg "trash " (:title target) ", do 2 meat damage, and end the run")
                                      :async true
                                      :effect (effect (wait-for
                                                     (trash state side (make-eid state eid) target {:cause :subroutine :suppress-checkpoint true})
                                                     (wait-for
                                                       (damage state side (make-eid state eid) :meat 2 {:unpreventable true
                                                                                   :suppress-checkpoint true
                                                                                   :card card})
                                                       (end-run state side eid card))))}
                                     {:async true
                                      :msg "do 2 meat damage and end the run"
                                      :effect (effect (wait-for (damage state side (make-eid state eid) :meat 2 {:unpreventable true
                                                                                         :suppress-checkpoint true
                                                                                         :card card})
                                                             (end-run state side eid card)))})
                                   card nil))})]})

(defcard "Flyswatter"
  ;; special note - this will make flyswatter play the purge sound on rez when it purges, instead of the rez sound
  ;; I think it's a neat feature - nbkelly
  {:suppress-rez-sound (effect (and run this-server (not (is-disabled-reg? state card))))
   :on-rez {:req (req run this-server)
            :msg (msg "purge virus counters")
            :async true
            :effect (effect
                      (play-sfx state side "virus-purge")
                      (purge state side eid))}
   :subroutines [end-the-run]})

(defcard "Flywheel"
  (let [sub {:label "Gain 1 [Credit]. You may draw 1 card"
             :async true
             :msg "gain 1 [Credit]"
             :effect (effect (wait-for
                            (gain-credits state side (make-eid state eid) 1)
                            (maybe-draw state side eid card 1)))}]
    {:subroutines [sub sub]}))

(defcard "Formicary"
  {:derezzed-events
   [{:event :approach-server
     :interactive (effect (not= ((get-autoresolve :auto-fire) state side eid card nil) "No"))
     :silent (effect (= ((get-autoresolve :auto-fire) state side eid card nil) "No"))
     :optional
     {:prompt (msg "Rez and move " (card-str state card {:visible true}) " to protect the approached server?")
      :autoresolve (get-autoresolve :auto-fire)
      :req (req (can-rez? state side card)
                     (can-pay? state side eid card nil (get-rez-cost state side card nil)))
      :yes-ability
      {:async true
       :effect (effect (wait-for (rez state side (make-eid state eid) card)
                              (when (rezzed? (:card async-result))
                                (system-msg state side (str "uses Formicary to move itself to the innermost position of the attacked server. The runner is now encountering it"))
                                (move state side (get-card state card)
                                      [:servers (target-server run) :ices]
                                      {:front true})
                                (swap! state assoc-in [:run :position] 1)
                                (set-next-phase state :encounter-ice)
                                (set-current-ice state)
                                (update-all-ice state side)
                                (update-all-icebreakers state side))
                              (effect-completed state side eid)))}}}]
   :subroutines [(end-the-run-unless-runner-pays (->c :net 2))]
   :abilities [(set-autoresolve :auto-fire "Formicary rezzing and moving itself on approach")]})

(defcard "Free Lunch"
  {:abilities [(power-counter-ability (runner-loses-credits 1))]
   :subroutines [gain-power-counter
                 gain-power-counter]})

(defcard "Funhouse"
  {:on-encounter (choose-one-helper
                   {:player :runner}
                   [{:option {:msg/type :choice_take-tags
                              :msg/count 1}
                     :req (req (not (forced-to-avoid-tags? state :runner)))
                     :ability {:msg "force the runner to take 1 tag on encountering it"
                               :async true
                               :effect (effect (gain-tags state :runner eid 1 {:unpreventable true}))}}
                    {:option (->msg-map :choice_end-the-run)
                     :ability {:msg "end the run"
                               :async true
                               :effect (effect (end-run state :runner eid card))}}])
   :subroutines [(tag-or-pay-credits 4)]})

(defcard "Galahad"
  (grail-ice end-the-run))

(defcard "Gatekeeper"
  (let [reveal-and-shuffle {:prompt "Reveal and shuffle up to 3 agendas into R&D"
                            :show-discard true
                            :choices {:card #(and (corp? %)
                                                  (or (in-hand? %)
                                                      (in-discard? %))
                                                  (agenda? %))
                                      :max (effect 3)}
                            :async true
                            :effect (effect (wait-for
                                           (reveal-loud state side (make-eid state eid) card {:and-then ", and shuffle [them] into R&D"} targets)
                                           (doseq [c targets]
                                             (move state :corp c :deck))
                                           (shuffle! state :corp :deck)
                                           (effect-completed state :corp eid)))
                            :cancel shuffle-my-deck!}
        draw-reveal-shuffle {:async true
                             :label "Draw cards, reveal and shuffle agendas"
                             :waiting-prompt true
                             :effect (effect (wait-for (draw-up-to state side (make-eid state eid) card 3)
                                                    (continue-ability state side reveal-and-shuffle card nil)))}]
    {:static-abilities [(ice-strength-bonus (effect (= :this-turn (:rezzed card))) 6)]
     :subroutines [draw-reveal-shuffle
                   end-the-run]}))

(defcard "Gemini"
  (constellation-ice (do-net-damage 1)))

(defcard "Gold Farmer"
  (letfn [(gf-lose-credits [state side eid n]
            (if (pos? n)
              (wait-for (lose-credits state :runner (make-eid state eid) 1)
                        (gf-lose-credits state side eid (dec n)))
              (effect-completed state side eid)))]
    {:implementation "Auto breaking will break even with too few credits"
     :on-break-subs {:req (req (some :printed (:broken-subs context)))
                     :msg (msg (let [n-subs (count (filter :printed (:broken-subs context)))]
                                 (str "force the runner to lose "
                                      n-subs
                                      " [Credits] for breaking printed subs")))
                     :async true
                     :effect (effect (gf-lose-credits state side eid (count (filter :printed (:broken-subs context)))))}
     :subroutines [(end-the-run-unless-runner-pays (->c :credit 3))
                   (end-the-run-unless-runner-pays (->c :credit 3))]}))

(defcard "Grim"
  {:on-rez take-bad-pub
   :subroutines [trash-program-sub]})

(defcard "Grubber"
  {:on-rez {:change-in-game-state {:silent true :req (req (protecting-a-central? card))}
            :async true
            :msg "take 1 bad publicity"
            :effect (effect (gain-bad-publicity state side eid 1))}
   :subroutines [(end-the-run-unless-runner-pays (->c :credit 3))
                 (end-the-run-unless-runner-pays (->c :credit 3))]})

(defcard "Guard"
  {:static-abilities [{:type :bypass-ice
                       :req (req (same-card? card target))
                       :value false}]
   :subroutines [end-the-run]})

(defcard "Gutenberg"
  {:subroutines [(tag-trace 7)]
   :static-abilities [(ice-strength-bonus (effect (protecting-rd? card)) 3)]})

(defcard "Gyri Labyrinth"
  {:subroutines [{:req (req run)
                  :label "Reduce Runner's hand size by 2"
                  :msg "reduce the Runner's maximum hand size by 2 until the start of the next Corp turn"
                  :effect (effect (register-lingering-effect
                                    state side card
                                    {:type :hand-size
                                     :duration :until-corp-turn-begins
                                     :req (req (= :runner side))
                                     :value -2}))}]})

(defcard "Hadrian's Wall"
  (wall-ice [end-the-run end-the-run]))

(defcard "Hafrún"
  (letfn [(prevent-sub-break-by [t]
            {:type :prevent-paid-ability
             :duration :end-of-run
             :value true
             :req (req (let [[break-card break-ability] targets]
                         (and (same-card? break-card t)
                              (or (contains? break-ability :break)
                                  (contains? break-ability :breaks)
                                  (contains? break-ability :heap-breaker-break)
                                  (contains? break-ability :break-cost)))))})]
    {:subroutines [end-the-run]
     :on-rez {:optional
              {:prompt "Trash a card from HQ to prevent subroutines from being broken by a Runner card abilities for the remainder of the run?"
               :req (req run this-server
                              (seq (:hand corp)))
               :waiting-prompt true
               :yes-ability
               {:cost [(->c :trash-from-hand 1)]
                :async true
                :effect
                (effect (continue-ability
                          state side {:waiting-prompt true
                           :prompt {:msg/type :prompt_choose-installed-runner-cards
                                    :msg/count 1}
                           :async true
                           :choices {:card #(and (installed? %)
                                                 (runner? %))}
                           :msg (msg "trash 1 card from HQ to prevent subroutines from being broken by "
                                     (:title target)
                                     " abilities for the remainder of the run")
                           :effect (effect (let [t target]
                                          (register-lingering-effect
                                            state side card
                                            {:type :icon
                                             :duration :end-of-run
                                             :req (req (same-card? t target))
                                             :value (make-icon "H" card)})
                                          (register-lingering-effect state side card (prevent-sub-break-by t))
                                          (effect-completed state side eid)))}
                          card nil))}
               :no-ability {:effect (effect (system-msg state :corp (str "declines to use " (:title card))))}}}}))

(defcard "Hákarl 1.0"
  {:runner-abilities [(bioroid-break 1 1)]
   :subroutines [(do-brain-damage 1)
                 end-the-run]
   :on-rez {:req (req run this-server
                           (->> (get-all-installed state) (remove #(same-card? card %)) (filter rezzed?) (count) (pos?)))
            :prompt "Derez another card to prevent the runner from using printed abilities on bioroid ice this turn?"
            :choices {:not-self true
                      :req (req (installed? target)
                                     (rezzed? target))}
            :waiting-prompt true
            :async true
            :effect (effect (wait-for
                           (derez state side (make-eid state eid) target)
                           (system-msg state side "prevents the runner from using printed abilities on bioroid ice for the rest of the turn")
                           (register-lingering-effect
                             state side card
                             {:type :prevent-paid-ability
                              :duration :end-of-turn
                              :req (req (ice? target)
                                             (= :runner side)
                                             (has-subtype? target "Bioroid"))
                              :value true})
                            (effect-completed state side eid)))}})

(defcard "Hagen"
  {:subroutines [{:label "Trash 1 program"
                  :prompt "Choose a program that is not a decoder, fracter or killer"
                  :msg (msg "trash " (:title target))
                  :change-in-game-state {:silent true
                                         :req (req (some #(and (program? %) (not (has-any-subtype? % ["Decoder" "Fracter" "Killer"]))) (all-installed state :runner)))}
                  :choices {:card #(and (installed? %)
                                        (program? %)
                                        (not (has-any-subtype? % ["Decoder" "Fracter" "Killer"])))}
                  :async true
                  :effect (effect (clear-wait-prompt state :runner)
                                  (trash state side eid target {:cause :subroutine}))}
                 end-the-run]
   :static-abilities [(ice-strength-bonus (effect (- (count (filter #(has-subtype? % "Icebreaker")
                                                                 (all-active-installed state :runner))))))]})

(defcard "Hailstorm"
  {:subroutines [{:label  "Remove a card in the Heap from the game"
                  :change-in-game-state {:silent true
                                         :req (req (not (zone-locked? state :runner :discard))
                                                        (seq (:discard runner)))}
                  :prompt  (->msg-map :prompt_choose-a-card-in-heap)
                  :choices (effect (cancellable (:discard runner) :sorted))
                  :msg     (msg "remove " (:title target) " from the game")
                  :effect  (effect (move state :runner target :rfg))}
                 end-the-run]})

(defcard "Hammer"
  (let [breakable-fn (effect (or (empty? (filter #(and (:printed %) (:broken %) (not (contains? (set (:breaker-subtypes %)) "Killer"))) (:subroutines card)))
                              (has-subtype? target "Killer")))]
    {:static-abilities [{:type :cannot-auto-break-subs-on-ice
                         :req (req (same-card? card (:ice context))
                                        (not (has-subtype? (:breaker context) "Killer")))
                         :value true}]
     :subroutines [(assoc (give-tags 1) :breakable breakable-fn)
                   {:label "Choose a resource or piece of hardware to trash"
                    :msg (msg "trash " (:title target))
                    :prompt "Trash a resource or piece of hardware"
                    :change-in-game-state {:silent true
                                           :req (req (some #(or (hardware? %) (resource? %)) (all-installed state :runner)))}
                    :choices {:req (req (installed? target)
                                             (or (hardware? target)
                                                 (resource? target)))}
                    :async true
                    :breakable breakable-fn
                    :effect (effect (trash state side eid target {:cause :subroutine}))}
                   {:label "Choose a program to trash that is not a decoder, fracter or killer"
                    :change-in-game-state {:silent true
                                           :req (req (some #(and (program? %) (not (has-any-subtype? % ["Decoder" "Fracter" "Killer"]))) (all-installed state :runner)))}
                    :prompt "Trash a program that is not a decoder, fracter or killer"
                    :msg (msg "trash " (:title target))
                    :breakable breakable-fn
                    :choices {:card #(and (installed? %)
                                          (program? %)
                                          (not (has-any-subtype? % ["Decoder" "Fracter" "Killer"])))}
                    :async true
                    :effect (effect (trash state side eid target {:cause :subroutine}))}]}))

(defcard "Descent"
  (let [shuffle-ab
        {:label "Draw 1 card and shuffle up to 2 agendas in HQ and/or Archives into R&D"
         :msg "draw 1 card"
         :async true
         :cost [(->c :credit 1)]
         :effect
         (effect (play-sfx state side "click-card")
              (wait-for
                (draw state side (make-eid state eid) 1)
                (continue-ability
                  state side
                  {:prompt "Choose up to 2 agendas in HQ and/or Archives"
                   :choices {:max 2
                   :card #(and (agenda? %)
                               (or (in-hand? %)
                                   (in-discard? %)))}
                   :async true
                   :show-discard true
                   :effect (effect (wait-for
                                  (reveal-loud state side (make-eid state eid) card {:and-then " and shuffle [them] into R&D"}
                                               targets)
                                  (doseq [c targets]
                                    (move state :corp c :deck))
                                  (shuffle! state :corp :deck)
                                  (effect-completed state side eid)))}
                  card nil)))}]
    {:events [{:event :corp-turn-begins
               :skippable true
               :interactive (effect true)
               :req (req (rezzed? card))
               :optional {:prompt (msg "Add " (card-str state card) " to HQ?")
                          :yes-ability {:effect (effect (move state side card :hand))
                                        :msg (msg "add " (card-str state card) " to HQ")}}}]
     :expend shuffle-ab
     :subroutines [end-the-run]}))

(defcard "Harvester"
  (let [sub {:label "Runner draws 3 cards and discards down to maximum hand size"
             :msg "make the Runner draw 3 cards and discard down to [runner-pronoun] maximum hand size"
             :async true
             :effect (effect (wait-for (draw state :runner (make-eid state eid) 3)
                                    (continue-ability
                                      state :runner
                                      (let [delta (- (count (get-in @state [:runner :hand])) (hand-size state :runner))]
                                        (when (pos? delta)
                                          {:prompt (msg "Choose " (quantify delta "card") " to discard")
                                           :player :runner
                                           :choices {:max delta
                                                     :card #(in-hand? %)}
                                           :async true
                                           :display-side :runner
                                           :msg (msg "discard " (enumerate-cards targets))
                                           :effect (effect (let [discard (seq (map #(move state side % :discard) targets))
                                                              ev (if (= side :runner) :runner-discard-to-hand-size :corp-discard-to-hand-size)]
                                                          (queue-event state ev {:cards discard})
                                                          (checkpoint state nil eid {:durations [ev]})))}))
                                      card nil)))}]
    {:subroutines [sub
                   sub]}))

(defcard "Heimdall 1.0"
  {:subroutines [(do-brain-damage 1)
                 end-the-run end-the-run]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Heimdall 2.0"
  {:subroutines [(do-brain-damage 1)
                 {:msg "do 1 core damage and end the run"
                  :async true
                  :effect (effect (wait-for (damage state side (make-eid state eid) :brain 1 {:card card})
                                         (end-run state side eid card)))}
                 end-the-run]
   :runner-abilities [(bioroid-break 2 2)]})

(defcard "Herald"
  {:flags {:rd-reveal (effect true)}
   :subroutines [(gain-credits-sub 2)
                 {:async true
                  :label "Pay up to 2 [Credits] to place up to 2 advancement counters"
                  :prompt (->msg-map :prompt_how-many-advancement-counters-do-you-want-to-place)
                  :choices (effect (mapv str (range (inc (min 2 (:credit corp))))))
                  :effect (effect (let [c (str->int target)]
                                 (if (can-pay? state side (assoc eid :source card :source-type :subroutine) card (:title card) (->c :credit c))
                                   (let [new-eid (make-eid state {:source card :source-type :subroutine})]
                                     (wait-for (pay state :corp new-eid card (->c :credit c))
                                               (system-msg state :corp (:msg async-result))
                                               (continue-ability
                                                 state side
                                                 {:msg (msg "pay " c " [Credits] and place " (quantify c "advancement counter")
                                                            " on " (card-str state target))
                                                  :choices {:req (req (can-be-advanced? state target))}
                                                  :async true
                                                  :effect (effect (add-prop state side eid target :advance-counter c {:placed true}))}
                                                 card nil)))
                                   (effect-completed state side eid))))}]
   :on-access {:async true
               :req (req (not (in-discard? card)))
               :msg "force the Runner to encounter Herald"
               :effect (effect (force-ice-encounter state side eid card))}})

(defcard "Himitsu-Bako"
  {:abilities [{:msg "add itself to HQ"
                :cost [(->c :credit 1)]
                :effect (effect (move state side card :hand))}]
   :subroutines [end-the-run]})

(defcard "Hive"
  {:static-abilities [{:type :lose-printed-subroutines
                       :req (req (same-card? card target))
                       :value (effect (max 0 (get-in @state [:corp :agenda-point])))}]
   :subroutines [end-the-run
                 end-the-run
                 end-the-run
                 end-the-run
                 end-the-run]})

(defcard "Holmegaard"
  {:subroutines [(trace-ability 4 {:label "Runner cannot access any cards this run"
                                   :msg "stop the Runner from accessing any cards this run"
                                   :effect (effect (prevent-access state side))})
                 {:label "Trash an icebreaker"
                  :prompt "Choose an icebreaker to trash"
                  :msg (msg "trash " (:title target))
                  :change-in-game-state {:silent true
                                         :req (req (some #(has-subtype? % "Icebreaker") (all-installed state :runner)))}
                  :choices {:card #(and (installed? %)
                                        (has-subtype? % "Icebreaker"))}
                  :async true
                  :effect (effect (clear-wait-prompt state :runner)
                                  (trash state side eid target {:cause :subroutine}))}]})

(defcard "Hortum"
  (letfn [(hort [n] {:prompt (->msg-map :prompt_choose-a-card-to-add-to-hq)
                     :async true
                     :choices (effect (cancellable (:deck corp) :sorted))
                     :msg "add 1 card to HQ from R&D"
                     :cancel shuffle-my-deck!
                     :effect (effect (move state side target :hand)
                                  (if (< n 2)
                                    (continue-ability state side (hort (inc n)) card nil)
                                    (do (shuffle! state side :deck)
                                        (system-msg state side (str "shuffles R&D"))
                                        (effect-completed state side eid))))})]
    (let [breakable-fn (effect (when (or (> 3 (get-counters card :advancement))
                                      (not (has-subtype? target "AI"))
                                      (not= (:title card) "Hortum") ;; loki protection
                                      (is-disabled-reg? state card))
                              :unrestricted))]
      {:advanceable :always
       :subroutines [{:label "Gain 1 [Credits] (Gain 4 [Credits])"
                      :breakable breakable-fn
                      :msg (msg "gain " (if (wonder-sub card 3) "4" "1") " [Credits]")
                      :async true
                      :effect (effect (gain-credits state :corp eid (if (wonder-sub card 3) 4 1)))}
                     {:label "End the run (Search R&D for up to 2 cards and add them to HQ, shuffle R&D, end the run)"
                      :async true
                      :breakable breakable-fn
                      :effect (effect (if (wonder-sub card 3)
                                     (wait-for
                                       (resolve-ability state side (make-eid state eid) (hort 1) card nil)
                                       (do (system-msg state side
                                                       (str "uses " (:title card) " to add 2 cards to HQ from R&D, "
                                                            "shuffle R&D, and end the run"))
                                           (end-run state side eid card)))
                                     (do (system-msg state side (str "uses " (:title card) " to end the run"))
                                         (end-run state side eid card))))}]})))

(defcard "Hourglass"
  {:subroutines [runner-loses-click
                 runner-loses-click
                 runner-loses-click]})

(defcard "Howler"
  {:subroutines
   [{:label "Install and rez a piece of Bioroid ice from HQ or Archives"
     :req (req (some #(and (corp? %)
                           (or (in-hand? %)
                               (in-discard? %))
                           (has-subtype? % "Bioroid"))
                     (concat (:hand corp) (:discard corp))))
     :async true
     :prompt "Choose a piece of Bioroid ice in HQ or Archives to install"
     :show-discard true
     :choices {:card #(and (corp? %)
                           (or (in-hand? %)
                               (in-discard? %))
                           (has-subtype? % "Bioroid"))}
     :effect (effect (wait-for (corp-install state side (make-eid state eid) target (zone->name (target-server run))
                                          {:ignore-all-cost true
                                           :install-state :rezzed-no-cost
                                           :msg-keys {:install-source card
                                                      :display-origin true}
                                           :index (card-index state card)})
                            (let [new-ice (:card async-result)]
                              (register-events
                                state side card
                                [{:event :run-ends
                                  :duration :end-of-run
                                  :async true
                                  :effect (effect (wait-for (derez state side (make-eid state eid) new-ice {:suppress-checkpoint true
                                                                                    :msg-keys {:and-then " and trash itself"}})
                                                         (trash state side eid card {:cause :subroutine})))}])
                              (effect-completed state side eid))))}]})

(defcard "Hudson 1.0"
  (let [sub {:msg "prevent the Runner from accessing more than 1 card during this run"
             :effect (effect (max-access state 1))}]
    {:subroutines [sub
                   sub]
     :runner-abilities [(bioroid-break 1 1)]}))

(defcard "Hunter"
  {:subroutines [(tag-trace 3)]})

(defcard "Hydra"
  (letfn [(otherwise-tag [message ability]
            {:msg (msg (if tagged message "give the Runner 1 tag"))
             :label (str (capitalize message) " if the Runner is tagged; otherwise, give the Runner 1 tag")
             :async true
             :effect (effect (if tagged
                            (ability state :runner eid card nil)
                            (gain-tags state :runner eid 1)))})]
    {:subroutines [(otherwise-tag
                     "do 3 net damage"
                     (effect (damage state :runner eid :net 3 {:card card})))
                   (otherwise-tag
                     "gain 5 [Credits]"
                     (effect (gain-credits state :corp eid 5)))
                   (otherwise-tag
                     "end the run"
                     (effect (end-run state side eid card)))]}))

(defcard "Ice Wall"
  (wall-ice [end-the-run]))

(defcard "Ichi 1.0"
  {:subroutines [trash-program-sub
                 trash-program-sub
                 (trace-ability 1 {:label "Give the Runner 1 tag and do 1 core damage"
                                   :msg "give the Runner 1 tag and do 1 core damage"
                                   :async true
                                   :effect (effect (wait-for (damage state :runner (make-eid state eid) :brain 1 {:card card :suppress-checkpoint true})
                                                          (gain-tags state :corp eid 1)))})]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Ichi 2.0"
  {:subroutines [trash-program-sub
                 trash-program-sub
                 (trace-ability 3 {:label "Give the Runner 1 tag and do 1 core damage"
                                   :msg "give the Runner 1 tag and do 1 core damage"
                                   :async true
                                   :effect (effect (wait-for (damage state :runner (make-eid state eid) :brain 1 {:card card})
                                                          (gain-tags state :corp eid 1)))})]
   :runner-abilities [(bioroid-break 2 2)]})

(defcard "Inazuma"
  {:subroutines
   [{:msg "prevent the Runner from breaking subroutines on the next piece of ice they encounter this run"
     :change-in-game-state {:silent true :req (req run)}
     :effect
     (effect (register-events
              state side card
              [{:event :encounter-ice
                :duration :end-of-run
                :unregister-once-resolved true
                :msg (msg "prevent the runner from breaking subroutines on " (:title (:ice context)))
                :effect (effect (register-lingering-effect
                                 state side card
                                 (let [encountered-ice (:ice context)]
                                   {:type :cannot-break-subs-on-ice
                                    :duration :end-of-encounter
                                    :req (req (same-card? encountered-ice (:ice context)))
                                    :value true})))}]))}
    {:msg "prevent the Runner from jacking out until after the next piece of ice"
     :change-in-game-state {:silent true :req (req run)}
     :effect
     (effect (let [lingering (register-lingering-effect
                            state side card
                            {:type :cannot-jack-out
                             :value true
                             :duration :end-of-run})]
            (register-events
              state side card
              [{:event :encounter-ice
                :duration :end-of-run
                :unregister-once-resolved true
                :effect (effect (unregister-effect-by-uuid state side lingering))}])))}]})

(defcard "Information Overload"
  (assoc (variable-subs-ice
           (fn [state] (count-tags state))
           runner-trash-installed-sub)
         :on-encounter (tag-trace 1)))

(defcard "Interrupt 0"
  (let [sub {:label "Make the Runner pay 1 [Credits] to use icebreaker"
             :msg "make the Runner pay 1 [Credits] to use icebreakers to break subroutines during this run"
             :effect (effect (register-lingering-effect
                               state side card
                               {:type :break-sub-additional-cost
                                :duration :end-of-run
                                :req (req ; The card is an icebreaker
                                               (has-subtype? (:card context) "Icebreaker")
                                               ; and is using a break ability
                                               (contains? (:ability context) :break)
                                               (pos? (:break (:ability context) 0)))
                                :value (->c :credit 1)}))}]
    {:subroutines [sub
                   sub]}))

(defcard "IP Block"
  {:on-encounter (assoc (give-tags 1)
                        :req (effect (seq (filter #(has-subtype? % "AI") (all-active-installed state :runner))))
                        :msg "give the runner 1 tag because there is an installed AI")
   :subroutines [(tag-trace 3)
                 end-the-run-if-tagged]})

(defcard "IQ"
  {:subroutines [end-the-run]
   :static-abilities [(ice-strength-bonus (effect (count (:hand corp))))]
   :rez-cost-bonus (effect (count (:hand corp)))
   :leave-play (effect (remove-watch state (keyword (str "iq" (:cid card)))))})

(defcard "Ireress"
  (variable-subs-ice
    (fn [state] (count-bad-pub state))
    (runner-loses-credits 1)))

(defcard "It's a Trap!"
  {:on-expose {:msg "do 2 net damage"
               :async true
               :effect (effect (damage state side eid :net 2 {:card card}))}
   :subroutines [(assoc runner-trash-installed-sub
                        :effect (effect (wait-for (trash state side (make-eid state eid) target {:cause :subroutine})
                                               (system-msg state :corp (str "uses " (:title card) " to trash itself"))
                                               (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                               (encounter-ends state side eid))))]})

(defcard "Ivik"
  {:subroutines [(do-net-damage 2)
                 end-the-run]
   :rez-cost-bonus (effect (- (subtype-ice-count corp "Code Gate")))})

(defcard "Jaguarundi"
  {:on-encounter {:req (req (threat-level 4 state))
                  :async true
                  :effect (effect
                            (continue-ability
                              state side
                              (choose-one-helper
                                {:player :runner}
                                [{:option {:msg/type :choice_take-tags
                                           :msg/count 1}
                                  :ability {:msg "give the Runner 1 tag"
                                            :async true
                                            :effect (effect (gain-tags state :runner eid 1))}}
                                 {:option (->msg-map :choice_spend-click)
                                  :req (req (can-pay? state :runner nil card nil [(->c :click 1)]))
                                  :ability {:msg "force the runner to spend [Click] on encountering it"
                                            :async true
                                            :effect (effect (wait-for (pay state :runner (make-eid state eid) card (->c :click 1))
                                                                      (system-msg state side (:msg async-result))
                                                                      (effect-completed state :runner eid)))}}])
                              card nil))}
   :subroutines [(give-tags 1)
                 {:label "Do 1 core damage if the Runner is tagged"
                  :change-in-game-state {:silent true :req (req tagged)}
                  :msg "do 1 core damage"
                  :async true
                  :effect (effect (damage state side eid :brain 1 {:card card}))}]})

(defcard "Janus 1.0"
  {:subroutines [(do-brain-damage 1)
                 (do-brain-damage 1)
                 (do-brain-damage 1)
                 (do-brain-damage 1)]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Jua"
  {:on-encounter {:msg "prevent the Runner from installing cards for the rest of the turn"
                  :effect (effect (register-turn-flag! state side card :runner-lock-install (constantly true)))}
   :subroutines [{:label "Choose 2 installed Runner cards, if able. The Runner must add 1 of those to the top of the Stack"
                  :change-in-game-state {:silent true :req (req (>= (count (all-installed state :runner)) 2))}
                  :async true
                  :prompt {:msg/type :prompt_choose-installed-runner-cards
                           :msg/count 2}
                  :choices {:card #(and (runner? %)
                                        (installed? %))
                            :max 2
                            :all true}
                  :msg (msg "add either " (card-str state (first targets))
                            " or " (card-str state (second targets))
                            " to the top of the Stack")
                  :effect (effect (continue-ability
                                    state side (when (= 2 (count targets))
                                      {:player :runner
                                       :waiting-prompt true
                                       :prompt "Choose a card to move to the top of the Stack"
                                       :choices {:card #(some (partial same-card? %) targets)}
                                       :effect (effect (move state :runner target :deck {:front true})
                                                    (system-msg state :runner (str "selected " (card-str state target) " to move to the top of the Stack")))})
                                    card nil))}]})

(defcard "Kakugo"
  {:events [{:event :pass-ice
             :async true
             :req (req (same-card? (:ice context) card))
             :msg "do 1 net damage"
             :effect (effect (damage state side eid :net 1 {:card card}))}]
   :subroutines [end-the-run]})

(defcard "Kamali 1.0"
  (letfn [(brain-damage-unless-runner-pays [cost text]
            (choose-one-helper
              {:player :runner
               :label (str "Do 1 core damage unless the Runner trashes 1 installed " text)}
              [{:option {:msg/type :choice_suffer-core-damage
                         :msg/count 1}
                :ability {:msg "do 1 core damage"
                          :async true
                          :effect (effect (damage state side eid :brain 1 {:card card}))}}
               (cost-option cost :runner)]))]
    {:subroutines [(brain-damage-unless-runner-pays [(->c :resource 1)] "resource")
                   (brain-damage-unless-runner-pays [(->c :hardware 1)] "piece of hardware")
                   (brain-damage-unless-runner-pays [(->c :program 1)] "program")]
     :runner-abilities [(bioroid-break 1 1)]}))

(defcard "Karunā"
  {:subroutines [{:label "Do 2 net damage. The Runner may jack out"
                  :async true
                  :effect (effect (wait-for (resolve-ability state side (make-eid state eid)
                                                          (do-net-damage 2)
                                                          card nil)
                                         (continue-ability state side (offer-jack-out) card nil)))}
                 (do-net-damage 2)]})

(defcard "Kessleroid"
  {:static-abilities [{:type :cannot-be-trashed
                       :req (req (same-card? card target)
                                      (= :runner side))
                       :value true}]
   :subroutines [end-the-run
                 end-the-run]})

(defcard "Kitsune"
  {:subroutines [{:label "Force the Runner to access a card in HQ"
                  :optional
                  {:req (req (pos? (count (:hand corp))))
                   :prompt "Force the Runner to access a card in HQ?"
                   :yes-ability
                   {:async true
                    :prompt (->msg-map :prompt_choose-a-card-in-hq)
                    :choices {:card (every-pred in-hand? corp?)
                              :all true}
                    :label "Force the Runner to breach HQ and access a card"
                    :msg (msg "force the Runner to breach HQ and access " (:title target))
                    :effect (effect (wait-for (breach-server state :runner (make-eid state eid) [:hq] {:no-root true
                                                                               :access-first target})
                                           (system-msg state :corp (str "uses " (:title card) " to trash itself"))
                                           (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                           (encounter-ends state side eid)))}}}]})

(defcard "Klevetnik"
  (let [on-rez-ability {:prompt "Choose an installed resource"
                        :waiting-prompt true
                        :choices {:card #(and (installed? %)
                                              (resource? %))}
                        :async true
                        :msg (msg "let the Runner gain 2 [Credits] to"
                                  " blank the text box of " (:title target)
                                  " until the Corp next turn ends")
                        :effect (effect (let [t target
                                           duration (if (= :corp (:active-player @state))
                                                      :until-next-corp-turn-ends
                                                      :until-corp-turn-ends)]
                                       (wait-for (gain-credits state :runner (make-eid state eid) 2)
                                                 (register-lingering-effect
                                                   state side card
                                                   {:type :disable-card
                                                    :req (req (same-card? t target))
                                                    :duration duration
                                                    :value true})
                                                 (effect-completed state side eid))))}]
    {:subroutines [end-the-run]
     :on-rez {:optional
              {:prompt (->msg-map :prompt_let-the-runner-gain-credits)
               :waiting-prompt true
               :req (req run this-server
                              (seq (all-installed-runner-type state :resource)))
               :yes-ability {:async true
                             :effect (effect (continue-ability state side on-rez-ability card nil))}
               :no-ability {:effect (effect (system-msg state :corp (str "declines to use " (:title card))))}}}}))

(defcard "Knowledge Seeker"
  {:events [{:event :end-of-encounter
             :req (req (= (:ice context) card)
                            (>= (get-counters card :virus) 3))
             :interactive (effect true)
             :async true
             :msg "purge virus counters and derez itself"
             :effect (effect (wait-for (derez state side (make-eid state eid) card)
                                    (play-sfx state side "virus-purge")
                                    (purge state side eid)))}]
   :subroutines [{:label "Place 1 virus counter on this card"
                  :msg "place 1 virus counter on itself"
                  :effect (effect (add-counter state side eid card :virus 1))
                  :async true}
                 {:label "Rearrange the top 4 cards of R&D"
                  :async true
                  :waiting-prompt true
                  :change-in-game-state {:silent true :req (req (seq (:deck corp)))}
                  :effect (effect (resolve-ability state side eid (reorder-choice :corp (take 4 (:deck corp))) card targets))}
                 end-the-run]})

(defcard "Komainu"
    {:on-encounter {:interactive (effect true)
                    :effect (effect (let [sub-count (count (:hand runner))]
                                   (register-lingering-effect
                                     state side card
                                     {:type :additional-subroutines
                                      :req (req (same-card? card target))
                                      :duration :end-of-run
                                      :value (effect {:subroutines (vec (repeat sub-count (do-net-damage 1)))})})))}})

(defcard "Konjin"
  {:on-encounter (do-psi {:async true
                          :label "Force the runner to encounter another ice"
                          :prompt (->msg-map :prompt_choose-a-piece-of-ice)
                          :choices {:card #(and (ice? %)
                                                (rezzed? %))
                                    :not-self true}
                          :msg (msg "force the Runner to encounter " (card-str state target))
                          :effect (effect (force-ice-encounter state side eid target))})})

(defcard "Lab Dog"
  {:subroutines [{:label "Force the Runner to trash an installed piece of hardware"
                  :player :runner
                  :async true
                  :msg (msg "force the Runner to trash " (:title target) " and trash itself")
                  :prompt (->msg-map :prompt_choose-a-piece-of-hardware-to-trash)
                  :choices {:card #(and (installed? %)
                                        (hardware? %))}
                  :effect (effect (wait-for (trash state side (make-eid state eid) target {:cause :subroutine})
                                         (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                         (encounter-ends state side eid)))}]})

(defcard "Lamplighter"
  (let [trash-self {:async true
                    :interactive (effect true)
                    :automatic :pre-draw-cards
                    :req (req
                           (let [target-zone (or (second (:previous-zone (:card context)))
                                                 ;; stolen from central...
                                                 (first (:previous-zone (:card context))))
                                 target-zone (cond
                                               (= target-zone :deck) :rd
                                               (= target-zone :hand) :hq
                                               (= target-zone :discard) :archives
                                               :else target-zone)]
                             (= target-zone (second (get-zone card)))))
                    :msg (msg "trash itself")
                    :effect (effect (trash state :corp eid card {:cause-card card :cause :effect}))}]
    {:subroutines [(tag-or-pay-credits 3)
                   end-the-run-if-tagged]
     :events [(assoc trash-self :event :agenda-scored)
              (assoc trash-self :event :agenda-stolen)]}))

(defcard "Lancelot"
  (grail-ice trash-program-sub))

(defcard "Lethe"
  {:events [(merge
              (give-tags 1)
              {:event :bypassed-ice
               :req (req (same-card? card target))})
            (merge
              (give-tags 1)
              {:event :subroutines-broken
               :req (req (same-card? (:ice context) card)
                              (:all-subs-broken context))})]
   :subroutines [{:change-in-game-state {:silent true :req (req (seq (:discard corp)))}
                  :label "add card from Archives to R&D"
                  :prompt "Choose a card to add to the top or bottom of R&D"
                  :show-discard true
                  :choices {:card #(and (corp? %)
                                        (in-discard? %))}
                  :async true
                  :effect (effect (continue-ability
                                 state side
                                 (move-card-to-top-or-bottom target :corp)
                                 card nil))}
                 add-runner-card-to-grip]})

(defcard "Lionsmane"
  {:subroutines (let [two-net-option {:option "Corp does 2 net damage"
                                      :ability {:msg "do 2 net damage"
                                                :display-side :corp
                                                :async true
                                                :effect (effect (damage state :corp eid :net 2))}}]
                  [(do-net-damage 2)
                   (choose-one-helper
                     {:label "Do 2 net damage unless the Runner pays 3 [Credits]"
                      :player :runner}
                     [(cost-option [(->c :credit 3)] :runner)
                      two-net-option])
                   (choose-one-helper
                     {:label "Do 2 net damage unless the Runner jacks out"
                      :player :runner}
                     [{:option (->msg-map :choice_jack-out)
                       :ability {:msg "jack out"
                                 :display-side :runner
                                 :async true
                                 :effect (effect (jack-out state :runner eid))}}
                      two-net-option])])})

(defcard "Little Engine"
  {:subroutines [end-the-run
                 end-the-run
                 {:msg "make the Runner gain 5 [Credits]"
                  :async true
                  :effect (effect (gain-credits state :runner eid 5))}]})

(defcard "Lockdown"
  {:subroutines [{:label "The Runner cannot draw cards for the remainder of this turn"
                  :msg "prevent the Runner from drawing cards"
                  :effect (effect (prevent-draw state side))}]})

(defcard "Logjam"
  {:advanceable :always
   :static-abilities [(ice-strength-bonus (effect (get-counters card :advancement)))]
   :on-rez {:msg (msg "place " (quantify (inc (faceup-archives-types corp)) "advancement counter") " on itself")
            :async true
            :effect (effect (add-prop state side eid card
                                      :advance-counter
                                      (inc (faceup-archives-types corp))
                                      {:placed true}))}
   :subroutines [(combine-abilities (gain-credits-sub 2) end-the-run)
                 end-the-run
                 end-the-run]})

(defcard "Loki"
  {:on-encounter
   {:req (req (<= 2 (count (filter ice? (all-active-installed state :corp)))))
    :choices {:card #(and (ice? %)
                          (active? %))
              :not-self true}
    :msg (msg "choose " (card-str state target))
    :effect (effect (let [target-subtypes (:subtype target)]
                   (register-lingering-effect
                     state :corp card
                     {:type :gain-subtype
                      :duration :end-of-run
                      :req (req (same-card? card target))
                      :value (:subtypes target)})
                   (let [additional-subs (:subroutines target)]
                     (register-lingering-effect
                       state :corp card
                       {:type :additional-subroutines
                        :req (req (same-card? card target))
                        :duration :end-of-run
                        :value {:position :front
                                :subroutines (mapv :sub-effect additional-subs)}}))))}
   :subroutines [(choose-one-helper
                   {:label "End the run unless the Runner shuffles the grip into the stack"
                    :player :runner}
                   [{:option "Shuffle the grip into the stack"
                     :req (req (not (and (zero? (count (:hand runner)))
                                         (< (count (:deck runner)) 2)))) ; UFAQ 24
                     :ability {:msg "force the Runner to shuffle the grip into the stack"
                               :effect (effect (doseq [c (:hand runner)]
                                                 (move state :runner c :deck))
                                               (shuffle! state :runner :deck))}}
                    {:option (->msg-map :choice_end-the-run)
                     :ability end-the-run}])]})

(defcard "Loot Box"
  (letfn [(top-3 [state] (take 3 (get-in @state [:runner :deck])))]
    {:subroutines [(end-the-run-unless-runner-pays (->c :credit 2))
                   {:label "Reveal the top 3 cards of the Stack"
                    :async true
                    :effect (effect (if (seq (:deck runner))
                                   (do (system-msg state side (str "uses " (:title card) " to reveal "
                                                                   (enumerate-cards (top-3 state))
                                                                   " from the top of the stack"))
                                       (wait-for
                                         (reveal state side (make-eid state eid) (top-3 state))
                                         (continue-ability
                                           state side
                                           {:waiting-prompt true
                                            :prompt (->msg-map :prompt_choose-a-card-to-add-to-grip)
                                            :choices (effect (top-3 state))
                                            :msg (msg "add " (:title target) " to the Grip, gain " (:cost target)
                                                      " [Credits], shuffle the Stack and trash itself")
                                            :async true
                                            :effect (effect (move state :runner target :hand)
                                                         (wait-for (gain-credits state :corp (make-eid state eid) (:cost target))
                                                                   (shuffle! state :runner :deck)
                                                                   (wait-for (trash state :corp (make-eid state eid)  card {:cause :subroutine})
                                                                             (encounter-ends state side eid))))}
                                           card nil)))
                                   (do (system-msg state side (str "uses " (:title card)
                                                                   " to trash itself"))
                                       (wait-for (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                                 (encounter-ends state side eid)))))}]}))

(defcard "Lotus Field"
  {:static-abilities [{:type :cannot-lower-strength
                       :req (req (same-card? card (:ice context)))
                       :value true}]
   :subroutines [end-the-run]})

(defcard "Lycan"
  (morph-ice "Sentry" "Code Gate" trash-program-sub))

(defcard "Lycian Multi-Munition"
  (letfn [(ice-subtype-choice [choices]
            {:prompt (->msg-map :prompt_choose-an-ice-subtype)
             :choices choices
             :async true
             :effect (effect (if (msg-type? target :choice_done)
                            (effect-completed state side eid)
                            (let [remaining-choices (remove #{target} choices)
                                  new-choices (dedupe (conj remaining-choices (->msg-map :choice_done)))]
                              ;; note this is a lingering ability and persists so
                              ;; long as the card is rezzed
                              ;; if the card is hushed, it will not derez, so the subtypes will stay!
                              ;; - nbkelly, jan '24
                              (system-msg state side (str "uses " (:title card) " to make itself gain " target))
                              (register-lingering-effect
                                state side card
                                (let [ice card]
                                  {:type :gain-subtype
                                   :req (req (same-card? ice target))
                                   :value target}))
                              (continue-ability
                                state side
                                (ice-subtype-choice new-choices)
                                card nil))))})]
    {:on-rez {:async true
              :waiting-prompt true
              :effect (effect (continue-ability state side (ice-subtype-choice ["Barrier" "Code Gate" "Sentry"]) card nil))}
     :derez-effect {:effect (effect (unregister-effects-for-card state side card #(= :gain-subtype (:type %))))}
     :static-abilities [{:type :gain-subtype
                         :req (req (same-card? card target) (:subtype-target card))
                         :value (effect (:subtype-target card))}]
     :events [{:event :runner-turn-ends
               :req (req (rezzed? card))
               :async true
               :effect (effect (derez state :corp eid card))}
              {:event :corp-turn-ends
               :req (req (rezzed? card))
               :async true
               :effect (effect (derez state :corp eid card))}]
     :subroutines [{:label "(Code Gate) Force the Runner to lose [Click] and 1 [Credit]"
                    :msg "force the Runner to lose [Click] and 1 [Credit]"
                    :change-in-game-state {:silent true
                                           :req (req (has-subtype? card "Code Gate")
                                                          (or (pos? (:credit runner))
                                                              (pos? (:click runner))))}
                    :async true
                    :effect (effect (wait-for
                                   (lose-credits state :runner (make-eid state eid) 1)
                                   (lose-clicks state :runner 1)
                                   (effect-completed state side eid)))}
                   {:label "(Sentry) Trash a program"
                    :prompt (->msg-map :prompt_choose-a-program-to-trash)
                    :change-in-game-state {:silent true
                                           :req (req (has-subtype? card "Sentry")
                                                          (some program? (all-installed state :runner)))}
                    :msg (msg "trash " (:title target))
                    :choices {:card #(and (installed? %)
                                          (program? %))}
                    :async true
                    :effect (effect (trash state side eid target {:cause :subroutine}))}
                   {:label "(Barrier) Gain 1 [Credit] and end the run"
                    :msg "gain 1 [Credit] and end the run"
                    :change-in-game-state {:silent true :req (req (has-subtype? card "Barrier"))}
                    :async true
                    :effect (effect (wait-for
                                   (gain-credits state :corp (make-eid state eid) 1)
                                   (end-run state :corp eid card)))}]}))

(defcard "M.I.C."
  {:abilities [{:label "End the run unless the Runner spends [Click]"
                :msg "end the run unless the Runner spends [Click]"
                :req (req run this-server)
                :async true
                :cost [(->c :trash-can)]
                :effect (effect (wait-for (resolve-ability
                                         state side (make-eid state eid)
                                         (end-the-run-unless-runner-pays (->c :click 1))
                                         card nil)
                                       (if (and run (= (get-current-ice state) card))
                                         (encounter-ends state side eid)
                                         (effect-completed state side eid))))}]
   :subroutines [runner-loses-click
                 runner-loses-click
                 end-the-run]})

(defcard "Machicolation A"
  {:subroutines [trash-program-sub
                 trash-program-sub
                 trash-hardware-sub
                 {:label "Runner loses 3 [Credits], if able. End the run"
                  :msg (msg (if (>= (:credit runner) 3)
                              "make the Runner lose 3 [Credits] and end the run"
                              "end the run"))
                  :async true
                  :effect (effect (if (>= (:credit runner) 3)
                                 (wait-for (lose-credits state :runner (make-eid state eid) 3)
                                           (end-run state :corp eid card))
                                 (end-run state :corp eid card)))}]})

(defcard "Machicolation B"
  {:subroutines [trash-resource-sub
                 trash-resource-sub
                 (do-net-damage 1)
                 {:label "Runner loses [click], if able. End the run"
                  :msg (msg (if (pos? (:click runner))
                              "make the Runner lose [click] and end the run"
                              "end the run"))
                  :async true
                  :effect (effect (when (pos? (:click runner))
                                 (lose-clicks state :runner 1))
                               (end-run state :corp eid card))}]})

(defcard "Macrophage"
  {:subroutines [(trace-ability 4 {:label  "Purge virus counters"
                                   :msg    "purge virus counters"
                                   :async true
                                   :effect (effect (purge state side eid))})
                 (trace-ability 3 {:label   "Trash a virus"
                                   :prompt  "Choose a virus to trash"
                                   :choices {:card #(and (installed? %)
                                                         (has-subtype? % "Virus"))}
                                   :msg     (msg "trash " (:title target))
                                   :async   true
                                   :effect  (effect (clear-wait-prompt state :runner)
                                                    (trash state side eid target {:cause :subroutine}))})
                 (trace-ability 2 {:label   "Remove a virus in the Heap from the game"
                                   :req     (req (not (zone-locked? state :runner :discard)))
                                   :prompt  "Choose a virus in the Heap to remove from the game"
                                   :choices (effect (cancellable (filter #(has-subtype? % "Virus") (:discard runner)) :sorted))
                                   :msg     (msg "remove " (:title target) " from the game")
                                   :effect  (effect (move state :runner target :rfg))})
                 (trace-ability 1 end-the-run)]})

(defcard "Magnet"
  {:on-rez {:req (req (some #(some program? (:hosted %))
                            (remove-once #(same-card? % card)
                                         (filter ice? (all-installed state corp)))))
            :prompt (->msg-map :prompt_choose-a-program-to-host)
            :msg (msg "host " (card-str state target))
            :choices {:req (req (program? target)
                                     (ice? (:host target))
                                     (not (same-card? (:host target) card)))}
            :effect (effect (host state side card target)
                         (update-disabled-cards state)
                         (trigger-event
                           state :corp
                           :subroutines-should-update))}
   :static-abilities [{:type :disable-card
                       :req (req (same-card? (:host target) card)
                                      (not= (:title target) "Hush")
                                      (program? target))
                       :value true}]
   :subroutines [end-the-run]})

(defcard "Mamba"
  {:abilities [(power-counter-ability (assoc (do-net-damage 1) :req (effect run)))]
   :subroutines [(do-net-damage 1)
                 (do-psi gain-power-counter)]})

(defcard "Marker"
  {:subroutines [{:label "Give next encountered ice \"End the run\""
                  :msg "give next encountered ice \"[Subroutine] End the run\" after all its other subroutines for the remainder of the run"
                  :effect (effect
                            (register-events
                              state side card
                              [{:event :encounter-ice
                                :duration :end-of-run
                                :unregister-once-resolved true
                                :req (req (rezzed? (:ice context)))
                                :msg (msg "give " (:title (:ice context)) "\"[Subroutine] End the run\" after all its other subroutines")
                                :effect (effect (register-lingering-effect
                                               state side card
                                               (let [t-card (:ice context)]
                                                 {:type :additional-subroutines
                                                  :req (req (same-card? t-card target))
                                                  :duration :end-of-run
                                                  :value {:subroutines [end-the-run]}})))}]))}]})

(defcard "Markus 1.0"
  {:subroutines [runner-trash-installed-sub
                 end-the-run]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Maskirovka"
  {:subroutines [(gain-credits-sub 2)
                 end-the-run]})

(defcard "Masvingo"
  (assoc (hero-to-hero end-the-run)
         :on-rez {:async true
                  :effect (effect (add-prop state side eid card :advance-counter 1 {:placed true}))}))

(defcard "Matrix Analyzer"
  {:on-encounter (assoc (place-advancement-counter true) :cost [(->c :credit 1)])
   :subroutines [(tag-trace 2)]})

(defcard "Mausolus"
  {:advanceable :always
   :subroutines [{:label "Gain 1 [Credits] (Gain 3 [Credits])"
                  :msg (msg "gain " (if (wonder-sub card 3) 3 1) " [Credits]")
                  :async true
                  :effect (effect (gain-credits state side eid (if (wonder-sub card 3) 3 1)))}
                 {:label "Do 1 net damage (Do 3 net damage)"
                  :async true
                  :msg (msg "do " (if (wonder-sub card 3) 3 1) " net damage")
                  :effect (effect (damage state side eid :net (if (wonder-sub card 3) 3 1) {:card card}))}
                 {:label "Give the Runner 1 tag (and end the run)"
                  :async true
                  :msg (msg "give the Runner 1 tag"
                            (when (wonder-sub card 3)
                              " and end the run"))
                  :effect (effect (gain-tags state :corp eid 1)
                               (if (wonder-sub card 3)
                                 (end-run state side eid card)
                                 (effect-completed state side eid)))}]})

(defcard "Meridian"
  {:subroutines [(choose-one-helper
                   {:label "Gain 4 [Credits] and end the run"
                    :player :runner}
                   [{:option "Corp gains 4 [Credits] and end the run"
                     :ability {:msg "gain 4 [Credits] and end the run"
                               :async true
                               :effect (effect (wait-for (gain-credits state :corp (make-eid state eid) 4)
                                                         (end-run state :runner eid card)))}}
                    {:option {:msg/type :choice_add-to-score-area
                              :msg/title "Meridian"}
                     :ability {:msg "force the Runner to add Meridian to score area"
                               :async true
                               :effect (effect (wait-for (encounter-ends state side (make-eid state eid))
                                                         (as-agenda state :runner card -1)
                                                         (effect-completed state side eid)))}}])]})

(defcard "Merlin"
  (grail-ice (do-net-damage 2)))

(defcard "Meru Mati"
  {:subroutines [end-the-run]
   :static-abilities [(ice-strength-bonus (effect (protecting-hq? card)) 3)]})

(defcard "Metamorph"
  {:subroutines [{:label "Swap 2 pieces of ice or swap 2 installed non-ice"
                  :msg "swap 2 pieces of ice or swap 2 installed non-ice"
                  :async true
                  :prompt (->msg-map :prompt_choose-one)
                  :waiting-prompt true
                  :req (req (or (<= 2 (count (filter ice? (all-installed state :corp))))
                                (<= 2 (count (remove ice? (all-installed state :corp))))))
                  :choices (effect [(when (<= 2 (count (filter ice? (all-installed state :corp))))
                                   "Swap 2 pieces of ice")
                                 (when (<= 2 (count (remove ice? (all-installed state :corp))))
                                   "Swap 2 non-ice")])
                  :effect (effect
                            (continue-ability
                              state side (if (= target "Swap 2 pieces of ice")
                                {:prompt (->msg-map :prompt_choose-pieces-of-ice-to-swap)
                                 :choices {:card #(and (installed? %)
                                                       (ice? %))
                                           :not-self true
                                           :max 2
                                           :all true}
                                 :msg (msg "swap the positions of " (card-str state (first targets))
                                           " and " (card-str state (second targets)))
                                 :effect (effect (apply swap-ice state side targets))}
                                {:prompt "Choose 2 cards to swap"
                                 :choices {:card #(and (installed? %)
                                                       (not (ice? %)))
                                           :max 2
                                           :all true}
                                 :msg (msg "swap the positions of " (card-str state (first targets))
                                           " and " (card-str state (second targets)))
                                 :effect (effect (apply swap-installed state side targets))})
                              card nil))}]})

(defcard "Mestnichestvo"
  {:advanceable :always
   :on-encounter
   {:optional {:prompt "Remove 1 hosted advancement counter to make the Runner lose 3 [Credits]?"
               :req (req (pos? (get-counters (get-card state card) :advancement)))
               :yes-ability {:async true
                             :msg (msg "spend 1 hosted advancement counter from " (:title card) " to force the Runner to lose 3 [Credits]")
                             :effect (effect (wait-for (add-prop state :corp (make-eid state eid) card :advance-counter -1 {:placed true})
                                                    (lose-credits state :runner eid 3)))}
               :no-ability {:effect (effect (system-msg state :corp (str "declines to use " (:title card))))}}}
   :subroutines [(runner-loses-credits 3)
                 end-the-run]})

(defcard "Mganga"
  {:subroutines [(do-psi {:async true
                          :label "Do 2 net damage"
                          :msg "do 2 net damage and trash itself"
                          :effect (effect (wait-for (damage state :corp (make-eid state eid) :net 2 {:card card})
                                                 (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                                 (encounter-ends state side eid)))}
                         {:async true
                          :label "Do 1 net damage"
                          :msg "do 1 net damage and trash itself"
                          :effect (effect (wait-for (damage state :corp (make-eid state eid) :net 1 {:card card})
                                                 (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                                 (encounter-ends state side eid)))})]})

(defcard "Mind Game"
  {:subroutines [(do-psi {:label "Redirect the run to another server"
                          :async true
                          :prompt (->msg-map :prompt_choose-a-server)
                          :waiting-prompt true
                          :choices (effect (remove #{(-> @state :run :server central->name)} servers))
                          :msg (msg "redirect the run to " target
                                    " and for the remainder of the run, the runner must add 1 installed card to the bottom of the stack as an additional cost to jack out")
                          :effect (effect (let [can-redirect? (and (:run @state)
                                                                (= 1 (count (:encounters @state)))
                                                                (not= :success (:phase (:run @state))))]
                                         (when can-redirect?
                                           (redirect-run state side target :approach-ice))
                                         (register-lingering-effect
                                           state side card
                                           {:type :jack-out-additional-cost
                                            :duration :end-of-run
                                            :value [(->c :add-installed-to-bottom-of-deck 1)]})
                                         (wait-for (resolve-ability state side (make-eid state eid) (offer-jack-out) card nil)
                                                   (if (and can-redirect?
                                                            (not (:ended (:end-run @state))))
                                                     (encounter-ends state side eid)
                                                     (effect-completed state side eid)))))})]})

(defcard "Minelayer"
  {:subroutines [{:async true
                  :choices {:card #(and (ice? %)
                                        (in-hand? %))}
                  :prompt (->msg-map :prompt_choose-a-piece-of-ice-to-install-from-hq)
                  :change-in-game-state {:req (req (seq (:hand corp))) :silent true}
                  :label "install ice from HQ, ignoring all costs"
                  :effect (effect (corp-install state side eid target (zone->name (target-server run)) {:ignore-all-cost true
                                                                                             :msg-keys {:install-source card
                                                                                                        :display-origin true}}))}]})

(defcard "Mirāju"
  {:events [{:event :end-of-encounter
             :async true
             :req (req (same-card? card (:ice context))
                            (:broken (first (filter :printed (:subroutines (:ice context))))))
             :msg "make the Runner continue the run on Archives"
             :effect (effect (when (and (:run @state)
                                     (= 1 (count (:encounters @state)))
                                     (not= :success (:phase (:run @state))))
                            (redirect-run state side "Archives" :approach-ice))
                          (wait-for (resolve-ability state :runner
                                                     (make-eid state eid)
                                                     (offer-jack-out)
                                                     card nil)
                                    (derez state side eid card)))}]
   :subroutines [{:async true
                  :label "Draw 1 card, then shuffle 1 card from HQ into R&D"
                  :effect (effect (wait-for (resolve-ability
                                           state side (make-eid state eid)
                                           {:optional
                                            {:prompt {:msg/type :prompt_draw-cards
                                                      :msg/count 1}
                                             :yes-ability {:async true
                                                           :msg "draw 1 card"
                                                           :effect (effect (draw state side eid 1))}}}
                                           card nil)
                                         (continue-ability
                                           state side
                                           {:prompt "Choose 1 card in HQ to shuffle into R&D"
                                            :choices {:card #(and (in-hand? %)
                                                                  (corp? %))}
                                            :msg "shuffle 1 card in HQ into R&D"
                                            :effect (effect (move state side target :deck)
                                                            (shuffle! state side :deck))}
                                           card nil)))}]})

(defcard "Mlinzi"
  (letfn [(net-or-mill [net-dmg mill-cnt]
            (choose-one-helper
              {:label (str "Do " net-dmg " net damage")
               :player :runner}
              [{:option {:msg/type :choice_suffer-net-damage
                         :msg/count net-dmg}
                :ability {:msg (str "do " net-dmg " net damage")
                          :async true
                          :effect (effect (damage state :runner eid :net net-dmg {:card card}))}}
               {:option (capitalize (build-cost-label [(->c :trash-from-deck mill-cnt)]))
                :req (req (can-pay? state :runner eid card nil [(->c :trash-from-deck mill-cnt)]))
                :ability {:async true
                          :effect (effect (wait-for (pay state :runner (make-eid state eid) card [(->c :trash-from-deck mill-cnt)])
                                                    (system-msg state :runner (:msg async-result))
                                                    (effect-completed state side eid)))}}]))]
    {:subroutines [(net-or-mill 1 2)
                   (net-or-mill 2 3)
                   (net-or-mill 3 4)]}))

(defcard "Mother Goddess"
  (let [context-mg {:req (req (ice? (:card context)))
                   :effect (effect (update-all-subtypes state side))}
        mg {:req (req (ice? target))
            :effect (effect (update-all-subtypes state side))}]
    {:static-abilities [{:type :gain-subtype
                         :req (req (same-card? card target))
                         :value (effect (->> (vals (:servers corp))
                                          (mapcat :ices)
                                          (filter #(and (rezzed? %)
                                                        (not (same-card? card %))))
                                          (mapcat :subtypes)))}]
     :subroutines [end-the-run]
     :events [(assoc context-mg :event :rez)
              (assoc context-mg :event :derez)
              (assoc context-mg :event :card-moved)
              (assoc mg :event :ice-subtype-changed)]}))

(defcard "Muckraker"
  {:on-rez take-bad-pub
   :subroutines [(tag-trace 1)
                 (tag-trace 2)
                 (tag-trace 3)
                 end-the-run-if-tagged]})

(defcard "Mycoweb"
  {:subroutines [{:label "Install an ice from Archives, ignoring all costs"
                  :prompt "Choose an ice to install from Archives"
                  :show-discard true
                  :choices {:req (req (ice? target)
                                           (in-discard? target))}
                  :waiting-prompt true
                  :async true
                  :msg (msg (corp-install-msg target))
                  :effect (effect (corp-install state side eid target nil {:ignore-install-cost true}))}
                 (rez-an-ice {:cost-bonus -2})
                 (resolve-another-subroutine
                   #(has-subtype? % "Sentry")
                   "Resolve subroutine on a rezzed Sentry"
                   true)
                 (resolve-another-subroutine
                   #(has-subtype? % "Code Gate")
                   "Resolve subroutine on another rezzed Code Gate")]})

(defcard "N-Pot"
  (letfn [(etr-if-threat-x [x]
            (assoc end-the-run
                   :label (str "If threat >=" x ", End the run")
                   :change-in-game-state {:silent true
                                          :req (req (threat-level x state))}))]
    {:subroutines [end-the-run
                   (etr-if-threat-x 2)
                   (etr-if-threat-x 4)]
     :runner-abilities [(break-sub [(->c :credit 3)] 1 nil
                                   {:req (req (currently-encountering-card card state))})]}))

(defcard "Najja 1.0"
  {:subroutines [end-the-run end-the-run]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Nebula"
  (space-ice trash-program-sub))

(defcard "Negotiator"
  {:subroutines [(gain-credits-sub 2)
                 trash-program-sub]
   :runner-abilities [(break-sub [(->c :credit 2)] 1 "All" {:req (req (currently-encountering-card card state))})]})

(defcard "Nerine 2.0"
  (let [sub {:label "Do 1 core damage and Corp may draw 1 card"
             :async true
             :msg "do 1 core damage"
             :effect (effect (wait-for (damage state :runner (make-eid state eid) :brain 1 {:card card})
                                    (maybe-draw state side eid card 1)))}]
    {:subroutines [sub
                   sub]
     :runner-abilities [(bioroid-break 2 2)]
     :abilities [(set-autoresolve :auto-fire "Nerine 2.0 drawing cards")]}))

(defcard "Neural Katana"
  {:subroutines [(do-net-damage 3)]})

(defcard "News Hound"
  {:static-abilities [{:type :additional-subroutines
                       :req (req (same-card? card target)
                                      (pos? (count (concat (get-in @state [:corp :current])
                                                           (get-in @state [:runner :current])))))
                       :value {:subroutines [end-the-run]}}]
   :subroutines [(tag-trace 3)]})

(defcard "NEXT Bronze"
  {:subroutines [end-the-run]
   :static-abilities [(ice-strength-bonus (effect (next-ice-count corp)))]})

(defcard "NEXT Diamond"
  {:rez-cost-bonus (effect (- (next-ice-count corp)))
   :subroutines [(do-brain-damage 1)
                 (do-brain-damage 1)
                 {:prompt (->msg-map :prompt_choose-a-card-to-trash)
                  :label "Trash 1 installed Runner card"
                  :change-in-game-state {:silent true
                                         :req (req (seq (all-installed state :runner)))}
                  :msg (msg "trash " (:title target))
                  :choices {:card #(and (installed? %)
                                        (runner? %))}
                  :async true
                  :effect (effect (trash state side eid target {:cause :subroutine}))}]})

(defcard "NEXT Gold"
  (letfn [(trash-programs [cnt state side card eid]
            (if (pos? cnt)
              (wait-for (resolve-ability state side (make-eid state eid) trash-program-sub card nil)
                        (trash-programs (dec cnt) state side card eid))
              (effect-completed state side eid)))]
    {:x-fn (effect (next-ice-count corp))
     :subroutines [{:label "Do X net damage"
                    :msg (msg "do " ((get-x-fn) state side eid card targets) " net damage")
                    :async true
                    :effect (effect (damage state side eid :net ((get-x-fn) state side eid card targets) {:card card}))}
                   {:label "Trash X programs"
                    :async true
                    :effect (effect (trash-programs (min (count (filter program? (all-active-installed state :runner)))
                                                      ((get-x-fn) state side eid card targets))
                                                 state side card eid))}]}))

(defcard "NEXT Opal"
  (next-ice-variable-subs (install-from-hq-sub)))

(defcard "NEXT Sapphire"
  {:x-fn (effect (next-ice-count corp))
   :subroutines [{:label "Draw up to X cards"
                  :prompt (->msg-map :prompt_how-many-cards-do-you-want-to-draw)
                  :waiting-prompt true
                  :msg (msg "draw " (quantify target "card"))
                  :choices {:number (get-x-fn)
                            :default (effect 1)}
                  :async true
                  :effect (effect (draw state side eid target))}
                 {:label "Add up to X cards from Archives to HQ"
                  :prompt "Choose cards to add to HQ"
                  :show-discard  true
                  :choices {:card #(and (corp? %)
                                        (in-discard? %))
                            :max (get-x-fn)}
                  :effect (effect (doseq [c targets]
                                 (move state side c :hand)))
                  :msg (msg "add "
                            (let [seen (filter :seen targets)
                                  m (count (filter #(not (:seen %)) targets))]
                              (str (enumerate-cards seen :sorted)
                                   (when (pos? m)
                                     (str (when-not (empty? seen) " and ")
                                          (quantify m "unseen card")))))
                            " to HQ")}
                 {:label "Shuffle up to X cards from HQ into R&D"
                  :prompt "Choose cards to shuffle into R&D"
                  :choices {:card #(and (corp? %)
                                        (in-hand? %))
                            :max (get-x-fn)}
                  :effect (effect (doseq [c targets]
                                 (move state :corp c :deck))
                               (shuffle! state :corp :deck))
                  :cancel shuffle-my-deck!
                  :msg (msg "shuffle " (quantify (count targets) "card") " from HQ into R&D")}]})

(defcard "NEXT Silver"
  (next-ice-variable-subs end-the-run))

(defcard "Nightdancer"
  (let [sub {:label (str "The Runner loses [Click], if able. "
                         "You have an additional [Click] to spend during your next turn")
             :msg (str "force the runner to lose a [Click], if able. "
                       "Corp gains an additional [Click] to spend during [their] next turn")
             :effect (effect (lose-clicks state :runner 1)
                          (swap! state update-in [:corp :extra-click-temp] (fnil inc 0)))}]
    {:subroutines [sub
                   sub]}))

(defcard "Oduduwa"
  {:on-encounter
   {:msg "place 1 advancement counter on itself"
    :async true
    :effect (effect (wait-for
                   (add-prop state side (make-eid state eid) card :advance-counter 1 {:placed true})
                   (continue-ability
                     state side
                     (let [card (get-card state card)
                           counters ((get-x-fn) state side eid card targets)]
                       {:optional
                        {:prompt (str "Place " (quantify counters "advancement counter") " on another ice?")
                         :yes-ability
                         {:msg (msg "place " (quantify counters "advancement counter") " on " (card-str state target))
                          :async true
                          :choices {:card ice?
                                    :not-self true}
                          :effect (effect (add-prop state side eid target :advance-counter counters {:placed true}))}}})
                     (get-card state card) nil)))}
   :x-fn (effect (get-counters card :advancement))
   :subroutines [end-the-run
                 end-the-run]})

(defcard "Orion"
  (space-ice trash-program-sub
             (resolve-another-subroutine)
             end-the-run))

(defcard "Otoroshi"
  {:subroutines [{:async true
                  :label "Place 3 advancement counters on an installed card"
                  :msg "place 3 advancement counters on an installed card"
                  :prompt "Choose an installed card in the root of a remote server"
                  :req (req (some (complement ice?) (all-installed state :corp)))
                  :choices {:card #(and (corp? %)
                                        (installed? %)
                                        (not (ice? %)))}
                  :effect (effect (let [c target
                                     title (card-str state target)]
                                 (wait-for
                                   (add-counter state side (make-eid state eid) c :advancement 3 {:placed true})
                                   (continue-ability
                                     state side
                                     (choose-one-helper
                                       {:player :runner}
                                       [{:option (str "Access " title)
                                         :ability {:msg (str "force the Runner to access " title)
                                                   :async true
                                                   :effect (effect (access-card state :runner eid c))}}
                                        {:option {:msg/type :choice_pay-credits
                                                  :msg/credits 3}
                                         :req (req (can-pay? state :runner eid card nil [(->c :credit 3)]))
                                         :ability {:msg "force the Runner to pay 3 [Credits]"
                                                   :async true
                                                   :effect (effect (wait-for (pay state :runner (make-eid state eid) card (->c :credit 3))
                                                                             (system-msg state :runner (:msg async-result))
                                                                             (effect-completed state side eid)))}}])
                                     card nil))))}]})

(defcard "Owl"
  {:subroutines [add-program-to-top-of-stack]})

(defcard "Pachinko"
  {:subroutines [end-the-run-if-tagged
                 end-the-run-if-tagged]})

(defcard "Palisade"
  {:static-abilities [(ice-strength-bonus (effect (not (protecting-a-central? card))) 2)]
   :subroutines [end-the-run]})

(defcard "Paper Wall"
  {:events [{:event :subroutines-broken
             :req (req (same-card? card (:ice context))
                            (:all-subs-broken context))
             :async true
             :effect (effect (trash state :corp eid card {:cause-card card :cause :effect}))}]
   :subroutines [end-the-run]})

(defcard "Paywall"
  {:on-encounter (runner-loses-credits 1)
   :subroutines [(end-the-run-unless-runner-pays (->c :credit 1))]})

(defcard "Peeping Tom"
  (let [sub (end-the-run-unless-runner
              "takes 1 tag"
              "take 1 tag"
              (give-tags 1))]
    {:on-encounter {:prompt (->msg-map :prompt_choose-a-card-type)
                    :choices ["Event" "Hardware" "Program" "Resource"]
                    :async true
                    :effect (effect (let [n (count (filter #(is-type? % target) (:hand runner)))]
                                   (system-msg state side
                                               (str "uses " (:title card) " to name " target ", reveal "
                                                    (enumerate-cards (:hand runner) :sorted)
                                                    " from the grip, and gain " (quantify n "subroutine")))
                                   (wait-for
                                     (reveal state side (make-eid state eid) (:hand runner))
                                     (register-lingering-effect
                                       state side card
                                       {:type :additional-subroutines
                                        :duration :end-of-run
                                        :req (req (same-card? card target))
                                        :value {:subroutines (vec (repeat n sub))}})
                                     (effect-completed state side eid))))}}))

(defcard "Pharos"
  {:advanceable :always
   :subroutines [(give-tags 1)
                 end-the-run
                 end-the-run]
   :static-abilities [(ice-strength-bonus (effect (wonder-sub card 3)) 5)]})

(defcard "Phoneutria"
  {:subroutines [(do-net-damage 1)
                 (do-net-damage 1)]
   :events [{:event :pass-ice
             :req (req (same-card? (:ice context) card)
                            (<= 4 (count (:hand runner))))
             :msg "give the Runner 1 tag"
             :async true
             :effect (effect (gain-tags state side eid 1))}]})

(defcard "Ping"
  {:on-rez (assoc (give-tags 1) :req (effect (and run this-server)))
   :subroutines [end-the-run]})

(defcard "Piranhas"
  {:additional-cost [(->c :tag-or-bad-pub)]
   :subroutines [(maybe-draw-sub 1)
                 (do-net-damage 1)
                 (assoc end-the-run
                        :label "End the run if there are more cards in HQ than in the grip"
                        :change-in-game-state {:silent true
                                               :req (req (> (count (:hand corp)) (count (:hand runner))))})]})

(defcard "Pop-up Window"
  {:on-encounter (gain-credits-sub 1)
   :subroutines [(end-the-run-unless-runner-pays (->c :credit 1))]})

(defcard "Biawak"
  {:subroutines [(trash-type-or-end-the-run "program" program? trash-program-sub)
                 (trash-type-or-end-the-run "resource" resource? trash-resource-sub)
                 end-the-run]
   :interactions {:pay-credits
                  {:req (req (#{:rez} (:source-type eid))
                                  (seq (get-in @state [:corp :scored]))
                                  (same-card? card target))
                   :custom-amount 10
                   :max-uses 1
                   :custom (effect (let [cost-type "rez"
                                      targetcard target]
                                  (continue-ability
                                    state side
                                    {:prompt (str "Forfiet an agenda to pay for 10 [Credits] of the rez cost?")
                                     :async true
                                     :choices {:req (req (in-corp-scored? state side target))}
                                     :msg (msg "forfeit " (:title target) " to pay for 10 [Credits] its rez cost")
                                     :effect (effect (wait-for (forfeit state side (make-eid state eid) target)
                                                            (effect-completed state side (make-result eid 10))))
                                     :cancel {:async true
                                              :effect (effect (effect-completed state side (make-result eid 0)))}}
                                    card nil)))
                   :type :custom
                   :while-inactive true}}})


(defcard "Pulse"
  {:rez-sound "pulse"
   :on-rez {:req (req run this-server)
            :msg "force the runner to lose [Click]"
            :effect (effect (lose-clicks state :runner 1))}
   :subroutines [{:label "Runner loses 1 [Credits] for each rezzed piece of Harmonic ice"
                  :msg (msg "make the runner lose " (harmonic-ice-count corp) " [Credits]")
                  :async true
                  :effect (effect (lose-credits state :runner eid (harmonic-ice-count corp)))}
                 (end-the-run-unless-runner-pays (->c :click 1))]})

(defcard "Pup"
  (let [sub (choose-one-helper
              {:label "Do 1 net damage unless the Runner pays 1 [Credits]"
               :player :runner}
              [{:option {:msg/type :choice_suffer-net-damage
                         :msg/count 1}
                :player :corp
                :ability (do-net-damage 1)}
               {:option {:msg/type :choice_pay-credits
                         :msg/credits 1}
                :req (req (can-pay? state :runner eid card nil [(->c :credit 1)]))
                :ability {:async true
                          :effect (effect (wait-for (pay state :runner (make-eid state eid) card [(->c :credit 1)])
                                                    (system-msg state :runner (:msg async-result))
                                                    (effect-completed state side eid)))}}])]
    {:subroutines [sub
                   sub]}))

(defcard "Quandary"
  {:subroutines [end-the-run]})

(defcard "Quicksand"
  {:on-encounter gain-power-counter
   :subroutines [end-the-run]
   :static-abilities [(ice-strength-bonus (effect (get-counters card :power)))]})

(defcard "Rainbow"
  {:subroutines [end-the-run]})

(defcard "Ravana 1.0"
  (let [sub (resolve-another-subroutine
              #(has-subtype? % "Bioroid")
              "Resolve a subroutine on a rezzed bioroid ice")]
    {:subroutines [sub
                   sub]
     :runner-abilities [(bioroid-break 1 1)]}))

(defcard "Red Tape"
  {:subroutines [{:label "Give +3 strength to all ice for the remainder of the run"
                  :msg "give +3 strength to all ice for the remainder of the run"
                  :effect (effect (register-lingering-effect
                                  state side card
                                  {:type :ice-strength
                                   :duration :end-of-run
                                   :value 3})
                                  (update-all-ice state side))}]})

(defcard "Resistor"
  {:static-abilities [(ice-strength-bonus (effect (count-tags state)))]
   :subroutines [(trace-ability 4 end-the-run)]})

(defcard "Reverb"
  {:rez-cost-bonus (effect (- (count (filter #(and (ice? %)
                                                (not (same-card? card %))
                                                (not (rezzed? %)))
                                          (all-installed state :corp)))))
   :subroutines [end-the-run
                 end-the-run]})

(defcard "Rime"
  {:implementation "Can be rezzed anytime already"
   :on-rez {:effect (effect (update-all-ice state side))}
   :subroutines [(runner-loses-credits 1)]
   :static-abilities [{:type :ice-strength
                       :req (req (protecting-same-server? card target))
                       :value 1}]})

(defcard "Rototurret"
  {:subroutines [trash-program-sub
                 end-the-run]})

(defcard "RSVP"
  {:subroutines [{:label "Runner cannot spend credits this run"
                  :msg "prevent the runner from spending credits this run"
                  :effect (effect (when run
                                 (register-lingering-effect
                                   state side card
                                   {:type :cannot-pay-credit
                                    ;; you're allowed to spend 0 credits, our rules are just cursed
                                    :req (req (or (nil? (:amount context)) (pos? (:amount context))))
                                    :value true
                                    :duration :end-of-run})))}]})

(defcard "Sadaka"
  {:subroutines [{:label "Look at the top 3 cards of R&D"
                  :change-in-game-state {:silent true :req (req (not-empty (:deck corp)))}
                  :async true
                  :effect
                  (effect (continue-ability
                            state side (let [top-cards (take 3 (:deck corp))]
                              {:waiting-prompt true
                               :prompt {:msg/type :prompt_top-cards-of-rd
                                        :msg/count (count top-cards)
                                        :msg/titles top-cards}
                               :choices ["Arrange cards" "Shuffle R&D"]
                               :async true
                               :effect
                               (effect (if (= target "Arrange cards")
                                      (wait-for
                                        (resolve-ability state side (make-eid state eid) (reorder-choice :corp top-cards) card nil)
                                        (system-msg state :corp (str "rearranges the top "
                                                                     (quantify (count top-cards) "card")
                                                                     " of R&D"))
                                        (maybe-draw state side eid card 1))
                                      (do
                                        (shuffle! state :corp :deck)
                                        (system-msg state :corp (str "shuffles R&D"))
                                        (maybe-draw state side eid card 1))))})
                            card nil))}
                 {:label "Trash 1 card in HQ"
                  :async true
                  :effect
                  (effect (wait-for
                         (resolve-ability
                           state side (make-eid state eid)
                           {:waiting-prompt true
                            :prompt (->msg-map :prompt_choose-a-card-in-hq-to-trash)
                            :choices (effect (cancellable (:hand corp) :sorted))
                            :async true
                            :effect (effect (wait-for
                                           (trash state :corp (make-eid state eid) target {:cause :subroutine})
                                           (system-msg state :corp "trashes a card from HQ")
                                           (continue-ability state side trash-resource-sub card nil)))}
                           card nil)
                         (wait-for (trash state :corp (make-eid state eid) card {:cause-card card})
                                   (system-msg state :corp (str "uses " (:title card) " to trash itself"))
                                   (encounter-ends state side eid))))}]})

(defcard "Sagittarius"
  (constellation-ice trash-program-sub))

(defcard "Saisentan"
  (let [sub {:label "Do 1 net damage"
             :async true
             :msg "do 1 net damage"
             :effect (effect (damage state side eid :net 1 {:card card :cause :subroutine}))}]
    {:on-encounter {:waiting-prompt true
                    :prompt (->msg-map :prompt_choose-a-card-type)
                    :choices ["Event" "Hardware" "Program" "Resource"]
                    :msg (msg "choose the card type " target)
                    :effect (effect (update! state side (assoc card :card-target target)))}
     :events [{:event :damage
               :req (req (= (:damage-type context) :net)
                              (= (:cause context) :subroutine)
                              (same-card? (:card context) card))
               :async true
               :effect (effect (let [trashed-cards (:cards-trashed context)
                                  chosen-type (:card-target card)
                                  matching-type (filter #(= (:type %) chosen-type) trashed-cards)]
                              ;; theoretically, if this ice is made to deal 2 or more net damage from
                              ;; a sub (who knows what the future holds), we can be dealing out more
                              ;; than one additional damage...
                              (if-not (seq matching-type)
                                (effect-completed state side eid)
                                (letfn [(resolve-extra-damage [x eid]
                                          (system-msg state :corp (str "uses " (:title card) " to deal 1 additional net damage" (when (> x 1) (str " (" (dec x) " remaining)"))))
                                          (if-not (> x 1)
                                            (damage state side eid :net 1 {:card card})
                                            (wait-for (damage side :net (make-eid state eid) 1 {:card card})
                                                      (resolve-extra-damage (dec x) eid))))]
                                  (resolve-extra-damage (count matching-type) eid)))))}
              {:event :end-of-encounter
               :req (req (:card-target card))
               :effect (effect (update! state side (dissoc card :card-target)))}]
     :subroutines [sub
                   sub
                   sub]}))

(defcard "Salvage"
  (zero-to-hero (tag-trace 2)))

(defcard "Sand Storm"
  {:subroutines [{:async true
                  :label "Move this ice and the run to another server"
                  :prompt (->msg-map :prompt_choose-another-server-and-redirect-the-run)
                  :choices (effect (remove #{(zone->name (:server (:run @state)))} (cancellable servers)))
                  :msg (msg "move itself and the run on " target " and trash itself")
                  :change-in-game-state {:silent true :req (req (installed? card))}
                  :effect (effect (let [moved-ice (move state side card (conj (server->zone state target) :ices))]
                                 (redirect-run state side target)
                                 (wait-for (trash state side (make-eid state eid) moved-ice {:unpreventable true :cause :subroutine})
                                           (encounter-ends state side eid))))}]})

(defcard "Sandman"
  {:subroutines [add-runner-card-to-grip
                 add-runner-card-to-grip]})

(defcard "Sandstone"
  {:subroutines [end-the-run]
   :static-abilities [(ice-strength-bonus (effect (- (get-counters card :virus))))]
   :on-encounter {:msg "place 1 virus counter on itself"
                  :async true
                  :effect (effect (wait-for (add-counter state side (make-eid state eid) card :virus 1 nil)
                                         (update-ice-strength state side (get-card state card))
                                         (effect-completed state side eid)))}})

(defcard "Sapper"
  {:flags {:rd-reveal (effect true)}
   :subroutines [trash-program-sub]
   :on-access {:async true
               :req (req (not (in-discard? card)))
               :msg "force the Runner to encounter Sapper"
               :effect (effect (force-ice-encounter state side eid card))}})

(defcard "Scatter Field"
  {:static-abilities [(ice-strength-bonus (effect (= 1 (count (get-in @state [:corp :servers (second (get-zone card)) :ices])))) 4)]
   :subroutines [(install-from-hq-sub)
                 end-the-run]})

(defcard "Searchlight"
  (let [sub {:label "Trace X - Give the Runner 1 tag"
             :trace {:base (get-x-fn)
                     :label "Give the Runner 1 tag"
                     :successful (give-tags 1)}}]
    {:x-fn (effect (get-counters card :advancement))
     :advanceable :always
     :subroutines [sub
                   sub]}))

(defcard "Seidr Adaptive Barrier"
  {:static-abilities [(ice-strength-bonus (effect (count (:ices (card->server state card)))))]
   :subroutines [end-the-run]})

(defcard "Self-Adapting Code Wall"
  {:static-abilities [{:type :cannot-lower-strength
                       :req (req (same-card? card (:ice context)))
                       :value true}]
   :subroutines [end-the-run]})

(defcard "Semak-samun"
  {:static-abilities [{:type :cannot-break-subs-on-ice
                       :req (req (same-card? card (:ice context))
                                      (not (has-subtype? (:icebreaker context) "Fracter")))
                       :value true}]
   :subroutines [(end-the-run-unless-runner-pays (->c :net 3))]})

(defcard "Sensei"
  {:subroutines [{:label "Give encountered ice \"End the run\""
                  :msg "give encountered ice \"[Subroutine] End the run\" after all its other subroutines for the remainder of the run"
                  :effect (effect
                            (register-lingering-effect
                              state side card
                              {:type :additional-subroutines
                               :duration :end-of-run
                               :req (req (rezzed? target)
                                              (same-card? target current-ice)
                                              (not (same-card? card target)))
                               :value {:subroutines [end-the-run]}}))}]})

(defcard "Seraph"
  (let [encounter-ab
        (choose-one-helper
          {:player :runner}
          [{:option "Lose 3 [Credits]"
            :ability {:msg "force the Runner to lose 3 [Credits] on encountering it"
                      :async true
                      :effect (effect (lose-credits state :runner eid 3))}}
           {:option {:msg/type :choice_suffer-net-damage
                     :msg/count 2}
            :req (req (>= (count (:hand runner)) 2))
            :ability {:msg "force the Runner to suffer 2 net damage on encountering it"
                      :async true
                      :effect (effect (pay state :runner eid card [(->c :net 2)]))}}
           {:option {:msg/type :choice_take-tags
                     :msg/count 1}
            :req (req (not (forced-to-avoid-tags? state side)))
            :ability {:msg "force the Runner to take 1 tag on encountering it"
                      :async true
                      :effect (effect (gain-tags state :runner eid 1 {:unpreventable true}))}}])]
    {:on-encounter encounter-ab
     :subroutines [(runner-loses-credits 3)
                   (do-net-damage 2)
                   (give-tags 1)]}))

(defcard "Shadow"
  (wall-ice [(gain-credits-sub 2)
             (tag-trace 3)]))

(defcard "Sherlock 1.0"
  {:subroutines [(trace-ability 4 add-program-to-top-of-stack)
                 (trace-ability 4 add-program-to-top-of-stack)]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Sherlock 2.0"
  (let [sub (trace-ability 4 {:choices {:card #(and (installed? %)
                                                    (program? %))}
                              :label "Add 1 installed program to the bottom of the stack"
                              :msg (msg "add " (:title target) " to the bottom of the stack")
                              :effect (effect (move state :runner target :deck))})]
    {:subroutines [sub
                   sub
                   (give-tags 1)]
     :runner-abilities [(bioroid-break 2 2)]}))

(defcard "Shinobi"
  {:on-rez take-bad-pub
   :subroutines [(trace-ability 1 (do-net-damage 1))
                 (trace-ability 2 (do-net-damage 2))
                 (trace-ability 3 {:label "Do 3 net damage and end the run"
                                   :msg "do 3 net damage and end the run"
                                   :async true
                                   :effect (effect (wait-for (damage state side (make-eid state eid) :net 3 {:card card})
                                                          (end-run state side eid card)))})]})

(defcard "Shiro"
  {:subroutines [{:label "Rearrange the top 3 cards of R&D"
                  :msg "rearrange the top 3 cards of R&D"
                  :change-in-game-state {:silent true :req (req (seq (:deck corp)))}
                  :async true
                  :waiting-prompt true
                  :effect (effect (continue-ability
                                    state side (let [from (take 3 (:deck corp))]
                                      (when (pos? (count from))
                                        (reorder-choice :corp :runner from '() (count from) from)))
                                    card nil))}
                 {:label "The runner breaches R&D unless the corp pays 1 [Credit]"
                  :optional
                  {:prompt "Pay 1 [Credits] to keep the Runner from breaching R&D?"
                   :yes-ability {:cost [(->c :credit 1)]
                                 :msg "keep the Runner from breaching R&D"}
                   :no-ability {:async true
                                :msg "make the Runner breach R&D"
                                :effect (effect (breach-server state :runner eid [:rd] {:no-root true}))}}}]})

(defcard "Sleipnir"
  {:subroutines [(maybe-draw-sub 1)
                 {:prompt "Shuffle up 1 card from HQ or Archives into R&D?"
                  :label "You may shuffle 1 card from HQ or Archives into R&D"
                  :show-discard true
                  :waiting-prompt true
                  :choices {:card #(and (corp? %)
                                        (or (in-hand? %)
                                            (in-discard? %)))}
                  :async true
                  :msg {:public (msg "shuffle " (card-str state target) " into R&D")
                        :corp (msg "shuffle " (card-str state target {:maybe-visible true})
                                   " into R&D")}
                  :effect (effect (move state :corp target :deck)
                               (shuffle! state :corp :deck)
                               (effect-completed state :corp eid))}
                 end-the-run]})

(defcard "Slot Machine"
  (letfn [(top-3 [state] (take 3 (get-in @state [:runner :deck])))
          (top-3-names [cards] (map #(str (:title %) " (" (:type %) ")") cards))
          (effect-type [card] (keyword (str "slot-machine-top-3-" (:cid card))))
          (name-builder [card] (str (:title card) " (" (:type card) ")"))
          (top-3-types [state card et]
            (->> (get-effects state :corp et card)
                 first
                 (keep :type)
                 (into #{})
                 count))
          (ability []
            {:label "Encounter ability (manual)"
             :async true
             :effect (effect (move state :runner (first (:deck runner)) :deck)
                          (let [t3 (top-3 state)
                                effect-type (effect-type card)]
                            (register-lingering-effect
                              state side card
                              {:type effect-type
                               :duration :end-of-encounter
                               :value t3})
                            (system-msg state side
                                        (str "uses " (:title card) " to put the top card of the stack to the bottom,"
                                             " then reveal "
                                             (enumerate-str (top-3-names t3))
                                             " from the top of the stack"))
                            (reveal state side eid t3)))})]
    {:on-encounter (ability)
     :abilities [(ability)]
     :subroutines [{:label "Runner loses 3 [Credits]"
                    :msg "force the Runner to lose 3 [Credits]"
                    :async true
                    :effect (effect (lose-credits state :runner eid 3))}
                   {:label "Gain 3 [Credits]"
                    :async true
                    :effect (effect (let [et (effect-type card)
                                       unique-types (top-3-types state card et)]
                                   ;; When there are 3 cards in the deck, sub needs 2 or fewer unique types
                                   ;; When there are 2 cards in the deck, sub needs 1 unique type
                                   (if (or (and (<= unique-types 2)
                                                  (= 3 (count (first (get-effects state :corp et card)))))
                                             (and (= unique-types 1)
                                                  (= 2 (count (first (get-effects state :corp et card))))))
                                     (do (system-msg state :corp (str "uses " (:title card) " to gain 3 [Credits]"))
                                         (gain-credits state :corp eid 3))
                                     (effect-completed state side eid))))}
                   {:label "Place 3 advancement counters"
                    :async true
                    :effect (effect
                              (continue-ability
                                state side (let [et (effect-type card)
                                      unique-types (top-3-types state card et)]
                                  (when (and (= 3 (count (first (get-effects state :corp et card))))
                                             (= 1 unique-types))
                                    {:choices {:card installed?}
                                     :prompt (->msg-map :prompt_choose-an-installed-card)
                                     :msg (msg "place 3 advancement counters on "
                                               (card-str state target))
                                     :async true
                                     :effect (effect (add-prop state side eid target :advance-counter 3 {:placed true}))}))
                                card nil))}]}))

(defcard "Snoop"
  {:on-encounter {:msg (msg "reveal " (enumerate-cards (:hand runner) :sorted) " from the grip")
                  :async true
                  :effect (effect (reveal state side eid (:hand runner)))}
   :abilities [{:req (req (pos? (get-counters card :power)))
                :change-in-game-state {:req (req (seq (:hand runner)))}
                :cost [(->c :power 1)]
                :label "Reveal all cards in the grip and trash 1 card"
                :async true
                :effect (effect (continue-ability
                               state side
                               (with-revealed-hand :runner {:event-side :corp}
                                 {:prompt (->msg-map :prompt_choose-a-card-to-trash)
                                  :req (req (seq (:hand runner)))
                                  :choices {:card (every-pred in-hand? runner?)}
                                  :async true
                                  :msg (msg "trash " (:title target) " from the Grip")
                                  :effect (effect (trash state side eid target {:cause-card card}))})
                               card nil))}]
   :subroutines [(trace-ability 3 gain-power-counter)]})

(defcard "Snowflake"
  {:subroutines [(do-psi end-the-run)]})

(defcard "Sorocaban Blade"
  {:events [{:event :corp-trash
             :silent true
             :once-per-instance true
             :req (req (get-current-encounter state)
                         (some #(and (runner? %) (installed? %)) (map :card targets)))
             :effect (effect (update! state side (assoc-in card [:special :sorocaban-blade] true)))}
            {:event :end-of-encounter
             :silent true
             :req (req true)
             :effect
             (effect (update! state side (dissoc-in card [:special :sorocaban-blade])))}]
   :subroutines [trash-resource-sub
                 (assoc trash-hardware-sub
                        :change-in-game-state {:silent true :req (req (not (get-in card [:special :sorocaban-blade])))})
                 (assoc trash-program-sub
                        :change-in-game-state {:silent true :req (req (not (get-in card [:special :sorocaban-blade])))})]})

(defcard "Special Offer"
  {:subroutines [{:label "Gain 5 [Credits] and trash this ice"
                  :msg "gain 5 [Credits] and trash itself"
                  :async true
                  :effect (effect (wait-for (gain-credits state :corp (make-eid state eid) 5)
                                         (wait-for (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                                   (encounter-ends state side eid))))}]})

(defcard "Spiderweb"
  {:subroutines [end-the-run
                 end-the-run
                 end-the-run]})

(defcard "Starlit Knight"
  {:on-encounter {:interactive (effect true)
                  :req (req (threat-level 4 state))
                  :effect (effect (let [subs (sum-tag-effects state)]
                                 (register-lingering-effect
                                   state side card
                                   {:type :additional-subroutines
                                    :duration :end-of-run
                                    :req (req (same-card? card target))
                                    :value (effect {:subroutines (vec (repeat subs end-the-run))})})))}
   :subroutines [(give-tags 1)
                 (give-tags 1)]})

(defcard "Stavka"
  {:on-rez {:optional {:prompt "Trash another card to give Stavka +5 strength?"
                       :waiting-prompt true
                       :req (req (can-pay? state side (assoc eid :source card :source-type :ability)
                                           card nil
                                           [(->c :trash-other-installed 1)]))
                       :yes-ability {:prompt "Choose another installed card to trash"
                                     :cost [(->c :trash-other-installed 1)]
                                     :msg "give itself +5 strength for the remainder of the run"
                                     :effect (effect (when (:run @state)
                                                       (register-lingering-effect
                                                         state side card
                                                         {:type :ice-strength
                                                          :duration :end-of-run
                                                          :req (req (same-card? target card))
                                                          :value 5})
                                                       (update-ice-strength state side card)))}}}
   :subroutines [trash-program-sub
                 trash-program-sub]})

(defcard "Surveyor"
  {:static-abilities [(ice-strength-bonus (get-x-fn))]
   :x-fn (effect (* 2 (count (:ices (card->server state card)))))
   :subroutines [{:label "Trace X - Give the Runner 2 tags"
                  :trace {:base (get-x-fn)
                          :label "Give the Runner 2 tags"
                          :successful (give-tags 2)}}
                 {:label "Trace X - End the run"
                  :trace {:base (get-x-fn)
                          :label "End the run"
                          :successful end-the-run}}]})

(defcard "Susanoo-no-Mikoto"
  {:subroutines [{:async true
                  :change-in-game-state {:silent true :req (req run (not= (:server run) [:discard]))}
                  :msg "make the Runner continue the run on Archives"
                  :effect (effect (let [lingering (register-lingering-effect
                                                 state side card
                                                 {:type :cannot-jack-out
                                                  :value true
                                                  :duration :end-of-run})]
                                 (register-events
                                   state side card
                                   [{:event :encounter-ice
                                     :duration :end-of-run
                                     :unregister-once-resolved true
                                     :effect (effect (unregister-effect-by-uuid state side lingering))}])
                                 (if (and (= 1 (count (:encounters @state)))
                                          (not= :success (:phase run)))
                                   (do (redirect-run state side "Archives" :approach-ice)
                                       (encounter-ends state side eid))
                                   (effect-completed state side eid))))}]})

(defcard "Swarm"
  (let [sub (choose-one-helper
              {:label "Trash a program"
               :player :runner}
              [{:option (->msg-map :choice_the-corp-trashes-a-program)
                :player :corp
                :ability trash-program-sub}
               {:option {:msg/type :choice_pay-credits
                         :msg/credits 3}
                :req (req (can-pay? state :runner eid card nil [(->c :credit 3)]))
                :ability {:async true
                          :effect (effect (wait-for (pay state :runner (make-eid state eid) card [(->c :credit 3)])
                                                    (system-msg state :runner (:msg async-result))
                                                    (effect-completed state side eid)))}}])]
    (assoc (hero-to-hero sub)
           :on-rez take-bad-pub)))

(defcard "Swordsman"
  {:static-abilities [{:type :cannot-break-subs-on-ice
                       :req (req (same-card? card (:ice context))
                                      (has-subtype? (:icebreaker context) "AI"))
                       :value true}]
   :subroutines [{:async true
                  :prompt "Choose an AI program to trash"
                  :msg (msg "trash " (:title target))
                  :label "Trash an AI program"
                  :change-in-game-state {:silent true :req (req (some #(and (installed? %) (program? %) (has-subtype? % "AI")) (all-installed state :runner)))}
                  :choices {:card #(and (installed? %)
                                        (program? %)
                                        (has-subtype? % "AI"))}
                  :effect (effect (trash state side eid target {:cause :subroutine}))}
                 (do-net-damage 1)]})

(defcard "SYNC BRE"
  {:subroutines [(tag-trace 4)
                 (trace-ability 2 {:label "Runner reduces cards accessed by 1 for this run"
                                   :msg "reduce cards accessed for this run by 1"
                                   :effect (effect (access-bonus state side :total -1))})]})

(defcard "Syailendra"
  ;; "You can advance this ice.
  ;; When the Runner encounters this ice, if it has 3 or more hosted advancement
  ;; counters, place 1 advancement counter on an installed card you can advance.
  ;; {sub} Place 1 advancement counter on an installed card you can advance.
  ;; {sub} The Runner loses 2{c}.
  ;; {sub} Do 1 net damage."
  {:advanceable :always
   :on-encounter (assoc (place-advancement-counter true) :interactive (effect true) :req (effect (>= (get-counters card :advancement) 3)))
   :prompt "Place 1 advancement counter on an installed card"
   :subroutines [(place-advancement-counter true)
                 (runner-loses-credits 2)
                 (do-net-damage 1)]})


(defcard "Tapestry"
  {:subroutines [runner-loses-click
                 (maybe-draw-sub 1)
                 {:req (req (pos? (count (:hand corp))))
                  :prompt (->msg-map :prompt_choose-a-card-in-hq-to-add-to-the-top-of-rd)
                  :choices {:card #(and (in-hand? %)
                                        (corp? %))}
                  :msg "add 1 card in HQ to the top of R&D"
                  :effect (effect (move state side target :deck {:front true}))}]})

(defcard "Tatu-Bola"
  {:events [{:event :pass-ice
             :interactive (effect run)
             :req (req (same-card? (:ice context) card))
             :async true
             :effect (effect (continue-ability
                            state side
                            (if (seq (filter ice? (:hand corp)))
                              {:optional
                               {:prompt (msg "Gain 4 [Credits] and swap " (card-str state card) " with a piece of ice in HQ?")
                                :waiting-prompt true
                                :no-ability {:msg "decline to install a card"}
                                :yes-ability {:prompt (->msg-map :prompt_choose-a-piece-of-ice)
                                              :waiting-prompt true
                                              :choices (effect (filter ice? (:hand corp)))
                                              :async true
                                              :effect (effect (wait-for (swap-cards-async state side (make-eid state eid) target (get-card state card))
                                                                     (gain-credits state :corp eid 4)))
                                              :msg (msg "swap " (card-str state card)
                                                        " with a piece of ice from HQ and gain 4 [Credits]")}}}
                              {:prompt "You have no ice"
                               :choices [(->msg-map :choice_ok)]
                               :waiting-prompt true
                               :msg "decline to install a card"})
                            card nil))}]
   :subroutines [end-the-run]})

(defcard "Taurus"
  (constellation-ice trash-hardware-sub))

(defcard "Thimblerig"
  (let [ability {:interactive (effect run)
                 :skippable true
                 :optional
                 {:req (req (<= 2 (count (filter ice? (all-installed state :corp))))
                                 (if run (same-card? (:ice context) card) true))
                  :prompt (effect {:msg/type :prompt_swap-with-another-ice
                                   :msg/card (card-str state card)})
                  :yes-ability {:prompt "Choose a piece of ice to swap Thimblerig with"
                                :choices {:card ice?
                                          :not-self true}
                                :effect (effect (swap-ice state side card target))
                                :msg (msg "swap " (card-str state card)
                                          " with " (card-str state target))}}}]
    {:events [(assoc ability :event :pass-ice)
              (assoc ability :event :corp-turn-begins)]
     :subroutines [end-the-run]}))

(defcard "Thoth"
  {:on-encounter (give-tags 1)
   :subroutines [(trace-ability 4 {:label "Do 1 net damage for each Runner tag"
                                   :async true
                                   :msg (msg "do " (count-tags state) " net damage")
                                   :effect (effect (damage state side eid :net (count-tags state) {:card card}))})
                 (trace-ability 4 {:label "Runner loses 1 [Credits] for each tag"
                                   :async true
                                   :msg (msg "force the Runner to lose " (count-tags state) " [Credits]")
                                   :effect (effect (lose-credits state :runner eid (count-tags state)))})]})

(defcard "Tithe"
  {:subroutines [(do-net-damage 1)
                 (gain-credits-sub 1)]})

(defcard "Tithonium"
  {:alternative-cost [(->c :forfeit)]
   :cannot-host true
   :subroutines [trash-program-sub
                 trash-program-sub
                 {:label "Trash a resource and end the run"
                  :async true
                  :effect (effect (wait-for
                                 (resolve-ability
                                   state side (make-eid state eid)
                                   {:req (req (pos? (count (filter resource? (all-installed state :runner)))))
                                    :async true
                                    :choices {:all true
                                              :card #(and (installed? %)
                                                          (resource? %))}
                                    :effect (effect (wait-for (trash state side (make-eid state eid) target {:cause :subroutine})
                                                           (complete-with-result state side eid target)))}
                                   card nil)
                                 (system-msg state side
                                             (str "uses " (:title card) " to "
                                                  (if async-result
                                                    (str "trash " (:title async-result)
                                                         " and ends the run")
                                                    "end the run")))
                                 (end-run state side eid card)))}]})

(defcard "TL;DR"
  {:subroutines
   [{:label "Duplicate each subroutine on a piece of ice"
     :effect (effect
               (register-events
                 state side card
                 [{:event :encounter-ice
                   :duration :end-of-run
                   :unregister-once-resolved true
                   :msg (msg "duplicate each subroutine on " (:title (:ice context)))
                   :effect (effect (let [t (:ice context)]
                                  (register-lingering-effect
                                    state side card
                                    {:type :tldr-effect
                                     :duration :end-of-encounter
                                     :value 1
                                     :req (req (same-card? t target))})))}]))}]})

(defcard "TMI"
  {:on-rez {:trace {:base 2
                    :msg "keep TMI rezzed"
                    :label "Keep TMI rezzed"
                    :unsuccessful {:async true
                                   :effect (effect (derez state side eid card))}}}
   :subroutines [end-the-run]})

(defcard "Tocsin"
  (letfn [(next-t [t] (when (= t "Barrier") "Sentry"))
          (search-for-type [t chosen]
            (if t
              {:prompt (str "Pick a " t " to add to HQ")
               :choices (effect (cancellable (filter #(has-subtype? % t) (:deck corp)) :sorted))
               :async true
               :effect (effect (continue-ability state side (search-for-type (next-t t) (conj chosen target)) card nil))
               :cancel {:async true
                        :effect (effect (continue-ability
                                       state side
                                       (search-for-type (next-t t) chosen)
                                       card nil))}}
              (choose-one-helper
                {:prompt (if (seq chosen)
                           (str "You will tutor " (enumerate-cards chosen))
                           "You will shuffle R&D")}
                [{:option (->msg-map :choice_ok)
                  :ability (if (seq chosen)
                             {:async true
                              :effect (effect (wait-for
                                             (reveal-loud state side (make-eid state eid) card {:and-then ", and add [them] to HQ"} (vec chosen))
                                             (doseq [c chosen] (move state :corp c :hand))
                                             (shuffle! state :corp :deck)
                                             (effect-completed state side eid)))}
                             {:msg "shuffle R&D"
                              :effect (effect (shuffle! state side :deck))})}
                 {:option (->msg-map :choice_i-want-to-start-over)
                  :ability (search-for-type "Barrier" #{})}])))]
    {:subroutines [(runner-loses-credits 2)
                   end-the-run
                   end-the-run]
     :expend {:change-in-game-state {:req (req (seq (:deck corp)))}
              :cost [(->c :credit 1)]
              :msg "search R&D for up to 1 barrier and up to 1 sentry"
              :async true
              :effect (effect (continue-ability state side (search-for-type "Barrier" #{}) card nil))}}))

(defcard "Tollbooth"
  {:on-encounter {:async true
                  :effect (effect (wait-for (pay state :runner (make-eid state eid) card [(->c :credit 3)])
                                         (if (:cost-paid async-result)
                                           (do (system-msg state :runner (str (:msg async-result) " on encountering " (:title card)))
                                               (effect-completed state side eid))
                                           (do (system-msg state :corp (str "uses " (:title card) " to end the run"))
                                               (end-run state :corp eid card)))))}
   :subroutines [end-the-run]})

(defcard "Tour Guide"
  (variable-subs-ice
    (fn [state] (count (filter asset? (all-active-installed state :corp))))
    end-the-run))

(defcard "Trebuchet"
  {:on-rez take-bad-pub
   :subroutines [trash-installed-sub
                 (trace-ability 6 cannot-steal-or-trash-sub)]})

(defcard "Tree Line"
  {:static-abilities [(ice-strength-bonus (effect (get-counters card :advancement)))]
   :subroutines [{:msg "gain 1 [Credits] and end the run"
                  :async true
                  :effect (effect (wait-for (gain-credits state side (make-eid state eid) 1)
                                         (end-run state side eid card)))}]
   :advanceable :always
   :expend (assoc (place-advancement-counter nil 3 "an ice" ice?) :cost [(->c :credit 1)])})

(defcard "Tribunal"
  {:subroutines [runner-trash-installed-sub
                 runner-trash-installed-sub
                 runner-trash-installed-sub]})

(defcard "Tributary"
  {:subroutines [{:label "Draw 1 card and install a piece of ice from HQ protecting another server"
                  :async true
                  :effect (effect (wait-for
                                 (maybe-draw state side (make-eid state eid) card 1)
                                 (continue-ability
                                   state side
                                   {:choices {:card #(and (ice? %)
                                                          (in-hand? %))}
                                    :prompt (->msg-map :prompt_choose-a-piece-of-ice-to-install)
                                    :async true
                                    :effect (effect (let [this (zone->name (second (get-zone card)))
                                                       nice target]
                                                   (continue-ability state side
                                                                     {:prompt {:msg/type :prompt_choose-a-location-to-install
                                                                               :msg/title target}
                                                                      :choices (effect (remove #(= this %) (installable-servers state nice)))
                                                                      :async true
                                                                      :effect (effect (corp-install state side eid nice target {:ignore-install-cost true
                                                                                                                     :msg-keys {:install-source card
                                                                                                                                :display-origin true}}))}
                                                                     card nil)))}
                                   card nil)))}
                 {:label "Give +2 strength to each piece of ice for the remainder of the run"
                  :msg "give +2 strength to each piece of ice for the remainder of the run"
                  :effect (effect (register-lingering-effect
                                    state side card
                                    {:type :ice-strength
                                     :duration :end-of-run
                                     :value 2})
                                  (update-all-ice state side))}]
   :events [{:event :run
             :req (req (first-event? state side :run))
             :async true
             :effect (effect (let [target-server (:server run)]
                            (continue-ability
                              state side
                              {:optional
                               {:prompt (msg "Move " (:title card) " to the outermost position of " (zone->name target-server) "?")
                                :waiting-prompt true
                                :yes-ability {:once :per-turn
                                              :msg (msg "move itself to the outermost position of " (zone->name target-server))
                                              :async true
                                              :effect (effect (let [moved (move state side
                                                                             (get-card state card)
                                                                             (conj [:servers (first target-server)] :ices))]
                                                                 (redirect-run state side target-server)
                                                                 ;;ugly hack - TODO: figure out why the event gets disabled after the card moves!
                                                                 ;;- maybe this should be inserted into move? -nbkelly, Jan '24
                                                                 (unregister-events state side moved)
                                                                 (register-default-events state side moved)
                                                                 (effect-completed state side eid)))}}}
                              card nil)))}]})

(defcard "Troll"
  {:on-encounter
   (trace-ability 2 (choose-one-helper
                      {:player :runner}
                      [{:option (->msg-map :choice_spend-click)
                        :req (req (can-pay? state :runner eid card nil [(->c :click 1)]))
                        :ability {:msg "force the runner to spend [Click]"
                                  :async true
                                  :effect (effect (if (can-pay? state :runner eid card nil [(->c :click 1)])
                                                    (wait-for (pay state side (make-eid state eid) card (->c :click 1))
                                                              (system-msg state side (:msg async-result))
                                                              (effect-completed state :runner eid))
                                                    (end-run state :corp eid card)))}}
                       {:option (->msg-map :choice_end-the-run)
                        :ability end-the-run}]))})

(defcard "Tsurugi"
  {:subroutines [(end-the-run-unless-corp-pays [(->c :credit 1)])
                 (do-net-damage 1)
                 (do-net-damage 1)
                 (do-net-damage 1)]})

(defcard "Turing"
  {:static-abilities [{:type :cannot-break-subs-on-ice
                       :req (req (same-card? card (:ice context))
                                      (has-subtype? (:icebreaker context) "AI"))
                       :value true}
                      (ice-strength-bonus (effect (not (protecting-a-central? card))) 3)]
   :subroutines [(end-the-run-unless-runner-pays (->c :click 3))]})

(defcard "Turnpike"
  {:on-encounter (runner-loses-credits 1)
   :subroutines [(tag-trace 5)]})

(defcard "Týr"
  {:subroutines [(do-brain-damage 2)
                 (combine-abilities trash-installed-sub (gain-credits-sub 3))
                 end-the-run]
   :runner-abilities [(bioroid-break 1 1 {:additional-ability {:effect (effect (swap! state update-in [:corp :extra-click-temp] (fnil inc 0)))}})]})

(defcard "Tyrant"
  (zero-to-hero end-the-run))

(defcard "Universal Connectivity Fee"
  {:subroutines [{:label "Force the Runner to lose credits"
                  :msg (msg "force the Runner to lose " (if tagged "all credits and trash itself" "1 [Credits]"))
                  :async true
                  :effect (effect (if tagged
                                 (wait-for (lose-credits state :runner (make-eid state eid) :all)
                                           (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                           (encounter-ends state side eid))
                                 (lose-credits state :runner eid 1)))}]})

(defcard "Unsmiling Tsarevna"
  (let [breakable-fn (effect  (or (empty? (filter (every-pred :broken :printed) (:subroutines card)))
                               (not (any-effects state side :unsmiling-effect true? card [card]))))
        on-rez-ability {:async true
                        :msg (msg "let the Runner gain 2 [Credits] to"
                                  " prevent them from breaking more than 1 printed subroutine"
                                  " on this ice per encounter for the remainder of this run")
                        :effect
                        (effect (wait-for (gain-credits state :runner (make-eid state eid) 2)
                                       (register-lingering-effect
                                         state side card
                                         {:type :unsmiling-effect
                                          :duration :end-of-run
                                          :req (req (same-card? card target))
                                          :value true})
                                       (register-lingering-effect
                                         state side card
                                         {:type :cannot-auto-break-subs-on-ice
                                          :duration :end-of-run
                                          :req (req (same-card? card (:ice context)))
                                          :value true})
                                       (effect-completed state side eid)))}]
    {:subroutines [(assoc (give-tags 1)      :breakable breakable-fn)
                   (assoc (do-net-damage 2)  :breakable breakable-fn)
                   (assoc (maybe-draw-sub 2) :breakable breakable-fn)]
     :on-rez {:optional
              {:prompt (->msg-map :prompt_let-the-runner-gain-credits)
               :waiting-prompt true
               :req (req run this-server)
               :yes-ability {:async true
                             :effect (effect (continue-ability state side on-rez-ability card nil))}
               :no-ability
               {:effect (effect (system-msg state :corp (str "declines to use " (:title card))))}}}}))

(defcard "Upayoga"
  {:subroutines [(do-psi (runner-loses-credits 2))
                 (resolve-another-subroutine
                   #(has-subtype? % "Psi")
                   "Resolve a subroutine on a rezzed psi ice"
                   true)]})

(defcard "Uroboros"
  {:subroutines [(trace-ability 4 prevent-runs-this-turn)
                 (trace-ability 4 end-the-run)]})

(defcard "Valentão"
  {:additional-cost [(->c :tag-or-bad-pub)]
   :subroutines [(gain-credits-sub 2)
                 (runner-loses-credits 2)
                 (assoc end-the-run
                        :label "End the run if you have more credits than the Runner"
                        :change-in-game-state {:silent true :req (req (> (:credit corp) (:credit runner)))})]})

(defcard "Vampyronassa"
  {:subroutines [(runner-loses-credits 2)
                 (gain-credits-sub 2)
                 (do-net-damage 2)
                 (draw-up-to-sub 2 {:allow-zero-draws true})]})

(defcard "Vanilla"
  {:subroutines [end-the-run]})

(defcard "Vasilisa"
  {:on-encounter (assoc (place-advancement-counter true) :cost [(->c :credit 1)])
   :subroutines [(give-tags 1)]})

(defcard "Veritas"
  {:subroutines [(gain-credits-sub 2)
                 (runner-loses-credits 2)
                 (trace-ability 2 (give-tags 1))]})

(defcard "Vertigo"
  ;; "When the Runner passes this ice, if they have no remaining {click}, they
  ;; cannot steal or trash cards for the remainder of this run.
  ;; {sub} The Runner loses {click}."
  {:events [{:event :pass-ice
             :req (req (same-card? (:ice context) card))
             :change-in-game-state {:silent true :req (req (zero? (:click runner)))}
             :msg "prevent the Runner from stealing or trashing Corp cards for the remainder of the run"
             :effect (effect (register-run-flag!
                               state side card :can-steal
                               (fn [state _side _card]
                                 ((constantly false)
                                  (toast state :runner "Cannot steal due to Vertigo." "warning"))))
                             (register-run-flag!
                               state side card :can-trash
                               (fn [state _side card]
                                 ((constantly (not (corp? card)))
                                  (toast state :runner "Cannot trash due to Vertigo." "warning")))))}]
   :subroutines [runner-loses-click]})

(defcard "Vicsek"
  {:subroutines [{:label "Do X damage and give the Runner X tags."
                  :async true
                  :change-in-game-state {:silent true :req (req tagged)}
                  :effect (effect (let [x (count-tags state)]
                                 (wait-for (gain-tags state :side (make-eid state eid) x {:suppress-checkpoint true})
                                           (damage state side eid :net x))))}
                 {:label "Give the Runner 1 tag. Trash this ice."
                  :async true
                  :msg (msg "give the runner 1 tag")
                  :effect (effect (wait-for
                                 (gain-tags state side (make-eid state eid) 1)
                                 (wait-for
                                   (trash state side (make-eid state eid) card {:cause :subroutine})
                                   (encounter-ends state side eid))))}]})

(defcard "Vikram 1.0"
  {:implementation "Program prevention is not implemented"
   :subroutines [{:msg "prevent the Runner from using programs for the remainder of this run"}
                 (trace-ability 4 (do-brain-damage 1))
                 (trace-ability 4 (do-brain-damage 1))]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Viktor 1.0"
  {:subroutines [(do-brain-damage 1)
                 end-the-run]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Viktor 2.0"
  {:abilities [(power-counter-ability (do-brain-damage 1))]
   :subroutines [(trace-ability 2 gain-power-counter)
                 end-the-run]
   :runner-abilities [(bioroid-break 2 2)]})

(defcard "Viper"
  {:subroutines [(trace-ability 3 runner-loses-click)
                 (trace-ability 3 end-the-run)]})

(defcard "Virgo"
  (constellation-ice (give-tags 1)))

(defcard "Virtual Service Agent"
  {:subroutines [(runner-loses-credits 1)]
   :implementation "Might be incorrect if decoder is uninstalled"
   :events [{:event :end-of-encounter
             :req (req (let [printed-sub (first (filter :printed (:subroutines card)))]
                         (and (same-card? card (:ice context))
                              (or (not (:broken printed-sub))
                                  (not (contains? (set (:breaker-subtypes printed-sub)) "Decoder"))))))
             :msg "give the Runner 1 tag"
             :async true
             :effect (effect (gain-tags state side eid 1))}]})

(defcard "Waiver"
  {:subroutines [(trace-ability
                   5 {:label "Reveal the grip and trash cards"
                      :msg (msg "reveal "
                                (enumerate-cards (:hand runner) :sorted)
                                " from the grip")
                      :async true
                      :effect (effect (wait-for
                                     (reveal state side (make-eid state eid) (:hand runner))
                                     (let [delta (- target (second targets))
                                           cards (filter #(<= (:cost %) delta) (:hand runner))]
                                       (system-msg state side (str "uses " (:title card) " to trash "
                                                                   (enumerate-cards cards)))
                                       (trash-cards state side eid cards {:cause :subroutine}))))})]})

(defcard "Wall of Static"
  {:subroutines [end-the-run]})

(defcard "Wall of Thorns"
  {:subroutines [(do-net-damage 2)
                 end-the-run]})

(defcard "Watchtower"
  {:subroutines [{:label "Search R&D and add 1 card to HQ"
                  :prompt (->msg-map :prompt_choose-a-card-to-add-to-hq)
                  :msg "add a card from R&D to HQ"
                  :change-in-game-state {:req (req (seq (:deck corp)))}
                  :choices (effect (sort (:deck corp)))
                  :effect (effect (shuffle! state side :deck)
                                  (move state side target :hand))}]})

(defcard "Wave"
  {:on-rez
   {:optional {:prompt (->msg-map :prompt_search-rd-for-a-piece-of-ice)
               :req (req run this-server)
               :yes-ability {:prompt (->msg-map :prompt_choose-a-piece-of-ice)
                             :async true
                             :msg (msg "reveal " (:title target) " from R&D and add it to HQ")
                             :choices (effect (cancellable (filter #(ice? %) (:deck corp)) :sorted))
                             :cancel shuffle-my-deck!
                             :effect (effect (wait-for (reveal state side (make-eid state eid) target)
                                                    (shuffle! state side :deck)
                                                    (move state side target :hand)
                                                    (effect-completed state side eid)))}
               :no-ability {:effect (effect (system-msg state :corp (str "declines to use " (:title card))))}}}
   :rez-sound "wave"
   :subroutines [{:label (str "Gain 1 [Credits] for each rezzed piece of Harmonic ice")
                  :msg (msg "gain " (harmonic-ice-count corp) " [Credits]")
                  :async true
                  :effect (effect (gain-credits state :corp eid (harmonic-ice-count corp)))}]})

(defcard "Weir"
  {:subroutines [runner-loses-click
                 {:label "Runner trashes 1 card from the grip"
                  :change-in-game-state {:req (req (pos? (count (:hand runner)))) :silent true}
                  :prompt (->msg-map :prompt_choose-a-card-to-trash)
                  :player :runner
                  :choices (effect (:hand runner))
                  :not-distinct true
                  :display-side :corp
                  :msg (msg "force the Runner to trash " (:title target) " from [their] grip")
                  :async true
                  :effect (effect (trash state :runner eid target {:cause :subroutine}))}]})

(defcard "Wendigo"
  (implementation-note
    "Program prevention is not implemented"
    (morph-ice "Code Gate" "Barrier"
               {:msg "prevent the Runner from using a chosen program for the remainder of this run"})))

(defcard "Whirlpool"
  {:subroutines [{:label "The Runner cannot jack out for the remainder of this run"
                  :msg "prevent the Runner from jacking out and trash itself"
                  :async true
                  :effect (effect (register-lingering-effect
                                 state side card
                                 {:type :cannot-jack-out
                                  :value true
                                  :duration :end-of-run})
                               (wait-for (trash state :corp (make-eid state eid) card {:cause :subroutine})
                                         (encounter-ends state side eid)))}]})

(defcard "Whitespace"
  {:subroutines [(runner-loses-credits 3)
                 {:label "End the run if the Runner has 6 [Credits] or less"
                  :change-in-game-state {:req (req (< (:credit runner) 7)) :silent true}
                  :msg (simple-msg {:effect/type :end-run})
                  :async true
                  :effect (effect (end-run state :corp eid card))}]})

(defcard "Winchester"
  {:subroutines [(trace-ability 4 trash-program-sub)
                 (trace-ability 3 trash-hardware-sub)]
   :static-abilities [{:type :additional-subroutines
                       :req (req (same-card? card target)
                                      (protecting-hq? card))
                       :value {:subroutines [(trace-ability 3 end-the-run)]}}]})

(defcard "Woodcutter"
  (zero-to-hero (do-net-damage 1)))

(defcard "Wormhole"
  (space-ice (resolve-another-subroutine)))

(defcard "Wotan"
  {:subroutines [(end-the-run-unless-runner-pays (->c :click 2))
                 (end-the-run-unless-runner-pays (->c :credit 3))
                 (end-the-run-unless-runner-pays (->c :program 1))
                 (end-the-run-unless-runner-pays (->c :brain 1))]})

(defcard "Wraparound"
  {:subroutines [end-the-run]
   :static-abilities [(ice-strength-bonus
                        (effect (not-any? #(has-subtype? % "Fracter") (all-active-installed state :runner)))
                        7)]})

(defcard "Yagura"
  {:subroutines [{:label "Look at the top card of R&D"
                  :change-in-game-state {:silent true :req (req (seq (:deck corp)))}
                  :optional {:prompt (effect {:msg/type :prompt_move-to-the-bottom-of-rd
                                              :msg/title (first (:deck corp))})
                             :yes-ability {:msg "move the top card of R&D to the bottom"
                                           :effect (effect (move state side (first (:deck corp)) :deck))}
                             :no-ability {:effect (effect (system-msg state :corp (str "declines to use " (:title card) " to move the top card of R&D to the bottom")))}}}
                 (do-net-damage 1)]})

(defcard "Zed 1.0"
  {:subroutines [{:label "Do 1 core damage"
                  :async true
                  :effect (effect (if (spent-click-to-break-sub state run)
                                 (continue-ability state side (do-brain-damage 1) card nil)
                                 (do (system-msg state side "does not do core damage with Zed 1.0")
                                     (effect-completed state side eid))))}
                 {:label "Do 1 core damage"
                  :async true
                  :effect (effect (if (spent-click-to-break-sub state run)
                                 (continue-ability state side (do-brain-damage 1) card nil)
                                 (do (system-msg state side "does not do core damage with Zed 1.0")
                                     (effect-completed state side eid))))}]
   :runner-abilities [(bioroid-break 1 1)]})

(defcard "Zed 2.0"
  {:subroutines [trash-hardware-sub
                 trash-hardware-sub
                 {:label "Do 1 core damage"
                  :async true
                  :effect (effect (if (spent-click-to-break-sub state run)
                                 (continue-ability state side (do-brain-damage 2) card nil)
                                 (do (system-msg state side "does not do core damage with Zed 2.0")
                                     (effect-completed state side eid))))}]
   :runner-abilities [(bioroid-break 2 2)]})
