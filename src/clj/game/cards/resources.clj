(ns game.cards.resources
  (:require
   [clojure.string :as str]
   [game.core.access :refer [access-bonus access-n-cards breach-server get-only-card-to-access steal
                             num-cards-to-access steal-cost-bonus]]
   [game.core.agendas :refer [update-all-advancement-requirements
                              update-all-agenda-points]]
   [game.core.bad-publicity :refer [gain-bad-publicity]]
   [game.core.board :refer [all-active all-active-installed all-installed
                            all-installed-runner card->server get-all-cards server->zone]]
   [game.core.card :refer [agenda? asset? assoc-host-zones card-index corp? condition-counter?
                           event? facedown? get-agenda-points get-card get-counters
                           get-title get-zone hardware? has-subtype? has-any-subtype? ice? identity?
                           in-discard? in-hand? in-set-aside? in-scored? installed? verbal-card-index is-type? program? resource? rezzed?
                           runner? unique? upgrade? virus-program?]]
   [game.core.card-defs :refer [card-def]]
   [game.core.charge :refer [can-charge charge-ability]]
   [game.core.checkpoint :refer [fake-checkpoint]]
   [game.core.choose-one :refer [choose-one-helper]]
   [game.core.cost-fns :refer [has-trash-ability? install-cost rez-cost
                               trash-cost]]
   [game.core.costs :refer [total-available-credits]]
   [game.core.damage :refer [damage]]
   [game.core.def-helpers :refer [all-cards-in-hand* in-hand*? breach-access-bonus defcard draw-abi draw-loud offer-jack-out
                                  reorder-choice spend-credits take-credits take-n-credits-ability take-all-credits-ability trash-on-empty do-net-damage
                                  play-tiered-sfx
                                  run-any-server-ability run-server-ability make-icon]]
   [game.core.drawing :refer [draw click-draw-bonus]]
   [game.core.effects :refer [register-lingering-effect update-disabled-cards]]
   [game.core.eid :refer [complete-with-result effect-completed make-eid]]
   [game.core.engine :refer [not-used-once? pay register-events
                             register-once register-suppress resolve-ability
                             trigger-event trigger-event-sync unregister-events unregister-suppress-by-uuid checkpoint]]
   [game.core.events :refer [event-count first-event?
                             first-installed-trash-own? first-run-event?
                             first-successful-run-on-server? get-turn-damage no-event? no-run-event?  second-event? turn-events]]
   [game.core.expose :refer [expose]]
   [game.core.finding :refer [find-cid]]
   [game.core.flags :refer [card-flag? clear-persistent-flag! can-steal?
                            has-flag? in-corp-scored?
                            register-persistent-flag! register-turn-flag! zone-locked?]]
   [game.core.gaining :refer [gain gain-clicks gain-credits lose lose-clicks
                              lose-credits]]
   [game.core.hand-size :refer [corp-hand-size+ hand-size runner-hand-size+]]
   [game.core.hosting :refer [host]]
   [game.core.ice :refer [break-sub break-subroutine! get-strength ice-strength pump pump-ice
                          unbroken-subroutines-choice update-all-ice
                          update-all-icebreakers update-breaker-strength]]
   [game.core.identities :refer [disable-card enable-card]]
   [game.core.initializing :refer [card-init make-card]]
   [game.core.installing :refer [install-locked? runner-can-install? runner-can-pay-and-install?
                                 runner-install]]
   [game.core.link :refer [get-link link+]]
   [game.core.mark :refer [identify-mark-ability mark-changed-event is-mark?]]
   [game.core.memory :refer [available-mu]]
   [game.core.moving :refer [as-agenda flip-faceup forfeit mill move
                             remove-from-currently-drawing trash trash-cards]]
   [game.core.optional :refer [get-autoresolve never? set-autoresolve]]
   [game.core.payment :refer [build-spend-msg can-pay? ->c]]
   [game.core.pick-counters :refer [pick-virus-counters-to-spend]]
   [game.core.play-instants :refer [can-play-instant? play-instant]]
   [game.core.prevention :refer [damage-name prevent-damage preventable? prevent-encounter prevent-tag prevent-trash-installed-by-type prevent-up-to-n-tags prevent-up-to-n-damage]]
   [game.core.prompts :refer [cancellable]]
   [game.core.props :refer [add-counter]]
   [game.core.revealing :refer [reveal reveal-loud]]
   [game.core.rezzing :refer [derez rez]]
   [game.core.runs :refer [active-encounter? bypass-ice can-run-server? get-runnable-zones
                           get-current-encounter
                           update-current-encounter
                           make-run set-next-phase
                           successful-run-replace-breach total-cards-accessed]]
   [game.core.sabotage :refer [sabotage-ability]]
   [game.core.say :refer [play-sfx system-msg]]
   [game.core.servers :refer [central->name is-central? is-remote?
                              protecting-same-server? remote->name target-server unknown->kw
                              zone->name zones->sorted-names]]
   [game.core.set-aside :refer [set-aside set-aside-for-me]]
   [game.core.shuffling :refer [shuffle! shuffle-my-deck! fail-to-find!]]
   [game.core.tags :refer [gain-tags gain-tags-ability lose-tags]]
   [game.core.to-string :refer [card-str]]
   [game.core.toasts :refer [toast]]
   [game.core.threat :refer [threat-level]]
   [game.core.update :refer [update!]]
   [game.core.virus :refer [get-virus-counters number-of-runner-virus-counters]]
   [game.core.winning :refer [check-win-by-agenda]]
   [game.macros :refer [continue-ability effect msg req wait-for]]
   [game.utils :refer :all]
   [jinteki.i18n :refer [->msg-map msg-type? msg-with-cost simple-msg]]
   [jinteki.utils :refer :all]
   [jinteki.validator :refer [legal?]]
   [medley.core :refer [find-first]]))

(defn- genetics-trigger?
  "Returns true if Genetics card should trigger - does not work with Adjusted Chronotype"
  [state side event]
  (or (first-event? state side event)
      (and (has-flag? state side :persistent :genetics-trigger-twice)
           (second-event? state side event))))

(defn- shard-constructor
  "Function for constructing a Shard card"
  [title target-server message effect-fn]
  {:events [(assoc
              (successful-run-replace-breach
                {:target-server target-server
                 :ability
                 {:async true
                  :effect (effect (runner-install state side eid card {:ignore-all-cost true
                                                            :msg-keys {:display-origin true
                                                                       :install-source card}}))}})
              :location :hand)
            ;; note - below allows the shards to work off an installed bling
            (assoc
              (successful-run-replace-breach
                {:target-server target-server
                 :ability
                 {:async true
                  :req (req (in-hand*? state card))
                  :effect (effect (runner-install state side eid card {:ignore-all-cost true
                                                            :msg-keys {:display-origin true
                                                                       :install-source card}}))}})
              :location :hosted)]
   :abilities [{:async true
                :cost [(->c :trash-can)]
                :msg message
                :effect (effect (effect-fn state side eid card targets))}]})

(defn- move-virus-counter
  [state side eid from to count]
  (wait-for (add-counter state side (make-eid state eid) from :virus (- count) {:suppress-checkpoint true})
            (add-counter state side eid to :virus count)))

(defn companion-builder
  "pay-credits-req says when it can be used. turn-ends-ability defines what happens,
  and requires `effect-completed`."
  [pay-credits-req turn-ends-ability ability]
  (let [place-credit {:msg "add 1 [Credits] to itself"
                      :automatic :gain-credits
                      :async true
                      :effect (effect (add-counter state side eid card :credit 1))}]
    {:interactions {:pay-credits {:req pay-credits-req
                                  :type :credit}}
     :events [(assoc place-credit :event :runner-turn-begins)
              (assoc place-credit :event :agenda-stolen)
              {:event :runner-turn-ends
               :req (req (<= 3 (get-counters (get-card state card) :credit)))
               :interactive (effect true)
               :async true
               :effect (effect (continue-ability state side turn-ends-ability card targets))}]
     :abilities [ability]}))

(defn trash-when-tagged
  "Adds abilities for trashing a card when becoming tagged,
  and when updating disabled state while tagged, or on install.
  cname is provided for labelling the ability. Cards that disable things in a funny way (ie malia)
  may need to trigger a `disabled-cards-updated` event"
  [cname c]
  (letfn [(ev [] {:req (req tagged)
                  :interactive (effect true)
                  :ability-name (str cname " (trash if tagged)")
                  :msg (msg "trash itself due to being tagged")
                  :async true
                  :effect (effect (wait-for
                                 (trash state side (make-eid state eid) card {:cause-card card})
                                 (if (and (get-card state card) tagged)
                                   (continue-ability state side (ev) card nil)
                                   (effect-completed state side eid))))})
          (evs [] [(assoc (ev) :event :tags-changed)
                   (assoc (ev) :event :disabled-cards-updated)])]
    (assoc c
           :events (into [] (concat (:events c) (evs)))
           :on-install (ev))))

(defn bitey-boi
  [f]
  (let [selector (resolve f)
        descriptor (str f)]
    {:abilities [{:req (req (get-current-encounter state)
                                 (rezzed? current-ice)
                                 (not (:broken (selector (:subroutines current-ice)))))
                  :break 1
                  :breaks #{"All"}
                  :break-cost [(->c :trash-can)]
                  :cost [(->c :trash-can)]
                  :label (str "Break the " descriptor " subroutine")
                  :msg (msg "break the " descriptor " subroutine on " (:title current-ice)
                            " (\"[subroutine] " (:label (selector (:subroutines current-ice))) "\")")
                  :effect (effect (break-subroutine! state current-ice (selector (:subroutines current-ice))))}]}))

;; Card definitions

(defcard "Aaron Marrón"
  (let [am {:msg "place 2 power counters on itself"
            :async true
            :effect (effect (add-counter state side eid card :power 2))}]
    {:abilities [{:cost [(->c :power 1)]
                  :keep-menu-open :while-power-tokens-left
                  :msg "remove 1 tag and draw 1 card"
                  :async true
                  :effect (effect (wait-for (lose-tags state side (make-eid state eid) 1)
                                         (draw state side eid 1)))}]
     :events [(assoc am :event :agenda-scored)
              (assoc am :event :agenda-stolen)]}))

(defcard "Access to Globalsec"
  {:static-abilities [(link+ 1)]})

(defcard "Activist Support"
  {:events [{:event :corp-turn-begins
             :async true
             :effect (effect (if (zero? (count-tags state))
                            (do (gain-tags state :runner eid 1)
                                (system-msg state :runner (str "uses " (:title card) " to take 1 tag")))
                            (effect-completed state :runner eid)))}
            {:event :runner-turn-begins
             :async true
             :effect (effect (if (not (has-bad-pub? state))
                            (do (gain-bad-publicity state :corp eid 1)
                                (system-msg state :runner
                                            (str "uses " (:title card) " to give the corp 1 bad publicity")))
                            (effect-completed state :runner eid)))}]})

(defcard "Adjusted Chronotype"
  {:events [{:event :runner-click-loss
             :req (req (let [click-losses (->> (turn-events state side :runner-lose)
                                               (filter #(= :click (:type (first %))))
                                               (count))]
                            (or (= 1 click-losses)
                                (and (= 2 click-losses)
                                     (has-flag? state side :persistent :genetics-trigger-twice)))))
             :msg "gain [Click]"
             :effect (effect (gain-clicks state :runner 1))}]})

(defcard "Aeneas Informant"
  {:events [{:event :post-access-card
             :optional
             {:autoresolve (get-autoresolve :auto-fire)
              :req (req (:trash (:accessed-card-snapshot context))
                             (not (in-discard? (:accessed-card context))))
              :prompt "Gain 1 [Credits] and reveal accessed card?"
              :yes-ability {:msg (msg (str "gain 1 [Credits]"
                                           (when-not (installed? (:accessed-card context))
                                             (str " and reveal " (:title (:accessed-card context))))))
                            :async true
                            :effect (effect (gain-credits state side eid 1))}}}]
   :abilities [(set-autoresolve :auto-fire "Aeneas Informant")]})

(defcard "Aesop's Pawnshop"
  (let [ability {:async true
                 :label "trash a card to gain 3 [Credits]"
                 :once :per-turn
                 :req (req (>= (count (all-installed state :runner)) 2))
                 :choices {:not-self true
                           :req (req (runner? target)
                                          (installed? target))}
                 :waiting-prompt true
                 :msg (msg "trash " (:title target) " and gain 3 [Credits]")
                 :effect (effect (wait-for (trash state side (make-eid state eid) target {:unpreventable true :cause-card card})
                                        (gain-credits state side eid 3)))}]
    {:flags {:runner-phase-12 (effect (>= (count (all-installed state :runner)) 2))}
     :events [(assoc ability
                     :skippable true
                     :event :runner-turn-begins
                     :interactive (effect true))]
     :abilities [ability]}))

(defcard "Akshara Sareen"
  {:in-play [:click-per-turn 1]
   :on-install {:msg "give each player 1 additional [Click] to spend during their turn"
                :effect (effect (gain state :corp :click-per-turn 1))}
   :leave-play (effect (lose state :corp :click-per-turn 1))})

(defcard "Algo Trading"
  {:flags {:runner-phase-12 (effect (pos? (:credit runner)))}
   :abilities [{:label "Store up to 3 [Credit]"
                :prompt (->msg-map :prompt_how-many-credits-do-you-want-to-store)
                :once :per-turn
                :choices {:number (effect (min 3 (total-available-credits state :runner eid card)))}
                :async true
                :effect (effect (wait-for
                               (add-counter state side (make-eid state eid) card :credit target {:suppress-checkpoint true})
                               (lose-credits state side eid target)))
                :msg (msg "store " target " [Credit]")}
               {:action true
                :label "Take all hosted credits"
                :cost [(->c :click 1) (->c :trash-can)]
                :msg (msg "gain " (get-counters card :credit) " [Credits]")
                :async true
                :effect (effect (play-sfx state side "click-credit-3")
                             (take-credits state side eid card :credit :all))}]
   :events [{:event :runner-turn-begins
             :req (req (>= (get-counters card :credit) 6))
             :msg "place 2 [Credit] on itself"
             :async true
             :effect (effect (add-counter state side eid card :credit 2))}]})

(defcard "All-nighter"
  {:abilities [{:action true
                :cost [(->c :click 1) (->c :trash-can)]
                :effect (effect (gain-clicks state side 2))
                :msg "gain [Click][Click]"}]})

(defcard "Always Be Running"
  {:implementation "Run requirement not enforced"
   :events [{:event :runner-turn-begins
             :effect (effect (toast state :runner "Reminder: Always Be Running requires a run on the first click" "info"))}]
   :abilities [(assoc (break-sub [(->c :lose-click 2)] 1 "All" {:req (req true)}) :once :per-turn)]})

(defcard "Amelia Earhart"
  {:flags {:runner-phase-12 (effect true)}
   :events [{:event :run-ends
             :req (req (#{:hq :rd} (target-server context))
                            (>= (total-cards-accessed context) 3))
             :msg "add 1 power counter to itself"
             :async true
             :effect (effect (add-counter state side eid (get-card state card) :power 1))}
            {:event :runner-turn-begins
             :skippable true
             :optional
             {:prompt "Trash this resource to force the Corp to lose 10 [Credits]?"
              :req (req (>= (get-counters (get-card state card) :power) 3))
              :yes-ability
              {:msg "trash itself and force the Corp to lose 10 [Credits]"
               :async true
               :effect (effect (wait-for
                              (trash state side (make-eid state eid) card {:cause-card card})
                              (lose-credits state :corp eid (min 10 (:credit corp)))))}}}]})

(defcard "Angel Arena"
  {:on-install {:prompt (->msg-map :prompt_how-many-credits-do-you-want-to-spend)
                :choices :credit
                :msg (msg "place " (quantify target "power counter") " on itself")
                :async true
                :effect (effect (add-counter state side eid card :power target))}
   :events [(trash-on-empty :power)]
   :abilities [{:cost [(->c :power 1)]
                :keep-menu-open :while-power-tokens-left
                :msg "reveal the top card of Stack"
                :change-in-game-state {:req (req (seq (:deck runner)))}
                :async true
                :effect (effect
                          (let [top-card (first (:deck runner))]
                            (wait-for
                              (reveal-loud state side (make-eid state eid) card nil top-card)
                              (continue-ability
                                state side
                                {:optional
                                 {:prompt (msg "Add " (:title top-card) " to bottom of Stack?")
                                  :yes-ability
                                  {:msg (str "move " (:title top-card) " to the bottom of the Stack")
                                   :effect (effect (move state side (first (:deck runner)) :deck))}}}
                                card nil))))}]})

(defcard "Armitage Codebusting"
  {:data {:counter {:credit 12}}
   :events [(trash-on-empty :credit)]
   :abilities [(take-n-credits-ability 2 "resource" {:label "Take 2 [Credits]"
                                                     :action true
                                                     :cost [(->c :click 1)]
                                                     :keep-menu-open :while-clicks-left})]})

(defcard "Artist Colony"
  {:abilities [{:prompt (->msg-map :prompt_choose-a-card-to-install)
                :label "install a card"
                :change-in-game-state {:req (effect (seq (:deck runner)))}
                :req (req (not (install-locked? state side)))
                :cost [(->c :forfeit)]
                :choices (effect (cancellable (filter #(not (event? %)) (:deck runner)) :sorted))
                :cancel (assoc fail-to-find! :cost [(->c :forfeit)])
                :async true
                :effect (effect (trigger-event state side :searched-stack)
                                (shuffle! state side :deck)
                                (runner-install state side eid target {:msg-keys {:install-source card
                                                                       :include-cost-from-eid eid
                                                                       :display-origin true}}))}]})

(defcard "Arruaceiras Crew"
  {:abilities [{:req (req (active-encounter? state))
                :cost [(->c :gain-tag 1)]
                :once :per-turn
                :label "Give encountered ice -2 strength"
                :msg (msg "give " (card-str state current-ice) " -2 strength for the remainder of the encounter")
                :effect (effect (pump-ice state side current-ice -2 :end-of-encounter))}
               {:label "Trash encountered ice"
                :async true
                :req (req (active-encounter? state)
                               (not (pos? (ice-strength state side current-ice))))
                :cost [(->c :credit 2) (->c :trash-can)]
                :effect (effect (trash state side eid current-ice {:cause-card card}))
                :msg (msg "trash " (card-str state current-ice))}]})

(defcard "Asmund Pudlat"
  (letfn [(search-and-host [x]
            {:prompt (msg "Choose a virus or weapon card (" x " remaining)")
             :choices
             (effect (let [hosted-cards (:hosted (get-card state card))
                        not-hosted? (fn [c] (not-any? #(= (:title %) (:title c)) hosted-cards))]
                    (cancellable (filter #(and (not-hosted? %)
                                               (has-any-subtype? % ["Virus" "Weapon"]))
                                         (:deck runner)) :sorted)))
             :cancel shuffle-my-deck!
             :async true
             :waiting-prompt true
             :msg (msg "host " (get-title target) " on itself" (when (= x 1) " and shuffle the stack"))
             :effect (effect (host state side card target)
                          (if (> x 1)
                            (continue-ability state side (search-and-host (dec x)) card nil)
                            (do (shuffle! state side :deck)
                                (effect-completed state side eid))))})
          (trash-if-empty [state side eid card]
            (if-not (empty? (:hosted (get-card state card)))
              (effect-completed state side eid)
              (do (system-msg state side (str "trashes " (get-title card)))
                  (trash state side eid card {:unpreventable true :source-card card}))))]
    {:on-install (search-and-host 2)
     :events [{:event :runner-turn-begins
               :skippable true
               :label "Add a hosted card to the grip (start of turn)"
               :prompt "Choose a hosted card to move to the grip"
               :choices {:req (req (same-card? card (:host target)))}
               :msg (msg "add " (get-title target) " to the grip")
               :once :per-turn
               :async true
               :waiting-prompt true
               :cancel {:async true
                        :effect (effect (trash-if-empty state side eid card))}
               :effect (effect (move state side target :hand)
                            (trash-if-empty state side eid card))}]}))

(defcard "Assimilator"
  {:abilities [{:action true
                :label "Turn a facedown card faceup"
                :cost [(->c :click 2)]
                :keep-menu-open :while-2-clicks-left
                :prompt "Choose a facedown installed card"
                :choices {:card #(and (facedown? %)
                                      (installed? %)
                                      (runner? %))}
                :async true
                :msg (msg "turn " (:title target) " faceup")
                :effect (effect (if (event? target)
                               (trash state side eid target {:unpreventable true})
                               ;; Other cards are moved to rig and have events wired.
                               (do (flip-faceup state side target)
                                   (checkpoint state nil eid))))}]})

(defcard "Avgustina Ivanovskaya"
  {:events [{:event :runner-install
             :req (req (virus-program? (:card context))
                            (first-event? state side :runner-install #(virus-program? (:card (first %)))))
             :async true
             :effect (effect
                       (continue-ability
                         state side (sabotage-ability 1)
                         card nil))}]})

(defcard "Backstitching"
  ;; only fire the event for one backstitching per encounter (otherwise you have to press no 3x)
  (letfn [(is-min-index [state card]
            (let [stitches (filterv #(= (:title card) (:title %))
                                    (all-active-installed state :runner))
                  ordered (sort-by :index stitches)]
              (= (:index (first ordered)) (:index card))))]
    {:events [mark-changed-event
              (assoc identify-mark-ability :event :runner-turn-begins)
              {:event :encounter-ice
               :skippable true
               :async true
               :interactive (effect true)
               :optional
               {:prompt (msg "Trash " (:title card) " to bypass " (:title current-ice) "?")
                :req (req (is-min-index state card)
                               (= (:mark @state) (first (:server run))))
                :yes-ability {:msg (msg "bypass " (:title current-ice))
                              :async true
                              :effect (effect (wait-for (trash state side (make-eid state eid) card {:cause-card card :cause :runner-ability})
                                                     (bypass-ice state)
                                                     (effect-completed state side eid)))}}}]}))

(defcard "\"Baklan\" Bochkin"
  {:events [{:event :encounter-ice
             :automatic :pre-bypass
             :req (req (first-run-event? state side :encounter-ice))
             :async true
             :effect (effect (add-counter state side eid card :power 1))}]
   :abilities [{:label "Derez a piece of ice currently being encountered"
                :req (req (get-current-encounter state)
                               (rezzed? current-ice)
                               (<= (get-strength current-ice) (get-counters (get-card state card) :power)))
                :cost [(->c :trash-can)]
                :async true
                :effect (effect (wait-for
                               (derez state side (make-eid state eid) current-ice {:msg-keys {:include-cost-from-eid eid}})
                               (continue-ability state side (gain-tags-ability 1) card nil)))}]})

(defcard "Bank Job"
  {:data {:counter {:credit 8}}
   :events [(trash-on-empty :credit)
            (successful-run-replace-breach
              {:target-server :remote
               :ability
               {:async true
                :effect (effect (letfn [(select-credits-ability [bj]
                                       {:prompt (->msg-map :prompt_how-many-hosted-credits-do-you-want-to-take)
                                        :choices {:number (effect (get-counters (get-card state bj) :credit))}
                                        :msg (msg "gain " target " [Credits]")
                                        :async true
                                        :effect (effect (take-credits state side eid bj :credit target))})]
                               (if (< 1 (count (filter #(= (:title %) "Bank Job") (all-active-installed state :runner))))
                                 (continue-ability
                                   state side
                                   {:async true
                                    :prompt (msg "Choose a copy of " (:title card) " to use")
                                    :choices {:card #(and (installed? %)
                                                          (= (:title %) (:title card)))}
                                    :effect (effect (continue-ability state side (select-credits-ability target) target nil))}
                                   card nil)
                                 (continue-ability state side (select-credits-ability card) card nil))))}})]})

(defcard "Bazaar"
  (letfn [(hardware-and-in-hand? [target runner state]
            (and (hardware? target)
                 (some #(same-card? :title % target) (all-cards-in-hand* state :runner))))]
    {:events [{:event :runner-install
               :interactive (effect (hardware-and-in-hand? (:card context) runner state))
               :silent (effect (not (hardware-and-in-hand? (:card context) runner state)))
               :async true
               :req (req (hardware? (:card context))
                              (= [:hand] (:previous-zone (:card context))))
               :effect (effect (continue-ability
                                 state side (let [hw (:title (:card context))]
                                   {:optional
                                    {:req (req (some #(when (= (:title %) hw) %) (all-cards-in-hand* state :runner)))
                                     :prompt {:msg/type :prompt_install-another-copy
                                              :msg/title hw}
                                     :yes-ability
                                     {:async true
                                      :effect (effect (if-let [c (some #(when (= (:title %) hw) %) (:hand runner))]
                                                     (runner-install state side eid c {:msg-keys {:display-origin true
                                                                                                  :install-source card}})
                                                     (effect-completed state side eid)))}}})
                                 card nil))}]}))

(defcard "Beach Party"
  {:static-abilities [(runner-hand-size+ 5)]
   :events [{:event :runner-turn-begins
             :automatic :lose-clicks
             :msg "lose [Click]"
             :effect (effect (lose-clicks state side 1))}]})

(defcard "Beatriz Friere Gonzalez"
  {:abilities [(run-server-ability
                 :hq
                 {:action true
                  :cost [(->c :click 2)]
                  :events [(successful-run-replace-breach
                             {:target-server :hq
                              :duration :end-of-run
                              :unregister-once-resolved true
                              :mandatory true
                              :ability {:msg "breach R&D, accessing 1 additional card"
                                        :async true
                                        :effect (effect (register-events
                                                       state side
                                                       card [(breach-access-bonus :rd 1 {:duration :end-of-run})])
                                                     (breach-server state :runner eid [:rd] nil))}})]})]})

(defcard "Beth Kilrain-Chang"
  (let [ability {:once :per-turn
                 :automatic :gain-clicks
                 :label "Gain 1 [Credits], draw 1 card, or gain [Click] (start of turn)"
                 :req (req (:runner-phase-12 @state))
                 :async true
                 :effect (effect (let [c (:credit corp)
                                    b (:title card)]
                                (cond
                                  ;; gain 1 credit
                                  (<= 5 c 9)
                                  (do (system-msg state side (str "uses " b " to gain 1 [Credits]"))
                                      (gain-credits state side eid 1))
                                  ;; draw 1 card
                                  (<= 10 c 14)
                                  (do (system-msg state side (str "uses " b " to draw 1 card"))
                                      (draw state side eid 1))
                                  ;; gain 1 click
                                  (<= 15 c)
                                  (do (system-msg state side (str "uses " b " to gain [Click]"))
                                      (gain-clicks state side 1)
                                      (effect-completed state side eid))
                                  :else (effect-completed state side eid))))}]
    {:flags {:drip-economy true}
     :abilities [ability]
     :events [(assoc ability :event :runner-turn-begins)]}))

(defcard "Bhagat"
  {:events [{:event :successful-run
             :automatic :force-discard
             :async true
             :req (req (= :hq (target-server context))
                            (first-successful-run-on-server? state :hq))
             :msg "force the Corp to trash the top card of R&D"
             :effect (effect (mill state :corp eid :corp 1))}]})

(defcard "Bio-Modeled Network"
  {:prevention [{:prevents :damage
                 :type :ability
                 :max-uses 1
                 :ability {:async true
                           :cost [(->c :trash-can)]
                           :req (req
                                  (> (:remaining context) 1)
                                       (= :net (:type context))
                                       (preventable? context))
                           :msg (msg "prevent " (dec (:remaining context)) " " (damage-name state) " damage")
                           :effect (effect (prevent-damage state side eid (dec (:remaining context))))}}]})

(defcard "Biometric Spoofing"
  {:prevention [{:prevents :damage
                 :type :ability
                 :max-uses 1
                 :ability {:async true
                           :cost [(->c :trash-can)]
                           :req (req (preventable? context))
                           :msg (msg "prevent " (min 2 (:remaining context)) " " (damage-name state) " damage")
                           :effect (effect (prevent-damage state side eid (min 2 (:remaining context))))}}]})

(defcard "Blockade Runner"
  {:abilities [{:action true
                :cost [(->c :click 2)]
                :keep-menu-open :while-2-clicks-left
                :msg "draw 3 cards and shuffle 1 card from the grip back into the stack"
                :async true
                :effect (effect (play-sfx state side "click-card-3")
                             (wait-for (draw state side (make-eid state eid) 3)
                                       (continue-ability
                                         state side
                                         {:prompt "Choose a card in the grip to shuffle back into the stack"
                                          :req (req (seq (:hand runner)))
                                          :choices {:card #(and (in-hand? %)
                                                                (runner? %))}
                                          :effect (effect (move state side target :deck)
                                                          (shuffle! state side :deck))}
                                         card nil)))}]})

(defcard "Bloo Moose"
  (let [ability {:req (req (not (zone-locked? state :runner :discard)))
                 :label "Remove a card in the Heap from the game to gain 2 [Credits]"
                 :once :per-turn
                 :prompt (->msg-map :prompt_choose-a-card-in-heap)
                 :show-discard true
                 :choices {:card #(and (in-discard? %)
                                       (runner? %))}
                 :msg (msg "remove " (:title target) " from the game and gain 2 [Credits]")
                 :async true
                 :effect (effect (move state side target :rfg)
                                 (gain-credits state side eid 2))}]
  {:flags {:runner-phase-12 (effect (not (zone-locked? state :runner :discard)))}
   :events [(assoc ability
                   :event :runner-turn-begins
                   :automatic :gain-credits
                   :interactive (effect true))]
   :abilities [ability]}))

(defcard "Borrowed Satellite"
  {:static-abilities [(link+ 1)
                      (runner-hand-size+ 1)]})

(defcard "Bug Out Bag"
  {:on-install {:prompt (->msg-map :prompt_how-many-credits-do-you-want-to-spend)
                :choices :credit
                :msg (msg "place " (quantify target "power counter") " on itself")
                :async true
                :effect (effect (add-counter state side eid card :power target))}
   :events [{:event :runner-turn-ends
             :automatic :draw-cards
             :req (req (zero? (count (:hand runner))))
             :msg (msg "draw " (quantify (get-counters card :power) "card"))
             :async true
             :effect (effect (wait-for (draw state side (make-eid state eid) (get-counters card :power))
                                    (trash state side eid card {:cause-card card})))}]})

(defcard "Caldera"
  {:prevention [{:prevents :damage
                 :type :ability
                 :ability {:async true
                           :cost [(->c :credit 3)]
                           :msg (msg "prevent 1 " (damage-name state) " damage")
                           :req (req (contains? #{:net :core :brain} (:type context))
                                          (preventable? context))
                           :effect (effect (prevent-damage state side eid 1))}}]})

(defcard "Cacophony"
  (let [ev {:silent true
            :async true
            :effect (effect (add-counter state side eid card :power 1))}
        valid-ctx? (fn [evs] (some #(corp? (:card %)) evs))]
    {:events [{:interactive (effect true)
               :async true
               :effect (effect (add-counter state side eid card :power 1))
               :event :runner-trash
               :once-per-instance true
               :req (req (valid-ctx? targets)
                              (first-event? state side :runner-trash valid-ctx?)
                              (no-event? state :runner :agenda-stolen))}
              {:interactive (effect true)
               :effect (effect (add-counter state side eid card :power 1))
               :async true
               :event :agenda-stolen
               :req (req (no-event? state side :runner-trash valid-ctx?)
                              (first-event? state :runner :agenda-stolen))}
              {:event :runner-turn-ends
               :interactive (effect true)
               :skippable true
               :optional {:req (req (>= (get-counters card :power) 2))
                          :prompt "Sabotage 3?"
                          :waiting-prompt true
                          :yes-ability (assoc (sabotage-ability 3) :cost [(->c :power 2)])}}]}))

(defcard "Charlatan"
  {:abilities [{:action true
                :cost [(->c :click 2)]
                :label "Make a run"
                :prompt (->msg-map :prompt_choose-a-server)
                :choices (effect runnable-servers)
                :msg (msg "make a run on " target)
                :change-in-game-state {:req (req (seq runnable-servers))}
                :async true
                :effect
                (effect
                  (register-events
                    state side card
                    [{:event :approach-ice
                      :unregister-once-resolved true
                      :duration :end-of-run
                      :optional
                      {:prompt (msg "Pay " (get-strength (:ice context)) " [Credits] to bypass encountered piece of ice?")
                       :req (req (rezzed? (:ice context))
                                      (first-run-event? state side :approach-ice
                                                        (fn [targets]
                                                          (let [context (first targets)]
                                                            (rezzed? (:ice context)))))
                                      (can-pay? state :runner eid card nil
                                                [(->c :credit (get-strength (:ice context)))]))
                       :yes-ability
                       {:async true
                        :effect (effect (let [ice (:ice context)]
                                       (wait-for (pay state :runner (make-eid state eid) card [(->c :credit (get-strength ice))])
                                                 (if-let [payment-str (:msg async-result)]
                                                   (do (system-msg state :runner
                                                                   (str (build-spend-msg payment-str "use")
                                                                        (:title card) " to bypass " (:title ice)))
                                                       (register-events
                                                         state :runner card
                                                         [{:event :encounter-ice
                                                           :automatic :bypass
                                                           :req (req (same-card? ice (:ice context))
                                                                          (rezzed? (:ice context)))
                                                           :effect (effect (bypass-ice state))}])
                                                       (effect-completed state side eid))
                                                   (do (system-msg state :runner
                                                                   (str "can't afford to pay to bypass " (:title ice)))
                                                       (effect-completed state side eid))))))}}}])
                  (make-run state side eid target card))}]})

(defcard "Chatterjee University"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :label "Place 1 power counter"
                :msg "place 1 power counter on itself"
                :async true
                :effect (effect (add-counter state side eid card :power 1))}
               {:action true
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :change-in-game-state {:req (req (seq (:hand runner)))}
                :label "Install a program from the grip"
                :prompt (->msg-map :prompt_choose-a-program-to-install)
                :async true
                :choices
                {:async true
                 :req (req (program? target)
                                (in-hand*? state target)
                                (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus (- (get-counters card :power))}))
                 :effect (effect (wait-for (runner-install state side (make-eid state eid) target {:msg-keys {:install-source card
                                                                                      :display-origin true}
                                                                           :cost-bonus (- (get-counters card :power))})
                                        (if (pos? (get-counters card :power))
                                          (add-counter state side eid card :power -1)
                                          (effect-completed state side eid))))}}]})

(defcard "Chrome Parlor"
  {:prevention [{:prevents :damage
                 :type :event
                 :max-uses 1
                 :mandatory true
                 :ability {:async true
                           :req (req (has-subtype? (:source-card context) "Cybernetic")
                                          (preventable? context))
                           :msg (msg "prevent " (:remaining context) " " (damage-name state) " damage")
                           :effect (effect (prevent-damage state side eid :all))}}]})

(defcard "Citadel Sanctuary"
  {:prevention [{:prevents :damage
                 :type :ability
                 :prompt "Use Citadel Sanctuary to prevent meat damage?"
                 :ability {:async true
                           :cost [(->c :trash-can) (->c :trash-entire-hand)]
                           :req (req (= :meat (:type context))
                                          (preventable? context))
                           :msg (msg "prevent " (:remaining context) " " (damage-name state) " damage")
                           :effect (effect (prevent-damage state side eid :all))}}]
   :events [{:event :runner-turn-ends
             :automatic :trace
             :interactive (effect true)
             :msg "force the Corp to initiate a trace"
             :label "Trace 1 - If unsuccessful, Runner removes 1 tag"
             :trace {:base 1
                     :req (req tagged)
                     :unsuccessful {:msg "remove 1 tag"
                                    :async true
                                    :effect (effect (lose-tags state :runner eid 1))}}}]})

(defcard "Clan Vengeance"
  {:events [{:event :damage
             :req (req (pos? (:amount context)))
             :msg "place 1 power counter on itself"
             :async true
             :effect (effect (add-counter state side eid card :power 1))}]
   :abilities [{:label "Trash 1 random card from HQ for each hosted power counter"
                :async true
                :change-in-game-state {:req (req (pos? (get-counters card :power)))}
                :cost [(->c :trash-can)]
                :msg (msg "trash " (quantify (min (get-counters card :power) (count (:hand corp))) "card")
                          " from HQ")
                :effect (effect (trash-cards state side eid (take (min (get-counters card :power) (count (:hand corp)))
                                                       (shuffle (:hand corp))) {:cause-card card}))}]})

(defcard "Climactic Showdown"
  (letfn [(iced-servers [state side eid card]
            (filter #(-> (get-in @state (cons :corp (server->zone state %))) :ices count pos?)
                    (zones->sorted-names (get-runnable-zones state side eid card nil))))
          (trash-or-bonus [chosen-server]
            {:player :corp
             :waiting-prompt true
             :prompt (->msg-map :prompt_choose-a-piece-of-ice-to-trash)
             :choices {:card #(and (= (last (get-zone %)) :ices)
                                   (= chosen-server (rest (butlast (get-zone %)))))}
             :async true
             :display-side :corp
             :msg (msg "trash " (card-str state target))
             :effect (effect (trash state :corp eid target {:unpreventable true :cause-card card :cause :forced-to-trash}))
             :cancel {:display-side :corp
                      :msg (msg "decline to trash a piece of ice protecting " (zone->name chosen-server))
                      :effect (effect (register-events
                                     state :runner card
                                     [{:event :breach-server
                                       :automatic :pre-breach
                                       :duration :until-runner-turn-ends
                                       :req (req (#{:hq :rd} (:server context)))
                                       :once :per-turn
                                       :msg (msg "access 2 additional cards from " (zone->name target))
                                       :effect (effect (access-bonus state :runner (:server context) 2))}]))}})]
    {:events [{:event :runner-turn-begins
               :async true
               :interactive (effect true)
               :effect (effect (let [card (move state side card :rfg)]
                              (continue-ability
                                state side
                                (if (pos? (count (iced-servers state side eid card)))
                                  {:prompt (->msg-map :prompt_choose-a-server)
                                   :waiting-prompt true
                                   :choices (effect (iced-servers state side eid card))
                                   :msg (msg "choose " (zone->name (unknown->kw target))
                                             " and remove itself from the game")
                                   :async true
                                   :effect (effect (continue-ability
                                                     state :corp
                                                     (trash-or-bonus (rest (server->zone state target)))
                                                     card nil))}
                                  {:msg "remove itself from the game"})
                                card nil)))}]}))

(defcard "Compromised Employee"
  {:recurring 1
   :events [{:event :rez
             :req (req (ice? (:card context)))
             :msg "gain 1 [Credits]"
             :async true
             :effect (effect (gain-credits state :runner eid 1))}]
   :interactions {:pay-credits {:req (req (= :trace (:source-type eid)))
                                :type :recurring}}})

(defcard "Cookbook"
  {:special {:auto-fire :always}
   :events [{:event :runner-install
             :interactive (effect true)
             :optional {:prompt (->msg-map :prompt_place-virus-counter)
                        :req (req (has-subtype? (:card context) "Virus"))
                        :waiting-prompt true
                        :autoresolve (get-autoresolve :auto-fire)
                        :yes-ability {:msg (msg "place 1 virus counter on " (card-str state (:card context)))
                                      :async true
                                      :effect (effect (add-counter state side eid (:card context) :virus 1))}}}]
   :abilities [(set-autoresolve :auto-fire "Cookbook")]})

(defcard "Corporate Defector"
  {:events [{:event :corp-click-draw
             :msg (msg "force the Corp to reveal that they drew " (:title (:card context)))
             :async true
             :effect (effect (reveal state side eid (:card context)))}]})

(defcard "Councilman"
  {:events [{:event :rez
             :req (req (or (asset? (:card context))
                                (upgrade? (:card context)))
                            (can-pay? state :runner (assoc eid :source card :source-type :ability)
                                      card nil
                                      [(->c :credit (rez-cost state :corp (:card context)))]))
             :async true
             :effect
             (effect
               (continue-ability
                 state side {:optional
                  {:waiting-prompt true
                   :prompt (msg "Trash " (:title card) " and pay " (rez-cost state :corp (:card context))
                                " [Credits] to derez " (:title (:card context)) "?")
                   :yes-ability
                   {:cost [(->c :credit (rez-cost state :corp (:card context))) (->c :trash-self)]
                    :async true
                    :effect (effect
                              (wait-for (derez state :runner (make-eid state eid) (:card context)
                                          {:msg-keys
                                           {:source-card card
                                            #_#_:and-then
                                            {:effect/type :prevent-corp-rezzing-remainder-of-run
                                             :effect/card-str (:card context)}}})
                                (register-turn-flag!
                                  state side card :can-rez
                                  (fn [state _ card]
                                    (if (same-card? card (:card context))
                                      ((constantly false)
                                        (toast state :corp "Cannot rez the rest of this turn due to Councilman"))
                                      true)))
                                (effect-completed state side eid)))}}}
                 card targets))}]})

(defcard "Counter Surveillance"
  (let [ability (successful-run-replace-breach
                  {:mandatory true
                   :duration :end-of-run
                   :ability
                   {:async true
                    :effect (effect (let [tags (count-tags state)]
                                   (if (<= tags (total-available-credits state :runner eid card))
                                     ;; Can pay, do access
                                     (continue-ability
                                       state :runner
                                       {:async true
                                        :cost [(->c :credit tags)]
                                        :msg (msg "access up to " (quantify tags "card") " from " (zone->name (:server run)))
                                        :effect (effect (continue-ability
                                                      state :runner
                                                      {:async true
                                                       :prompt "How many cards do you want to access?"
                                                       :waiting-prompt true
                                                       :choices {:number (effect tags)
                                                                 :default (effect tags)}
                                                       :effect (effect (access-n-cards state side eid (:server run) target))}
                                                      card nil))}
                                       card targets)
                                     ;; Can't pay, don't access cards
                                     (do (system-msg state :runner (str "could not afford to use " (:title card)))
                                         (effect-completed state nil eid)))))}})]
    {:abilities [(run-any-server-ability
                   {:action true
                    :cost [(->c :click 1) (->c :trash-can)]
                    :events [ability]})]}))

(defcard "Crash Space"
  {:prevention [{:prevents :damage
                 :type :ability
                 :ability (assoc (prevent-up-to-n-damage 3 #{:meat})
                                 :cost [(->c :trash-can)])}]
   :interactions {:pay-credits {:req (req (or (= :remove-tag (:source-type eid))
                                              (and (same-card? (:source eid) (:basic-action-card runner))
                                                   (= 5 (:ability-idx (:source-info eid))))))
                                :type :recurring}}
   :recurring 2})

(defcard "Crowdfunding"
  (let [ability {:async true
                 :once :per-turn
                 :automatic :gain-credits
                 :label "Take 1 [Credits] (start of turn)"
                 :msg "gain 1 [Credits]"
                 :req (req (:runner-phase-12 @state)
                                (pos? (get-counters card :credit)))
                 :effect (effect
                           (letfn [(maybe-trash-myself [state side eid card]
                                     (system-msg state :runner (str "trashes Crowdfunding"
                                                                    (when (seq (:deck runner))
                                                                      " and draws 1 card")))
                                     (wait-for
                                       (trash state :runner (make-eid state eid) card {:cause-card card :suppress-checkpoint true})
                                       (wait-for
                                         (draw state :runner (make-eid state eid) 1)
                                         (if (get-card state card)
                                           (maybe-trash-myself state side eid card)
                                           (effect-completed state side eid)))))]
                             (wait-for (take-credits state side (make-eid state eid) card :credit 1)
                                       (if (not (pos? (get-counters (get-card state card) :credit)))
                                         (maybe-trash-myself state side eid card)
                                          (effect-completed state side eid)))))}]
    {:data {:counter {:credit 3}}
     :highlight-in-discard true
     :flags {:drip-economy true
             :runner-turn-draw (effect (= 1 (get-counters (get-card state card) :credit)))
             :runner-phase-12 (effect (= 1 (get-counters (get-card state card) :credit)))}
     :abilities [ability]
     :events [(assoc ability :event :runner-turn-begins)
              {:event :runner-turn-ends
               :skippable true
               :async true
               :location :discard
               :req (req (runner-can-install? state side eid card nil))
               :effect (effect
                         (continue-ability
                           state side {:optional
                            {:req (req (<= 3 (count (:successful-run runner-reg)))
                                            (not (get-in @state [:runner :register :crowdfunding-prompt])))
                             :prompt "Install Crowdfunding from the Heap?"
                             :yes-ability {:async true
                                           :effect (effect (runner-install state :runner eid card {:ignore-all-cost true
                                                                                             :msg-keys {:install-source card
                                                                                                        :display-origin true}}))}
                             ;; Add a register to note that the player was already asked about installing,
                             ;; to prevent multiple copies from prompting multiple times.
                             :no-ability {:effect (effect (swap! state assoc-in [:runner :register :crowdfunding-prompt] true))}}}
                           card nil))}]}))

(defcard "Crypt"
  {:events [{:event :successful-run
             :silent true
             :optional {:prompt (effect {:msg/type :prompt_place-virus-counter-on
                                         :msg/title card})
                        :req (req (= :archives (target-server context)))
                        :autoresolve (get-autoresolve :auto-place-counter)
                        :yes-ability {:msg "place 1 virus counter on itself"
                                      :async true
                                      :effect (effect (add-counter state side eid card :virus 1))}}}]
   :abilities [{:action true
                :async true
                :label "Install a virus program from the stack"
                :prompt "Choose a virus"
                :change-in-game-state {:req (req (seq (:deck runner)))}
                :choices (effect (cancellable (filter #(and (program? %)
                                                         (has-subtype? % "Virus"))
                                                   (:deck runner)) :sorted))
                :cost [(->c :click 1) (->c :virus 3) (->c :trash-can)]
                :cancel (assoc fail-to-find! :cost [(->c :click 1) (->c :virus 3) (->c :trash-can)] :action true)
                :effect (effect (trigger-event state side :searched-stack)
                                (shuffle! state side :deck)
                                (runner-install state side (assoc eid :source card :source-type :runner-install) target {:msg-keys {:install-source card
                                                                                                                         :display-origin true}}))}
               (set-autoresolve :auto-place-counter "Crypt placing virus counters on itself")]})

(defcard "Cybertrooper Talut"
  {:static-abilities [(link+ 1)]
   :events [{:event :runner-install
             :silent true
             :req (req (has-subtype? (:card context) "Icebreaker")
                            (not (has-subtype? (:card context) "AI")))
             :effect (effect (pump state side (:card context) 2 :end-of-turn))}]})

(defcard "Dadiana Chacon"
  (letfn [(trash-effect [] {:async true
                            :req (req (zero? (get-in @state [:runner :credit])))
                            :msg "suffer 3 meat damage"
                            :effect (effect (wait-for
                                           (trash state :runner (make-eid state eid) card {:cause-card card :suppress-checkpoint true})
                                           (wait-for
                                             (damage state :runner (make-eid state eid) :meat 3 {:unboostable true :card card})
                                             (if (get-card state card)
                                               (continue-ability state side (trash-effect) card nil)
                                               (effect-completed state side eid)))))})]
    {:on-install {:async true
                  :effect (effect (if (zero? (get-in @state [:runner :credit]))
                                 (continue-ability state side (trash-effect) card nil)
                                 (effect-completed state side eid)))}
     :flags {:drip-economy true}
     :events [(assoc (trash-effect) :event :runner-credit-loss)
              (assoc (trash-effect) :event :runner-spent-credits)
              {:event :runner-turn-begins
               :automatic :gain-credits
               :once :per-turn
               :interactive (effect true)
               :async true
               :effect
               (effect (continue-ability
                         state side {:msg "gain 1 [Credits]"
                          :req (req (< (get-in @state [:runner :credit]) 6))
                          :async true
                          :effect (effect (gain-credits state :runner eid 1))}
                         card nil))}]}))

(defcard "Daily Casts"
  (let [ability {:once :per-turn
                 :automatic :gain-credits
                 :label "Take 2 [Credits] (start of turn)"
                 :req (req (:runner-phase-12 @state)
                                (pos? (get-counters card :credit)))
                 :msg (msg "gain " (min 2 (get-counters card :credit)) " [Credits]")
                 :async true
                 :effect (effect (take-credits state side eid card :credit 2))}]
    {:data {:counter {:credit 8}}
     :flags {:drip-economy true}
     :abilities [ability]
     :events [(assoc ability :event :runner-turn-begins)
              (trash-on-empty :credit)]}))

(defcard "Daeg, First Net-Cat"
  (let [ability {:async true
                 :interactive (effect true)
                 :effect (effect (continue-ability state side (charge-ability state side) card nil))}]
    {:events [(assoc ability :event :agenda-scored)
              (assoc ability :event :agenda-stolen)]}))

(defcard "Data Dealer"
  {:abilities [{:action true
                :cost [(->c :click 1) (->c :forfeit)]
                :async true
                :effect (effect (play-sfx state side "click-credit-3")
                                (gain-credits state side eid 9))
                :msg "gain 9 [Credits]"}]})

(defcard "Data Folding"
  (let [ability {:label "Gain 1 [Credits] (start of turn)"
                 :automatic :gain-credits
                 :msg "gain 1 [Credits]"
                 :once :per-turn
                 :req (req (<= 2 (available-mu state))
                                (:runner-phase-12 @state))
                 :async true
                 :effect (effect (gain-credits state side eid 1))}]
    {:flags {:drip-economy true}
     :abilities [ability]
     :events [(assoc ability :event :runner-turn-begins)]}))

(defcard "Data Leak Reversal"
  {:req (req (some #{:hq :rd :archives} (:successful-run runner-reg)))
   :abilities [{:action true
                :async true
                :req (req tagged)
                :change-in-game-state {:req (req (seq (:deck corp)))}
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :effect (effect (mill state :corp eid :corp 1))
                :msg "force the Corp to trash the top card of R&D"}]})

(defcard "DDoS"
  {:abilities [{:msg "prevent the corp from rezzing the outermost piece of ice during a run on any server this turn"
                :cost [(->c :trash-can)]
                :effect (effect
                          (register-turn-flag!
                            state side card :can-rez
                            (fn [state _ card]
                              (let [idx (card-index state card)]
                                (if (and (ice? card)
                                         idx
                                         (= (count (get-in @state (concat [:corp :servers] (:server (:run @state)) [:ices])))
                                            (inc idx)))
                                  ((constantly false) (toast state :corp "Cannot rez any outermost ice due to DDoS." "warning"))
                                  true)))))}]})

(defcard "Dean Lister"
  {:abilities [{:change-in-game-state {:req (req (some #(has-subtype? % "Icebreaker") (all-installed state :runner)))
                                       :pay-cost true}
                :label "pump icebreaker"
                :msg (msg "give +1 strength for each card in [their] Grip to " (:title target) " until the end of the run")
                :choices {:card #(and (installed? %)
                                      (has-subtype? % "Icebreaker"))}
                :cost [(->c :trash-can)]
                :effect (effect (when run
                               (register-lingering-effect
                                 state side card
                                 (let [breaker target]
                                   {:type :breaker-strength
                                    :duration :end-of-run
                                    :req (req (same-card? breaker target))
                                    :value (effect (count (:hand runner)))}))
                               (update-breaker-strength state side target)))}]})

(defcard "Debbie \"Downtown\" Moreira"
  {:on-install {:req (req (threat-level 4 state))
                :msg "place 2 [Credits] on itself"
                :async true
                :effect (effect (add-counter state side eid card :credit 2))}
   :events [{:event :play-event
             :req (req (has-subtype? (:card context) "Run"))
             :async true
             :effect (effect (add-counter state side eid card :credit 1))}]
   :abilities [{:msg "take 1 [Credits]"
                :async true
                :req (req (pos? (get-counters (get-card state card) :credit)))
                :effect (effect (spend-credits state side eid card :credit 1))}
               (run-any-server-ability {:action true :cost [(->c :click 1)]})]
   :interactions {:pay-credits {:req (req (get-in card [:special :run-id])
                                               (= (get-in card [:special :run-id]) (:run-id run)))
                                :type :credit}}})

(defcard "Decoy"
  {:prevention [{:prevents :tag
                 :type :ability
                 :label "Decoy"
                 :prompt "Trash Decoy to avoid 1 tag?"
                 :ability {:async true
                           :cost [(->c :trash-can)]
                           :msg "avoid 1 tag"
                           :req (req (preventable? context))
                           :effect (effect (prevent-tag state :runner eid 1))}}]})

(defcard "District 99"
  (letfn [(eligible-cards [runner]
            (filter #(same-card? :faction (:identity runner) %)
                    (:discard runner)))]
    {:implementation "Place counters manually for programs or pieces of hardware trashed manually (e.g. by being over MU)"
     :abilities [{:action true
                  :label "Add a card from the heap to the grip"
                  :change-in-game-state {:req (req (seq (eligible-cards runner))
                                                        (not (zone-locked? state :runner :discard)))}
                  :cost [(->c :click 1) (->c :power 3)]
                  :prompt (->msg-map :prompt_choose-a-card-to-add-to-grip)
                  :choices (effect (eligible-cards runner))
                  :effect (effect (move state side target :hand))
                  :msg (msg "add " (:title target) " from the heap to the grip")}
                 {:label "Place 1 power counter"
                  :once :per-turn
                  :async true
                  :effect (effect (add-counter state side eid card :power 1))
                  :msg "manually place 1 power counter on itself"}]
     :events (let [prog-or-hw (fn [targets]
                                (some #(or (program? (:card %))
                                           (hardware? (:card %)))
                                      targets))
                   trash-event (fn [side-trash]
                                 {:event side-trash
                                  :once-per-instance true
                                  :once :per-turn
                                  :req (req (prog-or-hw targets)
                                                 (first-event? state side side-trash prog-or-hw))
                                  :msg "place 1 power counter on itself"
                                  :async true
                                  :effect (effect (add-counter state side eid card :power 1))})]
               [(trash-event :corp-trash)
                (trash-event :runner-trash)])}))

(defcard "DJ Fenris"
  (let [is-draft-id? #(str/starts-with? (:code %) "00")
        sorted-id-list (fn [runner format] (->> (server-cards)
                                                (filter #(and (identity? %)
                                                              (has-subtype? % "G-mod")
                                                              (not= (-> runner :identity :faction)
                                                                    (:faction %))
                                                              (not (is-draft-id? %))
                                                              (or (#{:casual :quick-draft :preconstructed} format)
                                                                  (legal? format :legal %))))
                                                (sort-by :title)))
        fenris-effect {:async true
                       :waiting-prompt true
                       :prompt "Choose a g-mod identity to host"
                       :choices (effect (sorted-id-list runner (:format @state)))
                       :msg (msg "host " (:title target))
                       :effect (effect (let [card (assoc-host-zones card)
                                          ;; Work around for get-card and update!
                                          c (assoc target :type "Fake-Identity")
                                          c (make-card c)
                                          c (assoc c
                                                   :host (dissoc card :hosted)
                                                   :zone [:onhost])]
                                      ;; Manually host id on card
                                      (update! state side (assoc card :hosted [c]))
                                      (card-init state :runner c)
                                      ;; Clean-up
                                      (effect-completed state side eid)))}]
    {:on-install {:async true
                  :effect (effect (continue-ability state side fenris-effect card nil))}
     ;; TODO - make this work
     ;; Handle Dr. Lovegood / Malia
     :disable {:effect (effect (doseq [hosted (:hosted card)]
                              (disable-card state side hosted)))}
     :reactivate {:effect (effect (doseq [hosted (:hosted card)]
                                 (enable-card state side hosted)))}}))

(defcard "Donut Taganes"
  {:static-abilities [{:type :play-cost
                       :value 1}]})

(defcard "Dr. Lovegood"
  {:events [{:event :runner-turn-begins
             :skippable true
             :label "blank a card"
             :prompt "Choose an installed card to make its text box blank for the remainder of the turn"
             :once :per-turn
             :interactive (effect true)
             :choices {:card installed?}
             :msg (msg "make the text box of " (:title target) " blank for the remainder of the turn")
             :effect (effect
                       (let [c target]
                         (register-lingering-effect
                           state side card
                           {:type :icon
                            :duration :end-of-turn
                            :req (req (same-card? c target))
                            :value (make-icon "DL" card)})
                         (register-lingering-effect
                           state side card
                           {:type :disable-card
                            :duration :end-of-turn
                            :req (req (same-card? c target))
                            :value (effect true)})
                         (update-disabled-cards state)))}]})

(defcard "Dr. Nuka Vrolyck"
  {:data {:counter {:power 2}}
   :events [(trash-on-empty :power)]
   :abilities [(draw-abi 3 nil {:action true
                                :keep-menu-open :while-clicks-left
                                :cost [(->c :click 1) (->c :power 1)]
                                :change-in-game-state {:req (req (seq (:deck runner)))}})]})

(defcard "DreamNet"
  {:events [{:event :successful-run
             :automatic :draw-cards
             :async true
             :req (req (first-event? state :runner :successful-run))
             :msg (msg "draw 1 card"
                       (when (or (<= 2 (get-link state))
                                 (has-subtype? (:identity (:runner @state)) "Digital"))
                         " and gain 1 [Credit]"))
             :effect (effect (wait-for (draw state :runner (make-eid state eid) 1)
                                    (if (or (<= 2 (get-link state))
                                            (has-subtype? (:identity (:runner @state)) "Digital"))
                                      (gain-credits state :runner eid 1)
                                      (effect-completed state side eid))))}]})

(defcard "Drug Dealer"
  {:flags {:runner-phase-12 (effect (some #(card-flag? % :drip-economy true) (all-active-installed state :runner)))}
   :abilities [{:label "Lose 1 [Credits] (start of turn)"
                :msg (msg (if (zero? (get-in @state [:runner :credit]))
                            "lose 0 [Credits] (Runner has no credits to lose)"
                            "lose 1 [Credits]"))
                :req (req (:runner-phase-12 @state))
                :once :per-turn
                :async true
                :effect (effect (lose-credits state side eid 1))}]
   :events [{:event :corp-turn-begins
             :automatic :draw-cards
             :msg (msg "draw " (if (zero? (count (get-in @state [:runner :deck])))
                                 "no cards (the stack is empty)"
                                 "1 card"))
             :async true
             :effect (effect (draw state :runner eid 1))}
            {:event :runner-turn-begins
             :automatic :lose-credits
             :msg (msg "lose " (if (zero? (get-in @state [:runner :credit]))
                                 "0 [Credits] (Runner has no credits to lose)"
                                 "1 [Credits]"))
             :once :per-turn
             :async true
             :effect (effect (lose-credits state side eid 1))}]})

(defcard "Duggar's"
  {:abilities [(draw-abi 10 nil {:action true
                                 :cost [(->c :click 4)]
                                 :change-in-game-state {:req (req (seq (:deck runner)))}
                                 :keep-menu-open :while-4-clicks-left})]})

(defcard "Dummy Box"
  (letfn [(valid-context? [context] (= :corp (:source-player context)))]
    {:prevention [(prevent-trash-installed-by-type "Dummy Box (Hardware)" #{"Hardware"} [(->c :trash-hardware-from-hand 1)] valid-context?)
                  (prevent-trash-installed-by-type "Dummy Box (Program)"  #{"Program"}  [(->c :trash-program-from-hand 1)]  valid-context?)
                  (prevent-trash-installed-by-type "Dummy Box (Resource)" #{"Resource"} [(->c :trash-resource-from-hand 1)] valid-context?)]}))

(defcard "Earthrise Hotel"
  (let [ability {:msg "draw 2 cards"
                 :automatic :draw-cards
                 :once :per-turn
                 :req (req (:runner-phase-12 @state))
                 :async true
                 :interactive (effect true)
                 :effect (effect (if (pos? (get-counters card :power))
                                (wait-for (add-counter state side (make-eid state eid) card :power -1)
                                          (draw state side eid 2))
                                (draw state side eid 2)))}]
    {:flags {:runner-turn-draw true
             :runner-phase-12 (effect (< 1 (count (filter #(card-flag? % :runner-turn-draw true)
                                                       (cons (get-in @state [:runner :identity])
                                                             (all-active-installed state :runner))))))}
     :data {:counter {:power  3}}
     :events [(assoc ability :event :runner-turn-begins)
              (trash-on-empty :power)]
     :abilities [ability]}))

(defcard "Eden Shard"
  (shard-constructor "Eden Shard" :rd "force the Corp to draw 2 cards" (effect (draw state :corp eid 2))))

(defcard "Emptied Mind"
  (let [ability {:req (req (zero? (count (:hand runner))))
                 :automatic :gain-clicks
                 :msg "gain [Click]"
                 :label "Gain [Click] (start of turn)"
                 :once :per-turn
                 :effect (effect (gain-clicks state side 1))}]
    {:events [(assoc ability :event :runner-turn-begins)]
     :abilities [ability]}))

(defcard "Enhanced Vision"
  {:events [{:event :successful-run
             :silent true
             :async true
             :effect (effect (let [target (first (shuffle (:hand corp)))]
                            (system-msg state :runner (str "uses " (:title card) " to force the Corp to reveal " (:title target) " from HQ"))
                            (reveal state :corp eid target)))
             :req (req (genetics-trigger? state side :successful-run))}]})

(defcard "Environmental Testing"
  (letfn [(maybe-trash-myself
            [state side eid card]
            (wait-for
              (trash state side (make-eid state eid) card {:cause-card card :suppress-checkpoint true})
              (wait-for
                (gain-credits state side (make-eid state eid) 9)
                (if (and (get-card state card)
                         (<= 4 (get-counters (get-card state card) :power)))
                  (do (system-msg state side "uses Environmental Testing to make another attempt to trash itself and gain 9 [Credit]")
                      (maybe-trash-myself state side eid (get-card state card)))
                  (effect-completed state side eid)))))]
    {:events [{:event :runner-install
               :silent (effect (not= 3 (get-counters card :power)))
               :req (req (or (hardware? (:card context))
                                  (program? (:card context)))
                              (not (:facedown? context)))
               :async true
               :msg "place 1 power counter on itself"
               :effect (effect (add-counter state :runner eid card :power 1))}
              {:event :counter-added
               :async true
               :req (req (<= 4 (get-counters (get-card state card) :power)))
               :msg "trash itself and gain 9 [Credit]"
               :effect (effect (maybe-trash-myself state side eid card))}]}))

(defcard "Eru Ayase-Pessoa"
  {:events [{:event :breach-server
             :automatic :pre-breach
             :req (req (threat-level 3 state)
                            (= :rd (:server context))
                            (= :archives (first (:server run))))
             :msg "access 1 additional card"
             :effect (effect (access-bonus state side :rd 1))}]
   :abilities [(run-server-ability
                 :archives
                 {:cost [(->c :gain-tag 1) (->c :click 1)]
                  :once :per-turn
                  :action true
                  :events [(successful-run-replace-breach
                             {:target-server :archives
                              :mandatory true
                              :duration :end-of-run
                              :unregister-once-resolved true
                              :ability {:msg "breach R&D"
                                        :async true
                                        :effect (effect (breach-server state :runner eid [:rd] nil))}})]})]})

(defcard "Fall Guy"
  (letfn [(valid-context? [context] (not= :ability-cost (:cause context)))]
    {:prevention [(prevent-trash-installed-by-type "Fall Guy" #{"Resource"} [(->c :trash-can)] valid-context?)]
    :abilities [{:label "Gain 2 [Credits]"
                 :msg "gain 2 [Credits]"
                 :cost [(->c :trash-can)]
                 :async true
                 :effect (effect (gain-credits state side eid 2))}]}))

(defcard "Fan Site"
  {:events [{:event :agenda-scored
             :msg (msg "add itself to [their] score area as an agenda worth 0 agenda points")
             :req (req (installed? card))
             :effect (effect (as-agenda state :runner card 0))}]})

(defcard "Fencer Fueno"
  (companion-builder
    ;; companion-builder: pay-credits-req
    (effect (:successful run))
    ;; companion-builder: turn-ends-ability
    (choose-one-helper
      [{:option {:msg/type :choice_pay-credits
                 :msg/credits 1}
        :req (req (can-pay? state :runner (assoc eid :source card :source-type :ability) card nil (->c :credit 1)))
        :ability {:msg "pay 1 [Credits]"
                  :async true
                  :effect (effect (pay state :runner eid card (->c :credit 1)))}}
       {:option {:msg/type :choice_trash
                 :msg/card "Fencer Fueno"}
        :ability {:msg "trash itself"
                  :async true
                  :effect (effect (trash state :runner eid card {:cause-card card}))}}])
    ;; companion-builder: ability
    {:req (req (pos? (get-counters (get-card state card) :credit))
                    (:successful run))
     :msg "take 1 [Credits]"
     :async true
     :effect (effect (spend-credits state side eid card :credit 1))}))

(defcard "Fester"
  {:events [{:event :purge
             :msg "force the Corp to lose 2 [Credits]"
             :async true
             :effect (effect (if (<= 2 (:credit corp))
                            (lose-credits state :corp eid 2)
                            (effect-completed state side eid)))}]})

(defcard "Film Critic"
  (letfn [(get-agenda [card] (first (filter agenda? (:hosted card))))
          (host-agenda? [agenda]
            {:optional {:prompt (str "Host " (:title agenda) " on Film Critic?")
                        :yes-ability {:effect (effect (host state side card agenda)
                                                   (swap! state dissoc :access))
                                      :msg (msg "host " (:title agenda) " instead of accessing it")}}})]
    {:events [{:event :access
               :req (req (empty? (filter agenda? (:hosted card)))
                              (agenda? (:accessed-card context)))
               :interactive (effect true)
               :async true
               :effect (effect (continue-ability state side (host-agenda? (:accessed-card context)) card nil))}]
     :abilities [{:action true
                  :cost [(->c :click 2)]
                  :label "Add hosted agenda to your score area"
                  :change-in-game-state {:req (req (get-agenda card))}
                  :async true
                  :msg (msg (let [c (get-agenda card)]
                              (str "add " (:title c) " to [their] score area and gain "
                                   (quantify (get-agenda-points c) "agenda point"))))
                  :effect (effect (let [c (move state :runner (get-agenda card) :scored)]
                                 (when (card-flag? c :has-events-when-stolen true)
                                   (card-init state :corp c {:resolve-effect false
                                                             :init-data true}))
                                 (update-all-advancement-requirements state)
                                 (update-all-agenda-points state)
                                 (check-win-by-agenda state side)
                                 (effect-completed state side eid)))}]}))

(defcard "Find the Truth"
  {:events [{:event :post-runner-draw
             :msg (msg "reveal that they drew "
                       (enumerate-cards runner-currently-drawing))
             :async true
             :effect (effect (let [current-draws runner-currently-drawing]
                            (reveal state side eid current-draws)))}
            {:event :successful-run
             :interactive (get-autoresolve :auto-peek (complement never?))
             :silent (get-autoresolve :auto-peek never?)
             :optional {:req (req (first-event? state side :successful-run)
                                       (-> @state :corp :deck count pos?))
                        :autoresolve (get-autoresolve :auto-peek)
                        :prompt {:msg/type :prompt_look-at-the-top-cards-of-rd
                                 :msg/count 1}
                        :yes-ability {:prompt (effect {:msg/type :prompt_the-top-card-of-rd-is
                                                       :msg/title (-> corp :deck first)})
                                      :msg "look at the top card of R&D"
                                      :choices [(->msg-map :choice_ok)]}}}]
   :abilities [(set-autoresolve :auto-peek "Find the Truth looking at the top card of R&D")]})

(defcard "First Responders"
  {:abilities [(draw-abi 1 nil {:cost [(->c :credit 2)]
                                :req (req (some corp? (map #(:card (first %)) (turn-events state :runner :damage))))
                                :change-in-game-state {:req (req (seq (:deck runner)))}})]})

(defcard "Fransofia Ward"
  {:static-abilities [{:type :rez-cost
                       :req (req (ice? target))
                       :value 1}]
   :events [{:event :encounter-ice
             :interactive (effect true)
             :skippable true
             :optional {:req (req (<= 15 (:credit corp)))
                        :prompt (msg "Trash Fransofia Ward to bypass " (:title (:ice context)) "?")
                        :yes-ability {:cost [(->c :trash-self)]
                                      :msg (msg "bypass " (:title (:ice context)))
                                      :effect (effect (bypass-ice state))}}}]})

(defcard "Friend of a Friend"
  {:abilities [{:action true
                :label "Gain 5 [Credits] and remove 1 tag"
                :msg "gain 5 [Credits] and remove 1 tag"
                :cost [(->c :click 1) (->c :trash-can)]
                :async true
                :effect (effect (play-sfx state side "click-credit-3")
                             (wait-for (gain-credits state side (make-eid state eid) 5)
                                       (lose-tags state :runner eid 1)))}
               {:action true
                :label "Gain 9 [Credits] and take 1 tag"
                :msg "gain 9 [Credits] and take 1 tag"
                :cost [(->c :click 1) (->c :trash-can)]
                :req (req (not tagged))
                :async true
                :effect (effect (play-sfx state side "click-credit-3")
                             (wait-for (gain-credits state side (make-eid state eid) 9)
                                       (gain-tags state :runner eid 1)))}]})

(defcard "Gang Sign"
  {:events [{:event :agenda-scored
             :async true
             :interactive (effect true)
             :msg "breach HQ"
             :effect (effect (breach-server state :runner eid [:hq] {:no-root true}))}]})

(defcard "Gbahali"
  (bitey-boi 'last))

(defcard "Gene Conditioning Shoppe"
  {:on-install {:msg "make Genetics trigger a second time each turn"
                :effect (effect (register-persistent-flag! state side card :genetics-trigger-twice (constantly true)))}
   :leave-play (effect (clear-persistent-flag! state side card :genetics-trigger-twice))})

(defcard "Ghost Runner"
  {:data {:counter {:credit 3}}
   :abilities [{:msg "gain 1 [Credits]"
                :req (req run
                               (pos? (get-counters card :credit)))
                :async true
                :effect (effect (spend-credits state side eid card :credit 1))}]
   :events [(trash-on-empty :credit)]
   :interactions {:pay-credits {:req (req run)
                                :type :credit}}})

(defcard "Globalsec Security Clearance"
  (let [ability {:once :per-turn
                 :label "Lose [Click] and look at the top card of R&D (start of turn)"
                 :req (req (:runner-phase-12 @state))
                 :optional
                 {:prompt "Lose [Click] to look at the top card of R&D?"
                  :waiting-prompt true
                  :autoresolve (get-autoresolve :auto-fire)
                  :yes-ability
                  {:msg "lose [Click] and look at the top card of R&D"
                   :prompt (effect (->> corp :deck first :title (str "The top card of R&D is ")))
                   :choices [(->msg-map :choice_ok)]
                   :effect (effect (lose-clicks state side 1))}}}]
  {:req (req (< 1 (get-link state)))
   :flags {:runner-phase-12 (effect true)}
   :abilities [ability (set-autoresolve :auto-fire "Globalsec Security Clearance")]
   :events [(assoc ability
                   :event :runner-turn-begins
                   :skippable true
                   :interactive (effect true))]}))

(defcard "Grifter"
  {:events [{:event :runner-turn-ends
             :automatic :gain-credits
             :async true
             :effect (effect (let [ab (if (:successful-run runner-reg)
                                     {:msg "gain 1 [Credits]"
                                      :async true
                                      :effect (effect (gain-credits state side eid 1))}
                                     {:msg "trash Grifter"
                                      :async true
                                      :effect (effect (trash state side eid card {:cause :runner-ability :cause-card card}))})]
                            (continue-ability state side ab card targets)))}]})

(defcard "Guru Davinder"
  {:static-abilities [{:type :cannot-pay-net
                       :value true}
                      {:type :cannot-pay-meat
                       :value true}]
   :prevention [{:prevents :damage
                 :type :event
                 :max-uses 1
                 :mandatory true
                 :ability {:async true
                           :req (req (or (= :meat (:type context))
                                              (= :net (:type context)))
                                          (preventable? context))
                           :msg (msg "prevent " (:remaining context) " " (damage-name state) " damage")
                           :effect (effect (wait-for (prevent-damage state side (make-eid state eid) :all)
                                                  (continue-ability
                                                    state side
                                                    (choose-one-helper
                                                      [{:option {:msg/type :choice_pay-credits
                                                                 :msg/credits 4}
                                                        :req (req (can-pay? state :runner (assoc eid :source card :source-type :ability) card nil (->c :credit 4)))
                                                        :ability {:msg "pay 4 [Credits]"
                                                                  :async true
                                                                  :effect (effect (pay state :runner eid card (->c :credit 4)))}}
                                                       {:option {:msg/type :choice_trash
                                                                 :msg/card "Guru Davinder"}
                                                        :ability {:msg "trash itself"
                                                                  :async true
                                                                  :effect (effect (trash state :runner eid card {:cause :runner-ability :cause-card card}))}}])
                                                    card nil)))}}]})

(defcard "Hackerspace"
  {:static-abilities [{:type :can-host
                       :req (req (resource? target)
                                      (has-any-subtype? target ["Connection" "Companion"])
                                      (unique? target))
                       :cost-bonus -1}
                      (runner-hand-size+ (effect (if (and (some #(has-subtype? % "Connection") (:hosted card))
                                                       (some #(has-subtype? % "Companion") (:hosted card)))
                                                2 0)))]})

(defcard "Hades Shard"
  (shard-constructor "Hades Shard" :archives "breach Archives"
                     (effect (breach-server state side eid [:archives] {:no-root true}))))

(defcard "Hannah \"Wheels\" Pilintra"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :once :per-turn
                :label "Run a remote server"
                :async true
                :prompt (->msg-map :prompt_choose-a-remote-server)
                :req (req (->> runnable-servers
                               (map unknown->kw)
                               (filter is-remote?)
                               not-empty))
                :choices (effect (cancellable
                                (->> runnable-servers
                                     (map unknown->kw)
                                     (filter is-remote?)
                                     (map remote->name))))
                :msg (msg "gain [Click] and make a run on " target)
                :makes-run true
                :effect (effect (gain-clicks state side 1)
                             (register-events
                               state side card
                               [{:event :run-ends
                                 :duration :end-of-run
                                 :unregister-once-resolved true
                                 :req (req (:unsuccessful context)
                                                (same-card? card (:source-card context)))
                                 :async true
                                 :msg "take 1 tag"
                                 :effect (effect (gain-tags state :runner eid 1))}])
                             (make-run state side eid target card))}
               {:action true
                :cost [(->c :click 1) (->c :trash-can)]
                :async true
                :label "Gain [Click][Click]. Remove 1 tag"
                :effect (effect (gain-clicks state side 2)
                                (lose-tags state side eid 1))
                :msg "gain [Click][Click] and remove 1 tag"}]})

(defcard "Hard at Work"
  (let [ability {:msg "gain 2 [Credits] and lose [Click]"
                 :automatic :lose-clicks
                 :once :per-turn
                 :async true
                 :effect (effect (lose-clicks state side 1)
                                 (gain-credits state side eid 2))}]
    {:flags {:drip-economy true}
     :events [(assoc ability :event :runner-turn-begins)]
     :abilities [ability]}))

(defcard "Hernando Cortez"
  {:static-abilities [{:type :rez-additional-cost
                       :req (req (<= 10 (:credit corp))
                                      (ice? target))
                       :value (effect [(->c :credit (count (:subroutines target)))])}]})

(defcard "Human First"
  {:events [{:event :agenda-scored
             :msg (msg "gain " (get-agenda-points (:card context)) " [Credits]")
             :async true
             :effect (effect (gain-credits state :runner eid (get-agenda-points (:card context))))}
            {:event :agenda-stolen
             :msg (msg "gain " (get-agenda-points (:card context)) " [Credits]")
             :async true
             :effect (effect (gain-credits state :runner eid (get-agenda-points (:card context))))}]})

(defcard "Hunting Grounds"
  {:prevention [{:prevents :encounter
                 :type :event
                 :ability {:async true
                           :once :per-turn
                           :req (req (preventable? context)
                                          (not-used-once? state {:once :per-turn} card))
                           :msg (msg "prevent the encounter ability on " (:title current-ice))
                           :effect (effect (prevent-encounter state side eid))}}]
   :abilities [(letfn [(ri [cards]
                         (when (seq cards)
                           {:async true
                            :effect (effect (wait-for (runner-install state side (make-eid state eid) (first cards) {:facedown true
                                                                                             :msg-keys {:install-source card
                                                                                                        :display-origin true}})
                                                   (continue-ability state side (ri (rest cards)) card nil)))}))]
                 {:async true
                  :label "Install the top 3 cards of the stack facedown"
                  :msg "install the top 3 cards of the stack facedown"
                  :change-in-game-state {:req (req (seq (:deck runner)))}
                  :cost [(->c :trash-can)]
                  :effect (effect (continue-ability state side (ri (take 3 (:deck runner))) card nil))})]})

(defcard "Ice Analyzer"
  {:implementation "Credit use restriction is not enforced"
   :events [{:event :rez
             :req (req (ice? (:card context)))
             :async true
             :effect (effect (add-counter state :runner eid card :credit 1))}]
   :abilities [{:async true
                :effect (effect (spend-credits state side eid card :credit 1))
                :msg "take 1 hosted [Credits] to install programs"}]
   :interactions {:pay-credits {:req (req (= :runner-install (:source-type eid))
                                               (program? target))
                                :type :credit}}})

(defcard "Ice Carver"
  {:static-abilities [{:type :ice-strength
                       :req (req (get-current-encounter state)
                                      (same-card? current-ice target))
                       :value -1}]})

(defcard "Info Bounty"
  {:events [mark-changed-event
            (assoc identify-mark-ability :event :runner-turn-begins)
            {:event :run-ends
             :async true
             :interactive (effect true)
             :once :per-turn
             :req (req (:marked-server context)
                            (first-event? state side :run-ends #(:marked-server (first %)))
                            (let [run-server (first (:server context))
                                  evs (mapcat rest (filter #(= :end-breach-server (first %)) (:events context)))]
                              (some #(= run-server (:from-server (first %))) evs)))
             :msg (msg "gain 2 [Credits]")
             :effect (effect (gain-credits state side eid 2))}]})

(defcard "Inside Man"
  {:recurring 2
   :interactions {:pay-credits {:req (req (= :runner-install (:source-type eid))
                                               (hardware? target))
                                :type :recurring}}})

(defcard "Investigative Journalism"
  {:req (req (has-bad-pub? state))
   :abilities [{:action true
                :cost [(->c :click 4) (->c :trash-can)]
                :msg "give the Corp 1 bad publicity"
                :effect (effect (gain-bad-publicity state :corp 1))}]})

(defcard "Investigator Inez Delgado"
  {:abilities [{:msg (msg "add itself to [their] score area as an agenda worth 0 agenda points")
                :label "Add to score area and reveal cards in server"
                :async true
                :prompt (->msg-map :prompt_choose-a-server)
                :choices (effect remotes)
                :req (req (:stole-agenda runner-reg))
                :effect (effect (let [moved-card (as-agenda state :runner card 0)
                                   zone (server->zone state target)
                                   path (conj (into [(->c :corp)] zone) :content)
                                   cards (get-in @state path)]
                               (register-events
                                 state side moved-card
                                 [{:event :win
                                   :req (req (= :runner (:winner context)))
                                   :unregister-once-resolved true
                                   :msg "reveal set 2"}])
                               (expose state :runner eid (get-in @state [:corp :servers (unknown->kw target) :content]))))}]})

(defcard "Investigator Inez Delgado 2"
  {:abilities [{:msg (msg "add itself to [their] score area as an agenda worth 0 agenda points")
                :label "Add to score area and reveal the top 3 cards of R&D"
                :async true
                :req (req (:stole-agenda runner-reg))
                :effect (effect (let [moved-card (as-agenda state :runner card 0)]
                               (register-events
                                 state side moved-card
                                 [{:event :win
                                   :req (req (= :runner (:winner context)))
                                   :unregister-once-resolved true
                                   :msg "reveal set 5"}])
                               (if (seq (:deck corp))
                                 (reveal-loud state side eid card nil (take 3 (:deck corp)))
                                 (effect-completed state side eid))))}]})

(defcard "Investigator Inez Delgado 3"
  {:abilities [{:msg (msg "add itself to [their] score area as an agenda worth 0 agenda points")
                :label "Add to score area and reveal the top 3 cards of R&D"
                :async true
                :req (req (:stole-agenda runner-reg))
                :effect (effect (let [moved-card (as-agenda state :runner card 0)]
                               (register-events
                                 state side moved-card
                                 [{:event :win
                                   :req (req (= :runner (:winner context)))
                                   :unregister-once-resolved true
                                   :msg "reveal set 8"}])
                               (if (seq (:hand corp))
                                 (reveal-loud state side eid card nil (:hand corp))
                                 (effect-completed state side eid))))}]})

(defcard "Investigator Inez Delgado 4"
  {:abilities [{:msg (msg "add itself to [their] score area as an agenda worth 0 agenda points")
                :label "Add to score area and reveal the top 3 cards of R&D"
                :async true
                :req (req (:stole-agenda runner-reg))
                :effect (effect (let [moved-card (as-agenda state :runner card 0)]
                               (if (seq (concat (:hand corp) [(first (:deck corp))]))
                                 (reveal-loud state side eid card nil (concat (:hand corp) [(first (:deck corp))]))
                                 (effect-completed state side eid))))}]})

(defcard "Jackpot!"
  {:implementation "Credit gain must be manually triggered"
   :events [{:event :runner-turn-begins
             :silent true
             :async true
             :effect (effect (add-counter state :runner eid card :credit 1))}
            ;; TODO (NoahTheDuke, Oct 2020):
            ;; This is an async ability and it's getting called in `move`, which is sync.
            ;; This won't work long-term, but it's the best solution at the moment.
            {:event :card-moved
             :interactive (effect true)
             :optional
             {:req (req (in-scored? (:moved-card context))
                             (= :runner (:scored-side (:moved-card context))))
              :waiting-prompt true
              :prompt (effect {:msg/type :prompt_trash
                               :msg/title card})
              :yes-ability
              {:prompt (->msg-map :prompt_how-many-hosted-credits-do-you-want-to-take)
               :choices {:number (effect (get-counters card :credit))}
               :async true
               :effect (effect (wait-for (take-credits state side (make-eid state eid) card :credit target)
                                      (system-msg state :runner (str "trashes " (:title card) " to gain " target " [Credits]"))
                                      (trash state :runner eid card {:cause-card card})))}}}]})

(defcard "Jak Sinclair"
  (let [ability {:label "Make a run (start of turn)"
                 :prompt (->msg-map :prompt_choose-a-server)
                 :once :per-turn
                 :req (req (:runner-phase-12 @state))
                 :choices (effect runnable-servers)
                 :msg (msg "make a run on " target " during which no programs can be used")
                 :makes-run true
                 :async true
                 :effect (effect (make-run state side eid target card))}]
    {:implementation "Doesn't prevent program use"
     :flags {:runner-phase-12 (effect true)}
     :install-cost-bonus (effect (- (get-link state)))
     :events [{:event :runner-turn-begins
               :skippable true
               :interactive (effect true)
               :optional
               {:once :per-turn
                :prompt "Make a run?"
                :yes-ability ability}}]
     :abilities [ability]}))

(defcard "Jarogniew Mercs"
  {:on-install {:async true
                :effect (effect (wait-for (gain-tags state :runner (make-eid state eid) 1)
                                       (add-counter state :runner eid card :power (+ 3 (count-tags state)) nil)))}
   :events [(trash-on-empty :power)]
   :flags {:untrashable-while-resources true}
   :prevention [{:prevents :damage
                 :type :ability
                 :ability {:async true
                           :cost [(->c :power 1)]
                           :msg "prevent 1 meat damage"
                           :req (req (= :meat (:type context))
                                          (preventable? context))
                           :effect (effect (prevent-damage state side eid 1))}}]})

(defcard "John Masanori"
  {:events [{:event :successful-run
             :automatic :draw-cards
             :req (req (first-event? state side :successful-run))
             :interactive (effect true)
             :msg "draw 1 card"
             :async true
             :effect (effect (draw state side eid 1))}
            {:event :unsuccessful-run
             :req (req (first-event? state side :unsuccessful-run))
             :async true
             :msg "take 1 tag"
             :effect (effect (gain-tags state :runner eid 1))}]})

(defcard "Joshua B."
  (let [ability {:msg "gain [Click]"
                 :once :per-turn
                 :label "Gain [Click] (start of turn)"
                 :effect (effect (gain-clicks state side 1)
                              (register-events
                                state side card
                                [(merge (gain-tags-ability 1)
                                        {:event :runner-turn-ends
                                         :unregister-once-resolved true
                                         :interactive (effect true)})]))}]
    {:flags {:runner-phase-12 (effect true)}
     :events [{:event :runner-turn-begins
               :skippable true
               :optional {:prompt (->msg-map :prompt_gain-click)
                          :once :per-turn
                          :yes-ability ability
                          :no-ability
                          {:effect (effect (system-msg state side (str "declines to use " (:title card) " to gain [Click]"))
                                           (update! state side (assoc-in card [:special :joshua-b] false)))}}}]
     :abilities [ability]}))

(defcard "Juli Moreira Lee"
  {:data {:counter {:power 4}}
   :events [(trash-on-empty :power)
            {:event :action-played
             :once :per-turn
             :req (req (let [valid-ctx? (fn [[ctx]] (resource? (:card ctx)))]
                         (and (valid-ctx? targets)
                              (= :runner side)
                              (first-event? state side :action-played valid-ctx?))))
             :msg "gain [Click]"
             :async true
             :effect (effect (if (pos? (get-counters card :power))
                            (do (gain-clicks state side 1)
                                (add-counter state side eid card :power -1))
                            (do (gain-clicks state side 1)
                                (effect-completed state side eid))))}]})

(defcard "Kasi String"
  {:special {:auto-place-counter :always}
   :events [{:event :run-ends
             :optional
             {:req (req (first-event? state :runner :run-ends #(is-remote? (:server (first %))))
                             (not (:did-steal target))
                             (:did-access target)
                             (is-remote? (:server target)))
              :autoresolve (get-autoresolve :auto-place-counter)
              :waiting-prompt true
              :prompt (effect {:msg/type :prompt_place-power-counter-on
                               :msg/title card})
              :yes-ability {:msg "place 1 power counter on itself"
                            :async true
                            :effect (effect (add-counter state side eid card :power 1 {:placed true}))}
              :no-ability {:effect (effect (system-msg state side (str "declines to use " (:title card))))}}}
            {:event :counter-added
             :req (req (<= 4 (get-counters (get-card state card) :power)))
             :msg "add itself to [their] score area as an agenda worth 1 agenda point"
             :effect (effect (as-agenda state :runner card 1))}]
   :abilities [(set-autoresolve :auto-place-counter "Kasi String placing power counters on itself")]})

(defcard "Kati Jones"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :msg "store 3 [Credits]"
                :once :per-turn
                :async true
                :effect (effect (add-counter state side eid card :credit 3))}
               (take-all-credits-ability
                 {:action true
                  :cost [(->c :click 1)]
                  :once :per-turn})]})

(defcard "Keros Mcintyre"
  {:events [{:event :derez
             :req (req (first-event? state side :derez #(= :runner (:side (first %))))
                            (= (:side context) :runner))
             :msg "gain 2 [Credits]"
             :async true
             :effect (effect (gain-credits state side eid 2))}]})

(defcard "\"Knickknack\" O'Brian"
  {:events [{:async true
             :once :per-turn
             :event :run
             :interactive (effect true)
             :req (req (>= (count (all-installed state :runner)) 2)
                            (first-event? state side :run))
             :waiting-prompt true
             :skippable true
             :choices {:not-self true
                       :req (req (runner? target)
                                      (installed? target))}
             :msg (msg "trash " (:title target) " to gain " (:cost target)
                       " [Credits] and draw a card")
             :effect (effect (wait-for
                            (trash state side (make-eid state eid) target {:unpreventable true :cause-card card})
                            (wait-for
                              (gain-credits state side (make-eid state eid) (:cost target))
                              (draw state side eid 1))))}]})

(defcard "Kongamato"
  (bitey-boi 'first))

(defcard "Lago Paranoá Shelter"
  {:events [{:event :corp-install
             :optional {:prompt "Trash the top card of the stack?"
                        :waiting-prompt true
                        :autoresolve (get-autoresolve :auto-fire)
                        :req (req (not (ice? (:card target)))
                                       (not (condition-counter? (:card target)))
                                       (first-event? state side :corp-install #(and (not (ice? (:card (first %))))
                                                                                    (not (condition-counter? (:card (first %)))))))
                        :yes-ability {:msg (msg (if (seq (:deck runner))
                                                  (str "trash the top card ("
                                                       (:title (first (:deck runner)))
                                                       ") from the stack and draw 1 card")
                                                  "trash no cards from the stack (it is empty)"))
                                      :async true
                                      :effect (effect (wait-for (mill state :runner (make-eid state eid) :runner 1)
                                                             (draw state :runner eid 1)))}
                        :no-ability {:effect (effect (system-msg state side (str "declines to use " (:title card))))}}}]
   :abilities [(set-autoresolve :auto-fire "Lago Paranoá Shelter")]})

(defcard "Laguna Velasco District"
  {:events [{:event :runner-click-draw
             :msg "draw 1 additional card"
             :effect (effect (click-draw-bonus state side 1))}]})

(defcard "Levy Advanced Research Lab"
  (letfn [(lab-keep [cards]
            {:waiting-prompt true
             :prompt "Choose a Program to add to the grip"
             :choices (concat (filter program? cards) [(->msg-map :choice_none)])
             :async true
             :effect (effect (if (msg-type? target :choice_none)
                            (system-msg state side (str "declines to use " (get-title card) " to add a program from the top of the stack to the grip"))
                            (do (system-msg state side (str "uses " (get-title card) " to add " (-> target :title) " from the top of the stack to the grip"))
                                (move state side target :hand)))
                          (continue-ability
                            state side
                            (when-let [to-bottom (not-empty (remove #(= % target) cards))]
                              (reorder-choice :runner :corp to-bottom '() (count to-bottom) to-bottom "bottom"))
                            card nil))})]
    {:abilities [{:action true
                  :cost [(->c :click 1)]
                  :change-in-game-state {:req (req (seq (:deck runner)))}
                  :keep-menu-open :while-clicks-left
                  :label "Reveal the top 4 cards of the stack"
                  :msg (msg "reveal " (enumerate-cards (take 4 (:deck runner))) " from the top of the stack")
                  :async true
                  :effect (effect (let [from (take 4 (:deck runner))]
                                 (wait-for (reveal state side (make-eid state eid) from)
                                           (continue-ability state side (lab-keep from) card nil))))}]}))

(defcard "Lewi Guilherme"
  (let [ability (choose-one-helper
                  {:label "lose 1 [Credits] or trash"
                   :interactive true}
                  [{:option {:msg/type :choice_pay-credits
                             :msg/credits 1}
                    :req (req (can-pay? state :runner (assoc eid :source card :source-type :ability) card nil (->c :credit 1)))
                    :ability {:msg "pay 1 [Credits]"
                              :async true
                              :effect (effect (pay state :runner eid card (->c :credit 1)))}}
                   {:option {:msg/type :choice_trash
                             :msg/card "Lewi Guilherme"}
                    :ability {:msg "trash itself"
                              :async true
                              :effect (effect (trash state :runner eid card {:cause-card card}))}}])]
    {:flags {:drip-economy true}
     :static-abilities [(corp-hand-size+ -1)]
     :events [(assoc ability :event :runner-turn-begins)]}))

(defcard "Liberated Account"
  {:data {:counter {:credit 16}}
   :abilities [(take-n-credits-ability 4 "resource" {:action true
                                                     :cost [(->c :click 1)]
                                                     :keep-menu-open :while-clicks-left
                                                     :label "take 4 [Credits]"})]
   :events [(trash-on-empty :credit)]})

(defcard "Liberated Chela"
  {:abilities [{:action true
                :cost [(->c :click 5) (->c :forfeit)]
                :msg "add itself to [their] score area"
                :label "Add liberated Chela to your score area"
                :async true
                :effect
                (effect (continue-ability
                          state side (if (seq (:scored corp))
                            {:optional
                             {:waiting-prompt true
                              :prompt (msg "Forfeit an agenda to prevent " (:title card) " from being added to Runner's score area?")
                              :player :corp
                              :async true
                              :yes-ability
                              {:player :corp
                               :prompt (->msg-map :prompt_choose-an-agenda-to-forfeit)
                               :choices {:card #(in-corp-scored? state side %)}
                               :async true
                               :effect (effect (wait-for (forfeit state side (make-eid state eid) target)
                                                      (move state :runner card :rfg)
                                                      (effect-completed state side eid)))}
                              :no-ability
                              {:msg "add itself to [their] score area as an agenda worth 2 points"
                               :effect (effect (as-agenda state :runner card 2))}}}
                            {:msg "add itself to [their] score area as an agenda worth 2 points"
                             :effect (effect (as-agenda state :runner card 2))})
                          card nil))}]})

(defcard "Light the Fire!"
  (let [successful-run-event
        {:event :successful-run
         :duration :end-of-run
         :async true
         :req (req run
                        (is-remote? (:server run)))
         :effect (effect (trash-cards state side eid (:content run-server)))
         :msg "trash all cards in the server for no cost"}
        disable-card-effect
        {:type :disable-card
         :duration :end-of-run
         :req (req run
                        (some #{:content} (:zone target))
                        (some #{(first (:server (:run @state)))} (:zone target)))
         :value true}]
    {:abilities [{:action true
                  :label "Run a remote server"
                  :cost [(->c :click 1) (->c :trash-can) (->c :brain 1)]
                  :prompt (->msg-map :prompt_choose-a-remote-server)
                  :choices (effect (cancellable (filter #(can-run-server? state %) remotes)))
                  :msg (msg "make a run on " target " during which cards in the root of the attacked server lose all abilities")
                  :makes-run true
                  :async true
                  :effect (effect
                            (register-events state side card [successful-run-event])
                            (register-lingering-effect state side card disable-card-effect)
                            (make-run state side eid target card))}]}))

(defcard "Logic Bomb"
  {:abilities [{:label "Bypass the encountered ice"
                :req (req (get-current-encounter state)
                               (rezzed? current-ice))
                :msg (msg "bypass "
                          (:title current-ice)
                          (when (pos? (:click runner))
                            (str " and loses "
                                 (apply str (repeat (:click runner) "[Click]")))))
                :cost [(->c :trash-can)]
                :effect (effect (bypass-ice state)
                             (lose-clicks state :runner (:click runner)))}]})

(defcard "London Library"
  {:abilities [{:action true
                :async true
                :label "Install and host a non-virus program"
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :prompt "Choose a non-virus program in the grip"
                :change-in-game-state {:req (req (seq (all-cards-in-hand* state :runner)))}
                :choices {:req (req (program? target)
                                         (not (has-subtype? target "Virus"))
                                         (in-hand*? state target))}
                :effect (effect (runner-install state side eid target {:host-card card :ignore-install-cost true
                                                            :msg-keys {:install-source card
                                                                       :include-cost-from-eid eid
                                                                       :display-origin true}}))}
               {:action true
                :label "Add a hosted program to the grip"
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :change-in-game-state {:req (req (seq (:hosted (get-card state card))))}
                :choices {:req (req (same-card? card (:host target)))}
                :msg (msg "add " (:title target) " to [their] Grip")
                :effect (effect (move state side target :hand))}]
   :events [{:event :runner-turn-ends
             :interactive (effect true)
             :async true
             :effect (effect (trash-cards state side eid (filter program? (:hosted card)) {:cause-card card}))}]})

(defcard "Manuel Lattes de Moura"
  {:static-abilities [{:type :basic-ability-additional-trash-cost
                       :req (req (same-card? card target)
                                      (= :corp side)
                                      (threat-level 3 state))
                       :value [(->c :trash-from-hand 1)]}]
   :events [{:event :breach-server
             :automatic :pre-breach
             :req (req tagged
                            (#{:hq :rd} (:server context)))
             :msg (msg "access 1 additional card from " (zone->name (:server context)))
             :effect (effect (access-bonus state side (:server context) 1))}]})

(defcard "\"Pretty\" Mary da Silva"
  {:implementation "only works after other abilities increasing the number of accesses have resolved"
   :events [{:event :breach-server
             :automatic :last
             :async true
             :interactive (effect true)
             :req (req (= :rd (:server context))
                            (not (get-only-card-to-access state)))
             :effect (effect
                       (let [num-access (:random-access-limit (num-cards-to-access state side :rd nil))]
                         (continue-ability
                           state side
                           (when (and num-access (>= num-access 2))
                             {:optional
                              {:prompt (->msg-map :prompt_access-additional-card)
                               :yes-ability
                               {:msg "access 1 additional card"
                                :effect (effect (access-bonus state side :rd 1))}}})
                           card nil)))}]})

(defcard "Maxwell James"
  ;; TODO - once we implement paid ability windows (if ever),
  ;; we can enforce the errata'd condition on this
  {:static-abilities [(link+ 1)]
   :abilities [{:req (req (some #{:hq} (:successful-run runner-reg)))
                :prompt "Choose a piece of ice protecting a remote server"
                :choices {:card #(and (ice? %)
                                      (rezzed? %)
                                      (is-remote? (second (get-zone %))))}
                :label "Derez a piece of ice protecting a remote server"
                :cost [(->c :trash-can)]
                :async true
                :effect (effect (derez state side eid target {:msg-keys {:include-cost-from-eid eid}}))}]})

(defcard "Miss Bones"
  {:data {:counter {:credit 12}}
   :interactions {:pay-credits {:req (req (= :runner-trash-corp-cards (:source-type eid))
                                               (installed? target))
                                :type :credit}}
   :abilities [{:prompt (->msg-map :prompt_how-many-hosted-credits-do-you-want-to-take)
                :label "Take hosted credits"
                :choices {:number (effect (get-counters card :credit))}
                :msg (msg "gain " target " [Credits] for trashing installed cards")
                :async true
                :effect (effect (spend-credits state side eid card :credit target))}]
   :events [(trash-on-empty :credit)]})

(defcard "Motivation"
  (let [ability {:label "Look at the top card of the stack (start of turn)"
                 :req (req (:runner-phase-12 @state))
                 :once :per-turn
                 :optional
                 {:waiting-prompt true
                  :prompt "Look at the top card of the stack?"
                  :autoresolve (get-autoresolve :auto-fire)
                  :yes-ability
                  {:prompt (effect (->> runner :deck first :title (str "The top card of the stack is ")))
                   :msg "look at the top card of the stack"
                   :choices [(->msg-map :choice_ok)]}}}]
    {:special {:auto-fire :always}
     :flags {:runner-turn-draw true
             :runner-phase-12 (effect (some #(card-flag? % :runner-turn-draw true) (all-active-installed state :runner)))}
     :events [(assoc ability :event :runner-turn-begins)]
     :abilities [ability (set-autoresolve :auto-fire "Motivation")]}))

(defcard "Mr. Li"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :msg "draw 2 cards"
                :async true
                ;; there's no event for when a draw gets prevented, so this will leave a floating
                ;; eid for later draws - we need to unregister the events after the draw to get
                ;; around this (see Genetics Pavilion) - nbkelly, 2022
                :effect (effect (register-events
                               state side
                               card
                               [{:event :runner-draw
                                 :unregister-once-resolved true
                                 :duration :end-of-turn
                                 :waiting-prompt true
                                 :prompt (->msg-map :prompt_choose-a-card-to-add-to-the-bottom-of-stack)
                                 :choices {:req (req (some #(same-card? target %) runner-currently-drawing))}
                                 :msg "add 1 card to the bottom of the Stack"
                                 :effect (effect (move state side target :deck))}])
                             (play-sfx state side "click-card-2")
                             (wait-for (draw state side (make-eid state eid) 2)
                                       (unregister-events state side card)
                                       (effect-completed state side eid)))}]})

(defcard "Muertos Gang Member"
  {:on-install {:player :corp
                :waiting-prompt true
                :prompt (->msg-map :prompt_choose-a-card-to-derez)
                :req (req (some #(and (rezzed? %) (not (agenda? %))) (all-installed state :corp)))
                :choices {:card #(and (corp? %)
                                      (not (agenda? %))
                                      (rezzed? %))
                          :all true}
                :async true
                :effect (effect (derez state :corp (assoc eid :source card) target))}
   :uninstall
   (effect
     (continue-ability
       state side {:player :corp
        :waiting-prompt true
        :prompt "Choose a card to rez, ignoring the rez cost"
        :choices {:card (complement rezzed?)}
        :async true
        :effect (effect (rez state side eid target {:ignore-cost :rez-cost :no-msg true}))}
       card nil))
   :abilities [(draw-abi 1 nil {:cost [(->c :trash-can)]})]})

(defcard "Mystic Maemi"
  (companion-builder
    ;; companion-builder: pay-credits-req
   (effect (and
         (event? target)
         (or (= 0 (count (:cost-paid eid)))
             (:x-cost eid))
         (= :play (:source-type eid))))
   ;; companion-builder: turn-ends-ability
   (choose-one-helper
     [{:option {:msg/type :choice_trash
                :msg/card "Mystic Maemi"}
       :ability {:async true
                 :msg "trash itself"
                 :effect (effect (trash state side eid card {:cause-card card}))}}
      {:option "Trash a random card from the grip"
       :req (req (can-pay? state :runner eid card nil [(->c :randomly-trash-from-hand 1)]))
       :ability {:async true
                 :effect (effect (continue-ability state side {:cost [(->c :randomly-trash-from-hand 1)] :msg :cost} card nil))}}])
    ;; companion-builder: ability
    {:req (req (pos? (get-counters (get-card state card) :credit)))
     :msg "take 1 [Credits]"
     :async true
     :effect (effect (take-credits state side eid card :credit 1))}))

(defcard "Net Mercur"
  {:abilities [{:msg "gain 1 [Credits]"
                :async true
                :req (req (pos? (get-counters (get-card state card) :credit)))
                :effect (effect (spend-credits state side eid card :credit 1))}]
   :events [(choose-one-helper
              {:event :spent-credits-from-card
               :req (req run (has-subtype? (:card context) "Stealth"))
               :once :per-run}
              [{:option "Place 1 [Credits] on Net Mercur"
                :ability {:msg "place 1 [Credits] on itself"
                          :async true
                          :effect (effect (add-counter state :runner eid card :credit 1))}}
               {:option {:msg/type :choice_draw-cards
                         :msg/count 1}
                :ability {:msg "draw 1 card"
                          :async true
                          :effect (effect (draw state side eid 1))}}])]
   ;; Normally this should be (req true), but having pay-credits prompts on
   ;; literally every interaction would get tiresome. Therefore Net Mercur will
   ;; only ask for payments during a run, traces, psi games, and prevention abilities.
   ;; With the release of twinning, net mercur should always ask when spending credits on
   ;; the opponents turn as well.
   :interactions {:pay-credits {:req (req (or
                                            run
                                            (= :corp (:active-player @state))
                                            (#{:psi :trace} (:source-type eid))
                                            (get-in @state [:prevent])))
                                :type :credit}}})

(defcard "Network Exchange"
  {:on-install {:msg "increase the install cost of non-innermost ice by 1"}
   :static-abilities [{:type :install-cost
                       :req (req (ice? target))
                       :value (effect (when (pos? (count (:dest-zone (second targets)))) 1))}]})

(defcard "Neutralize All Threats"
  {:events [(breach-access-bonus :hq 1)
            {:event :breach-server
             :req (req (= :archives (:server context))
                            (seq (filter :trash (:discard corp))))
             :effect (effect (swap! state assoc-in [:per-turn (:cid card)] true))}
            {:event :pre-trash
             :req (req (let [cards (map first (rest (turn-events state side :pre-trash)))]
                         (and (empty? (filter :trash cards))
                              (number? (:trash (:accessed-card context))))))
             :once :per-turn
             :msg (msg "reveal " (card-str state (:accessed-card context) {:visible true}))
             :async true
             :effect (effect (swap! state assoc-in [:runner :register :must-trash-with-credits] true)
                          (reveal state side eid (:accessed-card context)))}
            {:event :post-access-card
             :req (req (get-in @state [:runner :register :must-trash-with-credits]))
             :effect (effect (swap! state assoc-in [:runner :register :must-trash-with-credits] false))}]})

(defcard "New Angeles City Hall"
  (letfn [(prevent-another-tag []
            {:optional
             {:req (req (pos? (get-in @state [:prevent :tag :remaining]))
                             (can-pay? state side (assoc eid :source card :source-type :ability) card nil [(->c :credit 2)]))
              :prompt (msg "Pay 2 [Credits] to avoid another tag? (" (get-in @state [:prevent :tag :remaining]) " remaining)")
              :yes-ability {:async true
                            :cost [(->c :credit 2)]
                            :msg (msg-with-cost
                                  {:effect/type :avoid-tags
                                   :effect/count 1})
                            :effect (effect (wait-for (prevent-tag state :runner (make-eid state eid) 1)
                                                   (continue-ability
                                                     state side
                                                     (prevent-another-tag)
                                                     card nil)))}}})]
  {:prevention [{:prevents :tag
                 :type :ability
                 :label "New Angeles City Hall"
                 :prompt "Pay 2 [Credits] to avoid a tag?"
                 :ability {:async true
                           :cost [(->c :credit 2)]
                           :msg (msg-with-cost
                                  {:effect/type :avoid-tags
                                   :effect/count 1})
                           :req (req (preventable? context))
                           :effect (effect (wait-for (prevent-tag state :runner (make-eid state eid) 1)
                                                  (continue-ability state side (prevent-another-tag) card nil)))}}]
   :events [{:event :agenda-stolen
             :async true
             :msg "trash itself"
             :effect (effect (trash state side eid card {:cause :runner-ability :cause-card card}))}]}))

(defcard "Nurse Hạnh"
  {:events [{:event :archives-flipped
             :req (req (>= (:count context) 2))
             :msg "draw 2 cards"
             :async true
             :effect (effect (draw state side eid 2))}]})

(defcard "No Free Lunch"
  {:abilities [{:label "Gain 3 [Credits]"
                :msg "gain 3 [Credits]"
                :cost [(->c :trash-can)]
                :async true
                :effect (effect (gain-credits state side eid 3))}
               {:label "Remove 1 tag"
                :msg "remove 1 tag"
                :change-in-game-state {:req (req tagged)}
                :cost [(->c :trash-can)]
                :async true
                :effect (effect (lose-tags state :runner eid 1))}]})

(defcard "No One Home"
  {:prevention [{:prevents :damage
                 :type :event
                 :prompt (effect {:msg/type :prompt_trash-to-force-the-corp-to-trace
                                  :msg/title card})
                 :ability {:async true
                           :msg "force the Corp to trace"
                           :req (req (= :net (:type context))
                                          (first-event? state side :pre-damage-flag #(= :net (:type (first %))))
                                          (no-event? state side :runner-prevents-all-tags)
                                          (no-event? state side :runner-gain-tag)
                                          (preventable? state :damage))
                           :effect (effect (wait-for
                                          (trash state side (make-eid state eid) card {:unpreventable true :cause-card card})
                                          (continue-ability
                                            state :corp
                                            {:label "Trace 0 - if unsuccessful, the Runner prevents any amount of net damage"
                                             :trace {:base 0
                                                     :unsuccessful {:async true
                                                                    :effect (effect (continue-ability state :runner (prevent-up-to-n-damage :all #{:net}) card nil))}}}
                                            card nil)))}}
                {:prevents :tag
                 :type :event
                 :prompt (effect {:msg/type :prompt_trash-to-force-the-corp-to-trace
                                  :msg/title card})
                 :ability {:async true
                           :msg "force the Corp to trace"
                           :req (req (first-event? state side :tag-interrupt)
                                          (preventable? state :tag)
                                          (no-event? state side :all-damage-was-prevented #(= :net (:type (first %))))
                                          (no-event? state side :damage #(= :net (:damage-type (first %)))))
                           :effect (effect (wait-for
                                          (trash state side (make-eid state eid) card {:unpreventable true :cause-card card})
                                          (continue-ability
                                            state :corp
                                            {:label "Trace 0 - if unsuccessful, the Runner avoids any number of tags"
                                             :trace {:base 0
                                                     :unsuccessful {:async true
                                                                    :effect (effect (continue-ability state :runner (prevent-up-to-n-tags :all) card nil))}}}
                                            card nil)))}}]})

(defcard "Off-Campus Apartment"
  {:flags {:runner-install-draw true}
   :static-abilities [{:type :can-host
                      :req (req (resource? target) (has-subtype? target "Connection"))}]
   :events [{:event :runner-install
             :req (req (same-card? card (:host (:card context))))
             :async true
             :effect (effect (draw state side eid 1))}]})

(defcard "Officer Frank"
  {:abilities [{:cost [(->c :credit 1) (->c :trash-can)]
                :req (req (find-first #(= :meat (:damage-type (first %))) (turn-events state :runner :damage)))
                :change-in-game-state {:req (req (seq (:hand corp)))}
                :msg "force the Corp to trash 2 random cards from HQ"
                :async true
                :effect (effect (trash-cards state :corp eid (take 2 (shuffle (:hand corp))) {:cause-card card}))}]})

(defcard "Open Market"
  (let [ability {:once :per-turn
                 :automatic :gain-credits
                 :label "Take 1 [Credits] (start of turn)"
                 :req (req (:runner-phase-12 @state)
                                (pos? (get-counters card :credit)))
                 :msg (msg "gain " (min 1 (get-counters card :credit)) " [Credits]")
                 :async true
                 :effect (effect (take-credits state side eid card :credit 1))}]
    {:data {:counter {:credit 6}}
     :automatic :gain-credits
     :flags {:drip-economy true}
     :interactions {:pay-credits {:req (req (= :runner-install (:source-type eid))
                                                 (has-any-subtype? target ["Job" "Connection"]))
                                  :type :credit}}
     :abilities [ability]
     :events [(assoc ability :event :runner-turn-begins)
              (trash-on-empty :credit)]}))

(defcard "Oracle May"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :change-in-game-state {:req (req (seq (:deck runner)))}
                :label "Name a card type"
                :once :per-turn
                :prompt (->msg-map :prompt_choose-one)
                :choices ["Event" "Hardware" "Program" "Resource"]
                :async true
                :effect (effect (let [c (first (get-in @state [:runner :deck]))]
                               (system-msg state side (str "uses " (:title card) " to name " target
                                                           " and reveal " (:title c)
                                                           " from the top of the stack"))
                               (wait-for
                                 (reveal state side (make-eid state eid) c)
                                 (if (is-type? c target)
                                   (do (system-msg state side (str "gains 2 [Credits] and draws " (:title c)))
                                       (play-sfx state side "professional-contacts")
                                       (wait-for (gain-credits state side (make-eid state eid) 2)
                                                 (draw state side eid 1)))
                                   (do (system-msg state side (str "trashes " (:title c)))
                                       (mill state side eid :runner 1))))))}]})

(defcard "Order of Sol"
  (let [ability {:msg "gain 1 [Credits]"
                 :req (req (zero? (:credit runner)))
                 :once :per-turn
                 :async true
                 :effect (effect (gain-credits state side eid 1))}]
    {:on-install {:async true
                  :effect (effect (continue-ability state side ability card nil))}
     :events [(assoc ability :event :runner-credit-loss)
              (assoc ability :event :runner-spent-credits)]}))

(defcard "PAD Tap"
  {:special {:auto-fire :always}
   :events [{:event :corp-credit-gain
             :optional {:prompt {:msg/type :prompt_gain-credits
                                 :msg/credits 1}
                        :req (req (not= (:action context) :corp-click-credit)
                                       (= 1 (->> (turn-events state :corp :corp-credit-gain)
                                                 (remove (fn [[context]]
                                                           (= (:action context) :corp-click-credit)))
                                                 count)))
                        :waiting-prompt true
                        :autoresolve (get-autoresolve :auto-fire)
                        :yes-ability {:msg "gain 1 [Credits]"
                                      :async true
                                      :effect (effect (gain-credits state :runner eid 1))}}}]
   :abilities [(set-autoresolve :auto-fire "PAD Tap")]
   :corp-abilities [{:action true
                     :label "Trash PAD Tap"
                     :async true
                     :cost [(->c :click 1) (->c :credit 3)]
                     :req (req (= :corp side))
                     :effect (effect (system-msg state :corp "spends [Click] and 3 [Credits] to trash PAD Tap")
                                     (trash state :corp eid card {:cause-card card}))}]})

(defcard "Paige Piper"
  (letfn [(pphelper [title cards]
            {:optional
             {:prompt (str "Search the stack for additional copies of " title "?")
              :yes-ability
              {:prompt (str "How many copies of " title " would you like to get?")
               :choices (take (inc (count cards)) ["0" "1" "2" "3" "4" "5"])
               :msg "shuffle the stack"
               :async true
               :effect (effect (let [target (str->int target)]
                              (trigger-event state side :searched-stack)
                              (shuffle! state :runner :deck)
                              (when (pos? target)
                                (system-msg state side (str "adds "
                                                            (quantify target "cop" "y" "ies")
                                                            " of " title " to the heap")))
                              (trash-cards state side eid (take target cards) {:unpreventable true :cause-card card})))}}})]
    {:events [{:event :runner-install
               :interactive (effect true)
               :req (req (first-event? state side :runner-install))
               :async true
               :effect (effect (continue-ability
                                 state side (pphelper (:title (:card context))
                                           (filterv #(= (:title %) (:title (:card context))) (:deck runner)))
                                 card nil))}]}))

(defcard "Paladin Poemu"
  (companion-builder
    ;; companion-builder: pay-credits-req
    (effect (and (= :runner-install (:source-type eid))
              (not (has-subtype? target "Connection"))))
    ;; companion-builder: turn-ends-ability
    {:prompt (->msg-map :prompt_choose-an-installed-card-to-trash)
     :waiting-prompt true
     :choices {:all true
               :card #(and (installed? %)
                           (runner? %))}
     :msg (msg "trash " (:title target))
     :async true
     :effect (effect (trash state side eid target {:cause :runner-ability :cause-card card}))}
    ;; companion-builder: ability
    {:req (req (pos? (get-counters (get-card state card) :credit)))
     :msg "take 1 [Credits]"
     :async true
     :effect (effect (take-credits state side eid card :credit 1))}))

(defcard "Paparazzi"
  {:prevention [{:prevents :damage
                 :type :event
                 :max-uses 1
                 :mandatory true
                 :ability {:async true
                           :req (req (= :meat (:type context))
                                          (preventable? context))
                           :msg (msg "prevent " (:remaining context) " " (damage-name state) " damage")
                           :effect (effect (prevent-damage state side eid :all))}}]
   :static-abilities [{:type :is-tagged
                       :value true}]})

(defcard "Patron"
  (let [ability {:prompt (->msg-map :prompt_choose-a-server)
                 :label "Choose a server (start of turn)"
                 :choices (effect (concat servers [(->msg-map :choice_no-server)]))
                 :skippable true
                 :once :per-turn
                 :req (req (:runner-phase-12 @state)
                                (not (used-this-turn? (:cid card) state)))
                 :msg (simple-msg (if (msg-type? target :choice_no-server)
                                   :target-no-server
                                   {:effect/type :target-server
                                    :effect/server target}))
                 :effect (effect (when (not (msg-type? target :choice_no-server))
                                (update! state side (assoc card :card-target target))))}]
    {:abilities [ability]
     :events [(assoc ability :event :runner-turn-begins)
              (assoc
                (successful-run-replace-breach
                  {:mandatory true
                   :ability (draw-abi 2)})
                :req (effect (when-let [card (get-card state card)]
                            (and (= (zone->name (:server context)) (:card-target card))
                                 (first-event? state side :successful-run
                                               (fn [targets]
                                                 (let [context (first targets)]
                                                   (= (zone->name (:server context))
                                                      (:card-target card)))))))))
              {:event :runner-turn-ends
               :silent true
               :effect (effect (update! state side (dissoc (get-card state card) :card-target)))}]}))

(defcard "Paule's Café"
  {:abilities [{:action true
                :label "Host a program or piece of hardware"
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :choices {:card #(and (#{"Program" "Hardware"} (:type %))
                                      (in-hand? %)
                                      (runner? %))}
                :effect (effect (host state side card target))
                :msg (msg "host " (:title target) "")}
               (letfn [(discount [state card]
                         (if (and (= :runner (:active-player @state))
                                  (not (get-in @state [:per-turn (:cid card)])))
                           (->> (all-active-installed state :runner)
                                (filter #(and (resource? %)
                                              (has-subtype? % "Connection")
                                              (:uniqueness %)))
                                count
                                -)
                           0))]
                 {:async true
                  :label "Install hosted card"
                  :cost [(->c :credit 1)]
                  :req (req (seq (:hosted card))
                                 (some #(runner-can-pay-and-install? state :runner (assoc eid :source card) % {:cost-bonus (discount state card)})
                                       (:hosted card)))
                  :choices {:req (req (same-card? card (:host target))
                                           (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus (discount state card)}))}
                  :effect (effect (runner-install
                                 state side
                                 (assoc eid :source card :source-type :runner-install)
                                 target
                                 {:cost-bonus (discount state card)
                                  :msg-keys {:install-source card
                                             :display-origin true
                                             :include-cost-from-eid eid}})
                            (swap! state assoc-in [:per-turn (:cid card)] true))})]})

(defcard "Penumbral Toolkit"
  {:data {:counter {:credit 4}}
   :install-cost-bonus (effect (if (some #{:hq} (:successful-run runner-reg)) -2 0))
   :abilities [{:msg "gain 1 [Credits]"
                :req (req run (pos? (get-counters card :credit)))
                :async true
                :effect (effect (spend-credits state side eid card :credit 1))}]
   :events [(trash-on-empty :credit)]
   :interactions {:pay-credits {:req (req run)
                                :type :credit}}})

(defcard "Personal Workshop"
  (let [remove-counter
        {:async true
         :req (req (seq (:hosted card)))
         :msg (msg "remove 1 power counter from " (:title target))
         :choices {:card #(:host %)}
         :effect (effect (wait-for
                        (add-counter state side (make-eid state eid) target :power -1)
                        (if (pos? (get-counters (get-card state target) :power))
                          (effect-completed state side eid)
                          (runner-install state side eid (dissoc target :counter) {:ignore-all-cost true
                                                                                   :msg-keys {:display-origin true
                                                                                              :install-source card}}))))}]
    {:flags {:drip-economy true}
     :abilities [{:action true
                  :async true
                  :label "Host a program or piece of hardware"
                  :cost [(->c :click 1)]
                  :keep-menu-open :while-clicks-left
                  :prompt "Choose a program or piece of hardware in the grip"
                  :choices {:card #(and (or (program? %)
                                            (hardware? %))
                                        (in-hand? %)
                                        (runner? %))}
                  :effect (effect (if (not (pos? (:cost target)))
                                 (runner-install state side (assoc eid :source card :source-type :runner-install) target {:ignore-all-cost true
                                                                                                                          :msg-keys {:display-origin true
                                                                                                                                     :install-source card}})
                                 (do (host state side card
                                           (assoc target :counter {:power (:cost target)}))
                                     (effect-completed state side eid))))
                  :msg (msg "install and host " (:title target))}
                 (assoc remove-counter
                        :label "Remove 1 power counter from a hosted card"
                        :cost [(->c :credit 1)])
                 {:async true
                  :label "Remove power counters from a hosted card"
                  :choices {:card #(:host %)}
                  :req (req (seq (:hosted card)))
                  :effect (effect
                            (continue-ability
                              state side (let [paydowntarget target
                                    num-counters (get-counters (get-card state paydowntarget) :power)]
                                {:async true
                                 :prompt "How many power counters do you want to remove?"
                                 :choices {:number (effect (min num-counters
                                                             (total-available-credits state :runner eid card)))}
                                 :effect (effect (wait-for
                                                (pay state :runner (make-eid state eid) card [(->c :credit target)])
                                                (if-let [payment-str (:msg async-result)]
                                                  (do (system-msg state side
                                                                  (str (build-spend-msg payment-str "use") (:title card)
                                                                       " to remove " (quantify target "power counter")
                                                                       " from " (:title paydowntarget)))
                                                      (if (= num-counters target)
                                                        (runner-install state side (assoc eid :source card :source-type :runner-install) (dissoc paydowntarget :counter) {:ignore-all-cost true
                                                                                                                                                                          :msg-keys {:display-origin true
                                                                                                                                                                                     :install-source card}})
                                                        (add-counter state side eid paydowntarget :power (- target))))
                                                  (effect-completed state side eid))))})
                              card nil))}]
     :events [(assoc remove-counter :event :runner-turn-begins)]}))

(defcard "Political Operative"
  {:req (req (some #{:hq} (:successful-run runner-reg)))
   :abilities [{:async true
                :fake-cost [(->c :trash-can)]
                :label "Trash a rezzed card"
                :effect
                (effect
                  (continue-ability
                    ;; TODO: Convert this to a cost
                    state side {:prompt "Choose a rezzed card with a trash cost"
                     :choices {:card #(and (:trash %)
                                           (rezzed? %)
                                           (can-pay? state side (assoc eid :source card :source-type :ability) card nil [(->c :credit (trash-cost state :runner %))]))}
                     :async true
                     :effect (effect
                               (continue-ability
                                 state side {:async true
                                  :msg (msg "trash " (card-str state target))
                                  :cost [(->c :credit (trash-cost state :runner target)) (->c :trash-can)]
                                  :effect (effect (trash state side eid target {:cause-card card}))}
                                 card targets))}
                    card nil))}]})

(defcard "Power Tap"
  {:events [{:event :initialize-trace
             :msg "gain 1 [Credits]"
             :async true
             :effect (effect (gain-credits state :runner eid 1))}]})

(defcard "Professional Contacts"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :msg "gain 1 [Credits] and draw 1 card"
                :async true
                :effect (effect (wait-for (gain-credits state side (make-eid state eid) 1)
                                       (play-sfx state side "professional-contacts")
                                       (draw state side eid 1)))}]})

(defcard "Psych Mike"
  {:special {:auto-fire :always}
   :events [{:event :run-ends
             :optional {:req (req (= :rd (target-server context))
                                       (first-successful-run-on-server? state :rd)
                                       (pos? (total-cards-accessed target :deck)))
                        :prompt "Gain 1 [Credits] for each card you accessed from R&D?"
                        :autoresolve (get-autoresolve :auto-fire)
                        :yes-ability
                        {:msg (msg "gain " (total-cards-accessed target :deck) " [Credits]")
                         :async true
                         :effect (effect (gain-credits state :runner eid (total-cards-accessed target :deck)))}}}]
   :abilities [(set-autoresolve :auto-fire "Psych Mike")]})

(defcard "Public Sympathy"
  {:static-abilities [(runner-hand-size+ 2)]})

(defcard "Rachel Beckman"
  (trash-when-tagged
    "Rachel Beckman"
    {:in-play [:click-per-turn 1]}))

(defcard "Raymond Flint"
  {:events [{:event :corp-gain-bad-publicity
             :async true
             :msg "breach HQ"
             :effect (effect (breach-server state :runner eid [:hq] {:no-root true}))}]
   :abilities [{:label "Expose 1 installed card"
                :choices {:card installed?}
                :async true
                :cost [(->c :trash-can)]
                :effect (effect (expose state side eid [target]))}]})

(defcard "Reclaim"
  {:abilities
   [{:action true
     :async true
     :label "Install a program, piece of hardware, or Virtual resource from the heap"
     :req (req (some #(and (or (program? %)
                               (hardware? %)
                               (and (resource? %)
                                    (has-subtype? % "Virtual")))
                           (runner-can-pay-and-install?
                             state side
                             (assoc eid :source card :source-type :runner-install) % {:no-toast true}))
                     (:discard runner)))
     :cost [(->c :click 1) (->c :trash-can) (->c :trash-from-hand 1)]
     :effect
     (effect
       (continue-ability
         state side {:async true
          :prompt (->msg-map :prompt_choose-a-card-to-install)
          :choices (effect (vec (sort-by
                              :title
                              (filter #(and (or (program? %)
                                                (hardware? %)
                                                (and (resource? %)
                                                     (has-subtype? % "Virtual")))
                                            (runner-can-pay-and-install? state :runner (assoc eid :source card) %))
                                      (:discard runner)))))
          :effect (effect (runner-install state :runner (assoc eid :source card :source-type :runner-install) target {:msg-keys {:install-source card
                                                                                                                              :display-origin true
                                                                                                                              :include-cost-from-eid eid}}))}
         card nil))}]})

(defcard "Red Team"
  {:data {:counter {:credit 12}}
   :events [(trash-on-empty :credit)
            {:event :successful-run
             :automatic :gain-credits
             :req (req this-card-run)
             :msg (simple-msg {:effect/type :gain-credits
                               :effect/count (min 3 (get-counters card :credit))})
             :interactive (effect true)
             :async true
             :effect (effect (take-credits state side eid card :credit 3))}]
   :abilities [{:action true
                :cost [(->c :click 1)]
                :prompt (->msg-map :prompt_choose-a-server)
                :req (req (->> runnable-servers
                               (map unknown->kw)
                               (filter is-central?)
                               (remove (into #{} (:made-run runner-reg)))
                               not-empty))
                :choices (effect (cancellable
                                (->> runnable-servers
                                     (map unknown->kw)
                                     (filter is-central?)
                                     (remove (into #{} (:made-run runner-reg)))
                                     (map central->name))))
                :label "make a run on a central server"
                :msg (simple-msg {:effect/type :make-a-run-on
                                  :effect/server target})
                :makes-run true
                :async true
                :effect (effect (make-run state side eid target card))}]})

(defcard "Rent Rioters"
  {:abilities [{:action true
                :cost [(->c :click 3) (->c :trash-can)]
                :keep-menu-open :while-clicks-left
                :label "gain 9 [Credits]"
                :msg (msg "gain 9 [Credits]")
                :async true
                :effect (effect (play-sfx state side "click-credit-3")
                             (gain-credits state side eid 9))}]})

(defcard "Rogue Trading"
  {:data {:counter {:credit 18}}
   :events [(trash-on-empty :credit)]
   :abilities [{:action true
                :cost [(->c :click 2)]
                :keep-menu-open :while-2-clicks-left
                :msg "gain 6 [Credits] and take 1 tag"
                :async true
                :effect (effect (play-sfx state side "click-credit-3")
                             (wait-for (take-credits state side (make-eid state eid) card :credit 6 {:suppress-checkpoint true})
                                       (gain-tags state :runner eid 1)))}]})

(defcard "Rolodex"
  {:on-install {:async true
                :msg "look at the top 5 cards of the stack"
                :waiting-prompt true
                :effect (effect (continue-ability
                                  state side (let [from (take 5 (:deck runner))]
                                    (when (pos? (count from))
                                      (reorder-choice :runner :corp from '() (count from) from)))
                                  card nil))}
   :on-trash {:async true
              :effect (effect (system-msg state :runner
                                       (str "trashes "
                                            (enumerate-cards (take 3 (:deck runner)))
                                            " from the stack due to " (:title card) " being trashed"))
                           (mill state :runner eid :runner 3))}})

(defcard "Rosetta 2.0"
  (let [find-rfg (fn [state card]
                   (last (filter #(= (:cid card) (get-in % [:persistent :from-cid]))
                                 (get-in @state [:runner :rfg]))))]
    {:abilities [{:action true
                  :req (req (not (install-locked? state side)))
                  :label "Install a program from the stack"
                  :async true
                  :cost [(->c :click 1) (->c :rfg-program 1)]
                  :effect
                  (effect
                    (continue-ability
                      state side {:async true
                       :prompt "Choose a non-virus program to install"
                       :choices (effect (concat
                                       (->> (:deck runner)
                                            (filter
                                              #(and (program? %)
                                                    (not (has-subtype? % "Virus"))
                                                    (runner-can-pay-and-install? state :runner (assoc eid :source card) % {:cost-bonus (- (:cost (find-rfg state card)))})))
                                            (sort-by :title)
                                            (seq))
                                       [(->msg-map :choice_done)]))
                       :effect (effect (trigger-event state side :searched-stack)
                                    (shuffle! state side :deck)
                                    (if (msg-type? target :choice_done)
                                      (do (system-msg state side (str (:latest-payment-str eid) " to use " (:title card) " to shuffle the Stack"))
                                          (effect-completed state side eid))
                                      (runner-install state side (assoc eid :source card :source-type :runner-install)
                                                      target {:msg-keys {:display-origin true
                                                                         :include-cost-from-eid eid
                                                                         :install-source card}
                                                              :cost-bonus (- (:cost (find-rfg state card)))})))}
                      card nil))}]}))

(defcard "Sacrificial Clone"
  {:prevention [{:prevents :damage
                 :type :ability
                 :max-uses 1
                 :ability {:async true
                           :cost [(->c :trash-can)]
                           :req (req (preventable? context))
                           :msg (msg "prevent " (:remaining context) " " (damage-name state) " damage")
                           :effect (effect (wait-for (prevent-damage state side (make-eid state eid) :all)
                                                  (let [cards (concat (get-in runner [:rig :hardware])
                                                                      (filter #(not (has-subtype? % "Virtual"))
                                                                              (get-in runner [:rig :resource]))
                                                                      (:hand runner))]
                                                    (system-msg state side (str "uses " (:title card) " to trash "
                                                                                (quantify (count cards) "card")
                                                                                " (" (enumerate-str (map :title cards)) "),"
                                                                                " lose " (quantify (:credit (:runner @state)) "credit")
                                                                                ", and lose " (quantify (count-real-tags state) "tag")))
                                                    (wait-for (trash-cards
                                                                state side (make-eid state eid)
                                                                (concat (get-in runner [:rig :hardware])
                                                                        (filter #(not (has-subtype? % "Virtual"))
                                                                                (get-in runner [:rig :resource]))
                                                                        (:hand runner))
                                                                {:cause-card card})
                                                              (wait-for (lose-credits state side (make-eid state eid) :all)
                                                                        (lose-tags state side eid :all))))))}}]})
(defcard "Sacrificial Construct"
  (letfn [(valid-context? [context] (and (not= :ability-cost (:cause context))
                                         (not (:game-trash context))))]
    {:prevention [(prevent-trash-installed-by-type "Sacrificial Construct"  #{"Program" "Hardware"}  [(->c :trash-can)] valid-context?)]}))

(defcard "Safety First"
  {:static-abilities [(runner-hand-size+ -2)]
   :events [{:event :runner-turn-ends
             :automatic :pre-draw-cards
             :async true
             :effect (effect (if (< (count (:hand runner)) (hand-size state :runner))
                            (do (system-msg state :runner (str "uses " (:title card) " to draw 1 card"))
                                (draw state :runner eid 1))
                            (effect-completed state :runner eid)))}]})

(defcard "Salsette Slums"
  {:interactions
   {:access-ability
    {:label "Remove card from game"
     :req (req (not (get-in @state [:per-turn (:cid card)]))
                    (not (in-discard? target))
                    (:trash target)
                    (can-pay? state :runner (assoc eid :source card :source-type :ability)
                              card (:title target) [(->c :credit (trash-cost state side target))]))
     :once :per-turn
     :async true
     :trash? false
     :effect (effect (let [trash-cost (trash-cost state side target)]
                    (wait-for (pay state side (make-eid state eid) card [(->c :credit trash-cost)])
                              (let [payment-str (:msg async-result)
                                    card (move state :corp target :rfg)]
                                (system-msg state side
                                            (str payment-str
                                                 " to remove " (:title target)
                                                 " from the game"))
                                (complete-with-result state side eid card)))))}}})

(defcard "Salvaged Vanadis Armory"
  {:events [{:event :damage
             :fake-cost [(->c :trash-can)]
             :optional
             {:waiting-prompt true
              :prompt "Trash Salvaged Vanadis Armory to force the Corp to trash the top cards of R&D?"
              :yes-ability {:async true
                            :cost [(->c :trash-can)]
                            :msg (msg "force the Corp to trash the top "
                                      (quantify (get-turn-damage state :runner) "card")
                                      " of R&D")
                            :effect (effect (mill state :corp eid :corp (get-turn-damage state :runner)))}}}]})

;; TODO - limit selection to what runner can play
(defcard "Same Old Thing"
  {:abilities [{:action true
                :async true
                :label "play an event in the heap"
                :cost [(->c :click 2) (->c :trash-can)]
                :change-in-game-state {:req (req (not (zone-locked? state :runner :discard))
                                                      (pos? (count (filter event? (:discard runner)))))}
                :prompt "Choose an event in the heap"
                :msg (msg "play " (:title target))
                :show-discard true
                :choices {:req (req (event? target)
                                         (in-discard? target)
                                         (can-play-instant? state side eid target {:base-cost [(->c :click 2)]}))}
                :effect (effect (play-instant state side eid target))}]})

(defcard "Scrubber"
  {:recurring 2
   :interactions {:pay-credits {:req (req (= :runner-trash-corp-cards (:source-type eid))
                                               (corp? target))
                                :type :recurring}}})

(defcard "Security Testing"
  (let [ability {:prompt (->msg-map :prompt_choose-a-server)
                 :label "Choose a server (start of turn)"
                 :skippable true
                 :choices (effect (concat servers [(->msg-map :choice_no-server)]))
                 :interactive (effect true)
                 :msg (simple-msg (if (msg-type? target :choice_no-server)
                                   :target-no-server
                                   {:effect/type :target-server
                                    :effect/server target}))
                 :req (req (:runner-phase-12 @state)
                                (not (used-this-turn? (:cid card) state)))
                 :effect (effect (when (not (msg-type? target :choice_no-server))
                                (update! state side (assoc card :card-target target))))}]
    {:events [(assoc ability :event :runner-turn-begins)
              (assoc
                (successful-run-replace-breach
                  {:mandatory true
                   :ability
                   {:msg "gain 2 [Credits]"
                    :async true
                    :effect (effect (gain-credits state side eid 2))}})
                :req (effect (when-let [card (get-card state card)]
                            (and (= (zone->name (:server context)) (:card-target card))
                                 (first-event? state side :successful-run
                                               (fn [targets]
                                                 (let [context (first targets)]
                                                   (= (zone->name (:server context))
                                                      (:card-target card)))))))))
              {:event :runner-turn-ends
               :silent true
               :effect (effect (update! state side (dissoc card :card-target)))}]
     :abilities [ability]}))

(defcard "Shadow Team"
  {:on-draw {:req (req (runner-can-pay-and-install? state side eid card)
                            (in-set-aside? card))
             :msg (msg "install itself")
             :async true
             :effect (effect (runner-install state side eid card))}
   :events [{:event :run
             :req (req (seq (:hand runner)))
             :msg :cost
             :cost [(->c :trash-from-hand 1)]}
            {:event :successful-run
             :req (req (#{:hq :rd :archives} (target-server context)))
             :msg (msg "destroy itself")
             :effect (effect (move state side card :destroyed))}]})

(defcard "Side Hustle"
  {:data {:counter {:credit 1}}
   :events [{:event :run
             :async true
             :interactive (effect (>= (get-counters card :credit) 5))
             :effect (effect (add-counter state side eid card :credit 1 nil))}
            {:event :counter-added
             :async true
             :interactive (effect true)
             :req (req (<= 6 (get-counters (get-card state card) :credit)))
             :automatic :draw-cards
             :msg (msg "gain " (get-counters (get-card state card) :credit) " [Credits], draw 1 card, and trash itself")
             :effect (effect
                       (wait-for
                         (take-credits state side (make-eid state eid) card :credit :all {:suppress-checkpoint true})
                         (wait-for (draw state side (make-eid state eid) 1 {:suppress-checkpoint true})
                                   (trash state side eid card {:cause-card card}))))}]})

(defcard "Smartware Distributor"
  (let [start-of-turn-ability {:once :per-turn
                               :automatic :gain-credits
                               :label "Take 1 [Credits] (start of turn)"
                               :req (req (:runner-phase-12 @state)
                                              (pos? (get-counters card :credit)))
                               :msg (simple-msg {:effect/type :gain-credits
                                                 :effect/count 1})
                               :async true
                               :effect (effect (take-credits state side eid card :credit 1))}]
    {:flags {:drip-economy (effect (pos? (get-counters card :credit)))}
     :abilities [{:action true
                  :cost [(->c :click 1)]
                  :msg "place 3 [Credits]"
                  :req (req (not (:runner-phase-12 @state)))
                  :async true
                  :effect (effect (add-counter state side eid card :credit 3))}
                 start-of-turn-ability]
     :events [(assoc start-of-turn-ability :event :runner-turn-begins)]}))

(defcard "Slipstream"
  {:events [{:event :pass-ice
             :optional
             {:req (req (rezzed? (get-card state (:ice context)))
                             (some #(and (ice? %)
                                         (not (protecting-same-server? (:ice context) %))
                                         (= run-position (card-index state %))
                                         (is-central? (second (get-zone %))))
                                   (all-installed state :corp)))
              :prompt (msg "Trash " (:title card) " to approach a piece of ice protecting a central server?")
              :yes-ability
              {:async true
               :effect
               (effect
                 (continue-ability
                   state side (let [passed-ice (:ice context)]
                     {:async true
                      :prompt "Choose a piece of ice protecting a central server at the same position"
                      :choices {:req (req (ice? target)
                                               (not (protecting-same-server? passed-ice target))
                                               (= run-position (card-index state target))
                                               (not (same-card? target passed-ice))
                                               (is-central? (second (get-zone target))))}
                      :msg (msg "approach " (card-str state target))
                      :effect (effect (wait-for (trash state side (make-eid state eid) card {:unpreventable true :cause-card card})
                                             (let [dest (second (get-zone target))]
                                               (swap! state
                                                      update :run
                                                      assoc :position (inc run-position) :server [dest])
                                               (set-next-phase state :approach-ice)
                                               (update-all-ice state side)
                                               (update-all-icebreakers state side)
                                               (continue-ability state side (offer-jack-out) card nil))))})
                   card nil))}}}]})

(defcard "Spoilers"
  {:events [{:event :agenda-scored
             :async true
             :interactive (effect true)
             :msg "trash the top card of R&D"
             :effect (effect (mill state :corp eid :corp 1))}]})

(defcard "Starlight Crusade Funding"
  {:on-install {:msg "ignore additional costs on Double events"
                :effect (effect (swap! state assoc-in [:runner :register :double-ignore-additional] true))}
   :events [{:event :runner-turn-begins
             :automatic :lose-clicks
             :msg "lose [Click] and ignore additional costs on Double events"
             :effect (effect (lose-clicks state :runner 1)
                          (swap! state assoc-in [:runner :register :double-ignore-additional] true))}]
   :leave-play (effect (swap! state update-in [:runner :register] dissoc :double-ignore-additional))})

(defcard "Stick and Poke"
  {:events [{:event :encounter-ice
             :req (req (first-event? state side :encounter-ice))
             :interactive (effect true)
             :effect (effect (register-lingering-effect
                            state side card
                            (let [ice (:ice context)]
                              {:duration :end-of-encounter
                               :type :additional-subroutines
                               :req (req (rezzed? target) (same-card? target ice))
                               :value {:position :front
                                       :subroutines
                                       [{:label "[Stick] Do 1 net damage. The Runner draws 1 card."
                                         :msg "Do 1 net damage"
                                         :async true
                                         :effect (effect (wait-for
                                                        (damage state side (make-eid state eid) :net 1)
                                                        (draw-loud state :runner eid card 1)))}]}})))}]})

(defcard "Stim Dealer"
  {:events [{:event :runner-turn-begins
             :async true
             :msg (msg (if (>= (get-counters card :power) 2)
                         "take 1 core damage"
                         "gain [Click]"))
             :effect (effect (if (>= (get-counters card :power) 2)
                            (wait-for (add-counter state side (make-eid state eid) card :power (- (get-counters card :power)))
                                      (damage state side eid :brain 1 {:unpreventable true :card card}))
                            (wait-for (add-counter state side (make-eid state eid) card :power 1)
                                      (gain-clicks state side 1)
                                      (effect-completed state side eid))))}]})

(defcard "Stoneship Chart Room"
  {:abilities [(draw-abi 2 nil {:cost [(->c :trash-can)]
                                :change-in-game-state {:req (req (seq (:deck runner)))}})
               {:label "Charge a card"
                :req (req (can-charge state side))
                :cost [(->c :trash-can)]
                :async true
                :effect (effect (continue-ability state side (charge-ability state side) card nil))}]})

(defcard "Street Magic"
  (letfn [(runner-break [unbroken-subs]
            {:prompt (->msg-map :prompt_choose-a-subroutine-to-resolve)
             :choices unbroken-subs
             :async true
             :effect (effect (let [sub (first (filter #(and (not (:broken %))
                                                         (= target (make-label (:sub-effect %))))
                                                   (:subroutines current-ice)))]
                            (wait-for (resolve-ability state :corp (make-eid state {:source current-ice :source-type :subroutine})
                                                       (:sub-effect sub) current-ice nil)
                                      (if (and (:run @state)
                                               (not (:ended (:end-run @state)))
                                               (rest unbroken-subs))
                                        (continue-ability
                                          state side
                                          (runner-break (remove-once #(= target %) unbroken-subs))
                                          card nil)
                                        (effect-completed state side eid)))))})]
    {:abilities [{:implementation "Effect is manually triggered"
                  :label "Choose subroutine order"
                  :req (req (pos? (count (remove :broken (:subroutines current-ice)))))
                  :async true
                  :msg (msg "choose the order the unbroken subroutines on "
                         (:title current-ice) " resolve")
                  :effect (effect (continue-ability state side (runner-break (unbroken-subroutines-choice current-ice)) card nil))}]}))

(defcard "Street Peddler"
  {:on-install {:interactive (effect (some #(card-flag? % :runner-install-draw true) (all-active state :runner)))
                :effect (effect (doseq [c (take 3 (:deck runner))]
                               (host state side (get-card state card) c {:facedown true})))}
   ;; req to use ability - can pay to install at least one of the cards
   :abilities [{:async true
                :fake-cost [(->c :trash-can)]
                :label "Install a hosted card"
                :change-in-game-state {:req (req (some #(and (not (event? (get-card state %)))
                                                             (runner-can-pay-and-install?
                                                               state side
                                                               (assoc eid :source card :source-type :runner-install)
                                                               (get-card state %)
                                                               {:cost-bonus -1
                                                                :no-toast true}))
                                                       (seq (:hosted card))))}
                :effect (effect (let [set-aside-cards (set-aside state side eid (:hosted card))]
                               (wait-for
                                 (pay state side (make-eid state eid) card (->c :trash-can))
                                 (continue-ability
                                   state side
                                   {:prompt "Choose a set-aside card to install"
                                    :waiting-prompt true
                                    :not-distinct true
                                    :async true
                                    :choices (effect (if-let [options (seq (filter #(and (not (event? %))
                                                                                      (runner-can-pay-and-install? state side (assoc eid :source card) % {:cost-bonus -1})) set-aside-cards))]
                                                    options
                                                    [(->msg-map :choice_done)]))
                                    :msg (msg (if (msg-type? target :choice_done)
                                                (str "trash " (enumerate-cards set-aside-cards :sorted))
                                                (str "install " (:title target) ", lowering its install cost by 1 [Credits]. "
                                                     (enumerate-cards (remove-once #(same-card? % target) set-aside-cards) :sorted)
                                                     " are trashed as a result")))
                                    :effect (effect (if (msg-type? target :choice_done)
                                                   (trash-cards state side (assoc eid :source card) (filter #(not (same-card? % target)) set-aside-cards) {:unpreventable true :cause-card card})
                                                   (wait-for (runner-install state side (make-eid  state (assoc eid :source card :source-type :runner-install)) target {:cost-bonus -1})
                                                             (trash-cards state side (assoc eid :source card) (filter #(not (same-card? % target)) set-aside-cards) {:unpreventable true :cause-card card}))))}
                                   card nil))))}]})

(defcard "Symmetrical Visage"
  {:events [{:event :runner-click-draw
             :req (req (genetics-trigger? state side :runner-click-draw))
             :msg "gain 1 [Credits]"
             :async true
             :effect (effect (gain-credits state side eid 1))}]})

(defcard "Synthetic Blood"
  {:events [{:event :damage
             :req (req (genetics-trigger? state side :damage))
             :msg "draw 1 card"
             :async true
             :effect (effect (draw state :runner eid 1))}]})

(defcard "Tallie Perrault"
  {:abilities [{:label "Draw 1 card for each bad publicity the Corp has"
                :async true
                :cost [(->c :trash-can)]
                :change-in-game-state {:req (req (pos? (count-bad-pub state)))}
                :effect (effect (draw state side eid (count-bad-pub state)))
                :msg (msg "draw " (quantify (count-bad-pub state) "card"))}]
   :events [{:event :play-operation
             :optional
             {:req (req (or (has-subtype? (:card context) "Black Ops")
                            (has-subtype? (:card context) "Gray Ops")))
              :waiting-prompt true
              :prompt "Give the Corp 1 bad publicity and take 1 tag?"
              :yes-ability {:msg "give the Corp 1 bad publicity and take 1 tag"
                            :async true
                            :effect (effect (wait-for (gain-bad-publicity state :corp (make-eid state eid) 1 {:suppress-checkpoint true})
                                              (gain-tags state :runner eid 1)))}}}]})

(defcard "Tech Trader"
  {:events [{:event :costs-paid
             :async true
             :interactive (effect true)
             :req (req (= :runner (:side context))
                            (->> context :payment (map :paid/type) (some #{:trash-can})))
             :msg "gain 1 [Credits]"
             :effect (effect (gain-credits state side eid 1))}]})

(defcard "Technical Writer"
  {:events [{:event :runner-install
             :silent true
             :req (req (or (hardware? (:card context))
                                (program? (:card context)))
                            (not (:facedown? context)))
             :msg "place 1 [Credits] on itself"
             :async true
             :effect (effect (add-counter state :runner eid card :credit 1))}]
   :abilities [{:action true
                :cost [(->c :click 1) (->c :trash-can)]
                :label "Take all hosted credits"
                :msg (msg "gain " (get-counters card :credit) " [Credits]")
                :async true
                :effect (effect (gain-credits state side eid (get-counters card :credit)))}]})

(defcard "Telework Contract"
  {:data {:counter {:credit 9}}
   :events [(trash-on-empty :credit)]
   :abilities [(take-n-credits-ability 3 "resource" {:action true
                                                     :cost [(->c :click 1)]
                                                     :once :per-turn})]})

(defcard "Temple of the Liberated Mind"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :label "Place 1 power counter"
                :msg "place 1 power counter on itself"
                :async true
                :effect (effect (add-counter state side eid card :power 1))}
               {:label "Gain [Click]"
                :cost [(->c :power 1)]
                :req (req (= (:active-player @state) :runner))
                :msg "gain [Click]" :once :per-turn
                :effect (effect (gain-clicks state side 1))}]})

(defcard "Temüjin Contract"
  {:data {:counter {:credit 20}}
   :on-install {:prompt (->msg-map :prompt_choose-a-server)
                :choices (effect servers)
                :msg (msg "target " target)
                :effect (effect (update! state side (assoc card :card-target target)))}
   :events [(trash-on-empty :credit)
            {:event :successful-run
             :automatic :gain-credits
             :req (req (= (zone->name (:server context)) (:card-target (get-card state card))))
             :msg (msg "gain " (min 4 (get-counters card :credit)) " [Credits]")
             :async true
             :effect (effect (take-credits state side eid card :credit 4))}]})

(defcard "The Archivist"
  {:static-abilities [(link+ 1)]
   :events [{:event :agenda-scored
             :interactive (effect true)
             :trace {:base 1
                     :req (req (or (has-subtype? (:card context) "Initiative")
                                   (has-subtype? (:card context) "Security")))
                     :unsuccessful
                     {:effect (effect (gain-bad-publicity state :corp 1)
                                      (system-msg state :corp (str "takes 1 bad publicity")))}}}]})

(defcard "The Artist"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :label "Gain 2 [Credits]"
                :msg "gain 2 [Credits]"
                :once :per-turn
                :once-key :artist-credits
                :async true
                :effect (effect (play-sfx state side "click-credit-2")
                                (gain-credits state side eid 2))}
               {:action true
                :cost [(->c :click 1)]
                :label "Install a program or piece of hardware"
                :req (req (some #(and (or (hardware? %)
                                          (program? %))
                                      (runner-can-pay-and-install? state side (assoc eid :source card) %  {:cost-bonus -1}))
                                (all-cards-in-hand* state :runner)))
                :prompt (->msg-map :prompt_choose-a-program-or-piece-of-hardware-to-install)
                :choices
                {:req (req (or (hardware? target)
                                    (program? target))
                                (in-hand*? state target)
                                (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus -1}))}
                :once :per-turn
                :once-key :artist-install
                :async true
                :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install)
                                                target {:msg-keys {:install-source card
                                                                   :display-source true}
                                                        :cost-bonus -1}))}]})

(defcard "The Back"
  {:implementation "Placing power counters is manual"
   ; :events [{:event :spent-credits-from-card
               ; :req (req (and (:run @state)
                                ; (hardware? target)
                                ; (not (used-this-turn? (:cid card) state))))
               ; :once :per-turn
               ; :async true
               ; :effect (effect (system-msg (str "places 1 power counter on " (:title card)))
                                 ; (add-counter card :power 1))}]
   :abilities [{:label "Manually place 1 power counter"
                :async true
                :effect (effect (system-msg state side (str "manually places 1 power counter on " (:title card)))
                             (add-counter state side eid card :power 1))}
               {:action true
                :label "Shuffle back cards with [Trash] abilities"
                :req (req (pos? (get-counters card :power))
                               (some has-trash-ability? (:discard runner))
                               (not (zone-locked? state :runner :discard)))
                :cost [(->c :click 1) (->c :remove-from-game)]
                :show-discard true
                :choices {:max (effect (* 2 (get-counters card :power)))
                          :req (req (runner? target)
                                         (in-discard? target)
                                         (has-trash-ability? target))}
                :msg (msg "shuffle " (enumerate-cards targets :sorted)
                          " into the stack")
                :async true
                :effect (effect (doseq [c targets] (move state side c :deck))
                             (shuffle! state side :deck)
                             (effect-completed state side eid))}]})

(defcard "The Black File"
  {:on-install {:msg "prevent the Corp from winning the game unless they are flatlined"}
   :static-abilities [{:type :cannot-win-on-points
                       :req (req (= :corp side)
                                      (< (get-counters card :power) 3))
                       :value true}]
   :events [{:event :runner-turn-begins
             :async true
             :effect (effect (if (<= 2 (get-counters card :power))
                            (do (move state side card :rfg)
                                (system-msg state side "removes The Black File from the game")
                                (check-win-by-agenda state side)
                                (effect-completed state side eid))
                            (add-counter state side eid card :power 1)))}]
   :on-trash {:effect (effect (check-win-by-agenda state side))}
   :leave-play (effect (check-win-by-agenda state side))})

(defcard "The Class Act"
  (let [draw-ability {:req (req (= :this-turn (installed? card)))
                      :async true
                      :interactive (effect true)
                      :automatic :pre-draw-cards ;; queue this before smaller draws
                      :msg "draw 4 cards"
                      :effect (effect (draw state :runner eid 4))}]
    {:events [(assoc draw-ability :event :corp-turn-ends)
              (assoc draw-ability :event :runner-turn-ends)
              {:event :pre-runner-draw
               :req (req (first-event? state :runner :pre-runner-draw)
                              (< 1 (count (:deck runner)))
                              (pos? (:count context)))
               :once :per-turn
               :once-key :the-class-act-put-bottom
               :async true
               :effect
               (effect (let [cards (set-aside-for-me state :runner eid (take (inc (:count context)) (:deck runner)))]
                      (continue-ability
                        state side
                        {:waiting-prompt true
                         :prompt (->msg-map :prompt_choose-a-card-to-add-to-the-bottom-of-stack)
                         :choices {:card #(some (fn [c] (same-card? c %)) cards)
                                   :all true}
                         :msg {:public (msg "add the " (verbal-card-index state target) " card on the top of the stack to the bottom")
                               :runner (msg "add the " (verbal-card-index state target) " card on the top of the stack (" (:title target) ") to the bottom")}
                         :effect (effect (doseq [c (reverse cards)]
                                        (move state :runner
                                              c :deck
                                              (if (same-card? c target) nil {:front true}))))}
                        card nil)))}]}))

(defcard "The Helpful AI"
  {:static-abilities [(link+ 1)]
   :abilities [{:msg (msg "give +2 strength to " (:title target))
                :label "pump icebreaker"
                :choices {:card #(and (has-subtype? % "Icebreaker")
                                      (installed? %))}
                :cost [(->c :trash-can)]
                :effect (effect (pump state side target 2 :end-of-turn))}]})

(defcard "The Masque A"
  {:abilities [{:action true
                :cost [(->c :click 1) (->c :trash-can)]
                :label "Make a run and gain [click]. If successful, draw 1 card"
                :prompt (->msg-map :prompt_choose-a-server)
                :choices (effect runnable-servers)
                :msg (msg "make a run on " target " and gain [click]")
                :async true
                :effect (effect
                          (gain-clicks state :runner 1)
                          (register-events
                            state side card
                            [{:event :successful-run
                              :automatic :draw-cards
                              :unregister-once-resolved true
                              :duration :end-of-run
                              :async true
                              :msg "draw 1 card"
                              :effect (effect (draw state :runner eid 1))}])
                          (make-run state side eid target card))}]})

(defcard "The Masque B"
  {:implementation "Successful run condition not implemented"
   :abilities [{:action true
                :cost [(->c :click 1) (->c :trash-can)]
                :label "Make a run and gain [click]. If successful, make another run on another server"
                :prompt (->msg-map :prompt_choose-a-server)
                :choices (effect runnable-servers)
                :msg (msg "make a run on " target " and gain [click]")
                :async true
                :effect (effect (gain-clicks state side 1)
                                (make-run state side eid target card))}]})

(defcard "The Nihilist"
  (let [corp-choice (choose-one-helper
                      {:player :corp}
                      [{:option "Trash the top card of R&D"
                        :req (req (seq (:deck corp)))
                        :ability {:msg "force the Corp to trash the top card of R&D"
                                  :async true
                                  :effect (effect (mill state :corp eid :corp 1))}}
                       {:option "The Runner draws 2 cards"
                        :ability {:msg "draw 2 cards"
                                  :async true
                                  :effect (effect (draw state :runner eid 2))}}])
        maybe-spend-2 {:event :runner-turn-begins
                       :skippable true
                       :interactive (effect true)
                       :optional
                       {:prompt "Spend 2 virus counters?"
                        :yes-ability
                        {:req (req (<= 2 (number-of-runner-virus-counters state)))
                         :async true
                         :effect (effect (wait-for (resolve-ability state side (make-eid state eid) (pick-virus-counters-to-spend 2) card nil)
                                                (if (:msg async-result)
                                                  (do (system-msg state side (str "spends " (:msg async-result)))
                                                      (continue-ability state side corp-choice card nil))
                                                  (effect-completed state side eid))))}}}]
    {:events [maybe-spend-2
              {:event :runner-install
               :once :per-turn
               :msg "place 2 virus counters on itself"
               :req (req (has-subtype? (:card context) "Virus"))
               :async true
               :effect (effect (add-counter state side eid card :virus 2))}]}))

(defcard "The Shadow Net"
  (letfn [(events [runner] (filter #(and (event? %) (not (has-subtype? % "Priority"))) (:discard runner)))]
    {:abilities [{:action true
                  :async true
                  :cost [(->c :click 1) (->c :forfeit)]
                  :req (req (pos? (count (events runner)))
                                 (not (zone-locked? state :runner :discard)))
                  :label "Play an event from the heap, ignoring all costs"
                  :prompt (->msg-map :prompt_choose-an-event-to-play)
                  :msg (msg "play " (:title target) " from the heap, ignoring all costs")
                  :choices (effect (cancellable (events runner) :sorted))
                  :effect (effect (play-instant state side eid target {:ignore-cost true}))}]}))

(defcard "The Source"
  {:static-abilities [{:type :advancement-requirement
                       :value 1}
                      {:type :steal-additional-cost
                       :value (effect (->c :credit 3))}]
   :events [{:event :agenda-scored
             :async true
             :effect (effect (trash state side eid card {:cause :runner-ability :cause-card card}))}
            {:event :agenda-stolen
             :async true
             :effect (effect (trash state side eid card {:cause :runner-ability :cause-card card}))}]})

(defcard "The Supplier"
  (let [ability {:label "Install a hosted card (start of turn)"
                 :skippable true
                 :prompt "Choose a hosted card to install"
                 :req (req (some #(runner-can-pay-and-install? state side (assoc eid :source card)
                                                               % {:cost-bonus -2})
                                 (:hosted card)))
                 :choices
                 {:req (req (= "The Supplier" (:title (:host target)))
                                 (runner? target)
                                 (runner-can-pay-and-install? state side (assoc eid :source card)
                                                              target {:cost-bonus -2}))}
                 :once :per-turn
                 :async true
                 :effect
                 (effect (if-not (runner-can-install? state side eid target nil)
                        (effect-completed state side eid)
                        (do (update! state side
                                     (-> card
                                         (assoc :supplier-installed (:cid target))
                                         (update-in [:hosted]
                                                    (fn [coll]
                                                      (remove-once #(same-card? % target) coll)))))
                            (runner-install state side (assoc eid :source card :source-type :runner-install)
                                            target {:cost-bonus -2
                                                    :msg-keys {:display-origin true
                                                               :install-source card}}))))}]
    {:flags {:drip-economy true}  ; not technically drip economy, but has an interaction with Drug Dealer
     :abilities [{:action true
                  :label "Host a resource or piece of hardware"
                  :cost [(->c :click 1)]
                  :keep-menu-open :while-clicks-left
                  :prompt (->msg-map :prompt_choose-a-card-in-grip)
                  :choices {:card #(and (or (hardware? %)
                                            (resource? %))
                                        (in-hand? %))}
                  :effect (effect (host state side card target))
                  :msg (msg "install and host " (:title target))}
                 ability]
     ; A card installed by The Supplier is ineligible to receive the turn-begins event for this turn.
     :suppress [{:event :runner-turn-begins
                 :req (req (= (:cid target) (:supplier-installed (get-card state card))))}]
     :events [(assoc ability :event :runner-turn-begins)
              {:event :runner-turn-ends
               :silent true
               :req (req (:supplier-installed card))
               :effect (effect (update! state side (dissoc card :supplier-installed)))}]}))

(defcard "The Turning Wheel"
  (letfn [(ttw-ab [name server]
            {:label (str "Access an additional card in " name)
             :cost [(->c :power 2)]
             :req (req run)
             :keep-menu-open :while-2-power-tokens-left
             :msg (msg "access 1 additional card from " name " for the remainder of the run")
             :effect (effect (register-events
                              state side card [(breach-access-bonus server 1 {:duration :end-of-run})]))})
          (ttw-bounce [name server]
            {:action true
             :label (str "Shortcut: Bounce " name)
             :cost [(->c :click 1)]
             :keep-menu-open :while-clicks-left
             :msg (msg "bounce off of " name " for a counter (shortcut)")
             :async true
             :effect (effect (swap! state assoc-in [:runner :register :made-click-run] true)
                          (swap! state update-in [:runner :register :unsuccessful-run] conj server)
                          (swap! state update-in [:runner :register :made-run] conj server)
                          (add-counter state :runner eid card :power 1))})]
    {:events [{:event :run-ends
               :req (req (not (:did-steal context))
                              (some #{:hq :rd} (:server context)))
               :async true
               :effect (effect (add-counter state side eid card :power 1))
               :silent true}]
     :abilities [(ttw-ab "R&D" :rd)
                 (ttw-ab "HQ" :hq)
                 (ttw-bounce "R&D" :rd)
                 (ttw-bounce "HQ" :hq)]}))

(defcard "The Twinning"
  {:events [{:event :spent-credits-from-card
             :req (req (letfn [(valid-ctx? [[{:keys [card] :as ctx} & rem]]
                                 (or (and (runner? card)
                                          (installed? card))
                                     (and rem (valid-ctx? rem))))]
                         (and (some #(valid-ctx? [%]) targets)
                              (first-event? state side :spent-credits-from-card valid-ctx?))))
             :once-per-instance true
             :async true
             :msg "place a power counter on itself"
             :effect (effect (add-counter state :runner eid card :power 1 {:placed true}))}
            {:event :breach-server
             :automatic :pre-breach
             :async true
             :interactive (effect true)
             :req (req (#{:rd :hq} (:server context)))
             :change-in-game-state {:silent true :req (req (pos? (get-counters card :power)))}
             :effect (effect
                       (let [target-server (:server context)]
                         (continue-ability
                           state side
                           {:prompt (msg "How many additional " (zone->name target-server) " accesses do you want to make?")
                            :choices {:number (effect (min 2 (get-counters card :power)))
                                      :default (effect (min 2 (get-counters card :power)))}
                            :msg (msg "access " (quantify target "additional card") " from "
                                      (zone->name target-server))
                            :async true
                            :effect (effect (access-bonus state side target-server (max 0 target))
                                            (add-counter state :runner eid card :power (- target) {:placed true}))}
                           card nil)))}]})

(defcard "Theophilius Bagbiter"
  {:static-abilities [(runner-hand-size+ (effect (:credit runner)))]
   :on-install {:async true
                :effect (effect (swap! state assoc-in [:runner :hand-size :base] 0)
                             (lose-credits state :runner eid :all))}
   :leave-play (effect (swap! state assoc-in [:runner :hand-size :base] 5))})

(defcard "Thunder Art Gallery"
  (let [first-event-check (fn [state fn1 fn2]
                            (and (fn1 state :runner :runner-lose-tag (fn [[context]] (= :runner (:side context))))
                                 (fn2 state :runner :runner-prevent (fn [[context]] (= :tag (:type context))))))
        ability {:async true
                 :prompt (->msg-map :prompt_choose-a-card-in-grip)
                 :waiting-prompt true
                 :choices {:req (req (runner? target)
                                          (in-hand? target)
                                          (not (event? target))
                                          (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus -1}))}
                 :effect (effect (runner-install state side (assoc eid
                                                        :source card
                                                        :source-type :runner-install)
                                                 target {:cost-bonus -1
                                                         :msg-keys {:install-source card
                                                                    :display-origin true}}))}]
    {:events [(assoc ability
                     :event :runner-lose-tag
                     :req (effect (and (first-event-check state first-event? no-event?)
                                    (= side :runner))))
              (assoc ability
                     :event :runner-prevent
                     :req (effect (and (first-event-check state no-event? first-event?)
                                    (= :tag (:type context)))))]}))

(defcard "Tri-maf Contact"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :msg "gain 2 [Credits]"
                :once :per-turn
                :async true
                :effect (effect (play-sfx state side "click-credit-2")
                                (gain-credits state side eid 2))}]
   :on-trash {:async true
              :effect (effect (damage state side eid :meat 3 {:unboostable true :card card}))}})

(defcard "Trickster Taka"
  (companion-builder
    ;; companion-builder: pay-credits req
    (effect (and (= :ability (:source-type eid))
              (program? target)
              run))
    ;; companion-builder: turn-ends-ability
    (choose-one-helper
      [{:option {:msg/type :choice_take-tags
                 :msg/count 1}
        :ability {:msg "take 1 tag"
                  :async true
                  :effect (effect (gain-tags state :runner eid 1))}}
       {:option {:msg/type :choice_trash
                 :msg/card "Trickster Taka"}
        :ability {:msg "trash itself"
                  :async true
                  :effect (effect (trash state :runner eid card {:cause-card card}))}}])
    ;; companion-builder: ability
    {:req (req (pos? (get-counters (get-card state card) :credit))
                    run
                    (not (:successful run))
                    (not (:unsuccessful run)))
     :msg "take 1 [Credits]"
     :async true
     :effect (effect (spend-credits state side eid card :credit 1))}))

(defcard "Tsakhia \"Bankhar\" Gantulga"
  (let [sub {:variable true
             :sub-effect {:effect (effect (damage state :corp eid :net 1 {:card card :cause :subroutine}))
                          :label "Do 1 net damage"
                          :async true
                          :msg "do 1 net damage"}}
        matches-server (fn [target card state side]
                         (= (:card-target card)
                            (zone->name (second (get-zone target)))))
        ability {:prompt (->msg-map :prompt_choose-a-server)
                 :label "Choose a server (start of turn)"
                 :skippable true
                 :choices (effect (concat servers [(->msg-map :choice_no-server)]))
                 :interactive (effect true)
                 :waiting-prompt true
                 :msg (simple-msg (if (msg-type? target :choice_no-server)
                                   :target-no-server
                                   {:effect/type :target-server
                                    :effect/server target}))
                 :req (req (:runner-phase-12 @state)
                                (not (used-this-turn? (:cid card) state)))
                 :effect (effect (when (not (msg-type? target :choice_no-server))
                                (update! state side (assoc card :card-target target))))}]
    {:events [(assoc ability :event :runner-turn-begins)
              {:event :encounter-ice
               :req (req (matches-server (:ice target) card state side)
                           (first-event? state side :encounter-ice #(matches-server (:ice (first %)) card state side)))
               :effect (effect
                         (register-events
                           state side card
                           (let [target-ice (:ice context)]
                             [{:event :pre-resolve-subroutine
                               :duration :end-of-encounter
                               :async true
                               :req (req (get-card state target-ice))
                               :msg "force the Corp to resolve \"[Subroutine] Do 1 net damage\""
                               :effect (effect (update-current-encounter state :replace-subroutine sub)
                                            (effect-completed state side eid))}])))}
              {:event :runner-turn-ends
               :silent true
               :effect (effect (update! state side (dissoc card :card-target)))}]
     :abilities [ability]}))

(defcard "Tyson Observatory"
  {:abilities [{:action true
                :prompt (->msg-map :prompt_choose-a-piece-of-hardware)
                :msg (msg "add " (:title target) " to [their] Grip")
                :label "Search stack for a piece of hardware"
                :choices (effect (cancellable (filter hardware? (:deck runner)) :sorted))
                :cost [(->c :click 2)]
                :cancel (assoc fail-to-find!
                               :cost [(->c :click 2)]
                               :msg "shuffle the stack")
                :keep-menu-open :while-2-clicks-left
                :change-in-game-state {:req (req (seq (:deck runner)))}
                :effect (effect (trigger-event state side :searched-stack)
                                (shuffle! state side :deck)
                                (move state side target :hand))}]})

(defcard "Underdome Irregulars"
  {:events [{:event :runner-action-phase-ends
             :interactive (effect true)
             :async true
             :effect (effect
                       (continue-ability
                         state side
                         (if (no-event? state :corp :rez #(ice? (:card (first %))))
                           {:msg "trash itself"
                            :async true
                            :effect (effect (trash state side eid card))}
                           (choose-one-helper
                             {:interactive (effect true)}
                             [{:option {:msg/type :choice_draw-cards
                                        :msg/count 2}
                               :ability {:change-in-game-state {:silent true :req (req (seq (get-in @state [:runner :deck])))}
                                         :msg "draw 2 cards"
                                         :async true
                                         :effect (effect (draw state side eid 2))}}
                              {:option {:msg/type :choice_remove-tags
                                        :msg/count 1}
                               :ability {:change-in-game-state {:silent true :req (req tagged)}
                                         :msg "remove 1 tag"
                                         :async true
                                         :effect (effect (lose-tags state side eid 1))}}]))
                         card nil))}]})

(defcard "Underworld Contact"
  (let [ability {:label "Gain 1 [Credits] (start of turn)"
                 :once :per-turn
                 :automatic :gain-credits
                 :async true
                 :effect (effect (if (and (<= 2 (get-link state))
                                         (:runner-phase-12 @state))
                                (do (system-msg state :runner (str "uses " (:title card) " to gain 1 [Credits]"))
                                    (gain-credits state :runner eid 1))
                                (effect-completed state side eid)))}]
    {:flags {:drip-economy true}
     :abilities [ability]
     :events [(assoc ability :event :runner-turn-begins)]}))

(defcard "Urban Art Vernissage"
  (let [is-eligible?
          (fn [cr] (and (program? cr)
                        (has-subtype? cr "Trojan")
                        (not (has-subtype? cr "Virus"))))
        ability {:async true
                 :label "Return a non-virus trojan program to the grip"
                 :once :per-turn
                 :req (req (some is-eligible? (all-installed-runner state)))
                 :choices {:req (req (runner? target)
                                          (installed? target)
                                          (is-eligible? target))}
                 :msg (msg "add " (:title target) " to the grip and place 2 [Credits] on itself")
                 :effect (effect (move state side target :hand)
                              (add-counter state side eid card :credit 2))}]
    {:interactions {:pay-credits {:req (req (= :runner-install (:source-type eid)))
                                  :type :credit}}
     :flags {:runner-phase-12 (effect (some is-eligible? (all-installed-runner state)))}
     :events [(assoc ability
                     :skippable true
                     :event :runner-turn-begins
                     :interactive (effect true))]
     :abilities [ability]}))

(defcard "Utopia Shard"
  (shard-constructor "Utopia Shard" :hq "force the Corp to discard 2 cards from HQ at random"
                     (effect (trash-cards state :corp eid (take 2 (shuffle (:hand corp))) {:cause-card card}))))

(defcard "Valentina Ferreira Carvalho"
  {:on-install (choose-one-helper
                 {:req (req (threat-level 3 state)
                                (= (:active-player @state) :runner))
                  :optional true
                  :no-wait-msg true}
                 [{:option {:msg/type :choice_remove-tags
                            :msg/count 1}
                   :req (req tagged)
                   :ability {:msg "remove 1 tag"
                             :async true
                             :effect (effect (lose-tags state :runner eid 1))}}
                  {:option {:msg/type :choice_gain-credits
                            :msg/credits 2}
                   :ability {:msg "gain 2 [Credits]"
                             :async true
                             :effect (effect (gain-credits state :runner eid 2))}}])
   :events [{:event :runner-lose-tag
             :req (req (= :runner (:side context))
                            (pos? (:amount context)))
             :msg "gain 1 [Credits]"
             :async true
             :interactive (effect true)
             :effect (effect (gain-credits state :runner eid 1))}]})

(defcard "Verbal Plasticity"
  {:events [{:event :runner-click-draw
             :req (req (genetics-trigger? state side :runner-click-draw))
             :msg "draw 1 additional card"
             :effect (effect (click-draw-bonus state side 1))}]})

(defcard "Virus Breeding Ground"
  {:events [{:event :runner-turn-begins
             :async true
             :effect (effect (add-counter state side eid card :virus 1))}]
   :abilities [{:action true
                :cost [(->c :click 1)]
                :label "move hosted virus counter"
                :change-in-game-state {:req (req (pos? (get-counters card :virus)))}
                :async true
                :effect (effect (continue-ability
                               state side
                               {:msg (msg "move 1 virus counter to " (:title target))
                                :choices {:not-self true
                                          :card #(pos? (get-virus-counters state %))}
                                :async true
                                :effect (effect (move-virus-counter state side eid card target 1))}
                               card nil))}]})

(defcard "Wasteland"
  {:events [{:event :runner-trash
             :once-per-instance true
             :req (req (letfn [(valid-ctx?
                                 [targets]
                                 (some
                                   (every-pred installed? runner? (complement condition-counter?))
                                   (map :card targets)))]
                         (and (valid-ctx? targets)
                              (first-event? state side :runner-trash valid-ctx?))))
             :msg "gain 1 [Credits]"
             :async true
             :effect (effect (gain-credits state side eid 1))}]})

(defcard "Whistleblower"
  {:events [{:event :successful-run
             :skippable true
             :optional
             {:autoresolve (get-autoresolve :auto-fire)
              :prompt "Name an agenda?"
              :yes-ability
              {:async true
               :prompt "Name an agenda"
               :choices {:card-title (effect (and (corp? target)
                                               (agenda? target)))}
               :effect (effect (system-msg state side (str "trashes " (:title card)
                                                " to use " (:title card)
                                                " to name " (:title target)))
                               (register-events
                                 state side card
                                 (let [named-agenda target]
                                   [{:event :access
                                     :duration :end-of-run
                                     :unregister-once-resolved true
                                     :async true
                                     :req (req (and
                                                 (= (:title (:accessed-card context)) named-agenda)
                                                 (can-steal? state side (:accessed-card context))))
                                     :effect (effect (steal state side eid (:accessed-card context)))}]))
                               (trash state side eid card {:unpreventable true :cause-card card}))}}}]
   :abilities [(set-autoresolve :auto-fire "Whistleblower")]})

(defcard "Wireless Net Pavilion"
  {:implementation "[Erratum] Should be unique"
   :static-abilities [{:type :card-ability-additional-cost
                       :req (req (same-card? (:card context) (:basic-action-card corp))
                                      (= "Trash 1 resource if the Runner is tagged"
                                         (:label (:ability context))))
                       :value (->c :credit 2)}]})

(defcard "Woman in the Red Dress"
  (let [ability {:msg (msg "reveal " (:title (first (:deck corp))) " from the top of R&D")
                 :label "Reveal the top card of R&D (start of turn)"
                 :once :per-turn
                 :req (req (:runner-phase-12 @state))
                 :async true
                 :effect (effect (wait-for
                                (reveal state side (make-eid state eid) (first (:deck corp)))
                                (continue-ability
                                  state side
                                  {:optional
                                   {:player :corp
                                    :waiting-prompt true
                                    :prompt (msg "Draw " (:title (first (:deck corp))) "?")
                                    :yes-ability
                                    {:async true
                                     :effect (effect (system-msg state side (str "draws " (:title (first (:deck corp)))))
                                                     (draw state side eid 1))}
                                    :no-ability
                                    {:effect (effect (system-msg state side (str "declines to use " (:title card))))}}}
                                  card nil)))}]
    {:events [(assoc ability :event :runner-turn-begins)]
     :abilities [ability]}))

(defcard "Word on the Street"
  {:events [{:event :pre-agenda-scored
             :req (req (= :this-turn (:installed (:scored-card context))))
             :msg "add itself to the score area as an agenda worth -1 agenda points"
             :display-side :corp
             :effect (effect (let [fake-gendie (as-agenda state :corp card -1)]
                            (update! state :corp (assoc-in fake-gendie [:flags :cannot-forfeit] true))))}
            {:event :agenda-scored
             :msg "trash itself, gain 4 [Credits] and draw a card"
             :effect (effect (wait-for
                            (trash state side (make-eid state eid) card {:suppress-checkpoint true})
                            (wait-for
                              (gain-credits state side (make-eid state eid) 4 {:suppress-checkpoint true})
                              (draw state side eid 1))))
             :async true}]})

(defcard "Wyldside"
  (let [ab {:msg "draw 2 cards and lose [Click]"
            :once :per-turn
            :async true
            :effect (effect (lose-clicks state side 1)
                         (draw state side eid 2))}]
    {:flags {:runner-turn-draw true
             :runner-phase-12 (effect (< 1 (count (filter #(card-flag? % :runner-turn-draw true)
                                                       (cons (get-in @state [:runner :identity])
                                                             (all-active-installed state :runner))))))}
     :events [(assoc ab
                     :event :runner-turn-begins
                     :automatic :lose-clicks
                     :interactive (effect true))]
     :abilities [ab]}))

(defcard "Xanadu"
  {:static-abilities [{:type :rez-cost
                       :req (req (ice? target))
                       :value 1}]})

(defcard "Zona Sul Shipping"
  (trash-when-tagged
    "Zona Sul Shipping"
    {:events [{:event :runner-turn-begins
               :automatic :gain-credits
               :async true
               :effect (effect (add-counter state side eid card :credit 1))}]
     :abilities [(take-all-credits-ability {:action true
                                            :cost [(->c :click 1)]})]}))
