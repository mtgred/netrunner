(ns game.cards.events
  (:require
   [clojure.set :as set]
   [clojure.string :as str]
   [game.core.access :refer [access-card breach-server get-only-card-to-access
                             num-cards-to-access]]
   [game.core.agendas :refer [update-all-agenda-points]]
   [game.core.bad-publicity :refer [gain-bad-publicity]]
   [game.core.board :refer [all-active-installed all-installed server->zone]]
   [game.core.card :refer [agenda? asset? card-index condition-counter? corp?
                           event? facedown? faceup? get-card get-counters
                           get-nested-host get-title get-zone hardware?
                           has-subtype? ice? identity? in-discard? in-hand?
                           installed? is-type? operation? program? resource?
                           rezzed? runner? same-faction? upgrade?]]
   [game.core.charge :refer [can-charge charge-ability charge-card]]
   [game.core.checkpoint :refer [fake-checkpoint]]
   [game.core.choose-one :refer [choose-one-helper cost-option]]
   [game.core.cost-fns :refer [play-cost rez-cost]]
   [game.core.damage :refer [damage]]
   [game.core.def-helpers :refer [all-cards-in-hand* breach-access-bonus
                                  defcard drain-credits draw-abi
                                  gain-credits-ability in-hand*? make-icon
                                  offer-jack-out reorder-choice
                                  run-any-server-ability
                                  run-central-server-ability
                                  run-remote-server-ability run-server-ability
                                  run-server-from-choices-ability scry
                                  tutor-abi with-revealed-hand]]
   [game.core.drawing :refer [draw]]
   [game.core.effects :refer [register-lingering-effect]]
   [game.core.eid :refer [complete-with-result effect-completed make-eid
                          make-result]]
   [game.core.engine :refer [checkpoint not-used-once? pay register-events
                             register-pending-event resolve-ability
                             trigger-event trigger-event-simult
                             unregister-events]]
   [game.core.events :refer [first-event? first-run-event? run-event-count
                             run-events turn-events]]
   [game.core.expose :refer [expose]]
   [game.core.finding :refer [find-cid find-latest]]
   [game.core.flags :refer [any-flag-fn? can-rez? can-trash?
                            clear-all-flags-for-card! clear-run-flag!
                            clear-turn-flag! in-corp-scored?
                            register-run-flag! register-turn-flag!
                            zone-locked?]]
   [game.core.gaining :refer [gain gain-clicks gain-credits lose lose-clicks
                              lose-credits]]
   [game.core.hand-size :refer [corp-hand-size+ hand-size]]
   [game.core.hosting :refer [host]]
   [game.core.ice :refer [get-strength pump pump-all-icebreakers
                          update-all-ice update-breaker-strength]]
   [game.core.identities :refer [disable-identity]]
   [game.core.initializing :refer [card-init make-card]]
   [game.core.installing :refer [install-as-condition-counter install-locked?
                                 runner-can-install?
                                 runner-can-pay-and-install? runner-install]]
   [game.core.link :refer [get-link]]
   [game.core.mark :refer [identify-mark-ability mark-changed-event]]
   [game.core.memory :refer [available-mu]]
   [game.core.moving :refer [as-agenda flip-facedown forfeit mill move
                             swap-ice trash trash-cards]]
   [game.core.payment :refer [->c can-pay? cost-target x-cost-value]]
   [game.core.play-instants :refer [play-instant]]
   [game.core.prevention :refer [damage-type prevent-damage prevent-end-run
                                 prevent-up-to-n-damage prevent-up-to-n-tags
                                 preventable?]]
   [game.core.prompts :refer [cancellable clear-wait-prompt]]
   [game.core.props :refer [add-counter add-prop]]
   [game.core.revealing :refer [reveal reveal-loud]]
   [game.core.rezzing :refer [derez get-rez-cost rez]]
   [game.core.runs :refer [bypass-ice gain-next-run-credits get-runnable-zones
                           make-run prevent-access
                           successful-run-replace-breach total-cards-accessed]]
   [game.core.sabotage :refer [sabotage-ability]]
   [game.core.say :refer [system-msg]]
   [game.core.servers :refer [central->name is-remote? remote->name
                              target-server unknown->kw zone->name
                              zones->sorted-names]]
   [game.core.set-aside :refer [get-set-aside set-aside]]
   [game.core.shuffling :refer [fail-to-find! shuffle! shuffle-into-deck]]
   [game.core.tags :refer [gain-tags gain-tags-ability lose-tags]]
   [game.core.threat :refer [threat-level]]
   [game.core.to-string :refer [card-str]]
   [game.core.toasts :refer [toast]]
   [game.core.update :refer [update!]]
   [game.core.virus :refer [get-virus-counters]]
   [game.macros :refer [continue-ability effect msg req wait-for]]
   [game.utils :refer :all]
   [jinteki.i18n :refer [->msg-map msg-type? msg-with-cost simple-msg]]
   [jinteki.utils :refer :all]
   [jinteki.validator :refer [legal?]]))

(defn- cutlery
  [subtype]
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :subroutines-broken
             :async true
             :req (req (let [pred (every-pred :all-subs-broken #(has-subtype? (:ice %) subtype))]
                         (and (pred context)
                              ;; don't need to show messages if the ice is already trashed!
                              (get-card state (:ice context))
                              (first-run-event? state side :subroutines-broken #(pred (first %))))))
             :msg (msg-with-cost
                    {:effect/type :trash-card
                     :effect/card-str (:ice context)})
             :effect (effect (trash state side eid (:ice context) {:cause-card card}))}]})

;; Card definitions

(defcard "Account Siphon"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [(successful-run-replace-breach
              {:target-server :hq
               :this-card-run true
               :ability (drain-credits :runner :corp 5 2 2)})]})

(defcard "Aircheck"
  {:makes-run true
   :data {:counter {:credit 4}}
   :interactions {:pay-credits {:req (req run) :type :credit}}
   :static-abilities [{:type :cannot-pay-credits-from-pool
                       :req (req (= :runner side))
                       :value true}
                      {:type :cannot-lose-credits
                       :req (req (= :runner side))
                       :value true}]
   :on-play (run-server-from-choices-ability
              ["HQ" "R&D"]
              {:events [{:event :run-ends
                         :unregister-once-resolved true
                         :req (req (:successful context)
                                        this-card-run
                                        (or (= [:hq] (:server context))
                                            (= [:rd] (:server context))))
                         :prompt (->msg-map :prompt_choose-a-remote-server-to-run)
                         :choices (effect (cancellable
                                         (->> runnable-servers
                                              (map unknown->kw)
                                              (filter is-remote?)
                                              (map remote->name))))
                         :msg (simple-msg
                                {:effect/type :make-a-run-on
                                 :effect/server target})
                         :async true
                         :effect (effect (make-run state side eid target card))}]})})

(defcard "Always Have a Backup Plan"
  {:makes-run true
   :on-play {:prompt (->msg-map :prompt_choose-a-server)
             :change-in-game-state (effect (seq runnable-servers))
             :choices (effect runnable-servers)
             :async true
             :msg (simple-msg
                    {:effect/type :make-a-run-on
                     :effect/server target})
             :effect (effect (wait-for (make-run state side (make-eid state eid) target card)
                                    (let [card (get-card state card)
                                          run-again (get-in card [:special :run-again])]
                                      (if run-again
                                        (make-run state side eid run-again card {:ignore-costs true})
                                        (effect-completed state side eid)))))}
   :events [{:event :run-ends
             :optional {:req (req (not (get-in card [:special :run-again]))
                                       (:unsuccessful target))
                        :prompt "Make another run on the same server?"
                        :yes-ability
                        {:effect (effect (let [last-run (get-in @state [:runner :register :last-run])
                                            attacked-server (first (:server last-run))
                                            ice (:ice (ffirst (run-events last-run :encounter-ice)))]
                                        (update! state side (update card :special
                                                                    assoc
                                                                    :run-again attacked-server
                                                                    :run-again-ice ice))))}}}
            {:event :encounter-ice
             :automatic :bypass
             :once :per-run
             :req (req (get-in card [:special :run-again])
                            (same-card? (:ice context) (get-in card [:special :run-again-ice])))
             :msg (simple-msg
                    {:effect/type :bypass-ice
                     :effect/card-str (:ice context)})
             :effect (effect (bypass-ice state))}]})

(defcard "Amped Up"
  {:on-play
   {:msg (simple-msg
           {:effect/type :gain-clicks
            :effect/count 3}
           {:effect/type :suffer-core-damage
            :effect/value 1})
    :async true
    :effect (effect (gain-clicks state side 3)
                    (damage state side eid :brain 1 {:unpreventable true :card card}))}})

(defcard "Another Day, Another Paycheck"
  {:events [{:event :agenda-stolen
             :trace {:base 0
                     :unsuccessful
                     {:async true
                      :effect (effect (gain-credits state :runner eid (+ (:agenda-point runner) (:agenda-point corp))))
                      :msg (simple-msg
                            {:effect/type :gain-credits
                             :effect/count (+ (:agenda-point runner) (:agenda-point corp))})}}}]})

(defcard "Apocalypse"
  (let [corp-trash {:async true
                    :effect (effect
                             (let [ai (all-installed state :corp)
                                   onhost (filter #(= [:onhost] (:zone %)) ai)
                                   ;; trash cards from right to left
                                   ;; otherwise, auto-killing servers would move the cards to the next server
                                   ;; so they could no longer be trashed in the same loop
                                   unhosted (->> ai
                                                 (remove #(= [:onhost] (:zone %)))
                                                 (sort-by #(vec (:zone %)))
                                                 (reverse))
                                   allcorp (concat onhost unhosted)]
                               (trash-cards state :runner eid allcorp {:cause-card card})))}
        runner-facedown {:effect (effect (let [installedcards (all-active-installed state :runner)
                                            ishosted (fn [c] (= '(:onhost) (get c :zone)))
                                            hostedcards (filter ishosted installedcards)
                                            nonhostedcards (remove ishosted installedcards)]
                                        (doseq [oc hostedcards
                                                :let [c (get-card state oc)]
                                                :when (not (condition-counter? c))]
                                          (flip-facedown state side c))
                                        (doseq [oc nonhostedcards
                                                :let [c (get-card state oc)]]
                                          (flip-facedown state side c))))}]
    {:on-play {:req (req (some #{:hq} (:successful-run runner-reg))
                              (some #{:rd} (:successful-run runner-reg))
                              (some #{:archives} (:successful-run runner-reg)))
               :async true
               :msg (simple-msg
                     :trash-all-installed-corp
                     :turn-all-installed-runner-facedown)
               :effect (effect (wait-for
                              (resolve-ability state side (make-eid state eid) corp-trash card nil)
                              (continue-ability state side runner-facedown card nil)))}}))

(defcard "Ashen Epilogue"
  {:on-play
   {:msg (simple-msg
          (if (zone-locked? state :runner :discard)
            :shuffle-grip-into-stack
            :shuffle-grip-and-heap-into-stack))
    :rfg-instead-of-trashing true
    :async true
    :effect (effect (shuffle-into-deck state :runner :hand :discard)
                 (let [top-5 (take 5 (get-in @state [:runner :deck]))]
                   (doseq [c top-5]
                     (move state side c :rfg))
                   (system-msg state side
                               {:msg/type :msg_rfg-n-cards-from-stack
                                :msg/count (count top-5)
                                :msg/card-strs top-5})
                   (draw state :runner eid 5 {:loud true})))}})

(defcard "Bahia Bands"
  (let [all [{:label "draw 2 cards"
              :msg (simple-msg
                     {:effect/type :draw-cards
                      :effect/count 2})
              :async true
              :effect (effect (draw state side eid 2))}
             {:label "install a card from the grip, paying 1 [Credits] less"
              :msg (simple-msg
                     {:effect/type :install-from-grip-with-discount
                      :effect/title (get-title card)
                      :effect/discount 1})
              :req (req (not (install-locked? state side)))
              :async true
              :effect (effect (continue-ability
                                state side
                                {:prompt (->msg-map :prompt_choose-a-card-to-install)
                                 :waiting-prompt true
                                 :choices {:req (req (or (hardware? target)
                                                       (program? target)
                                                       (resource? target))
                                                  (in-hand*? state target)
                                                  (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus -1}))}
                                 :async true
                                 :effect (effect (runner-install state side (assoc eid :source card
                                                                              :source-type :runner-install)
                                                   target {:cost-bonus -1
                                                           :msg-keys {:install-source card
                                                                      :display-origin true}}))}
                                card nil))}
             {:label "remove 1 tag"
              :msg (simple-msg
                     {:effect/type :remove-tags
                      :effect/count 1})
              :async true
              :effect (effect (lose-tags state side eid 1))}
             {:label "place 4 [Credits] for paying trash costs"
              :msg (simple-msg
                     {:effect/type :place-credits-on-self-for-trash-costs
                      :effect/credits 4})
              :async true
              :effect (effect (add-counter state side eid (get-card state card) :credit 4 nil))}]
        choice (fn choice [abis rem]
                 {:prompt {:msg/type :prompt_choose-an-ability-to-resolve-remaining
                           :msg/count rem}
                  :waiting-prompt true
                  :choices (mapv #(capitalize (:label %)) abis)
                  :async true
                  :effect (effect
                            (let [chosen (some #(when (= target (capitalize (:label %))) %) abis)]
                              (wait-for
                                (resolve-ability state side (make-eid state eid) chosen card nil)
                                (continue-ability state side
                                  (when (< 1 rem)
                                    (choice (remove-once #(= % chosen) abis) (dec rem)))
                                  card nil))))})]
    {:makes-run true
     :on-play (run-any-server-ability)
     :interactions {:pay-credits {:req (req (= :runner-trash-corp-cards (:source-type eid))
                                               (corp? target))
                                  :type :credit}}
     :events [{:event :successful-run
               :interactive (effect true)
               :async true
               :req (req this-card-run)
               :effect (effect (continue-ability
                              state side
                              (choice all 2)
                              card nil))}]}))

(defcard "Because I Can"
  {:makes-run true
   :on-play run-remote-server-ability
   :events [(successful-run-replace-breach
              {:target-server :remote
               :this-card-run true
               :ability
               {:msg (simple-msg
                       {:effect/type :shuffle-cards-in-server-into-rd
                        :effect/server (first (:server run))})
                :label "shuffle all cards in the server into R&D"
                :effect (effect (doseq [c (:content run-server)]
                               (move state :corp c :deck))
                             (shuffle! state :corp :deck))}})]})

(defcard "Beta Build"
  {:makes-run true
   :on-play {:async true
             :effect
             (effect (wait-for
                       [installed-card
                        (resolve-ability
                          state side (make-eid state eid)
                          {:prompt "Install a non-virus program"
                           :choices (effect (cancellable (filterv #(and (program? %)
                                                                        (not (has-subtype? % "Virus"))
                                                                        (runner-can-install? state side eid % {:no-toast true}))
                                                                  (:deck runner))))
                           :async true
                           :effect (effect (runner-install state side eid target {:ignore-all-cost :true
                                                                                  :msg-keys {:display-origin true
                                                                                             :source-card card}}))}
                          card nil)]
                       (continue-ability state side
                          (run-any-server-ability
                            {:events [{:event :run-ends
                                       :unregister-once-resolved true
                                       :duration :end-of-run
                                       :interactive (effect true)
                                       :automatic :last
                                       :change-in-game-state {:silent true
                                                              :req (req (get-card state installed-card))}
                                      :msg (simple-msg
                                             {:effect/type :add-card-to-top-of-stack
                                              :effect/card-str installed-card})
                                       :effect (effect (move state side installed-card :deck {:front true}))}]})
                          card nil)))}})

(defcard "Black Hat"
  {:on-play
   {:trace
    {:base 4
     :unsuccessful
     {:effect (effect (register-events
                        state side card [(breach-access-bonus :rd 2 {:duration :end-of-turn})
                              (breach-access-bonus :hq 2 {:duration :end-of-turn})]))}}}})

(defcard "Blackmail"
  {:makes-run true
   :on-play {:req (req (has-bad-pub? state))
             :prompt (->msg-map :prompt_choose-a-server)
             :change-in-game-state {:req (req (seq runnable-servers))}
             :choices (effect runnable-servers)
             :msg (simple-msg :prevent-ice-rezzed-during-run)
             :async true
             :effect (effect (register-run-flag!
                               state side card
                               :can-rez
                               (fn [state _side card]
                                 (if (ice? card)
                                   ((constantly false)
                                    (toast state :corp "Cannot rez ice on this run due to Blackmail"))
                                   true)))
                             (make-run state side eid target card))}})

(defcard "Blueberry!™ Diesel"
  {:on-play {:async true
             :change-in-game-state {:req (req (seq (:deck runner)))}
             :prompt "Move a card to the bottom of the stack?"
             :not-distinct true
             :choices (effect (conj (vec (take 2 (:deck runner))) (->msg-map :choice_no)))
             :effect (effect (when-not (msg-type? target :choice_no)
                            (move state side target :deck))
                          (system-msg state side
                                      (str "looks at the top 2 cards of the stack"
                                           (when-not (msg-type? target :choice_no)
                                             " and adds one to the bottom of the stack")))
                          (system-msg state side (str "uses " (:title card) " to draw 2 cards"))
                          (draw state :runner eid 2))}})

(defcard "Bravado"
  ; Bravado only counts distinct pieces of ice that were passed.
  ; That means if a piece of ice was reinstalled and then repassed, it needs to be counted twice.
  ; This is handled by tracking :card-moved and counting them in :special :bravado-moved.
  (letfn [(iced-servers [state side eid card]
            (filter #(-> (get-in @state (cons :corp (server->zone state %))) :ices count pos?)
                    (zones->sorted-names (get-runnable-zones state side eid card nil))))]
    {:makes-run true
     :on-play {:async true
               :change-in-game-state {:req (req (seq (iced-servers state side eid card)))}
               :prompt (->msg-map :prompt_choose-an-iced-server)
               :choices (effect (iced-servers state side eid card))
               :effect (effect (register-events
                                 state side card
                                 [{:event :pass-ice
                                   :duration :end-of-run
                                   :effect (effect
                                             (update! state side (update-in (get-card state card)
                                                                   [:special :bravado-passed]
                                                                   (fnil conj #{}) (:cid (:ice context)))))}])
                         (make-run state side eid target (get-card state card)))}
     :events [{:event :run-ends
               :silent true
               :msg (simple-msg
                      {:effect/type :gain-credits
                       :effect/count (+ 6 (count (get-in card [:special :bravado-passed]))
                                       (get-in card [:special :bravado-moved] 0))})
               :async true
               :effect (effect (let [qty (+ 6 (count (get-in card [:special :bravado-passed]))
                                         (get-in card [:special :bravado-moved] 0))]
                              (gain-credits state :runner eid qty)))}
              {:event :card-moved
               :silent true
               :req (req (get (get-in card [:special :bravado-passed])
                              (:cid (:moved-card context))))
               :effect (effect (let [card (update! state side (update-in card [:special :bravado-moved] (fnil inc 0)))]
                              (update! state side
                                       (update-in card [:special :bravado-passed]
                                                  disj (:cid (:moved-card context))))))}]}))

(defcard "Bribery"
  {:makes-run true
   :on-play
   {:async true
    :base-play-cost [(->c :x-credits)]
    :choices (effect runnable-servers)
    :msg (simple-msg
           {:effect/type :make-a-run-on
            :effect/server target}
           {:effect/type :increase-rez-cost-first-unrezzed-approached-ice
            :effect/credits (x-cost-value eid)})
    :prompt (->msg-map :prompt_choose-a-server)
    :effect (effect (let [bribery-x (x-cost-value eid)]
                   (register-events
                     state side card
                     [{:event :approach-ice
                       :duration :end-of-run
                       :unregister-once-resolved true
                       :req (req (not (rezzed? (:ice context)))
                                      (first-run-event? state side :approach-ice
                                                        (fn [targets]
                                                          (let [context (first targets)]
                                                            (not (rezzed? (:ice context)))))))
                       :effect (effect
                                 (register-lingering-effect
                                   state side card
                                   (let [approached-ice (:ice context)]
                                     {:type :rez-additional-cost
                                      :duration :end-of-run
                                      :unregister-once-resolved true
                                      :req (req (same-card? approached-ice target))
                                      :value [(->c :credit bribery-x)]})))}]))
                 (make-run state side eid target card))}})

(defcard "Brute-Force-Hack"
  (letfn [(valid? [state target eid]
            (and (rezzed? target) (ice? target)
                 (<= (rez-cost state :corp target nil) (x-cost-value eid))))]
    {:on-play
     {:async true
      :base-play-cost [(->c :x-credits)]
      :change-in-game-state {:req (req (some #(valid? state % eid) (all-installed state :corp)))}
      :prompt (msg "derez an ice with a rez cost of " (x-cost-value eid) " or lower")
      :choices {:req (req (valid? state target eid))}
      :effect (effect (derez state side eid target))}}))

(defcard "Build Script"
  {:on-play
   {:msg (simple-msg
           {:effect/type :gain-credits
            :effect/count 1}
           {:effect/type :draw-cards
            :effect/count 2})
    :async true
    :effect (effect (wait-for (gain-credits state side (make-eid state eid) 1)
                      (draw state side eid 2)))}})

(defcard "Burner"
  (letfn [(move-ab [chosen-cards n]
            {:prompt (str "Choose a card (" n " remaining)")
             :choices chosen-cards
             :async true
             :waiting-prompt true
             :effect (effect (let [target-card target]
                            (continue-ability
                              state side
                              {:prompt (str "Choose where to put " (:title target-card))
                               :choices [(->msg-map :choice_top-of-rd) (->msg-map :choice_bottom-of-rd)]
                               :async true
                               :msg (simple-msg
                                      (if (msg-type? target :choice_top-of-rd)
                                        {:effect/type :add-card-to-top-of-rd
                                         :effect/title (get-title target-card)}
                                        {:effect/type :add-card-to-bottom-of-rd
                                         :effect/title (get-title target-card)}))
                               :effect (effect
                                         (if (msg-type? target :choice_top-of-rd)
                                           (move state :corp target-card :deck {:front true})
                                           (move state :corp target-card :deck {:front false}))
                                         (if (= 1 n)
                                           (effect-completed state side eid)
                                           (continue-ability
                                             state side
                                             (move-ab
                                               (remove-once #(= % target-card) chosen-cards)
                                               (dec n))
                                             card nil)))}
                              card nil)))})]
    {:makes-run true
     :on-play (run-server-ability :hq)
     :events [(successful-run-replace-breach
                {:target-server :hq
                 :this-card-run true
                 :mandatory true
                 :ability
                 {:req (req (<= 1 (count (:hand corp))))
                  :async true
                  :effect (effect
                            (let [chosen-cards (take 3 (shuffle (:hand corp)))]
                              (wait-for
                                (reveal-loud state side (make-eid state eid) card nil chosen-cards)
                                (continue-ability
                                  state side
                                  (move-ab chosen-cards (min 2 (count chosen-cards)))
                                  card nil))))}})]}))

(defcard "By Any Means"
  {:on-play
   {:effect
    (effect
      (register-events
        state side card
        [{:event :access
          :duration :end-of-turn
          :req (req (can-trash? state :runner (:accessed-card context))
                         (not (in-discard? (:accessed-card context))))
          :interactive (effect true)
          :async true
          :msg (simple-msg
                 {:effect/type :trash-card-at-no-cost
                  :effect/card-str (assoc (:accessed-card context) :seen true)}
                 {:effect/type :suffer-meat-damage
                  :effect/value 1})
          :effect (effect (wait-for (trash state side (make-eid state eid) (assoc (:accessed-card context) :seen true)
                                      {:cause-card card :accessed true})
                            (swap! state assoc-in [:runner :register :trashed-card] true)
                            (swap! state assoc-in [:runner :register :trashed-accessed-card] true)
                            (damage state :runner eid :meat 1 {:unboostable true})))}]))}})

(defcard "Calling in Favors"
  {:on-play
   {:change-in-game-state {:req (req (some #(and (has-subtype? % "Connection") (resource? %))
                                       (all-active-installed state :runner)))}
    :msg (simple-msg
           {:effect/type :gain-credits
            :effect/count (count (filter #(and (has-subtype? % "Connection") (resource? %))
                                   (all-active-installed state :runner)))})
    :async true
    :effect (effect (gain-credits state side eid
                      (count (filter #(and (has-subtype? % "Connection") (resource? %))
                               (all-active-installed state :runner)))))}})

(defcard "Career Fair"
  {:on-play
   {:prompt "Choose a resource to install"
    :change-in-game-state {:req (req (seq (all-cards-in-hand* state :runner)))}
    :choices {:req (req (resource? target)
                             (in-hand*? state target)
                             (runner-can-pay-and-install? state side eid card {:cost-bonus -3}))}
    :async true
    :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install) target {:cost-bonus -3
                                                                                                  :msg-keys {:install-source card
                                                                                                             :display-origin true}}))}})

(defcard "Careful Planning"
  {:on-play
   {:prompt "Choose a card in or protecting a remote server"
    :choices {:card #(is-remote? (second (get-zone %)))}
    :msg (simple-msg
           {:effect/type :prevent-corp-rez-card-during-turn
            :effect/card-str target})
    :effect (effect
              (let [t target
                    c card]
                (register-lingering-effect
                  state side card
                  {:type :icon
                   :req (req (same-card? target t))
                   :duration :post-runner-turn-ends
                   :value (make-icon "CP" c)}))
              (register-turn-flag! state side card :can-rez
                                   (fn [state _side card]
                                     (if (same-card? card target)
                                       ((constantly false)
                                        (toast state :corp "Cannot rez the rest of this turn due to Careful Planning"))
                                       true))))}})

(defcard "Carpe Diem"
  {:makes-run true
   :events [mark-changed-event]
   :on-play
   {:async true
    :effect (effect (wait-for
                   (resolve-ability state side (make-eid state eid) identify-mark-ability card nil)
                   (let [marked-server (:mark @state)]
                     (update! state :runner (assoc card :card-target (central->name marked-server)))
                     (system-msg state side (str "uses " (:title card) " to gain 4 [Credits]"))
                     (wait-for (gain-credits state :runner (make-eid state eid) 4)
                               (continue-ability
                                 state side
                                 {:optional
                                  {:prompt (str "Run on " (zone->name marked-server) "?")
                                   :no-ability {:effect (effect (system-msg state side (str "declines to use " (:title card) " to make a run")))}
                                   :yes-ability {:msg (str "make a run on " (zone->name marked-server))
                                                 :async true
                                                 :effect (effect (make-run state side eid marked-server card))}}}
                                 card nil)))))}})

(defcard "CBI Raid"
  (letfn [(cbi-final [chosen original]
            {:player :corp
             :prompt (str "The top cards of R&D will be " (enumerate-cards chosen))
             :choices [(->msg-map :choice_done) (->msg-map :choice_start-over)]
             :async true
             :effect (effect (if (msg-type? target :choice_done)
                               (do (doseq [c (reverse chosen)]
                                     (move state :corp c :deck {:front true}))
                                 (system-msg state side
                                   (str "The top cards of R&D are "
                                     " are " (enumerate-cards chosen))
                                   {:log-side :corp})
                                 (effect-completed state side eid))
                               (continue-ability state side (cbi-choice original () (count original) original)
                                 card nil)))})
          (cbi-choice [remaining chosen n original]
            {:player :corp
             :prompt (->msg-map :prompt_choose-a-card-to-move-next-onto-rd)
             :choices remaining
             :async true
             :effect (effect
                       (continue-ability
                         state side
                         (let [chosen (cons target chosen)]
                           (if (< (count chosen) n)
                             (cbi-choice (remove-once #(= target %) remaining) chosen n original)
                             (cbi-final chosen original)))
                         card nil))})]
    {:makes-run true
     :on-play (run-server-ability :hq)
     :events [(successful-run-replace-breach
                {:target-server :hq
                 :mandatory true
                 :this-card-run true
                 :ability
                 {:msg (simple-msg :force-add-all-hq-cards-to-top-of-rd)
                  :player :corp
                  :waiting-prompt true
                  :async true
                  :effect (effect
                            (continue-ability
                              state side
                              (when-let [from (seq (:hand corp))]
                                (cbi-choice from () (count from) from))
                              card nil))}})]}))

(defcard "Chain Reaction"
  (let [corp-choice {:player :corp
                     :prompt "Choose a Runner card to trash"
                     :async true
                     :req (req (seq (all-installed state :runner)))
                     :choices {:card (every-pred runner? installed?)}
                     :waiting-prompt true
                     :display-side :corp
                     :msg (simple-msg
                            {:effect/type :trash-card
                             :effect/card-str target})
                     :effect (effect (trash state :corp eid target))}
        cards-to-trash (fn [state] (min 2 (count (all-installed state :corp))))
        runner-choice {:prompt (msg "choose " (quantify (cards-to-trash state) "card") " to trash")
                       :async true
                       :choices {:card (every-pred corp? installed?)
                                 :max (effect (cards-to-trash state))
                                 :all true}
                       :waiting-prompt true
                       :msg {:public (simple-msg
                                       {:effect/type :trash-cards
                                        :effect/count (count targets)
                                        :effect/card-strs targets})
                             :corp (simple-msg
                                     {:effect/type :trash-cards
                                      :effect/count (count targets)
                                      :effect/card-strs (mapv #(assoc % :maybe-visible true) targets)})}
                       :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets)
                                         (continue-ability
                                           state :corp corp-choice card nil)))}]
    {:on-play {:async true
               :change-in-game-state {:req (effect (or (seq (all-installed state :corp))
                                                    (seq (all-installed state :runner))))}
               :req (req (some #{:hq} (:successful-run runner-reg))
                              (some #{:rd} (:successful-run runner-reg))
                              (some #{:archives} (:successful-run runner-reg)))
               :effect (effect (if (seq (all-installed state :corp))
                              (continue-ability state :runner runner-choice card nil)
                              (continue-ability state :corp corp-choice card nil)))}}))

(defcard "Charm Offensive"
  {:makes-run true
   :on-play (run-server-ability :archives)
   :events [{:event :breach-server
             :req (req (= :archives (:server context)))
             :silent true
             :effect (effect (let [ts (distinct (map :title (:discard corp)))]
                               (update! state side
                                 (update-in card [:special :accessed] concat ts))))}
            {:event :access-card
             :req (req (in-discard? (:accessed-card context)))
             :silent true
             :effect (effect (update! state side
                               (update-in card [:special :accessed] conj (:title (:accessed-card context)))))}
            {:event :run-ends
             :req (req (seq (get-in card [:special :accessed])))
             :async true
             :interactive (effect true)
             :effect (effect (let [rezzed-titles
                                   (map :title (filter rezzed? (all-installed state :corp)))
                                   isec (set/intersection
                                          (into #{} rezzed-titles)
                                          (into #{} (get-in card [:special :accessed])))]
                               (if (seq isec)
                                 (continue-ability
                                   state side
                                   ;; note - the frontend will highlight all applicable cards
                                   ;; if that wasn't so, this would be an unusable approach
                                   {:async true
                                    :prompt "Trash a rezzed copy of a card you accessed"
                                    :choices {:card #(and (rezzed? %)
                                                       (contains? isec (:title %)))}
                                    :msg (simple-msg
                                           {:effect/type :trash-card
                                            :effect/card-str target})
                                    :effect (effect (trash state side eid target {:cause-card card}))}
                                   card nil)
                                 (effect-completed state side eid))))}]})

(defcard "Chastushka"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [(successful-run-replace-breach
              {:target-server :hq
               :this-card-run true
               :mandatory true
               :ability (sabotage-ability 4)})]})

(defcard "Chrysopoeian Skimming"
  {:on-play {:prompt "Choose an agenda to reveal"
             :player :corp
             :waiting-prompt true
             :choices (effect (conj (filter agenda? (:hand corp)) (->msg-map :choice_done)))
             :async true
             :effect (effect
                       (if (msg-type? target :choice_done)
                         (do (system-msg state :corp "declines to reveal an agenda from HQ")
                           (scry state :runner eid card :corp 3))
                         (wait-for (reveal-loud state side (make-eid state eid) card {:forced true} target)
                           (continue-ability
                             state :runner
                             {:msg (simple-msg
                                     {:effect/type :gain-clicks
                                      :effect/count 1}
                                     {:effect/type :draw-cards
                                      :effect/count 1})
                              :async true
                              :effect (effect (gain-clicks state :runner 1)
                                        (draw state :runner eid 1))}
                             card nil))))}})

(defcard "Clean Getaway"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :successful-run
             :req (req this-card-run)
             :msg (simple-msg
                    {:effect/type :gain-credits
                     :effect/count 6})
             :async true
             :effect (effect (gain-credits state :runner eid 6))}]})

(defcard "Code Siphon"
  (letfn [(rd-ice [state]
            (* -3 (count (get-in @state [:corp :servers :rd :ices]))))]
    {:makes-run true
     :on-play (run-server-ability :rd)
     :events [(successful-run-replace-breach
                {:target-server :rd
                 :this-card-run true
                 :ability
                 {:async true
                  :prompt (->msg-map :prompt_choose-a-program-to-install)
                  :msg (simple-msg
                         {:effect/type :runner-install-card
                          :effect/title target}
                         {:effect/type :take-tags
                          :effect/count 1})
                  :choices (effect (filter #(and (program? %)
                                              (runner-can-pay-and-install? state side (assoc eid :source card) % {:cost-bonus (rd-ice state)}))
                                        (:deck runner)))
                  :effect (effect (trigger-event state side :searched-stack)
                               (shuffle! state side :deck)
                               (wait-for (runner-install state side (make-eid state eid) target {:cost-bonus (rd-ice state)
                                                                            :msg-keys {:install-source card
                                                                                       :display-origin true}})
                                         (gain-tags state side eid 1)))}})]}))

(defcard "Cold Read"
  {:implementation "Used programs restriction not enforced"
   :makes-run true
   :data {:counter {:credit 4}}
   :on-play (run-any-server-ability)
   :interactions {:pay-credits {:req (req run)
                                :type :credit}}
   :events [{:event :run-ends
             :prompt "Choose a program that was used during the run"
             :choices {:card #(and (program? %)
                                   (installed? %))}
             :msg (simple-msg
                    {:effect/type :trash-card
                     :effect/card-str target})
             :async true
             :effect (effect (trash state side eid target {:unpreventable true
                                                :cause-card card}))}]})

(defcard "Compile"
  (letfn [(compile-fn [where]
            {:prompt (->msg-map :prompt_choose-a-program-to-install)
             :choices (effect (cancellable (filter program? (get runner where))))
             :async true
             :cancel (when (= :deck where) fail-to-find!)
             :effect (effect (when (= :deck where)
                               (trigger-event state side :searched-stack)
                               (shuffle! state side :deck))
                             (wait-for
                               [installed-card (runner-install state side (make-eid state eid) target
                                                               {:ignore-all-cost true
                                                                :msg-keys {:display-origin true
                                                                           :install-source card}})]
                               (when installed-card
                                 (register-lingering-effect
                                  state side card
                                  {:type :icon
                                   :duration :end-of-run
                                   :req (req (same-card? target installed-card))
                                   :value (make-icon "C" card)})
                                 (register-events
                                  state side card
                                  [{:duration :end-of-run
                                    :event :run-ends
                                    :interactive (effect true)
                                    :change-in-game-state {:req (req (installed? (get-card state installed-card)))
                                                           :silent true}
                                    :msg (simple-msg
                                             {:effect/type :add-card-to-bottom-of-stack
                                              :effect/card-str installed-card})
                                    :effect (effect (move state side installed-card :deck))}]))
                               (effect-completed state side eid)))})]
    {:makes-run true
     :on-play (run-any-server-ability)
     :events [{:event :encounter-ice
               :skippable true
               :optional
               {:prompt (->msg-map :prompt_install-a-program)
                :req (req (first-run-event? state side :encounter-ice))
                :yes-ability
                {:async true
                 :prompt "Choose where to install the program from"
                 :choices (effect (if (not (zone-locked? state :runner :discard)) ["Stack" "Heap"] ["Stack"]))
                 :effect (effect (continue-ability
                                   state side (compile-fn (if (= "Stack" target) :deck :discard))
                                   card nil))}}}]}))

(defcard "Concerto"
  (letfn [(reveal-and-load-credits [stack]
            (when-let [topcard (first stack)]
              {:async true
               :msg (simple-msg
                     {:effect/type :reveal-top-of-stack
                      :effect/title topcard}
                     {:effect/type :move-seen-into-grip
                      :effect/seen [topcard]}
                     {:effect/type :place-credits-on-self
                      :effect/credits (:cost topcard)})
               :effect (effect (wait-for
                              (reveal state side (make-eid state eid) topcard)
                              (wait-for
                                (add-counter state side (make-eid state eid) card :credit (:cost topcard) {:placed true})
                                (move state :runner topcard :hand)
                                (effect-completed state side eid))))}))]
    {:makes-run true
     :interactions {:pay-credits {:req (req run)
                                  :type :credit}}
     :on-play {:async true
               :effect (effect (wait-for (resolve-ability state side (make-eid state eid)
                                                       (reveal-and-load-credits (:deck runner))
                                                       card nil)
                                      (continue-ability
                                        state side
                                        (run-any-server-ability)
                                        (get-card state card) nil)))}}))

(defcard "Contaminate"
  {:on-play
   {:msg (simple-msg
          {:effect/type :place-virus-counters
           :effect/count 3
           :effect/title target})
    :choices {:req (req (installed? target)
                             (runner? target)
                             (zero? (get-virus-counters state target)))}
    :change-in-game-state {:req (req (some #(zero? (get-virus-counters state %))
                                           (all-installed state :runner)))}
    :async true
    :effect (effect (add-counter state :runner eid target :virus 3 nil))}})

(defcard "Corporate \"Grant\""
  {:events [{:event :runner-install
             :req (req (first-event? state side :runner-install))
             :msg (simple-msg
                   {:effect/type :force-corp-lose-credits
                    :effect/credits 1})
             :async true
             :effect (effect (lose-credits state :corp eid 1))}]})

(defcard "Corporate Scandal"
  {:on-play {:msg (simple-msg
                   {:effect/type :give-bad-publicity
                    :effect/count 1})
             :implementation "No enforcement that this Bad Pub cannot be removed"
             :effect (effect (swap! state update-in [:corp :bad-publicity :additional] inc))}
   :leave-play (effect (swap! state update-in [:corp :bad-publicity :additional] dec))})

(defcard "Creative Commission"
  {:on-play {:msg (simple-msg
                   {:effect/type :gain-credits
                    :effect/count 5}
                   (when (pos? (:click runner))
                     {:effect/type :lose-clicks
                      :effect/count 1}))
             :async true
             :effect (effect (when (pos? (:click runner))
                            (lose-clicks state :runner 1))
                          (gain-credits state :runner eid 5))}})

(defcard "Credit Crash"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :pre-access-card
             :once :per-run
             :async true
             :req (req (not (agenda? (:accessed-card context))))
             :effect (effect (let [c (:accessed-card context)
                                cost (or (and (or (asset? c)
                                                  (upgrade? c)
                                                  (ice? c))
                                              (rez-cost state side c))
                                         (and (operation? c)
                                              (play-cost state side c)))
                                title (:title c)]
                            (if (can-pay? state :corp eid card nil [(->c :credit cost)])
                              (continue-ability
                                state :corp
                                {:optional
                                 {:waiting-prompt true
                                  :prompt (msg "Spend " cost " [Credits] to prevent the trash of " title "?")
                                  :player :corp
                                  :yes-ability {:async true
                                                :effect (effect (system-msg state :corp (str "spends " cost " [Credits] to prevent "
                                                                                          title " from being trashed at no cost"))
                                                             (lose-credits state :corp eid cost))}
                                  :no-ability {:msg (simple-msg
                                                     {:effect/type :trash-card-at-no-cost
                                                      :effect/card-str (assoc c :seen true)})
                                               :async true
                                               :effect (effect (trash state side eid (assoc c :seen true) {:cause-card card}))}}}
                                card nil)
                              (do (system-msg state side (str "uses " (:title card) " to trash " title " at no cost"))
                                  (trash state side eid (assoc c :seen true) nil)))))}]})

(defcard "Credit Kiting"
  {:on-play
   {:req (req (some #{:hq :rd :archives} (:successful-run runner-reg)))
    :prompt (->msg-map :prompt_choose-a-card-to-install)
    :choices {:req (req (not (event? target))
                             (in-hand*? state target)
                             (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus -8}))}
    :async true
    :cancel {:msg (simple-msg
                   {:effect/type :take-tags
                    :effect/count 1})
             :async true
             :effect (effect (gain-tags state :runner eid 1))}
    :effect (effect (let [new-eid (make-eid state {:source card :source-type :runner-install})]
                   (wait-for (runner-install state :runner new-eid target {:msg-keys {:install-source card
                                                                                      :display-origin true}
                                                                           :cost-bonus -8
                                                                           :suppress-checkpoint true})
                             (gain-tags state :runner eid 1))))}})

(defcard "Cyber Threat"
  {:makes-run true
   :on-play
   {:prompt (->msg-map :prompt_choose-a-server)
    :choices (effect runnable-servers)
    :async true
    :effect (effect (let [serv target]
                   (continue-ability
                     state :corp
                     (if (seq (filter #(and (installed? %)
                                            (not (rezzed? %))
                                            (ice? %)
                                            (can-pay? state side eid card nil
                                                      [(->c :credit (rez-cost state side %))]))
                                      (all-installed state :corp)))
                       {:optional
                        {:prompt (msg "Rez a piece of ice protecting " serv "?")
                         :yes-ability {:async true
                                       :prompt (msg "Choose a piece of ice protecting " serv " to rez")
                                       :player :corp
                                       :choices {:card #(and (installed? %)
                                                             (not (rezzed? %))
                                                             (ice? %)
                                                             (can-pay? state side eid card nil
                                                                       [(->c :credit (rez-cost state side %))]))}
                                       :effect (effect (rez state :corp eid target))
                                       :cancel {:async true
                                                :effect (effect (register-run-flag!
                                                                  state side card
                                                                  :can-rez
                                                                  (fn [state _side card]
                                                                    (if (ice? card)
                                                                      ((constantly false)
                                                                       (toast state :corp "Cannot rez ice on this run due to Cyber Threat"))
                                                                      true)))
                                                                (make-run state side eid serv card))}}
                         :no-ability {:async true
                                      :msg (simple-msg
                                            {:effect/type :run-on-with-no-rezzed-ice
                                             :effect/server serv})
                                      :effect (effect (register-run-flag!
                                                        state side card
                                                        :can-rez
                                                        (fn [state _side card]
                                                          (if (ice? card)
                                                            ((constantly false)
                                                             (toast state :corp "Cannot rez ice on this run due to Cyber Threat"))
                                                            true)))
                                                      (make-run state side eid serv card))}}}
                       {:async true
                        :effect (effect (register-run-flag!
                                          state side card
                                          :can-rez
                                          (fn [state _side card]
                                            (if (ice? card)
                                              ((constantly false)
                                               (toast state :corp "Cannot rez ice on this run due to Cyber Threat"))
                                              true)))
                                        (make-run state side eid serv card))
                        :msg (simple-msg
                              {:effect/type :run-on-with-no-rezzed-ice
                               :effect/server serv})})
                     card nil)))}})

(defcard "Data Breach"
  {:makes-run true
   :on-play (run-server-ability :rd)
   :events [{:event :run-ends
             :unregister-once-resolved true
             :optional {:req (req (:successful target)
                                       this-card-run
                                       (not (:run-again card))
                                       (= [:rd] (:server target)))
                        :prompt (->msg-map :prompt_make-another-run-on-rd)
                        :yes-ability (run-server-ability :rd)}}]})

(defcard "Day Job"
  {:on-play
   {:additional-cost [(->c :click 3)]
    :msg (simple-msg
          {:effect/type :gain-credits
           :effect/count 10})
    :async true
    :effect (effect (gain-credits state side eid 10))}})

(defcard "Deep Data Mining"
  {:makes-run true
   :on-play (run-server-ability :rd)
   :events [{:event :successful-run
             :req (req (= :rd (target-server context))
                            this-card-run)
             :silent true
             :effect (effect (register-events
                              state side card [(breach-access-bonus :rd
                                                         (max 0 (min 4 (available-mu state)))
                                                         {:duration :end-of-run})]))}]})

(defcard "Deep Dive"
  (letfn [(shuffle-back [state cards-to-shuffle]
            (doseq [c cards-to-shuffle]
              (move state :corp c :deck))
            (system-msg state :corp "shuffles R&D")
            (shuffle! state :corp :deck))
          (deep-dive-access [cards]
            ;; Accesses a card from a set of given cards.
            ;; Returns the set of unchosen cards as async-result
            {:prompt (->msg-map :prompt_choose-a-card-to-access)
             :waiting-prompt true
             :not-distinct true
             :choices cards
             :async true
             :effect (effect (wait-for
                            (access-card state side (make-eid state eid) target)
                            (let [new-cards (remove #(same-card? % target) cards)]
                              (effect-completed state side (make-result eid new-cards)))))})]
    {:on-play
     {:req (req (some #{:hq} (:successful-run runner-reg))
                     (some #{:rd} (:successful-run runner-reg))
                     (some #{:archives} (:successful-run runner-reg)))
      :async true
      :change-in-game-state {:req (req (seq (:deck corp)))}
      :effect (effect (set-aside state :corp eid (take 8 (:deck corp)))
                   (let [top-8 (sort-by :title (get-set-aside state :corp eid))]
                     (system-msg state side (str "uses " (get-title card)
                                                 " to set aside "
                                                 (enumerate-cards top-8)
                                                 " from the top of R&D"))
                     (wait-for
                       (resolve-ability state side (make-eid state eid)
                                        {:async true
                                         :prompt (str "The set aside cards are: "
                                                      (enumerate-cards top-8))
                                         :choices [(->msg-map :choice_ok)]}
                                        card nil)
                       (wait-for
                         [cards (resolve-ability state side (make-eid state eid) (deep-dive-access top-8) card nil)]
                         (if-let [cards (seq cards)]
                           (wait-for
                             (resolve-ability
                               state side (make-eid state eid)
                               {:optional
                                {:prompt "Pay [Click] to access another card?"
                                 :req (req (can-pay? state :runner
                                                     (assoc eid :source card :source-type :ability)
                                                     card nil [(->c :click 1)]))
                                 :no-ability
                                 {:effect (effect (system-msg state side (str "declines to use "
                                                                              (:title card)
                                                                              " to access another card")))}
                                 :yes-ability
                                 {:async true
                                  :cost [(->c :click 1)]
                                  :msg (simple-msg :access-another-card)
                                  :effect (effect (continue-ability state side (deep-dive-access cards) card nil))}}}
                               card nil)
                             (do (shuffle-back state (get-set-aside state :corp eid))
                                 (effect-completed state side eid)))
                           (do (shuffle-back state (get-set-aside state :corp eid))
                               (effect-completed state side eid)))))))}}))

(defcard "Déjà Vu"
  {:on-play
   {:change-in-game-state {:req (req (seq (:discard runner))
                                          (not (zone-locked? state :runner :discard)))}
    :prompt (->msg-map :prompt_choose-a-card-to-add-to-grip)
    :choices (effect (cancellable (:discard runner) :sorted))
    :msg (simple-msg
          {:effect/type :add-card-to-grip
           :effect/title (get-title card)})
    :async true
    :effect (effect (move state side target :hand)
                    (continue-ability
                      state side (when (has-subtype? target "Virus")
                        {:prompt "Choose a virus to add to Grip"
                         :change-in-game-state {:silent true
                                                :req (req (seq (filter #(has-subtype? % "Virus") (:discard runner))))}
                         :msg (simple-msg
                               {:effect/type :add-card-to-grip
                                :effect/title (get-title target)})
                         :choices (effect (cancellable (filter #(has-subtype? % "Virus") (:discard runner)) :sorted))
                         :effect (effect (move state side target :hand))})
                      card nil))}})

(defcard "Demolition Run"
  {:makes-run true
   :on-play (run-server-from-choices-ability ["HQ" "R&D"])
   :interactions {:access-ability
                  {:label "Trash card"
                   :trash? true
                   :msg (simple-msg
                         {:effect/type :trash-card-at-no-cost
                          :effect/card-str target})
                   :req (req (can-trash? state :runner target)
                                  (not (in-discard? target))) ;;for if the run gets diverted
                   :async true
                   :effect (effect (trash state side eid (assoc target :seen true) {:cause-card card}))}}})

(defcard "Deuces Wild"
  (let [all [{:effect (effect (gain-credits state side eid 3))
              :async true
              :label "Gain 3 [Credits]"
              :msg (simple-msg
                    {:effect/type :gain-credits
                     :effect/count 3})}
             {:async true
              :effect (effect (draw state side eid 2))
              :label "Draw 2 cards"
              :msg (simple-msg
                    {:effect/type :draw-cards
                     :effect/count 2})}
             {:async true
              :effect (effect (lose-tags state side eid 1))
              :label "Remove 1 tag"
              :msg (simple-msg
                    {:effect/type :remove-tags
                     :effect/count 1})}
             {:prompt "Choose 1 piece of ice to expose"
              :label "Expose 1 ice and make a run"
              :msg (simple-msg
                    {:effect/type :expose-card
                     :effect/title (get-title target)}
                    :make-a-run)
              :choices {:card #(and (installed? %)
                                    (ice? %))}
              :async true
              :effect (effect (wait-for (expose state side (make-eid state eid) [target])
                                     (continue-ability
                                       state side
                                       (run-any-server-ability)
                                       card nil)))
              :cancel (run-any-server-ability)}]
        choice (fn choice [abis]
                 {:prompt (->msg-map :prompt_choose-an-ability-to-resolve)
                  :choices (mapv #(:label %) abis)
                  :waiting-prompt true
                  :async true
                  :effect (effect (let [chosen (some #(when (= target (:label %)) %) abis)]
                                 (wait-for
                                   (resolve-ability state side (make-eid state eid) chosen card nil)
                                   (if (= (count abis) 4)
                                     (continue-ability state side (choice (remove-once #(= % chosen) abis)) card nil)
                                     (effect-completed state side eid)))))})]
    {:on-play
     {:async true
      :effect (effect (continue-ability state side (choice all) card nil))}}))

(defcard "Diana's Hunt"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :encounter-ice
             :skippable true
             :optional
             {:req (req (seq (filter program? (all-cards-in-hand* state :runner))))
              :prompt "Install a program from the grip?"
              :yes-ability
              {:prompt (->msg-map :prompt_choose-a-program-to-install)
               :async true
               :choices {:req (req (in-hand*? state target)
                                        (program? target))}
               :effect (effect (runner-install state side eid (assoc-in target [:special :diana-installed] true) {:ignore-all-cost true
                                                                                                       :msg-keys {:install-source card
                                                                                                                  :display-origin true}}))}}}
            {:event :run-ends
             :async true
             :effect (effect (let [installed-cards (filter #(get-in % [:special :diana-installed]) (all-active-installed state :runner))]
                            (if (seq installed-cards)
                              (do
                                (system-msg state :runner (str "trashes " (quantify (count installed-cards) "card")
                                                               " (" (enumerate-cards installed-cards :sorted)
                                                               ") at the end of the run from Diana's Hunt"))
                                (trash-cards state :runner eid installed-cards {:cause-card card}))
                              (effect-completed state side eid))))}]})

(defcard "Diesel"
  {:on-play (draw-abi 3)})

(defcard "Direct Access"
  {:makes-run true
   :static-abilities [{:type :disable-card
                       :req (req (or (same-card? target (:identity corp))
                                     (same-card? target (:identity runner))))

                       :value true}]
   :on-play {:async true
             :effect (effect
                       ;; note - this fake checkpoint forces abilities like RP to be blank
                       (fake-checkpoint state)
                       (continue-ability
                         state side
                         {:async true
                          :prompt (->msg-map :prompt_choose-a-server)
                          :choices (effect runnable-servers)
                          :effect (effect (make-run state side eid target card))}
                         card nil))}
   :events [{:event :run-ends
             :unregister-once-resolved true
             :async true
             :effect (effect (continue-ability
                            state :runner
                            {:optional
                             {:prompt "Shuffle Direct Access into the Stack?"
                              :yes-ability
                              {:msg (simple-msg :shuffle-self-into-stack)
                               :effect (effect (move state side (get-card state card) :deck)
                                               (shuffle! state side :deck))}}}
                            card nil))}]})

(defcard "Dirty Laundry"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :run-ends
             :req (req (:successful target)
                            this-card-run)
             :msg (simple-msg
                   {:effect/type :gain-credits
                    :effect/count 5})
             :async true
             :effect (effect (gain-credits state :runner eid 5))}]})

(defcard "Diversion of Funds"
    {:makes-run true
     :on-play (run-server-ability :hq)
     :events [(successful-run-replace-breach
                {:target-server :hq
                 :this-card-run true
                 :ability (drain-credits :runner :corp 5 1)})]})

(defcard "Divide and Conquer"
  {:makes-run true
   :on-play (run-server-ability :archives)
   :events [{:event :end-breach-server
             :async true
             :req (req (= :archives (:from-server target))
                            (:successful run))
             :effect (effect (wait-for (breach-server state side (make-eid state eid) [:hq] {:no-root true})
                                    (breach-server state side eid [:rd] {:no-root true})))}]})

(defcard "Drive By"
  {:on-play
   {:choices {:card #(let [topmost (get-nested-host %)]
                       (and (is-remote? (second (get-zone topmost)))
                            (= (last (get-zone topmost)) :content)
                            (not (:rezzed %))))}
    :async true
    :effect (effect (wait-for [{[exposed] :cards} (expose state side (make-eid state eid) [target])]
                      (if (or (asset? exposed)
                              (upgrade? exposed))
                        (do (system-msg state :runner (str "uses " (:title card) " to trash " (:title exposed)))
                            (trash state :runner eid (assoc exposed :seen true) {:cause-card card}))
                        (effect-completed state side eid))))}})

(defcard "Early Bird"
  {:makes-run true
   :on-play
   {:prompt (->msg-map :prompt_choose-a-server)
    :choices (effect runnable-servers)
    :msg (simple-msg
          {:effect/type :make-a-run-on
           :effect/server target}
          {:effect/type :gain-clicks
           :effect/count 1})
    :async true
    :effect (effect (gain-clicks state side 1)
                    (make-run state side eid target card))}})

(defcard "Easy Mark"
  {:on-play (gain-credits-ability 3)})

(defcard "Embezzle"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [(successful-run-replace-breach
              {:target-server :hq
               :this-card-run true
               :mandatory true
               :ability
               {:prompt (->msg-map :prompt_choose-a-card-type)
                :choices ["Asset" "Upgrade" "Operation" "ICE"]
                :msg (simple-msg
                      {:effect/type :reveal-n-cards-in-hq
                       :effect/count 2}
                      (case target
                        "Asset" :trash-all-assets-by-type
                        "ICE" :trash-all-ice-by-type
                        "Operation" :trash-all-operations-by-type
                        "Upgrade" :trash-all-upgrades-by-type))
                :async true
                :effect (effect (let [cards-to-reveal (take 2 (shuffle (:hand corp)))
                                   cards-to-trash (filter #(is-type? % target) cards-to-reveal)
                                   credits (* 4 (count cards-to-trash))]
                               (wait-for
                                 (reveal-loud state side (make-eid state eid) card nil cards-to-reveal)
                                 (if (pos? credits)
                                   (do (system-msg
                                         state side
                                         (str "uses " (:title card) " to trash "
                                              (enumerate-cards cards-to-trash :sorted)
                                              " from HQ and gain "
                                              credits " [Credits]"))
                                       (wait-for (trash-cards state :runner (make-eid state eid) (map #(assoc % :seen true) cards-to-trash) {:cause-card card})
                                                 (gain-credits state :runner eid credits)))
                                   (effect-completed state side eid)))))}})]})

(defcard "Emergency Shutdown"
  {:on-play
   {:req (req (some #{:hq} (:successful-run runner-reg)))
    :change-in-game-state {:req (req (some (every-pred ice? rezzed?) (all-installed state :corp)))}
    :choices {:card #(and (ice? %)
                          (rezzed? %))}
    :async true
    :effect (effect (derez state side eid target))}})

(defcard "Emergent Creativity"
  (letfn [(ec [trash-cost to-trash]
            {:async true
             :prompt "Choose a piece of hardware or program to install"
             :msg (simple-msg
                   {:effect/type :trash-cards
                    :effect/count (count to-trash)
                    :effect/card-strs (sort-by get-title to-trash)}
                   {:effect/type :install-from-stack-with-discount
                    :effect/title (get-title target)
                    :effect/discount trash-cost})
             :choices (effect (cancellable (filter #(and (or (program? %)
                                                             (hardware? %))
                                                         (runner-can-pay-and-install? state side (assoc eid :source card) % {:cost-bonus (- trash-cost)}))
                                                (:deck runner)) :sorted))
             :cancel {:msg (simple-msg
                            {:effect/type :trash-cards
                             :effect/count (count to-trash)
                             :effect/card-strs (sort-by get-title to-trash)}
                            :shuffle-stack)
                      :effect (effect (trigger-event state side :searched-stack)
                                      (shuffle! state side :deck))}
             :effect (effect (trigger-event state side :searched-stack)
                             (shuffle! state side :deck)
                             (runner-install state side (assoc eid :source card :source-type :runner-install)
                                             target {:cost-bonus (- trash-cost)}))})]
    {:on-play
     {:prompt "Choose pieces of hardware and/or programs to trash"
      :change-in-game-state {:req (req (or (seq (:deck runner))
                                           (seq (:hand runner))))}
      :choices {:card #(and (or (hardware? %)
                                (program? %))
                            (in-hand? %))
                :max (effect (count (:hand runner)))}
      :cancel (ec 0 [])
      :async true
      :effect (effect (let [trash-cost (reduce + (keep :cost targets))
                            to-trash targets]
                        (wait-for (trash-cards state side (make-eid state eid) to-trash {:unpreventable true :cause-card card})
                          (continue-ability state side (ec trash-cost to-trash) card nil))))}}))

(defcard "Employee Strike"
  {:on-play {:msg (simple-msg :disable-corp-id)}
   :static-abilities [{:type :disable-card
                       :req (req (same-card? target (:identity corp)))
                       :value true}]})

(defcard "En Passant"
  {:on-play
   {:req (req (:successful-run runner-reg))
    :prompt "Choose an unrezzed piece of ice that you passed on your last run"
    :choices {:req (req (some #(same-card? target %)
                              (->> (:events (:last-run runner-reg))
                                   (filter #(= :pass-ice (first %)))
                                   (map second)
                                   (keep #(get-card state (:ice (first %))))
                                   (filter (complement rezzed?)))))}
    :msg (simple-msg
          {:effect/type :trash-card
           :effect/card-str target})
    :async true
    :cancel {:msg (simple-msg :do-nothing)}
    :effect (effect (trash state side eid target {:cause-card card}))}})

(defcard "Encore"
  {:on-play
   {:req (req (some #{:hq} (:successful-run runner-reg))
                   (some #{:rd} (:successful-run runner-reg))
                   (some #{:archives} (:successful-run runner-reg)))
    :rfg-instead-of-trashing true
    :msg (simple-msg :take-additional-turn)
    :effect (effect (swap! state update-in [:runner :extra-turns] (fnil inc 0)))}})

(defcard "Escher"
  (letfn [(es [] {:async true
                  :prompt (->msg-map :prompt_choose-pieces-of-ice-to-swap)
                  :choices {:card #(and (installed? %)
                                        (ice? %))
                            :max 2}
                  :effect (effect (if (= (count targets) 2)
                                 (do (swap-ice state side (first targets) (second targets))
                                     (continue-ability state side (es) card nil))
                                 (do (system-msg state side "has finished rearranging ice")
                                     (effect-completed state side eid))))})]
    {:makes-run true
     :on-play (run-server-ability :hq)
     :events [(successful-run-replace-breach
                {:target-server :hq
                 :this-card-run true
                 :mandatory true
                 :ability
                 {:async true
                  :msg (simple-msg :rearrange-installed-ice)
                  :effect (effect (continue-ability state side (es) card nil))}})]}))

(defcard "Eureka!"
  {:on-play
   {:async true
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :effect (effect (let [topcard (first (:deck runner))
                       caninst (and (or (hardware? topcard)
                                        (program? topcard)
                                        (resource? topcard))
                                    (runner-can-pay-and-install? state side (assoc eid :source card) topcard {:cost-bonus -10}))]
                   (if caninst
                     (continue-ability
                       state side
                       {:optional
                        {:prompt {:msg/type :prompt_install
                                  :msg/title topcard}
                         :yes-ability {:async true
                                       :effect (effect (runner-install state side eid topcard {:msg-keys {:display-origin true
                                                                                               :install-source card}
                                                                                    :cost-bonus -10}))}
                         :no-ability {:async true
                                      :effect (effect (wait-for
                                                     (reveal state side (make-eid state eid) topcard)
                                                     (system-msg state side
                                                                 (str "reveals "
                                                                      (:title topcard)
                                                                      " from the top of the stack and trashes it"))
                                                     (trash state side eid topcard
                                                            {:unpreventable true
                                                             :cause-card card})))}}}
                       card nil)
                     (wait-for (reveal state side (make-eid state eid) topcard)
                               (system-msg state side (str "reveals " (:title topcard) " from the top of the stack and trashes it"))
                               (trash state side eid topcard {:unpreventable true :cause-card card})))))}})

(defcard "Exclusive Party"
  {:on-play
   {:msg
    (simple-msg
     {:effect/type :draw-cards
      :effect/count 1}
     {:effect/type :gain-credits
      :effect/count (count (filter #(= (:title %) (:title card)) (:discard runner)))})
    :async true
    :effect (effect (wait-for (draw state side (make-eid state eid) 1)
                           (gain-credits state side eid (count (filter #(= (:title %) (:title card)) (:discard runner))))))}})

(defcard "Executive Wiretaps"
  {:on-play
   {:msg (simple-msg
          {:effect/type :reveal-cards-in-hq
           :effect/titles (sort (mapv get-title (:hand corp)))
           :effect/count (count (mapv get-title (:hand corp)))})
    :change-in-game-state {:req (req (seq (:hand corp)))}
    :async true
    :effect (effect (reveal state side eid (:hand corp)))}})

(defcard "Exploit"
  {:on-play
   {:req (req (some #{:hq} (:successful-run runner-reg))
                   (some #{:rd} (:successful-run runner-reg))
                   (some #{:archives} (:successful-run runner-reg)))
    :prompt "Choose up to 3 pieces of ice to derez"
    :change-in-game-state {:req (req (some (every-pred ice? rezzed?) (all-installed state :corp)))}
    :choices {:max 3
              :card #(and (rezzed? %)
                          (ice? %))}
    :async true
    :effect (effect (derez state side eid targets))}})

(defcard "Exploratory Romp"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [(successful-run-replace-breach
              {:mandatory true
               :this-card-run true
               :ability
               {:req (req (some #(and (pos? (get-counters % :advancement))
                                      (= (first (:server run)) (second (get-zone %))))
                                (all-installed state :corp)))
                :prompt "How many advancements counters do you want to remove?"
                :choices ["0" "1" "2" "3"]
                :async true
                :waiting-prompt true
                :effect (effect (let [c (str->int target)]
                               (continue-ability
                                 state side
                                 {:choices {:card #(and (pos? (get-counters % :advancement))
                                                        (= (first (:server run)) (second (get-zone %))))}
                                  :msg (simple-msg
                                        {:effect/type :remove-advancement-counters
                                         :effect/card-str target
                                         :effect/count c})
                                  :async true
                                  :effect (effect (let [to-remove (min c (get-counters target :advancement))]
                                                 (add-prop state :corp eid target :advance-counter (- to-remove))))}
                                 card nil)))}})]})

(defcard "Express Delivery"
  {:on-play
   {:prompt (->msg-map :prompt_choose-a-card-to-add-to-grip)
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :choices (effect (take 4 (:deck runner)))
    :msg (simple-msg
          {:effect/type :look-at-top-cards-add-to-grip
           :effect/top-count 4
           :effect/add-count 1})
    :effect (effect (move state side target :hand)
                    (shuffle! state side :deck))}})

(defcard "Eye for an Eye"
  {:makes-run true
   :on-play (assoc (run-server-ability :hq) :req (effect (not tagged)))
   :interactions {:access-ability
                  {:label "Trash card"
                   :trash? true
                   :cost [(->c :trash-from-hand 1)]
                   :msg (simple-msg
                         {:effect/type :trash-accessed-card
                          :effect/title (get-title target)})
                   :async true
                   :effect (effect (trash state side eid (assoc target :seen true) {:accessed true :cause-card card}))}}
   :events [{:event :successful-run
             :silent true
             :req (req (= :hq (target-server context))
                            this-card-run)
             :async true
             :msg (simple-msg
                   {:effect/type :take-tags
                    :effect/count 1}
                   {:effect/type :access-additional-in-hq
                    :effect/count 1})
             :effect (effect
                       (wait-for (gain-tags state :runner (make-eid state eid) 1 {:unpreventable true})
                                 (register-events
                                   state side
                                   card [(breach-access-bonus :hq 1 {:duration :end-of-run})])
                                 (effect-completed state side eid)))}]})

(defcard "Falsified Credentials"
  {:on-play
   {:prompt (->msg-map :prompt_choose-one)
    :choices ["Agenda" "Asset" "Upgrade"]
    :msg (simple-msg
          {:effect/type :guess
           :effect/choice target})
    :async true
    :effect (effect
              (continue-ability
                state side
                (let [chosen-type target]
                  {:choices {:card #(let [topmost (get-nested-host %)]
                                      (and (is-remote? (second (get-zone topmost)))
                                           (= (last (get-zone topmost)) :content)
                                           (not (rezzed? %))))}
                   :async true
                   :effect (effect (wait-for [{[exposed] :cards} (expose state side (make-eid state eid) [target])]
                                     (continue-ability
                                       state :runner
                                       (when (and exposed
                                                  (= chosen-type (:type target)))
                                         {:msg (simple-msg
                                                {:effect/type :gain-credits
                                                 :effect/count 5})
                                          :async true
                                          :effect (effect (gain-credits state side eid 5))})
                                       card nil)))})
                card nil))}})

(defcard "Fear the Masses"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [(successful-run-replace-breach
              {:target-server :hq
               :this-card-run true
               :mandatory true
               :ability
               {:async true
                :msg (simple-msg
                      {:effect/type :force-corp-trash-top-of-rd
                       :effect/count 1})
                :effect (effect (wait-for
                               (mill state :corp (make-eid state eid) :corp 1)
                               (continue-ability
                                 state side
                                 (let [n (count (filter #(same-card? :title card %) (:hand runner)))]
                                   {:async true
                                    :prompt {:msg/type :prompt_how-many-copies-do-you-want-to-reveal
                                             :msg/title card}
                                    :choices {:card #(and (in-hand? %)
                                                          (same-card? :title card %))
                                              :max n}
                                    :msg (simple-msg
                                          {:effect/type :reveal-copies-of-self
                                           :effect/count (count targets)}
                                          {:effect/type :force-corp-trash-additional-top-of-rd
                                           :effect/count (count targets)})
                                    :effect (effect (wait-for
                                                   (reveal state :runner (make-eid state eid) targets)
                                                   (mill state :corp eid :corp (count targets))))})
                                 card nil)))}})]})

(defcard "Feint"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [{:event :encounter-ice
             :automatic :bypass
             :req (req (< (get-in card [:special :bypass-count] 0) 2))
             :msg (simple-msg
                   {:effect/type :bypass-ice
                    :effect/card-str (:ice context)})
             :effect (effect (bypass-ice state)
                          (update! state side (update-in card [:special :bypass-count] (fnil inc 0))))}
            {:event :successful-run
             :effect (effect (prevent-access state side))}]})

(defcard "Finality"
  {:makes-run true
   :on-play (run-server-ability :rd {:additional-cost [(->c :brain 1)]})
   :events [{:event :successful-run
             :silent true
             :req (req (= :rd (target-server context))
                            this-card-run)
             :effect (effect (register-events
                              state side card [(breach-access-bonus :rd 3 {:duration :end-of-run})]))}]})

(defcard "Fisk Investment Seminar"
  {:on-play
   {:msg (simple-msg
          {:effect/type :each-player-draws-cards
           :effect/count 3})
    :change-in-game-state {:req (req (or (seq (:deck runner))
                                         (seq (:deck corp))))}
    :async true
    :effect (effect (wait-for (draw state :runner (make-eid state eid) 3 {:suppress-checkpoint true})
                           (draw state :corp eid 3)))}})

(defcard "Forged Activation Orders"
  {:on-play
   {:choices {:card (every-pred ice? (complement rezzed?))}
    :change-in-game-state {:req (req (some (every-pred ice? (complement rezzed?)) (all-installed state :corp)))}
    :async true
    :effect (effect (let [ice target
                       serv (zone->name (second (get-zone ice)))
                       icepos (card-index state ice)]
                   (continue-ability
                     state :corp
                     (choose-one-helper
                       [{:option (str "Rez " (card-str state ice))
                         :req (req (can-rez? state :corp ice)
                                   (can-pay? state :corp eid ice nil (get-rez-cost state :corp ice nil)))
                         :ability {:msg (simple-msg
                                          {:effect/type :force-corp-rez
                                           :effect/title (get-title ice)})
                                   :async true
                                   :effect (effect (rez state :corp eid ice))}}
                        {:option {:msg/type :choice_trash
                                  :msg/card (card-str state ice)}
                         :ability {:msg (simple-msg
                                          {:effect/type :force-corp-trash
                                           :effect/title (get-title ice)})
                                   :async true
                                   :effect (effect (trash state :corp eid ice {:cause-card card
                                                                               :cause :forced-to-trash}))}}])
                     card nil)))}})

(defcard "Forked"
  (cutlery "Sentry"))

(defcard "Frame Job"
  {:on-play
   {:prompt (->msg-map :prompt_choose-an-agenda-to-forfeit)
    :change-in-game-state {:req (req (:scored runner))}
    :choices (effect (:scored runner))
    :msg (simple-msg
          {:effect/type :forfeit
           :effect/title (get-title target)}
          {:effect/type :give-bad-publicity
           :effect/count 1})
    :async true
    :effect (effect (wait-for (forfeit state side (make-eid state eid) target {:msg false})
                           (gain-bad-publicity state :corp eid 1)))}})

(defcard "Frantic Coding"
  {:on-play
   {:async true
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :effect
    (effect
      (continue-ability
        state side (let [top-ten (take 10 (:deck runner))]
          {:prompt {:msg/type :prompt_top-cards-of-stack
                    :msg/count (count top-ten)
                    :msg/titles top-ten}
           :choices [(->msg-map :choice_ok)]
           :async true
           :effect
           (effect
             (continue-ability
               state side {:prompt (->msg-map :prompt_install-a-program)
                :choices (concat
                           (->> top-ten
                                (filter #(and (program? %)
                                              (runner-can-pay-and-install? state side (assoc eid :source card) % {:cost-bonus -5})))
                                (sort-by :title)
                                (seq))
                           [(->msg-map :choice_done)])
                :async true
                :effect
                (effect (letfn [(log-and-trash-cards [cards eid]
                               (system-msg state side
                                           (str "uses " (get-title card)
                                                " to trash "
                                                (enumerate-cards cards)
                                                " from the top of the stack"))
                               (trash-cards state side eid cards {:unpreventable true :cause-card card}))]
                       (if (msg-type? target :choice_done)
                         (log-and-trash-cards top-ten eid)
                         (let [number-of-shuffles (count (turn-events state :runner :runner-shuffle-deck))]
                           (wait-for (runner-install state side (make-eid state {:source card :source-type :runner-install})
                                                     target {:cost-bonus -5
                                                             :msg-keys {:display-origin true
                                                                        :install-source card}})
                                     (if (= number-of-shuffles (count (turn-events state :runner :runner-shuffle-deck)))
                                       (log-and-trash-cards (remove #(same-card? % target) top-ten) eid)
                                       (do (system-msg state side "does not have to trash cards because the stack was shuffled")
                                           (effect-completed state side eid))))))))}
               card nil))})
        card nil))}})

(defcard "\"Freedom Through Equality\""
  {:events [{:event :agenda-stolen
             :msg (simple-msg
                   {:effect/type :add-self-to-score-area
                    :effect/value 1})
             :effect (effect (as-agenda state :runner card 1))}]})

(defcard "Freelance Coding Contract"
  {:on-play
   {:choices {:max 5
              :card #(and (program? %)
                          (in-hand? %))}
    :change-in-game-state {:req (req (seq (:hand runner)))}
    :msg (simple-msg
          {:effect/type :trash-cards
           :effect/count (count targets)
           :effect/card-strs targets}
          {:effect/type :gain-credits
           :effect/count (* 2 (count targets))})
    :async true
    :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:unpreventable true :cause-card card})
                           (gain-credits state side eid (* 2 (count targets)))))}})

(defcard "Game Day"
  {:on-play
   {:msg (simple-msg
          {:effect/type :draw-cards
           :effect/count (- (hand-size state :runner) (count (:hand runner)))})
    :change-in-game-state {:req (req (pos? (- (hand-size state :runner) (count (:hand runner)))))}
    :async true
    :effect (effect (draw state side eid (- (hand-size state :runner) (count (:hand runner)))))}})

(defcard "Glut Cipher"
  {:makes-run true
   :on-play (run-server-ability :archives)
   :events [(successful-run-replace-breach
              {:target-server :archives
               :this-card-run true
               :mandatory true
               :ability
               {:req (req (<= 5 (count (:discard corp))))
                :show-discard true
                :async true
                :player :corp
                :waiting-prompt true
                :prompt "Choose 5 cards from Archives to add to HQ"
                :choices {:max 5
                          :all true
                          :card #(and (corp? %)
                                      (in-discard? %))}
                :msg (simple-msg
                      (let [seen (seq (filter :seen targets))
                            unseen (count (remove :seen targets))]
                        (cond
                          (and seen (pos? unseen))
                          {:effect/type :move-seen-unseen-into-hq
                           :effect/seen seen
                           :effect/unseen-cnt unseen}
                          seen
                          {:effect/type :move-seen-into-hq
                           :effect/seen seen}
                          (pos? unseen)
                          {:effect/type :move-unseen-into-hq
                           :effect/unseen-cnt unseen}))
                      {:effect/type :trash-n-cards
                       :effect/count 5})
                :effect (effect (doseq [c targets]
                               (move state side c :hand))
                             (trash-cards state :corp eid (take 5 (shuffle (:hand (:corp @state))))
                                          {:cause-card card}))}})]})

(defcard "Government Investigations"
  {:flags {:prevent-secretly-spend (effect 2)}})

(defcard "Guinea Pig"
  {:on-play
   {:msg (simple-msg
          :trash-all-cards-in-grip
          {:effect/type :gain-credits
           :effect/count 10})
    :async true
    :effect (effect (wait-for (trash-cards state side (make-eid state eid) (:hand runner) {:unpreventable true
                                                                   :cause-card card})
                           (gain-credits state :runner eid 10)))}})

(defcard "Hacktivist Meeting"
  {:static-abilities [{:type :rez-additional-cost
                       :req (req (not (ice? target)))
                       :value [(->c :randomly-trash-from-hand 1)]}]})

(defcard "Harmony AR Therapy"
  (letfn [(choose-end [to-shuffle]
            (let [to-shuffle (sort to-shuffle)]
              {:msg (simple-msg
                     {:effect/type :shuffle-cards-into-stack
                      :effect/count (count to-shuffle)
                      :effect/titles (mapv #(if (string? %) % (get-title %)) to-shuffle)})
               :effect (effect (doseq [c-title to-shuffle]
                              (let [c (some #(when (= (:title %) c-title) %) (:discard runner))]
                                (move state side c :deck)))
                            (shuffle! state side :deck))}))
          (choose-next [to-shuffle target remaining]
            (let [remaining (if (msg-type? target :choice_done)
                              remaining
                              (remove #(= % target) remaining))
                  to-shuffle (if (msg-type? target :choice_done)
                               to-shuffle
                               (if target
                                 (concat to-shuffle [target])
                                 []))
                  remaining-choices (- 5 (count to-shuffle))
                  finished? (or (msg-type? target :choice_done)
                                (= 0 remaining-choices)
                                (empty? remaining))]
              {:prompt (msg (if finished?
                              (str "Shuffling: " (enumerate-str to-shuffle))
                              (str "Choose up to " remaining-choices
                                   (when (not-empty to-shuffle)
                                     " more")
                                   " cards."
                                   (when (not-empty to-shuffle)
                                     (str "[br]Shuffling: " (enumerate-str to-shuffle))))))
               :async true
               :choices (effect (if finished?
                               [(->msg-map :choice_ok) (->msg-map :choice_start-over)]
                               (concat remaining (when (not-empty to-shuffle) [(->msg-map :choice_done)]))))
               :effect (effect (if finished?
                              (if (msg-type? target :choice_ok)
                                (continue-ability state side (choose-end to-shuffle) card nil)
                                (continue-ability state side (choose-next '() nil (distinct (map :title (:discard runner)))) card nil))
                              (continue-ability state side (choose-next to-shuffle target remaining) card nil)))}))]
    {:on-play
     {:rfg-instead-of-trashing true
      :waiting-prompt true
      :async true
      :effect (effect (if (and (not (zone-locked? state :runner :discard))
                            (pos? (count (:discard runner))))
                     (continue-ability state side (choose-next '() nil (sort (distinct (map :title (:discard runner))))) card nil)
                     (do (system-msg state :runner (str "uses " (:title card) " to shuffle the stack"))
                         (shuffle! state :runner :deck)
                         (effect-completed state side eid))))}}))

(defcard "High-Stakes Job"
  {:makes-run true
   :on-play {:prompt (->msg-map :prompt_choose-a-server)
             :choices (effect (let [unrezzed-ice #(seq (filter (complement rezzed?) (:ices (second %))))
                                 bad-zones (keys (filter (complement unrezzed-ice) (get-in @state [:corp :servers])))]
                             (zones->sorted-names (remove (set bad-zones) (get-runnable-zones state side eid card nil)))))
             :async true
             :effect (effect (make-run state side eid target card))}
   :events [{:event :run-ends
             :req (req (:successful target)
                            this-card-run)
             :msg (simple-msg
                   {:effect/type :gain-credits
                    :effect/count 12})
             :async true
             :effect (effect (gain-credits state :runner eid 12))}]})

(defcard "Hostage"
  {:on-play
   {:prompt "Choose a Connection"
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :choices (effect (cancellable (filter #(has-subtype? % "Connection") (:deck runner)) :sorted))
    :msg (simple-msg
          {:effect/type :add-card-from-stack-to-grip
           :effect/card-str target}
          :shuffle-stack)
    :async true
    :cancel fail-to-find!
    :effect (effect (trigger-event state side :searched-stack)
                    (continue-ability
                      state side (let [connection target]
                        (if (runner-can-pay-and-install? state side (assoc eid :source card) connection)
                          {:optional {:prompt {:msg/type :prompt_install
                                               :msg/title connection}
                                      :yes-ability {:async true
                                                    :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install) connection nil)
                                                                    (shuffle! state side :deck))}
                                      :no-ability {:effect (effect (move state side connection :hand)
                                                                   (shuffle! state side :deck))}}}
                          {:effect (effect (move state side connection :hand)
                                           (shuffle! state side :deck))}))
                      card nil))}})

(defcard "Hot Pursuit"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [{:event :successful-run
             :automatic :gain-credits
             :async true
             :msg (simple-msg
                   {:effect/type :gain-credits
                    :effect/count 9}
                   {:effect/type :take-tags
                    :effect/count 1})
             :req (req (= :hq (target-server context))
                            this-card-run)
             :effect (effect (wait-for (gain-tags state :runner (make-eid state eid) 1 {:suppress-checkpoint true})
                                    (gain-credits state :runner eid 9)))}]})

(defcard "I've Had Worse"
  {:on-play {:async true
             :change-in-game-state {:req (req (seq (:deck runner)))}
             :effect (effect (draw state side eid 3))}
   :on-trash {:when-inactive true
              :interactive (effect true)
              :async true
              :req (req (#{:meat :net} (:cause context)))
              :msg (simple-msg
                    {:effect/type :draw-cards
                     :effect/count 3})
              :effect (effect (draw state :runner eid 3))}})

(defcard "Illumination"
  (letfn [(install-fn [remaining]
            {:prompt (str "install a card from the Grip, paying 1 [Credits] less ("
                          remaining " remaining)")
             :choices {:req (req (in-hand*? state target)
                                      (or (hardware? target)
                                          (resource? target)
                                          (program? target))
                                      (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus -1}))}
             :async true
             :waiting-prompt true
             :effect (effect (wait-for (runner-install state side (make-eid state eid) target {:cost-bonus -1
                                                                       :msg-keys {:install-source card
                                                                                  :display-origin true}})
                                    (if (> remaining 1)
                                      (continue-ability
                                        state side
                                        (install-fn (dec remaining))
                                        card nil)
                                      (effect-completed state side eid))))})]
    {:makes-run true
     :play-sound "illumination"
     :on-play (run-server-ability :rd)
     :events [(assoc (install-fn 3)
                     :event :successful-run
                     :interactive (effect true)
                     :req (effect (and this-card-run
                                    (= :rd (target-server context)))))]}))

(defcard "Immolation Script"
  {:makes-run true
   :on-play (run-server-ability :archives)
   :events [{:event :breach-server
             :automatic :pre-breach
             :async true
             :req (req (= :archives (:server context))
                            ;; don't prompt unless there's at least 1 rezzed piece of ice matching one in Archives
                            (not-empty (set/intersection
                                         (into #{} (map :title (filter ice? (:discard corp))))
                                         (into #{} (map :title (filter rezzed? (all-installed state :corp)))))))
             :prompt "Choose a piece of ice in Archives"
             :choices (effect (filter ice? (:discard corp)))
             :effect (effect (continue-ability
                               state side
                               (let [ice target]
                                 {:async true
                                  :prompt (msg "Choose a rezzed copy of " (:title ice) " to trash")
                                  :choices {:card #(and (ice? %)
                                                        (rezzed? %)
                                                        (same-card? :title % ice))}
                                  :msg (simple-msg
                                        {:effect/type :trash-card
                                         :effect/card-str target})
                                  :effect (effect (trash state side eid target {:cause-card card}))})
                               card nil))}]})

(defcard "In the Groove"
  {:events [(choose-one-helper
              {:event :runner-install
               :duration :end-of-turn
               :req (req (<= 1 (:cost (:card context)))
                              (not (:facedown context)))
               :interactive (effect (or (has-subtype? (:card context) "Cybernetic")
                                     (first-event? state side :runner-install)))}
              [{:option {:msg/type :choice_draw-cards
                         :msg/count 1}
                :ability {:msg (simple-msg
                                 {:effect/type :draw-cards
                                  :effect/count 1})
                          :async true
                          :effect (effect (draw state side eid 1))}}
               {:option {:msg/type :choice_gain-credits
                         :msg/credits 1}
                :ability {:msg (simple-msg
                                 {:effect/type :gain-credits
                                  :effect/count 1})
                          :async true
                          :effect (effect (gain-credits state side eid 1))}}])]})

(defcard "Independent Thinking"
  (letfn [(cards-to-draw [targets]
            (* (count targets)
               (if (some #(and (not (facedown? %)) (has-subtype? % "Directive")) targets) 2 1)))]
    {:on-play
     {:prompt "Choose up to 5 installed cards to trash"
      :change-in-game-state {:req (req (seq (all-installed state :runner)))}
      :choices {:max 5
                :card #(and (installed? %)
                         (runner? %))}
      :msg (simple-msg
            {:effect/type :trash-cards
             :effect/count (count targets)
             :effect/card-strs targets}
            {:effect/type :draw-cards
             :effect/count (cards-to-draw targets)})
      :async true
      :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause-card card})
                        (draw state :runner eid (cards-to-draw targets))))}}))

(defcard "Indexing"
  {:makes-run true
   :on-play (run-server-ability :rd)
   :events [(successful-run-replace-breach
              {:target-server :rd
               :this-card-run true
               :ability
               {:msg (simple-msg
                      {:effect/type :rearrange-top-n-cards-rd
                       :effect/count 5})
                :waiting-prompt true
                :async true
                :effect (effect
                          (continue-ability
                            state side (let [from (take 5 (:deck corp))]
                              (when (pos? (count from))
                                (reorder-choice :corp :corp from '() (count from) from)))
                            card nil))}})]})

(defcard "Infiltration"
  {:on-play (choose-one-helper
              [{:option {:msg/type :choice_gain-credits
                         :msg/credits 2}
                :ability (gain-credits-ability 2)}
               {:option "Expose a card"
                :ability {:choices {:card #(and (installed? %)
                                               (not (rezzed? %)))}
                          :async true
                          :effect (effect (expose state side eid [target]))}}])})

(defcard "Information Sifting"
  (letfn [(access-pile [cards pile pile-size]
            {:prompt (->msg-map :prompt_choose-a-card-to-access-you-must-access-all-cards)
             :choices [(str "Card from pile " pile)]
             :async true
             :req (req (if (:max-access run)
                         (< (total-cards-accessed run) (:max-access run))
                         true))
             :effect (effect (wait-for
                            (access-card state side (make-eid state eid) (first cards))
                            (if (< 1 (count cards))
                              (continue-ability state :runner (access-pile (rest cards) pile pile-size) card nil)
                              (effect-completed state side eid))))})
          (which-pile [p1 p2]
            {:waiting-prompt true
             :prompt "Choose a pile to access"
             :choices [(str "Pile 1 (" (quantify (count p1) "card") ")")
                       (str "Pile 2 (" (quantify (count p2) "card") ")")]
             :async true
             :effect (effect (let [choice (if (str/starts-with? target "Pile 1") 1 2)]
                            (system-msg state side (str "chooses to access " target))
                            (continue-ability
                              state side
                              (access-pile (if (= 1 choice) p1 p2) choice (count (if (= 1 choice) p1 p2)))
                              card nil)))})]
    (let [access-effect
          {:player :corp
           :req (req (<= 1 (count (:hand corp))))
           :async true
           :waiting-prompt true
           :prompt (msg "Choose up to " (quantify (dec (count (:hand corp))) "card") " for the first pile")
           :choices {:card #(and (in-hand? %)
                                 (corp? %))
                     :max (effect (dec (count (:hand corp))))}
           :effect (effect (continue-ability
                          state :runner
                             (which-pile (shuffle targets)
                                         (shuffle (vec (set/difference
                                                         (set (:hand corp)) (set targets)))))
                             card nil))}]
      {:makes-run true
       :on-play (run-server-ability :hq)
       :events [(successful-run-replace-breach
                  {:target-server :hq
                   :this-card-run true
                   :mandatory true
                   :ability access-effect})]})))

(defcard "Inject"
  {:on-play
   {:async true
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :effect (effect (let [cards (take 4 (:deck runner))
                       programs (filter program? cards)
                       others (remove program? cards)]
                   (wait-for
                     (reveal state side (make-eid state eid) cards)
                     (if (seq programs)
                       (wait-for (trash-cards state side (make-eid state eid) programs {:unpreventable true
                                                                   :cause-card card})
                                 (system-msg state side (str "reveals "
                                                             (enumerate-cards programs)
                                                             " from the top of the stack,"
                                                             " trashes them, and gains "
                                                             (count programs) " [Credits]"))
                                 (wait-for (gain-credits state side (make-eid state eid) (count programs))
                                           (doseq [c others]
                                             (move state side c :hand)
                                             (system-msg state side (str "adds " (:title c) " to the grip")))
                                           (effect-completed state side eid)))
                       (do (doseq [c others]
                             (move state side c :hand)
                             (system-msg state side (str "adds " (:title c) " to the grip")))
                           (effect-completed state side eid))))))}})

(defcard "Injection Attack"
  {:makes-run true
   :on-play
   {:prompt (->msg-map :prompt_choose-a-server)
    :choices (effect runnable-servers)
    :change-in-game-state {:req (req (seq runnable-servers))}
    :async true
    :effect (effect (continue-ability
                      state side (let [server target]
                        {:prompt (->msg-map :prompt_choose-an-icebreaker)
                         :choices {:card #(and (installed? %)
                                               (has-subtype? % "Icebreaker"))}
                         :async true
                         :effect (effect (pump state side target 2 :end-of-run)
                                         (make-run state side eid server card))})
                      card nil))}})

(defcard "Inside Job"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :encounter-ice
             :automatic :bypass
             :req (req (first-run-event? state side :encounter-ice)
                            this-card-is-run-source)
             :msg (simple-msg
                   {:effect/type :bypass-ice
                    :effect/card-str (:ice context)})
             :effect (effect (bypass-ice state))}]})

(defcard "Insight"
  {:on-play
   {:async true
    :player :corp
    :change-in-game-state {:req (req (seq (:deck corp)))}
    :waiting-prompt true
    :effect (effect (wait-for
                   (resolve-ability state :corp (make-eid state eid) (reorder-choice :corp (take 4 (:deck corp))) card targets)
                   (let [top-4 (take 4 (get-in @state [:corp :deck]))]
                     (system-msg state :runner (str "reveals "
                                                    (enumerate-cards top-4)
                                                    " from the top of R&D (top->bottom)"))
                     (reveal state :runner eid top-4))))}})

(defcard "Interdiction"
  (let [ab (effect (register-turn-flag!
                     state side card :can-rez
                     (fn [state _side card]
                       (if (and (= (:active-player @state) :runner) (not (ice? card)))
                         ((constantly false)
                          (toast state :corp "Cannot rez non-ice on the Runner's turn due to Interdiction"))
                         true))))]
    {:on-play {:msg (simple-msg :prevent-corp-rez-non-ice-on-runner-turn)
               :effect ab}
     :events [{:event :runner-turn-begins
               :silent true
               :effect ab}]
     :leave-play (effect (clear-all-flags-for-card! state side card))}))

(defcard "Into the Depths"
  ;; note - Into the Depths specifies "each time you passed an ICE". This means, unlike bravado,
  ;; passing the same ice multiple times (ie thimblerig) counts.
  (let [all [{:label "Gain 4 [Credits]"
              :msg (simple-msg
                    {:effect/type :gain-credits
                     :effect/count 4})
              :async true
              :effect (effect (gain-credits state side eid 4))}
             {:label "install a program from the stack"
              :msg (simple-msg :install-program-from-stack)
              :async true
              :req (req (not (install-locked? state side)))
              :effect (effect (continue-ability
                                state side
                                {:prompt (->msg-map :prompt_choose-a-program-to-install)
                                 :choices (effect
                                           (concat
                                            (->> (:deck runner)
                                                 (filter
                                                  #(and (program? %)
                                                        (runner-can-pay-and-install? state side (assoc eid :source card) %)))
                                                 (sort-by :title)
                                                 (seq))
                                            [(->msg-map :choice_done)]))
                                 :msg (simple-msg
                                       (if (msg-type? target :choice_done)
                                         :shuffle-stack
                                         {:effect/type :install-from-stack
                                          :effect/title (:title target)}))
                                 :async true
                                 :effect (effect
                                          (trigger-event state side :searched-stack)
                                          (shuffle! state side :deck)
                                          (if (msg-type? target :choice_done)
                                            (effect-completed state side eid)
                                            (runner-install state side (assoc eid :source card :source-type :runner-install)
                                                            target {:msg-keys {:install-source card
                                                                               :display-origin true}})))}
                                card nil))}
             {:label "charge a card"
              :async true
              :effect (effect (continue-ability state side (charge-ability state side) card nil))}]
        choice (fn choice [abis rem]
                 {:prompt {:msg/type :prompt_choose-an-ability-to-resolve-remaining
                           :msg/count rem}
                  :waiting-prompt true
                  :choices (mapv #(capitalize (:label %)) abis)
                  :async true
                  :effect (effect
                           (let [chosen (some #(when (= target (capitalize (:label %))) %) abis)]
                             (wait-for
                               (resolve-ability state side (make-eid state eid) chosen card nil)
                               (if (< 1 rem)
                                 (continue-ability state side (choice (remove-once #(= % chosen) abis) (dec rem)) card nil)
                                 (effect-completed state side eid)))))})]
    {:makes-run true
     :on-play (run-any-server-ability)
     :events [{:event :successful-run
               :automatic :gain-credits
               :interactive (effect true)
               :async true
               :req (req this-card-run)
               :effect (effect (let [ice-passed (run-event-count state side :pass-ice)
                                  num-choices (if (nil? ice-passed) 0 (min 3 ice-passed))]
                              (if (< 0 num-choices)
                                (continue-ability state side (choice all num-choices) card nil)
                                (effect-completed state side eid))))}]}))

(defcard "Isolation"
  {:on-play
   {:additional-cost [(->c :resource 1)]
    :msg (simple-msg
          {:effect/type :gain-credits
           :effect/count 7})
    :async true
    :effect (effect (gain-credits state side eid 7))}})

(defcard "Itinerant Protesters"
  {:on-play {:msg (simple-msg :reduce-corp-max-hand-size-bad-publicity)}
   :static-abilities [(corp-hand-size+ (effect (- (count-bad-pub state))))]})

(defcard "Jailbreak"
  {:makes-run true
   :on-play (run-server-from-choices-ability ["HQ" "R&D"])
   :events [{:event :successful-run
             :automatic :draw-cards
             :silent true
             :async true
             :msg (simple-msg
                   {:effect/type :draw-cards
                    :effect/count 1})
             :req (req (#{:hq :rd} (target-server context))
                            this-card-run)
             :effect (effect (register-events
                              state side card [(breach-access-bonus (target-server context) 1 {:duration :end-of-run})])
                             (draw state side eid 1))}]})

(defcard "Joy Ride"
  {:on-play {:async true
             :change-in-game-state {:req (req rd-runnable)}
             :effect (effect (make-run state side eid :rd card))}
   :events [{:event :successful-run
             :automatic :draw-cards
             :silent true
             :async true
             :req (req (= :rd (target-server context))
                            this-card-run)
             :msg (simple-msg
                   {:effect/type :draw-cards
                    :effect/count 5})
             :effect (effect (draw state side eid 5))}]})

(defcard "Katorga Breakout"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :successful-run
             :automatic :draw-cards
             :req (req this-card-run
                            (not (zone-locked? state :runner :discard)))
             :prompt (->msg-map :prompt_choose-a-card-to-add-to-grip)
             :waiting-prompt true
             :choices (effect (cancellable (:discard runner) :sorted))
             :msg (simple-msg
                   {:effect/type :add-card-to-grip
                    :effect/title (:title target)})
             :effect (effect (move state side target :hand))}]})

(defcard "Khusyuk"
  (let [access-revealed (fn [revealed]
                          {:async true
                           :prompt (->msg-map :prompt_choose-a-card-to-access)
                           :waiting-prompt true
                           :not-distinct true
                           :choices revealed
                           :req (req (not= (:max-access run) 0))
                           :effect (effect (access-card state side eid target))})
        select-install-cost (fn [state]
                              (let [current-values
                                    (->> (all-active-installed state :runner)
                                         (keep :cost)
                                         (remove zero?)
                                         frequencies
                                         (merge {1 0})
                                         (into (sorted-map)))]
                                {:async true
                                 :prompt "Choose an install cost from among your installed cards"
                                 ;; We don't want to generate 99 prompt buttons, so only add 99 at the end
                                 :choices (mapv str (for [x (->> current-values keys last inc (range 1) (#(concat % [99])))]
                                                      (str x " [Credit]: " (quantify (get current-values x 0) "card"))))
                                 :effect (effect
                                          (complete-with-result
                                            state side eid
                                            [(str->int (first (str/split target #" ")))
                                             (min 6 (str->int (nth (str/split target #" ") 2)))]))}))
        access-effect
        {:async true
         :effect (effect
                  (wait-for
                    [[install-cost reveals] (resolve-ability state side (make-eid state eid) (select-install-cost state) card nil)]
                    (let [revealed (set-aside state :corp eid (take reveals (:deck corp)))]
                      (system-msg state :runner (str "uses " (:title card) " to choose an install cost of "
                                                     install-cost
                                                     " [Credit] and set aside "
                                                     (if (seq revealed)
                                                       (str (enumerate-cards revealed)
                                                            " from the top of R&D (top->bottom)")
                                                       "no cards")))
                      (wait-for
                        (resolve-ability state side (make-eid state eid) (when (and (seq revealed)
                                                               (not (get-only-card-to-access state)))
                                                      (access-revealed revealed))
                                         card nil)
                        (let [remainder (filter #(get-card state %) revealed)]
                          (doseq [c remainder]
                            (move state :corp c :deck))
                          (shuffle! state :corp :deck)
                          (system-msg state :corp (str "shuffles " (enumerate-cards remainder true) " into R&D"))
                          (effect-completed state side eid))))))}]
    {:makes-run true
     :on-play (run-server-ability :rd)
     :events [(successful-run-replace-breach
               {:target-server :rd
                :this-card-run true
                :mandatory true
                :ability access-effect})]}))

(defcard "Knifed"
  (cutlery "Barrier"))

(defcard "Kompromat"
  (letfn [(iced-servers [state side eid card]
            (filter #(-> (get-in @state (cons :corp (server->zone state %))) :ices count pos?)
                    (zones->sorted-names (get-runnable-zones state side eid card nil))))]
    {:makes-run true
     :on-play {:async true
               :rfg-instead-of-trashing true
               :change-in-game-state {:req (req (seq (iced-servers state side eid card)))}
               :prompt (->msg-map :prompt_choose-an-iced-server)
               :choices (effect (iced-servers state side eid card))
               :effect (effect (make-run state side eid target card))}
     :events [{:event :run-ends
               :req (req this-card-run (:successful context))
               :async true
               :interactive (effect true)
               :effect (effect (let [valid-ice (filter #(and (ice? %)
                                                          (rezzed? %)
                                                          (= (first (:server context)) (second (get-zone %))))
                                                    (all-installed state :corp))]
                              (continue-ability
                                state side
                                (if (seq valid-ice)
                                  {:prompt "Derez an ice? (if you click done, you take a bad publicity)"
                                   :player :corp
                                   :waiting-prompt true
                                   :choices {:req (req (some #(same-card? % target) valid-ice))}
                                   :cancel {:display-side :runner
                                            :msg (simple-msg
                                                  {:effect/type :give-bad-publicity
                                                   :effect/count 1})
                                            :async true
                                            :effect (effect (gain-bad-publicity state :runner eid 1))}
                                   :msg (simple-msg
                                         {:effect/type :derez-card
                                          :effect/card-str target})
                                   :display-side :corp
                                   :async true
                                   :effect (effect (derez state side eid target {:no-msg true}))}
                                  {:msg (simple-msg
                                         {:effect/type :give-bad-publicity
                                          :effect/count 1})
                                   :async true
                                   :effect (effect (gain-bad-publicity state :runner eid 1))})
                                card nil)))}]}))

(defcard "Kraken"
  {:on-play
   {:req (req (:stole-agenda runner-reg))
    :prompt (->msg-map :prompt_choose-a-server)
    :change-in-game-state {:req (req (some ice? (all-installed state :corp)))}
    :choices (effect servers)
    :msg (simple-msg
          {:effect/type :force-trash-installed-ice
           :effect/server target})
    :async true
    :effect (effect
              (continue-ability
                state :corp
                (let [cause card
                      serv (second (server->zone state target))]
                  {:player :corp
                   :async true
                   :prompt (msg "Choose a piece of ice in " target " to trash")
                   :choices {:card #(and (ice? %)
                                         (= serv (second (get-zone %))))}
                   :effect (effect (system-msg state side {:msg/type :msg_trash-card
                                                           :msg/card-str target})
                                   (trash state :corp eid target {:cause-card cause}))})
                nil nil))}})

(defcard "Labor Rights"
  {:on-play
   {:rfg-instead-of-trashing true
    :async true
    :change-in-game-state {:req (req (or (seq (:deck runner))
                                         (and (seq (:discard runner))
                                              (not (zone-locked? state :runner :discard)))))}
    :effect (effect
              (let [mill-count (min 3 (count (:deck runner)))
                    top-n-msg (seq (take mill-count (:deck runner)))]
                (wait-for (mill state :runner (make-eid state eid) :runner mill-count)
                          (system-msg state :runner (if top-n-msg
                                                      (str "trashes " (enumerate-cards top-n-msg)
                                                           " from the top of the stack")
                                                      "trashes no cards from the top of the stack"))
                          (let [heap-count (min 3 (count (get-in @state [:runner :discard])))]
                            (continue-ability
                              state side
                              (if (not (zone-locked? state :runner :discard))
                                {:prompt (str "Choose " (quantify heap-count "card") " to shuffle into the stack")
                                 :show-discard true
                                 :async true
                                 :choices {:max heap-count
                                           :all true
                                           :not-self true
                                           :card #(and (runner? %)
                                                       (in-discard? %))}
                                 :effect (effect (doseq [c targets]
                                                (move state side c :deck))
                                              (system-msg state :runner (str "shuffles " (enumerate-cards targets)
                                                                             " from the heap into the stack, and draws 1 card"))
                                              (shuffle! state :runner :deck)
                                              (draw state :runner eid 1))}
                                {:async true
                                 :effect (effect
                                          (system-msg state :runner "shuffles the stack and draws 1 card")
                                          (shuffle! state :runner :deck)
                                          (draw state :runner eid 1))})
                              card nil)))))}})

(defcard "Lawyer Up"
  {:on-play
   {:msg (simple-msg
          {:effect/type :remove-tags
           :effect/count 2}
          {:effect/type :draw-cards
           :effect/count 3})
    :change-in-game-state {:req (req (or tagged (seq (:deck runner))))}
    :async true
    :effect (effect (wait-for (lose-tags state side (make-eid state eid) 2)
                           (draw state side eid 3)))}})

(defcard "Lean and Mean"
  {:makes-run true
   :on-play
   {:prompt (->msg-map :prompt_choose-a-server)
    :change-in-game-state {:req (req (seq runnable-servers))}
    :choices (effect runnable-servers)
    :msg (simple-msg
          {:effect/type :make-a-run-on
           :effect/server target}
          (when (<= (count (filter program? (all-active-installed state :runner))) 3)
            {:effect/type :give-strength-all-icebreakers-during-run
             :effect/bonus 2}))
    :async true
    :effect (effect (when (<= (count (filter program? (all-active-installed state :runner))) 3)
                      (pump-all-icebreakers state side 2 :end-of-run))
                    (make-run state side eid target card))}})

(defcard "Leave No Trace"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :run-ends
             :async true
             :effect (effect (let [rezzed-ice (->> (run-events target :rez)
                                                (keep (fn [[{:keys [card]}]]
                                                        (when (ice? card)
                                                          (get-card state card))))
                                                (filter rezzed?))]
                            (derez state :runner eid rezzed-ice)))}]})

(defcard "Legwork"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [{:event :successful-run
             :silent true
             :req (req (= :hq (target-server context))
                            this-card-run)
             :effect (effect (register-events
                              state side card [(breach-access-bonus :hq 2 {:duration :end-of-run})]))}]})

(defcard "Leverage"
  {:on-play
   {:optional
    {:req (req (some #{:hq} (:successful-run runner-reg)))
     :player :corp
     :prompt {:msg/type :prompt_take-bad-publicity
              :msg/count 2}
     :waiting-prompt true
     :yes-ability {:player :corp
                   :msg (simple-msg
                         {:effect/type :force-take-bad-publicity
                          :effect/count 2})
                   :effect (effect (gain-bad-publicity state :corp 2))}
     :no-ability {:player :runner
                  :msg (simple-msg :prevent-damage-until-next-turn)
                  :effect (effect
                            (register-lingering-effect
                              state side card
                              {:type :prevention
                               :duration :until-runner-turn-begins
                               :req (req (= :runner side))
                               :value {:prevents :damage
                                       :type :floating
                                       :max-uses 1
                                       :card card
                                       :mandatory true
                                       :ability {:async true
                                                 :card card
                                                 :condition :floating
                                                 :req (req (preventable? context))
                                                 :msg (simple-msg
                                                       (let [t (case (damage-type state)
                                                                 :meat :prevent-meat-damage
                                                                 (:brain :core) :prevent-core-damage
                                                                 :net :prevent-net-damage)]
                                                         {:effect/type t
                                                          :effect/count (:remaining context)}))
                                                 :effect (effect (prevent-damage state side eid :all))}}}))}}}})

(defcard "Levy AR Lab Access"
  {:on-play
   {:msg (simple-msg
          (if (zone-locked? state :runner :discard)
            :shuffle-grip-into-stack
            :shuffle-grip-and-heap-into-stack))
    :rfg-instead-of-trashing true
    :async true
    :effect (effect (shuffle-into-deck state side :hand :discard)
                    (draw state side eid 5))}})

(defcard "Lie Low"
  (letfn [(remove-tag-opt [x]
            {:option {:msg/type :choice_remove-tags
                      :msg/count x}
             :req (req (>= (count-tags state) x))
             :ability {:msg (simple-msg
                             {:effect/type :remove-tags
                              :effect/count x})
                       :async true
                       :effect (effect (lose-tags state side eid x))}})]
    {:on-play (choose-one-helper
               {:change-in-game-state {:req (req (or (seq (:deck runner)) tagged))}}
               [{:option {:msg/type :choice_draw-cards
                          :msg/count 4}
                 :ability {:msg (simple-msg
                                 {:effect/type :draw-cards
                                  :effect/count 4})
                           :async true
                           :effect (effect (draw state side eid 4))}}
                {:option "Remove up to 2 tags"
                 :ability (choose-one-helper (mapv remove-tag-opt [0 1 2]))}])}))

(defcard "Lucky Find"
  {:on-play
   {:msg (simple-msg
          {:effect/type :gain-credits
           :effect/count 9})
    :async true
    :effect (effect (gain-credits state side eid 9))}})

(defcard "Mad Dash"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :run-ends
             :async true
             :req (req this-card-run)
             :effect (effect (if (:did-steal target)
                            (do (system-msg state :runner
                                            "adds Mad Dash to [their] score area as an agenda worth 1 agenda point")
                                (as-agenda state :runner (get-card state card) 1)
                                (effect-completed state side eid))
                            (do (system-msg state :runner
                                            "suffers 1 meat damage from Mad Dash")
                                (damage state side eid :meat 1 {:card card}))))}]})

(defcard "Maintenance Access"
  {:makes-run true
   :events [{:event :pre-approach-server
             :unregister-once-resolved true
             :interactive (effect true)
             :msg (simple-msg :redirect-run-to-hq)
             :req (req (= :archives (-> run :server first)))
             :effect (effect (swap! state assoc-in [:run :server] [:hq]))}]
   :on-play (run-server-ability :archives)})

(defcard "Making an Entrance"
  (letfn [(entrance-trash [cards]
            {:prompt (->msg-map :prompt_choose-a-card-to-trash)
             :choices (concat cards [(->msg-map :choice_done)])
             :async true
             :effect (effect (if (msg-type? target :choice_done)
                            (continue-ability
                              state side
                              (when (seq cards)
                                (reorder-choice :runner :corp cards '()
                                                (count cards) cards))
                              card nil)
                            (wait-for (trash state side (make-eid state eid) target {:unpreventable true
                                                                :cause-card card})
                                      (system-msg state side (str "trashes " (:title target)))
                                      (continue-ability
                                        state side
                                        (when-let [cards (seq (remove-once #(= % target) cards))]
                                          (entrance-trash cards))
                                        card nil))))})]
    {:on-play
     {:msg (simple-msg
            {:effect/type :trash-or-rearrange-top-of-stack
             :effect/count 6})
      :change-in-game-state {:req (req (seq (:deck runner)))}
      :async true
      :waiting-prompt true
      :effect (effect (continue-ability state side (entrance-trash (take 6 (:deck runner))) card nil))}}))

(defcard "Marathon"
  {:makes-run true
   :on-play run-remote-server-ability
   :events [{:event :run-ends
             :req (req this-card-run)
             :effect (effect
                       (let [blocked-server (first (:server target))]
                         (register-lingering-effect
                           state side card
                           {:type :cannot-run-on-server
                            :req (req true)
                            :value [blocked-server]
                            :duration :end-of-turn}))
                       (when (:successful target)
                         (system-msg state :runner "gains [Click] and adds Marathon to [their] grip")
                         (gain-clicks state :runner 1)
                         (move state :runner card :hand)
                         (unregister-events state side card)))}]})

(defcard "Mars for Martians"
  (letfn [(count-clan [state]
            (->> (all-active-installed state :runner)
              (filter #(and (has-subtype? % "Clan") (resource? %)))
              (count)))]
    {:on-play
     {:msg (simple-msg
             {:effect/type :draw-cards
              :effect/count (count-clan state)}
             {:effect/type :gain-credits
              :effect/count (count-tags state)})
      :async true
      :effect (effect (wait-for (draw state side (make-eid state eid) (count-clan state))
                        (gain-credits state side eid (count-tags state))))}}))

(defcard "Mass Install"
  (letfn [(mhelper [n]
            (when (< n 3)
              {:async true
               :req (req (some #(and (program? %)
                                     (runner-can-pay-and-install? state side (assoc eid :source card :source-type :runner-install) %))
                               (all-cards-in-hand* state :runner)))
               :prompt (->msg-map :prompt_choose-a-program-to-install)
               :choices {:req (req (program? target)
                                        (in-hand*? state target)
                                        (runner-can-pay-and-install? state side (assoc eid :source card :source-type :runner-install) target))}
               :effect (effect (wait-for (runner-install state side (make-eid state eid) target {:msg-keys {:install-source card
                                                                                    :display-origin true}})
                                      (continue-ability state side (mhelper (inc n)) card nil)))}))]
    {:on-play
     {:async true
      :change-in-game-state {:silent true :req (req (seq (all-cards-in-hand* state :runner)))}
      :effect (effect (continue-ability state side (mhelper 0) card nil))}}))

(defcard "Meeting of Minds"
  (letfn [(credit-gain-abi [type]
            {:choices {:max (effect (count (:hand runner)))
                       :card #(and (runner? %)
                                (in-hand? %)
                                (has-subtype? % type))}
             :prompt (msg "Choose any number of " (decapitalize type) " resources to reveal")
             :msg (simple-msg
                    {:effect/type :reveal-cards-in-grip
                     :effect/count (count targets)
                     :effect/titles (sort-by get-title targets)}
                    {:effect/type :gain-credits
                     :effect/count (count targets)})
             :async true
             :effect (effect (wait-for
                               (reveal state side (make-eid state eid) targets)
                               (gain-credits state side eid (* 1 (count targets)))))})
          (tutor-abi [type]
            {:prompt (str "Choose a " (decapitalize type) " resource")
             :choices (effect (cancellable (filter #(has-subtype? % type)
                                             (:deck runner)) :sorted))
             :cancel {:async true
                      :msg (simple-msg :shuffle-stack)
                      :effect (effect (trigger-event state side :searched-stack)
                                (shuffle! state side :deck)
                                (continue-ability state side (credit-gain-abi type) card nil))}
             :msg (simple-msg
                    {:effect/type :add-card-from-stack-to-grip
                     :effect/card-str target}
                    {:effect/type :shuffle-stack})
             :async true
             :effect (effect (trigger-event state side :searched-stack)
                       (move state side target :hand)
                       (shuffle! state side :deck)
                       (continue-ability state side (credit-gain-abi type) card nil))})]
    {:on-play {:prompt (->msg-map :prompt_choose-one)
               :async true
               :waiting-prompt true
               :choices ["Connection" "Virtual"]
               :effect (effect (let [choice target]
                                 (continue-ability
                                   state side
                                   {:optional
                                    {:prompt (str "Search the stack for a " (decapitalize choice) " resource?")
                                     :yes-ability
                                     {:async true
                                      :msg (simple-msg
                                             (if (= "Connection" choice)
                                               :search-stack-for-connection-resource
                                               :search-stack-for-virtual-resource))
                                      :effect (effect (continue-ability state side (tutor-abi choice) card nil))}
                                     :no-ability
                                     {:async true
                                      :effect (effect (continue-ability state side (credit-gain-abi choice) card nil))}}}
                                   card nil)))}}))

(defcard "Mining Accident"
  {:on-play
   (assoc (choose-one-helper
            {:req (req (some #{:hq :rd :archives} (:successful-run runner-reg)))
             :player :corp}
            [{:option {:msg/type :choice_pay-credits
                       :msg/credits 5}
              :req (req (can-pay? state :corp eid card nil (->c :credit 5)))
              :ability {:msg (simple-msg
                               {:effect/type :force-corp-pay-credits
                                :effect/credits 5})
                        :async true
                        :effect (effect (wait-for [{:keys [msg]} (pay state :corp (make-eid state eid) card (->c :credit 5))]
                                          (system-msg state :corp msg)
                                          (effect-completed state side eid)))}}
             {:option "Take 1 bad publicity"
              :ability {:msg (simple-msg
                               {:effect/type :force-take-bad-publicity
                                :effect/count 1})
                        :async true
                        :effect (effect (gain-bad-publicity state :corp eid 1))}}])
          :rfg-instead-of-trashing true)})

(defcard "Möbius"
  {:on-play
   {:async true
    :change-in-game-state {:req (req rd-runnable)}
    :effect (effect (wait-for (make-run state side (make-eid state eid) :rd card)
                           (let [card (get-card state card)]
                             (if (get-in card [:special :run-again])
                               (make-run state side eid :rd card)
                               (effect-completed state side eid)))))}
   :events [{:event :successful-run
             :automatic :gain-credits
             :req (req (get-in card [:special :run-again])
                            (= :rd (target-server context)))
             :msg (simple-msg
                    {:effect/type :gain-credits
                     :effect/count 4})
             :async true
             :effect (effect (gain-credits state side eid 4))}
            {:event :run-ends
             :interactive (effect true)
             :optional {:req (req (:successful target)
                                       (not (get-in card [:special :run-again]))
                                       (= [:rd] (:server target)))
                        :prompt (->msg-map :prompt_make-another-run-on-rd)
                        :yes-ability {:effect (effect (clear-wait-prompt state :corp)
                                                      (update! state side (assoc-in card [:special :run-again] true)))}}}]})

(defcard "Modded"
  {:on-play
   {:prompt (->msg-map :prompt_choose-a-program-or-piece-of-hardware-to-install)
    :change-in-game-state {:req (req (seq (all-cards-in-hand* state :runner)))}
    :choices {:req (req (or (hardware? target)
                                 (program? target))
                             (in-hand*? state target)
                             (runner-can-pay-and-install? state side eid card {:cost-bonus -3}))}
    :async true
    :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install) target {:cost-bonus -3
                                                                                                  :msg-keys {:install-source card
                                                                                                             :display-origin true}}))}})

(defcard "Moshing"
  {:on-play
   {:additional-cost [(->c :trash-from-hand 3)]
    :msg (simple-msg
           {:effect/type :draw-cards
            :effect/count 3}
           {:effect/type :gain-credits
            :effect/count 3})
    :async true
    :effect (effect (wait-for (draw state side (make-eid state eid) 3)
                      (gain-credits state side eid 3)))}})

(defcard "Mutual Favor"
  {:on-play
   {:prompt (->msg-map :prompt_choose-an-icebreaker)
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :choices (effect (cancellable (filter #(has-subtype? % "Icebreaker") (:deck runner)) :sorted))
    :cancel fail-to-find!
    :msg (simple-msg
           {:effect/type :add-card-from-stack-to-grip
            :effect/card-str target}
           {:effect/type :shuffle-stack})
    :async true
    :effect (effect (trigger-event state side :searched-stack)
                    (continue-ability
                      state side (let [icebreaker target]
                        (if (and (:successful-run runner-reg)
                                 (runner-can-pay-and-install? state side (assoc eid :source card :source-type :runner-install) icebreaker))
                          {:optional
                           {:prompt {:msg/type :prompt_install
                                     :msg/title icebreaker}
                            :yes-ability
                            {:async true
                             :msg (simple-msg
                                    {:effect/type :runner-install-card
                                     :effect/title icebreaker})
                             :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install) icebreaker nil)
                                          (shuffle! state side :deck))}
                            :no-ability
                            {:effect (effect (move state side icebreaker :hand)
                                          (shuffle! state side :deck))}}}
                          {:effect (effect (move state side icebreaker :hand)
                                        (shuffle! state side :deck))}))
                      card nil))}})

(defcard "Net Celebrity"
  {:recurring 1
   :interactions {:pay-credits {:req (req run)
                                :type :recurring}}})

(defcard "Networking"
  {:on-play
   {:async true
    :msg (simple-msg
           (if tagged
             {:effect/type :remove-tags
              :effect/count 1}
             :do-nothing))
    :effect (effect (wait-for (lose-tags state side (make-eid state eid) 1)
                           (continue-ability
                             state side
                             {:optional
                              {:prompt (msg "Pay 1 [Credits] to add " (:title card) " to Grip?")
                               :req (req (can-pay? state side eid card nil [(->c :credit 1)]))
                               :yes-ability
                               {:cost [(->c :credit 1)]
                                :msg (simple-msg :add-self-to-grip)
                                :effect (effect (move state side card :hand))}}}
                             card nil)))}})

(defcard "Notoriety"
  {:on-play
   {:req (req (some #{:hq} (:successful-run runner-reg))
                   (some #{:rd} (:successful-run runner-reg))
                   (some #{:archives} (:successful-run runner-reg)))
    :msg (simple-msg
           {:effect/type :add-self-to-score-area
            :effect/value 1})
    :effect (effect (as-agenda state :runner card 1))}})

(defcard "Office Supplies"
  {:on-play
   (assoc (choose-one-helper
            [{:option {:msg/type :choice_gain-credits
                       :msg/credits 4}
              :ability {:msg (simple-msg
                               {:effect/type :gain-credits
                                :effect/count 4})
                        :async true
                        :effect (effect (gain-credits state :runner eid 4))}}
             {:option {:msg/type :choice_draw-cards
                       :msg/count 4}
              :ability {:msg (simple-msg
                               {:effect/type :draw-cards
                                :effect/count 4})
                        :async true
                        :effect (effect (draw state :runner eid 4))}}])
          :play-cost-bonus (effect (- (get-link state))))})

(defcard "On the Lam"
  {:prevention [{:prevents :tag
                 :type :ability
                 :prompt "Trash On the Lam to avoid up to 3 tags?"
                 :ability (assoc (prevent-up-to-n-tags 3) :cost [(->c :trash-can)])}
                {:prevents :damage
                 :type :ability
                 :prompt "Trash On the Lam to prevent up to 3 damage?"
                 :ability (assoc (prevent-up-to-n-damage 3 #{:net :meat :core :brain}) :cost [(->c :trash-can)])}]
   :on-play {:prompt "Choose a resource to host On the Lam on"
             :choices {:card #(and (resource? %)
                                   (installed? %))}
             :change-in-game-state {:req (req (some resource? (all-active-installed state :runner)))}
             :async true
             :effect (effect (system-msg state side (str "hosts On the Lam on " (:title target)))
                          (install-as-condition-counter state side eid card target))}})

(defcard "Out of the Ashes"
  (let [ashes-run {:prompt (->msg-map :prompt_choose-a-server)
                   :choices (effect runnable-servers)
                   :msg (simple-msg
                          {:effect/type :rfg-to-make-a-run-on
                           :effect/title card
                           :effect/server target})
                   :async true
                   :effect (effect (move state side card :rfg)
                             (make-run state side eid target card))}
        ashes-recur (fn ashes-recur []
                      {:optional
                       {:req (req (not (zone-locked? state :runner :discard)))
                        :prompt (effect (str "Remove Out of the Ashes from the game to make a run? ("
                                          (count (filter #(= "Out of the Ashes" (:title %)) (:discard runner)))
                                          " available)"))
                        :yes-ability
                        {:async true
                         :effect
                         (effect (wait-for (resolve-ability state side (make-eid state eid) ashes-run card nil)
                                   (if-let [next-out-of-ashes (some #(when (and (= "Out of the Ashes" (:title %))
                                                                             (not (same-card? card %))) %)
                                                                (:discard runner))]
                                     (continue-ability state side (ashes-recur) (get-card state next-out-of-ashes) nil)
                                     (effect-completed state side eid))))}}})]
    {:makes-run true
     :on-play (run-any-server-ability)
     :events [{:event :runner-turn-begins
               :skippable true
               :async true
               :interactive (effect true)
               :silent (effect (let [ashes (filter #(= "Out of the Ashes" (:title %))
                                                (:discard runner))]
                              (or (not= card (first ashes))
                                  (not (not-used-once? state {:once :per-turn
                                                              :once-key :out-of-ashes}
                                                       card)))))
               :location :discard
               :once :per-turn
               :once-key :out-of-ashes
               :effect (effect (wait-for (resolve-ability state side (make-eid state eid) (ashes-recur) card nil)
                                      (effect-completed state side eid)))}]}))

(defcard "Overclock"
  {:makes-run true
   :data {:counter {:credit 5}}
   :interactions {:pay-credits {:req (req run)
                                :type :credit}}
   :on-play (run-any-server-ability)})

(defcard "Paper Tripping"
  {:on-play
   {:msg (simple-msg
           {:effect/type :remove-all-tags
            :effect/count (count-tags state)})
    :change-in-game-state {:req (req tagged)}
    :async true
    :effect (effect (lose-tags state side eid :all))}})

(defcard "Peace in Our Time"
  {:on-play
   {:req (req (not (:scored-agenda corp-reg-last)))
    :msg (simple-msg
           {:effect/type :gain-credits
            :effect/count 10}
           {:effect/type :corp-gains-credits
            :effect/count 5})
    :async true
    :effect (effect (wait-for (gain-credits state :runner (make-eid state eid) 10)
                           (register-turn-flag! state side card :can-run nil)
                           (gain-credits state :corp eid 5)))}})

(defcard "Pinhole Threading"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [(successful-run-replace-breach
              {:mandatory true
               :this-card-run true
               :ability
               {:prompt "Choose a card in the root of another server to access"
                :choices {:req (req (not= (first (:server (:run @state)))
                                               (second (get-zone (get-nested-host target))))
                                         (= (last (get-zone (get-nested-host target)))
                                            :content))}
                :async true
                :waiting-prompt true
                :effect (effect (if (agenda? target)
                               (let [protected-card target]
                                 ;; Prevent the runner from stealing or trashing agendas
                                 ;; we can't just register a run flag, because there may be another
                                 ;; breach after this (ie ganked into kitsune),
                                 ;; so we have to clear the flags after this access.
                                 (register-run-flag!
                                   state side
                                   card :can-steal
                                   (fn [_ _ c] (not (same-card? c protected-card))))
                                 (register-run-flag!
                                   state side
                                   card :can-trash
                                   (fn [_ _ c] (not (same-card? c protected-card))))
                                 (wait-for (access-card state side (make-eid state eid) protected-card)
                                           (clear-run-flag! state side card :can-steal)
                                           (clear-run-flag! state side card :can-trash)
                                           (effect-completed state side eid)))
                               (access-card state side eid target)))}})]})

(defcard "Planned Assault"
  {:on-play
   {:prompt "Choose a Run event"
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :choices (effect (sort-by :title
                           (filter #(and (has-subtype? % "Run")
                                         (can-pay? state side (assoc eid :source card :source-type :play) % nil
                                                   [(->c :credit (play-cost state side %))]))
                                   (:deck runner))))
    :msg (simple-msg
           :search-stack-for-run-event
           :shuffle-stack
           {:effect/type :play-card-no-additional-costs
            :effect/title target})
    :async true
    :effect (effect (trigger-event state side :searched-stack)
                    (shuffle! state side :deck)
                    (play-instant state side eid target {:no-additional-cost true}))}})

(defcard "Political Graffiti"
  {:makes-run true
   :on-play (run-server-ability :archives)
   :static-abilities [{:type :agenda-value
                       :req (req (same-card? (:host card) target))
                       :value -1}]
   :events [{:event :purge
             :condition :hosted
             :async true
             :msg (simple-msg :trash-self)
             :effect (effect (wait-for (trash state :runner (make-eid state eid) card {:cause :purge
                                                               :cause-card card})
                                    (update-all-agenda-points state side)
                                    (effect-completed state side eid)))}
            (successful-run-replace-breach
              {:target-server :archives
               :this-card-run true
               :mandatory true
               :ability
               {:prompt (msg "Choose an agenda to host " (:title card) " on")
                :choices {:req (req (in-corp-scored? state side target))}
                :msg (simple-msg
                       {:effect/type :host-self-as-condition-counter
                        :effect/card-str target})
                :async true
                :effect (effect (wait-for (install-as-condition-counter state side (make-eid state eid) card target)
                                       (update-all-agenda-points state side)
                                       (effect-completed state side eid)))}})]})

(defcard "Populist Rally"
  {:on-play {:req (req (seq (filter #(has-subtype? % "Seedy") (all-active-installed state :runner))))
             :msg (simple-msg
                   {:effect/type :reduce-corp-click-next-turn
                    :effect/count 1})
             :effect (effect (lose state :corp :click-per-turn 1))}
   :events [{:event :corp-turn-ends
             :duration :until-corp-turn-ends
             :effect (effect (gain state :corp :click-per-turn 1))}]})

(defcard "Power Nap"
  {:on-play
   {:async true
    :msg (simple-msg
          {:effect/type :gain-credits
           :effect/count (+ 2 (count (filter #(has-subtype? % "Double") (:discard runner))))})
    :effect (effect (gain-credits state side eid (+ 2 (count (filter #(has-subtype? % "Double")
                                                          (:discard runner))))))}})

(defcard "Power to the People"
  {:events [{:event :access
             :req (req (agenda? (:accessed-card context))
                            (first-event? state side :access #(agenda? (:accessed-card (first %)))))
             :duration :end-of-turn
             :unregister-once-resolved true
             :msg (simple-msg
                   {:effect/type :gain-credits
                    :effect/count 7})
             :async true
             :effect (effect (gain-credits state side eid 7))}]})

(defcard "Prey"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :pass-ice
             :req (req (rezzed? (:ice context))
                            (not-used-once? state {:once :per-run} card)
                            (<= (get-strength (:ice context)) (count (all-installed state :runner))))
             :async true
             :effect
             (effect
               (continue-ability
                 state side (let [ice (:ice context)]
                   (if (pos? (get-strength ice))
                     {:optional
                      {:prompt (str "Trash " (quantify (get-strength ice) "installed card")
                                    " to trash " (:title ice) "?")
                       :once :per-run
                       :yes-ability
                       {:async true
                        :cost [(->c :trash-installed (get-strength ice))]
                        :msg (simple-msg
                              {:effect/type :trash-card
                               :effect/card-str ice})
                        :effect (effect (trash state side eid ice {:cause-card card}))}}}
                     {:optional
                      {:prompt {:msg/type :prompt_trash
                                :msg/title ice}
                       :once :per-run
                       :yes-ability
                       {:async true
                        :msg (simple-msg
                              {:effect/type :trash-card
                               :effect/card-str ice})
                        :effect (effect (trash state side eid ice {:cause-card card}))}}}))
                 card nil))}]})

(defcard "Privileged Access"
  (let [install-program-from-heap
          {:prompt (->msg-map :prompt_choose-a-program-to-install)
           :waiting-prompt true
           :async true
           :req (req (not (get-in card [:special :maybe-a-bonus-tag]))
                       (not (zone-locked? state :runner :discard))
                       (not (install-locked? state side))
                       (threat-level 3 state))
           :interactive (effect true)
           :ability-name "Privileged Access (program)"
           :choices (effect (concat
                           (->> (:discard runner)
                                (filter
                                  #(and (program? %)
                                        (runner-can-pay-and-install? state side (assoc eid :source card) %)))
                                (sort-by :title)
                                (seq))
                           [(->msg-map :choice_done)]))
           :effect (effect (if (msg-type? target :choice_done)
                          (effect-completed state side eid)
                          (do (update! state side (assoc-in card [:special :maybe-a-bonus-tag] true))
                              (wait-for
                                (runner-install state side (make-eid state (assoc eid :source card :source-type :runner-install))
                                                target {:msg-keys {:install-source card
                                                                   :display-origin true}})
                                (update! state side (dissoc-in card [:special :maybe-a-bonus-tag]))
                                (effect-completed state side eid)))))}
        install-resource-from-heap
          {:prompt "Choose a resource to install, paying 2 [Credits] less"
           :waiting-prompt true
           :req (req (not (get-in card [:special :maybe-a-bonus-tag]))
                       (not (zone-locked? state :runner :discard))
                          (not (install-locked? state side)))
           :async true
           :interactive (effect true)
           :ability-name "Privileged Access (resource)"
           :choices (effect (concat
                           (->> (:discard runner)
                                (filter
                                  #(and (resource? %)
                                        (runner-can-pay-and-install? state side (assoc eid :source card) % {:cost-bonus -2})))
                                (sort-by :title)
                                (seq))
                           [(->msg-map :choice_done)]))
           :effect (effect (if (msg-type? target :choice_done)
                          (effect-completed state side eid)
                          (do (update! state side (assoc-in card [:special :maybe-a-bonus-tag] true))
                              (wait-for
                                (runner-install state side (make-eid state (assoc eid :source card :source-type :runner-install))
                                                target {:cost-bonus -2
                                                        :msg-keys {:install-source card
                                                                   :display-origin true}})
                                (update! state side (dissoc-in card [:special :maybe-a-bonus-tag]))
                                (effect-completed state side eid)))))}]
    {:makes-run true
     :on-play (assoc (run-server-ability :archives) :req (effect (not tagged)))
     :events [(successful-run-replace-breach
                {:target-server :archives
                 :this-card-run true
                 :mandatory true
                 :ability {:async true
                           :msg (simple-msg
                                 {:effect/type :take-tags
                                  :effect/count 1})
                           :effect (effect
                                     (register-pending-event state :runner-gain-tag
                                                             card install-resource-from-heap)
                                     (register-pending-event state :runner-gain-tag
                                                             card install-program-from-heap)
                                     (wait-for (gain-tags state :runner (make-eid state eid) 1)
                                               (unregister-events state side card)
                                               (effect-completed state side eid)))}})]}))

(defcard "Process Automation"
  {:on-play
   {:msg (simple-msg
          {:effect/type :gain-credits
           :effect/count 2}
          {:effect/type :draw-cards
           :effect/count 1})
    :async true
    :effect (effect (wait-for (gain-credits state side (make-eid state eid) 2)
                           (draw state side eid 1)))}})

(defcard "Push Your Luck"
  (letfn [(guess [spent parity guessed?]
            {:async true
             :effect (effect (let [correct-guess (guessed? spent)]
                            (wait-for
                              (lose-credits state :runner (make-eid state eid) spent)
                              (system-msg state :runner (str "spends " spent " [Credit]"))
                              (system-msg state :corp (str (if correct-guess "correctly" "incorrectly")
                                                           " guesses " parity))
                              (wait-for
                                (trigger-event-simult state side (make-eid state eid) :reveal-spent-credits nil {:runner-credits spent})
                                (if correct-guess
                                  (effect-completed state side eid)
                                  (do (system-msg state :runner (str "gains " (* 2 spent) " [Credits]"))
                                      (gain-credits state :runner eid (* 2 spent))))))))})
          (corp-choice [spent]
            (choose-one-helper
              {:player :corp}
              [{:option "Even"
                :ability (guess spent "even" even?)}
               {:option "Odd"
                :ability (guess spent "odd" odd?)}]))
          (runner-choice [choices]
            {:prompt (->msg-map :prompt_how-many-credits-do-you-want-to-spend)
             :waiting-prompt true
             :choices choices
             :async true
             :effect (effect (continue-ability state :corp (corp-choice (str->int target)) card nil))})]
    {:on-play
     {:async true
      :effect (effect (let [all-amounts (range (inc (get-in @state [:runner :credit])))
                         valid-amounts (remove #(or (any-flag-fn? state :corp :prevent-secretly-spend %)
                                                    (any-flag-fn? state :runner :prevent-secretly-spend %))
                                               all-amounts)
                         choices (map str valid-amounts)]
                     (continue-ability state side (runner-choice choices) card nil)))}}))

(defcard "Pushing the Envelope"
  {:makes-run true
   :on-play {:prompt (->msg-map :prompt_choose-a-server)
             :change-in-game-state {:req (req (seq runnable-servers))}
             :choices (effect runnable-servers)
             :msg (simple-msg
                   :make-a-run
                   (when (<= (count (:hand runner)) 2)
                     {:effect/type :give-strength-all-icebreakers-during-run
                      :effect/bonus 2}))
             :async true
             :effect (effect (when (<= (count (:hand runner)) 2)
                            (pump-all-icebreakers state side 2 :end-of-run))
                          (make-run state side eid target card))}})

(defcard "Quality Time"
  {:on-play (draw-abi 5)})

(defcard "Queen's Gambit"
  {:on-play
   {:choices ["0" "1" "2" "3"]
    :prompt (->msg-map :prompt_how-many-advancement-counters-do-you-want-to-place)
    :async true
    :effect (effect
              (continue-ability
                state side (let [c (str->int target)]
                  {:choices {:card #(and (is-remote? (second (get-zone %)))
                                         (= (last (get-zone %)) :content)
                                         (not (:rezzed %)))}
                   :msg (simple-msg
                         {:effect/type :place-n-advancement-counters
                          :effect/count c
                          :effect/card-str target}
                         {:effect/type :gain-credits
                          :effect/count (* c 2)})
                   :async true
                   :effect (effect (wait-for
                                  (gain-credits state side (make-eid state eid) (* 2 c))
                                  (wait-for
                                    (add-prop state :corp (make-eid state eid) target :advance-counter c {:placed true})
                                    (register-turn-flag!
                                      state side
                                      card :can-access
                                      ;; prevent access of advanced card
                                      (fn [_ _ card] (not (same-card? target card))))
                                    (effect-completed state side eid))))})
                card nil))}})

(defcard "Quest Completed"
  {:on-play
   {:req (req (some #{:hq} (:successful-run runner-reg))
                   (some #{:rd} (:successful-run runner-reg))
                   (some #{:archives} (:successful-run runner-reg)))
    :change-in-game-state {:req (req (some (complement ice?) (all-installed state :corp)))}
    :choices {:card installed?}
    :msg (simple-msg
          {:effect/type :access-card
           :effect/card-str target})
    :async true
    :effect (effect (access-card state side eid target))}})

(defcard "Raindrops Cut Stone"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :subroutine-fired
             :req (req (some #(= % :play-area) (:zone card)))
             :async true
             :effect (effect (add-counter state side eid (get-card state card) :power 1 nil))}
            {:event :run-ends
             :async true
             :req (req this-card-run)
             :interactive (effect true)
             :effect (effect (let [cards-to-draw (get-counters (get-card state card) :power)]
                            (continue-ability
                              state side
                              {:msg (simple-msg
                                     (when (pos? cards-to-draw)
                                       {:effect/type :draw-cards
                                        :effect/count cards-to-draw})
                                     {:effect/type :gain-credits
                                      :effect/count 3})
                               :async true
                               :effect (effect (if (pos? cards-to-draw)
                                              (wait-for (draw state side (make-eid state eid) cards-to-draw)
                                                        (gain-credits state side eid 3))
                                              (gain-credits state side eid 3)))}
                              card nil)))}]})

(defcard "Rebirth"
  {:on-play
   {:prompt "Choose an identity"
    :rfg-instead-of-trashing true
    :choices (effect (let [is-draft-id? #(str/starts-with? (:code %) "00")
                        runner-identity (:identity runner)
                        format (:format @state)
                        is-swappable #(and (identity? %)
                                           (runner? %)
                                           (same-faction? runner-identity %)
                                           (not (is-draft-id? %))
                                           (not= (get-title runner-identity) (get-title %))
                                           (legal? format :legal %))
                        swappable-ids (filter is-swappable (server-cards))]
                    (sort-by :title swappable-ids)))
    :msg (simple-msg
          {:effect/type :change-identity
           :effect/title (assoc target :cid -1)})
    :effect (effect (let [old-runner-identity (:identity runner)]
                   ;; Handle hosted cards (Ayla) - Part 1
                   (doseq [c (:hosted old-runner-identity)]
                     (move state side c :temp-hosted))
                   (disable-identity state side)
                   ;; Move the selected ID to [:runner :identity] and set the zone
                   (let [new-id (-> target :title server-card make-card (assoc :zone [(->c :identity)]))
                         num-old-blanks (:num-disabled old-runner-identity)]
                     (swap! state assoc-in [side :identity] new-id)
                     (card-init state side new-id)
                     (when num-old-blanks
                       (dotimes [_ num-old-blanks]
                         (disable-identity state side)))))
                 ;; Handle hosted cards (Ayla) - Part 2
                 (doseq [c (get-in @state [:runner :temp-hosted])]
                   ;; Currently assumes all hosted cards are hosted facedown (Ayla)
                   (host state side (get-in @state [:runner :identity]) c {:facedown true})))}})

(defcard "Reboot"
  (letfn [(install-cards [state side eid card to-install titles]
            (if-let [f (first to-install)]
              (wait-for (runner-install state :runner (make-eid state eid) f {:facedown true :no-msg true})
                        (install-cards state side eid card (rest to-install) titles))
              (do
                (move state side (find-latest state card) :rfg)
                (system-msg state :runner (str "uses " (:title card) " to install " (enumerate-str titles) " facedown"))
                (effect-completed state side eid))))]
    {:makes-run true
     :on-play (assoc (run-server-ability :archives) :rfg-instead-of-trashing true)
     :events [(successful-run-replace-breach
                {:target-server :archives
                 :this-card-run true
                 :mandatory true
                 :ability
                 {:req (req (not (zone-locked? state :runner :discard)))
                  :async true
                  :prompt "Choose up to 5 cards to install"
                  :show-discard true
                  :choices {:max 5
                            :card #(and (in-discard? %)
                                        (runner? %))}
                  :effect (effect (install-cards state side eid card targets (map :title targets)))}})]}))

(defcard "Recon"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :encounter-ice
             :skippable true
             :optional (:optional (offer-jack-out
                                   {:req (req (first-run-event? state side :encounter-ice))}))}]})

(defcard "Rejig"
  (let [valid-target? (fn [card] (and (runner? card)
                                      (or (program? card)
                                          (hardware? card))))
        pick-up {:async true
                 :prompt "Choose a program or piece of hardware to add to the grip"
                 :choices {:card #(and (valid-target? %)
                                       (installed? %))}
                 :effect (effect (move state side target :hand)
                              (complete-with-result state side eid (:cost target)))}
        put-down (fn [bonus]
                   {:async true
                    :prompt (->msg-map :prompt_choose-a-program-or-piece-of-hardware-to-install)
                    :choices
                    {:req (req (valid-target? target)
                                    (in-hand*? state target)
                                    (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus (- bonus)}))}
                    :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install)
                                                    target {:cost-bonus (- bonus)
                                                            :msg-keys {:install-source card
                                                                       :display-origin true}}))})]
    {:on-play
     {:req (req (some valid-target? (all-installed state :runner)))
      :async true
      ;; install-cost is nil when nothing was picked up (Done)
      :effect (effect (wait-for [install-cost (resolve-ability state side (make-eid state eid) pick-up card nil)]
                        (continue-ability state side (put-down (or install-cost 0)) card nil)))}}))

(defcard "Reprise"
  (letfn [(opt-run []
            {:optional
             {:prompt "Run a server?"
              :yes-ability (run-any-server-ability)
               :no-ability {:effect (effect (system-msg state side (str "declines to use " (:title card) " to make a run")))}}})]
    {:makes-run true
     :on-play
     {:async true
      :req (req (:stole-agenda runner-reg))
      :prompt "Choose an installed Corp card to add to HQ"
      :waiting-prompt true
      :choices {:card #(and (installed? %)
                            (corp? %))}
      :msg (simple-msg
            {:effect/type :add-card-to-hq
             :effect/card-str target})
      :cancel (opt-run)
      :effect (effect (move state :corp target :hand)
                      (continue-ability state side (opt-run) card nil))}}))

(defcard "Reshape"
  {:on-play
   {:prompt "Choose 2 unrezzed pieces of ice to swap positions"
    :choices {:card #(and (installed? %)
                          (not (rezzed? %))
                          (ice? %))
              :max 2
              :all true}
    :msg (simple-msg
          {:effect/type :swap-two-ice-positions
           :effect/card-str (first targets)
           :effect/card-str2 (second targets)})
    :effect (effect (swap-ice state side (first targets) (second targets)))}})

(defcard "Retrieval Run"
  {:makes-run true
   :on-play (run-server-ability :archives)
   :events [(successful-run-replace-breach
              {:target-server :archives
               :this-card-run true
               :ability {:async true
                         :req (req (not (zone-locked? state :runner :discard))
                                        (seq (filter #(and (program? %) (runner-can-install? state side eid % {:no-toast true})) (:discard runner))))
                         :prompt (->msg-map :prompt_choose-a-program-to-install)
                         :waiting-prompt true
                         :choices (effect (filter #(and (program? %) (runner-can-install? state side eid % {:no-toast true})) (:discard runner)))
                         :effect (effect (runner-install state side eid target
                                                      {:msg-keys {:install-source card
                                                                  :display-origin true}
                                                       :ignore-all-cost true}))}})]})

(defcard "Rigged Results"
  (letfn [(choose-ice []
            {:waiting-prompt true
             :prompt "Choose a piece of ice to bypass"
             :choices {:card ice?}
             :msg (simple-msg
                   :make-a-run
                   {:effect/type :bypass-ice
                    :effect/card-str target})
             :async true
             :effect (effect (register-events
                               state side card
                               (let [target-ice target]
                                 [{:event :encounter-ice
                                   :automatic :bypass
                                   :req (req (same-card? target-ice (:ice context)))
                                   :msg (simple-msg
                                         {:effect/type :bypass-ice
                                          :effect/card-str (:ice context)})
                                   :effect (effect (bypass-ice state))}]))
                             (make-run state side eid (second (get-zone target)) card))})
          (corp-choice [choices spent]
            {:player :corp
             :waiting-prompt true
             :prompt "How many credits were spent?"
             :choices choices
             :async true
             :effect (effect (wait-for
                            (lose-credits state :runner (make-eid state eid) spent)
                            (system-msg state :runner (str "spends " spent " [Credit]"))
                            (system-msg state :corp (str "guesses " target " [Credit]"))
                            (wait-for (trigger-event-simult state side (make-eid state eid) :reveal-spent-credits nil {:runner-credits spent})
                                      (if (not= spent (str->int target))
                                        (continue-ability state :runner (choose-ice) card nil)
                                        (effect-completed state side eid)))))})
          (runner-choice [choices]
            {:waiting-prompt true
             :prompt (->msg-map :prompt_how-many-credits-do-you-want-to-spend)
             :choices choices
             :async true
             :effect (effect (continue-ability state side (corp-choice choices (str->int target)) card nil))})]
    {:on-play
     {:async true
      :effect (effect (let [all-amounts (range (min 3 (inc (get-in @state [:runner :credit]))))
                         valid-amounts (remove #(or (any-flag-fn? state :corp :prevent-secretly-spend %)
                                                    (any-flag-fn? state :runner :prevent-secretly-spend %))
                                               all-amounts)
                         choices (map str valid-amounts)]
                     (continue-ability state side (runner-choice choices) card nil)))}}))

(defcard "Rigging Up"
  {:on-play
   {:prompt (->msg-map :prompt_choose-a-program-or-piece-of-hardware-to-install)
    :choices {:req (req (or (hardware? target)
                                 (program? target))
                             (in-hand*? state target)
                             (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus -3}))}
    :change-in-game-state {:req (req (seq (all-cards-in-hand* state :runner)))}
    :async true
    :effect (effect (wait-for [rig-target (runner-install state side (make-eid state {:source card})
                                                          target {:cost-bonus -3
                                                                  :msg-keys {:install-source card
                                                                             :display-origin true}})]
                      (continue-ability
                        state side
                        {:optional
                         {:prompt (str "Charge " (:title rig-target) "?")
                          :req (req (can-charge state side rig-target))
                          :yes-ability
                          {:msg (simple-msg
                                 {:effect/type :charge-card
                                  :effect/card-str rig-target
                                  :effect/count 1})
                           :async true
                           :effect (effect (charge-card state side eid rig-target))}}}
                        card nil)))}})

(defcard "Rip Deal"
  (let [add-cards-from-heap
        {:optional
         {:prompt "Add cards from heap to grip?"
          :waiting-prompt true
          :req (req run
                         (pos? (count (:hand corp)))
                         (pos? (count (:discard runner)))
                         (not (zone-locked? state :runner :discard)))
          :yes-ability
          {:async true
           :effect (effect (let [random-access-limit (:random-access-limit (num-cards-to-access state side :hq nil))
                              cards-to-move (min (count (:hand corp))
                                                 random-access-limit
                                                 (count (:discard runner)))]
                          (continue-ability
                           state side
                           {:async true
                            :show-discard true
                            :prompt (str "Choose " (quantify cards-to-move "card")
                                         " to add from the heap to the grip")
                            :choices {:max cards-to-move
                                      :all true
                                      :card #(and (runner? %)
                                                  (in-discard? %))}
                            :msg (simple-msg
                                  {:effect/type :add-cards-from-heap-to-grip
                                   :effect/titles (sort-by get-title targets)})
                            :effect (effect (doseq [c targets]
                                           (move state side c :hand))
                                         (swap! state assoc-in [:run :prevent-hand-access] true)
                                         (effect-completed state side eid))}
                           card nil)))}}}]
    {:makes-run true
     :on-play (assoc (run-server-ability :hq) :rfg-instead-of-trashing true)
     :events [{:event :successful-run
               :automatic :draw-cards
               :silent true
               :req (req (= :hq (target-server context))
                              this-card-run)
               :effect (effect (register-events state side card
                                [{:event :candidates-determined
                                  :duration :end-of-run
                                  :async true
                                  :req (req (= :hq (:breached-server context)))
                                  :effect (effect (continue-ability state side add-cards-from-heap card nil))}]))}]}))

(defcard "Ritual"
  {:on-play {:async true
             :change-in-game-state (effect (and (seq (:deck runner))
                                             (pos? (get-in @state [:runner :click] 0))))
             :msg (simple-msg
                   {:effect/type :draw-cards
                    :effect/count (get-in @state [:runner :click])})
             :effect (effect (draw state side eid (get-in @state [:runner :click] 0)))}})

(defcard "Rumor Mill"
  (letfn [(eligible? [card] (and (:uniqueness card)
                                 (or (asset? card)
                                     (upgrade? card))
                                 (not (has-subtype? card "Region"))))]
    {:static-abilities [{:type :disable-card
                         :req (req (eligible? target))
                         :value true}]}))

(defcard "Run Amok"
  (letfn [(get-rezzed-cids [ice]
            (map :cid (filter #(and (rezzed? %)
                                    (ice? %))
                              ice)))]
    {:makes-run true
     :on-play {:prompt (->msg-map :prompt_choose-a-server)
               :change-in-game-state {:req (req (seq runnable-servers))}
               :choices (effect runnable-servers)
               :async true
               :effect (effect (update! state side (assoc-in card [:special :run-amok] (get-rezzed-cids (all-installed state :corp))))
                               (make-run state side eid target (get-card state card)))}
     :events [{:event :run-ends
               :req (req this-card-run)
               :async true
               :effect (effect (let [new (set (get-rezzed-cids (all-installed state :corp)))
                                  old (set (get-in (get-card state card) [:special :run-amok]))
                                  diff-cid (seq (set/difference new old))
                                  diff (map #(find-cid % (all-installed state :corp)) diff-cid)]
                              (continue-ability
                                state :runner
                                (when (seq diff)
                                  {:async true
                                   :prompt (->msg-map :prompt_choose-a-piece-of-ice-to-trash)
                                   :choices {:card #(some (partial same-card? %) diff)
                                             :all true}
                                   :effect (effect (trash state side eid target {:cause-card card}))})
                                card nil)))}]}))

(defcard "Running Hot"
  {:on-play
   {:msg (simple-msg
          {:effect/type :gain-clicks
           :effect/count 3})
    :additional-cost [(->c :brain 1)]
    :effect (effect (gain-clicks state side 3))}})

(defcard "Running Interference"
  {:makes-run true
   :static-abilities [{:type :rez-additional-cost
                       :req (req run (ice? target))
                       :value (effect [(->c :credit (:cost target))])}]
   :on-play (run-any-server-ability)})

(defcard "S-Dobrado"
  {:makes-run true
   :on-play run-central-server-ability
   :events [{:event :encounter-ice
             :automatic :bypass
             :req (req (first-run-event? state side :encounter-ice))
             :once :per-run
             :msg (simple-msg
                   {:effect/type :bypass-ice
                    :effect/card-str current-ice})
             :effect (effect (bypass-ice state))}
            {:event :encounter-ice
             :skippable true
             :req (req (= 2 (count (run-events state side :encounter-ice)))
                            (threat-level 4 state))
             :async true
             :effect (effect (continue-ability
                               state side {:optional {:prompt (msg "Spend [Click] to bypass " 
                                                        (card-str state current-ice)
                                                        "?")
                                           :waiting-prompt true
                                                      :yes-ability {:msg (simple-msg
                                                                          {:effect/type :bypass-ice
                                                                           :effect/card-str current-ice})
                                                         :cost [(->c :click 1)]
                                                         :effect (effect (bypass-ice state))}}}
                               card nil))}]})

(defcard "Satellite Uplink"
  {:on-play
   {:choices {:max (effect (min 2 (count (filter (complement faceup?) (all-installed state :corp)))))
              :card #(and (corp? %)
                          (installed? %)
                          (not (rezzed? %)))}
    :async true
    :change-in-game-state {:req (req (some (complement faceup?) (all-installed state :corp)))}
    :effect (effect (if (pos? (count targets))
                   (expose state side eid targets)
                   (effect-completed state side eid)))}})

(defcard "Scavenge"
  {:on-play
   {:req (req (some #(and (program? %)
                          (installed? %))
                    (all-active-installed state :runner)))
    :prompt "Choose an installed program to trash"
    :choices {:card #(and (program? %)
                          (installed? %))}
    :async true
    :effect (effect (let [trashed target
                       tcost (:cost trashed)]
                   (wait-for
                     (trash state side (make-eid state eid) target {:unpreventable true
                                               :cause-card card})
                     (continue-ability
                       state side
                       {:async true
                        :prompt (if (not (zone-locked? state :runner :discard))
                                  "Choose a program to install from the grip or heap"
                                  (->msg-map :prompt_choose-a-program-to-install))
                        :show-discard  (not (zone-locked? state :runner :discard))
                        :choices
                        {:req (req (program? target)
                                        (or (in-hand*? state target)
                                            (and (in-discard? target)
                                                 (not (zone-locked? state :runner :discard))))
                                        (runner-can-pay-and-install? state side (assoc eid :source card) target {:cost-bonus (- tcost)}))}
                        :msg (simple-msg
                              {:effect/type :trash-card
                               :effect/card-str trashed}
                              {:effect/type :install-with-discount
                               :effect/title target
                               :effect/discount tcost})
                        :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install)
                                                        target {:cost-bonus (- tcost)}))}
                       card nil))))}})

(defcard "Scrounge"
  (let [bottom-one-program {:prompt "Put a program on the bottom of the stack?"
                            :req (req (seq (filter program? (:discard runner))))
                            :choices {:req (req (program? target)
                                                     (in-discard? target))}
                            :show-discard true
                            :msg (simple-msg
                                  {:effect/type :add-card-to-bottom-of-stack
                                   :effect/card-str target})
                            :effect (effect (move state side target :deck))}]
    {:on-play {:prompt (->msg-map :prompt_choose-a-program-to-install)
               :label "Install program from the heap"
               :show-discard true
               :change-in-game-state {:req (req (some program? (:discard runner)))}
               :choices {:req (req (program? target)
                                        (in-discard? target)
                                        (runner-can-pay-and-install? state side (assoc eid :source card) target))}
               :async true
               :effect (effect (wait-for
                              (runner-install state side (make-eid state eid) target {:msg-keys {:install-source card
                                                                            :display-origin true
                                                                            :include-cost-from-eid eid}})
                              (continue-ability state side bottom-one-program card nil)))
               :cancel bottom-one-program}}))

(defcard "Scrubbed"
  {:events [{:event :encounter-ice
             :once :per-turn
             :effect (effect
                       (register-lingering-effect
                         state side card
                         (let [target-ice (:ice context)]
                           {:type :ice-strength
                            :duration :end-of-run
                            :req (req (same-card? target target-ice))
                            :value -2}))
                       (update-all-ice state side))}]})

(defcard "Security Leak"
  {:static-abilities [{:type :card-ability-additional-cost
                       :req (req (same-card? (:card context) (:basic-action-card corp))
                                      (= "Advance 1 installed card"
                                         (:label (:ability context))))
                      :value (->c :credit 1)}]})

(defcard "Sell Out"
  {:on-play {:additional-cost [(->c :resource 1)]
             :async true
             :msg (simple-msg
                   {:effect/type :gain-credits
                    :effect/count 4}
                   {:effect/type :draw-cards
                    :effect/count 2})
             :effect (effect (wait-for (gain-credits state side (make-eid state eid) 4 {:suppress-checkpoint true})
                                    (draw state side eid 2)))}})

(defcard "Shred"
  {:on-play (run-any-server-ability)
   :makes-run true
   :static-abilities [{:type :prevention
                       :req (req run (first-run-event? state side :end-run-interrupt))
                       :value {:prevents :end-run
                               :type :floating
                               :max-uses 1
                               :mandatory true
                               :ability {:async true
                                         :condition :floating
                                         :req (req (preventable? context))
                                         :effect (effect (let [cards-in-server (count (:content run-server))]
                                                        (continue-ability
                                                          state side
                                                          (when (pos? cards-in-server)
                                                            (choose-one-helper
                                                              {:player :corp}
                                                              [(cost-option [(->c :reveal-and-randomly-trash-from-hand cards-in-server)] :corp)
                                                               {:option "The run does not end"
                                                                :ability {:display-side :runner
                                                                          :async true
                                                                          :msg (simple-msg :prevent-run-ending)
                                                                          :effect (effect (prevent-end-run state side eid))}}]))
                                                          card nil)))}}}]})

(defcard "Showing Off"
  {:makes-run true
   :on-play (run-server-ability :rd)
   :events [{:event :successful-run
             :req (req (= :rd (target-server context))
                            this-card-run)
             :silent true
             :msg (simple-msg :access-from-bottom-of-rd)
             :effect (effect (swap! state assoc-in [:runner :rd-access-fn] reverse))}
            {:event :run-ends
             :effect (effect (swap! state assoc-in [:runner :rd-access-fn] seq))}]})

(defcard "Singularity"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [(successful-run-replace-breach
              {:target-server :remote
               :this-card-run true
               :mandatory true
               :ability
               {:async true
                :msg (simple-msg
                      {:effect/type :trash-all-cards-in-server-at-no-cost
                       :effect/server (first (:server (:run @state)))})
                :effect (effect (trash-cards state side eid (:content run-server) {:cause-card card}))}})]})

(defcard "Social Engineering"
  {:on-play
   {:prompt "Choose an unrezzed piece of ice"
    :choices {:card #(and (not (rezzed? %))
                          (installed? %)
                          (ice? %))}
    :change-in-game-state {:req (req (some (every-pred ice? (complement rezzed?)) (all-installed state :corp)))}
    :msg (simple-msg
          {:effect/type :select
           :effect/card-str target})
    :effect (effect
              (register-events
                state side card
                (let [ice target]
                  [{:event :rez
                    :duration :end-of-turn
                    :req (req (same-card? (:card context) ice))
                    :msg (simple-msg
                          {:effect/type :gain-credits
                           :effect/count (rez-cost state side (get-card state (:card context)))})
                    :async true
                    :effect (effect (gain-credits state :runner eid (rez-cost state side (get-card state (:card context)))))}])))}})

(defcard "Spark of Inspiration"
  (letfn [(shuffle-back [revealed-cards]
            {:async true
             :effect (effect (wait-for
                            (reveal-loud state side (make-eid state eid) card
                                         {:and-then " and shuffle the Stack"} revealed-cards)
                            (shuffle! state side :deck)
                            (effect-completed state side eid)))})
          (install-program [state side eid card revealed-card revealed-cards]
            (if (runner-can-pay-and-install? state side (assoc eid :source card) revealed-card {:cost-bonus -10})
              (continue-ability
                state side
                {:optional
                 {:prompt (str "Install " (:title revealed-card) " paying 10 [Credits] less?")
                  :waiting-prompt true
                  :yes-ability
                  {:async true
                   :effect (effect (wait-for
                                  (reveal-loud state side (make-eid state eid) card nil revealed-cards)
                                  (wait-for
                                    (runner-install
                                      state side
                                      (make-eid state {:source card :source-type :runner-install})
                                      revealed-card {:cost-bonus -10
                                                     :msg-keys {:install-source card
                                                                :display-origin true}})
                                    (shuffle! state side :deck)
                                    (system-msg state side "shuffles the Stack")
                                    (effect-completed state side eid))))}
                  :no-ability (shuffle-back revealed-cards)}}
                card nil)
              ;;can't afford to install it somehow
              (continue-ability state side (shuffle-back revealed-cards) card nil)))
          (spark-search-fn [state side eid card remainder revealed-cards]
            (if (not-empty remainder)
              (let [revealed-card (first remainder)
                    rest-of-deck (rest remainder)
                    revealed-cards (conj revealed-cards revealed-card)]
                (if (program? revealed-card)
                  (install-program state side eid card revealed-card revealed-cards)
                  (spark-search-fn state side eid card rest-of-deck revealed-cards)))
              (continue-ability state side (shuffle-back revealed-cards) card nil)))]
    {:on-play {:async true
               :change-in-game-state {:req (req (seq (:deck runner)))}
               :effect (effect (spark-search-fn state side eid card (:deck runner) []))}}))

(defcard "Spear Phishing"
  {:makes-run true
   :on-play (run-any-server-ability)
   :events [{:event :encounter-ice
             :automatic :bypass
             :req (req (= 1 run-position))
             :msg (simple-msg
                   {:effect/type :bypass-ice
                    :effect/card-str (:ice context)})
             :effect (effect (bypass-ice state))}]})

(defcard "Spec Work"
  {:on-play
   {:additional-cost [(->c :program 1)]
    :msg (simple-msg
          {:effect/type :gain-credits
           :effect/count 4}
          {:effect/type :draw-cards
           :effect/count 2})
    :async true
    :effect (effect (wait-for (gain-credits state side (make-eid state eid) 4)
                           (draw state side eid 2)))}})

(defcard "Special Order"
  {:on-play (tutor-abi true #(has-subtype? % "Icebreaker"))})

(defcard "Spooned"
  (cutlery "Code Gate"))

(defcard "Spot the Prey"
  {:makes-run true
   :on-play
   {:prompt "Choose 1 non-ice card to expose"
    :msg (simple-msg
          {:effect/type :expose-card
           :effect/title target}
          :make-a-run)
    :choices {:card #(and (installed? %)
                          (not (ice? %))
                          (corp? %))}
    :async true
    :effect (effect (wait-for (expose state side (make-eid state eid) [target])
                           (continue-ability
                             state side
                             (run-any-server-ability)
                             card nil)))}})

(defcard "Spree"
  {:data {:counter {:power 3}}
   :makes-run true
   :on-play (run-any-server-ability)
   :abilities [{:cost [(->c :power 1)]
                :label "Host an installed trojan on a piece of ice protecting this server"
                :prompt "Choose an installed trojan"
                :waiting-prompt true
                :choices {:card #(and (has-subtype? % "Trojan")
                                      (program? %)
                                      (installed? %))}
                :async true
                :effect (effect (let [trojan target]
                               (continue-ability
                                 state side
                                 {:prompt (->msg-map :prompt_choose-a-piece-of-ice-protecting-this-server)
                                  :choices {:card #(and (ice? %)
                                                        (= (first (:server run)) (second (get-zone %))))}
                                  :msg (simple-msg
                                        {:effect/type :host-card-on-card
                                         :effect/title trojan
                                         :effect/card-str target})
                                  :effect (effect (host state side target trojan)
                                               (update-all-ice state side))}
                                 card nil)))}]})

(defcard "Steelskin Scarring"
  {:on-play {:async true
             :msg (simple-msg
                   {:effect/type :draw-cards
                    :effect/count 3})
             :change-in-game-state {:req (req (seq (:deck runner)))}
             :effect (effect (draw state side eid 3))}
   :on-trash {:when-inactive true
              :interactive (effect true)
              :async true
              :req (req (let [zone (first (:zone (:card context)))]
                          (#{:hand :deck} zone)))
              :effect (effect (continue-ability
                                state side
                                {:optional
                                 {:prompt {:msg/type :prompt_draw-cards
                                           :msg/count 2}
                                  :waiting-prompt true
                                  :yes-ability {:msg (simple-msg
                                                      {:effect/type :draw-cards
                                                       :effect/count 2})
                                                :async true
                                                :effect (effect (draw state :runner eid 2))}
                                  :no-ability
                                  {:effect (effect (system-msg state side (str "declines to use " (:title card))))}}}
                                card nil))}})

(defcard "Stimhack"
  {:makes-run true
   :on-play {:prompt (->msg-map :prompt_choose-a-server)
             :change-in-game-state {:req (req (seq runnable-servers))}
             :choices (effect runnable-servers)
             :async true
             :effect (effect (gain-next-run-credits state side 9)
                             (make-run state side eid target card))}
   :events [{:event :run-ends
             :req (req this-card-run)
             :msg (simple-msg
                   {:effect/type :suffer-core-damage
                    :effect/value 1})
             :async true
             :effect (effect (damage state side eid :brain 1 {:unpreventable true
                                                   :card card}))}]})

(defcard "Strike Fund"
  {:on-play {:async true
             :msg (simple-msg
                   {:effect/type :gain-credits
                    :effect/count 4})
             :effect (effect (gain-credits state :runner nil 4)
                          (effect-completed state side eid))}
   :on-trash {:when-inactive true
              :interactive (effect true)
              :async true
              :req (req (let [zone (first (:zone (:card context)))]
                          (#{:hand :deck} zone)))
              :effect (effect (continue-ability
                                state side {:optional {:prompt {:msg/type :prompt_gain-credits
                                                                :msg/credits 2}
                                            :waiting-prompt true
                                            :yes-ability {:msg (simple-msg
                                                                {:effect/type :gain-credits
                                                                 :effect/count 2})
                                                          :async true
                                                          :effect (effect (gain-credits state :runner eid 2))}
                                            :no-ability
                                            {:effect (effect (system-msg state side (str "declines to use " (:title card))))}}}
                                card nil))}})

(defcard "Sure Gamble"
  {:on-play
   {:msg (simple-msg
          {:effect/type :gain-credits
           :effect/count 9})
    :async true
    :effect (effect (gain-credits state side eid 9))}})

(defcard "Surge"
  (letfn [(placed-virus-cards [state]
            (->> (turn-events state :runner :counter-added)
                 (filter #(= :virus (:counter-type (first %))))
                 (map first)
                 (keep #(get-card state (:card %)))
                 (seq)))]
    {:on-play
     {:req (req (placed-virus-cards state))
      :choices {:req (req (some #(same-card? % target) (placed-virus-cards state)))}
      :msg (simple-msg
            {:effect/type :place-virus-counters
             :effect/count 2
             :effect/title target})
      :async true
      :effect (effect (add-counter state :runner eid target :virus 2 nil))}}))

(defcard "SYN Attack"
  {:on-play
   (choose-one-helper
     {:player :corp}
     [{:option "Discard 2 cards from HQ"
       :req (req (<= 2 (count (:hand corp))))
       :ability {:msg (simple-msg
                        {:effect/type :force-corp-discard-from-hq
                         :effect/count 2})
                 :async true
                 :effect (effect (continue-ability
                                   state :corp
                                   {:prompt "Choose 2 cards to discard"
                                    :choices {:max 2
                                              :all true
                                              :card #(and (in-hand? %)
                                                          (corp? %))}
                                    :async true
                                    :effect (effect (trash-cards state :corp eid targets {:unpreventable true
                                                                                          :cause-card card
                                                                                          :cause :forced-to-trash}))}
                                   card nil))}}
      {:option {:msg/type :choice_draw-cards
                :msg/count 4}
       :ability {:msg (simple-msg
                        {:effect/type :force-corp-draw-cards
                         :effect/count 4})
                 :async true
                 :effect (effect (draw state :corp eid 4))}}])})

(defcard "System Outage"
  {:events [{:event :corp-draw
             :req (req (not (first-event? state side :corp-draw)))
             :msg (simple-msg
                   {:effect/type :force-corp-lose-credits
                    :effect/credits 1})
             :async true
             :effect (effect (lose-credits state :corp eid 1))}]})

(defcard "System Seizure"
  (let [ability {:req (req (get-in card [:special :ss-target]))
                 :effect (effect (update! state side (dissoc-in card [:special :ss-target])))}]
    {:events [{:event :pump-breaker
               :req (req (or (not (get-in card [:special :ss-target]))
                             (same-card? (:card context) (get-in card [:special :ss-target]))))
               :effect (effect (when-not (get-in card [:special :ss-target])
                              (update! state side (assoc-in card [:special :ss-target] (:card context))))
                            (let [new-pump (assoc (:effect context) :duration :end-of-run)]
                              (swap! state assoc :effects
                                     (->> (:effects @state)
                                          (remove #(= (:uuid %) (:uuid new-pump)))
                                          (#(conj % new-pump))
                                          (into []))))
                            (update-breaker-strength state side (:card context)))}
              (assoc ability :event :corp-turn-ends)
              (assoc ability :event :runner-turn-ends)]}))

(defcard "Tailgate"
  {:makes-run true
   :on-play (run-server-ability
              :hq
              {:play-cost-bonus (effect (- (count (get-in @state [:corp :servers :hq :ices]))))})
   :events [{:event :successful-run
             :silent (effect true)
             :req (req (= :hq (target-server context)) this-card-run)
             :effect (effect (register-events
                               state side card [(breach-access-bonus :hq 2 {:duration :end-of-run})]))}]})

(defcard "Take a Dive"
  {:on-play (run-server-from-choices-ability ["HQ" "R&D"] {:rfg-instead-of-trashing true})
   :events [{:event :successful-run
             :req (req (#{:hq :rd} (target-server context))
                            (pos? (or (:subroutines-fired context) 0)))
             :msg (simple-msg
                   {:effect/type :force-take-bad-publicity
                    :effect/count 1})
             :async true
             :effect (effect (gain-bad-publicity state :corp eid 1 {:card card}))}]})

(defcard "Test Run"
  {:on-play
   {:prompt (effect (if (not (zone-locked? state :runner :discard))
                   "Install a program from the stack or heap?"
                   "Install a program from the stack?"))
    :choices (effect ["Stack"
                      (when-not (zone-locked? state :runner :discard)
                        "Heap")])
    :msg (simple-msg
          (if (= "Stack" target)
            :install-program-from-stack
            :install-program-from-heap))
    :waiting-prompt true
    :async true
    :effect (effect
              (continue-ability
                state side
                (let [where target
                      where-key (if (= where "Heap") :discard :deck)]
                  {:prompt (->msg-map :prompt_choose-a-program-to-install)
                   :choices (effect (cancellable
                                     (filter #(and (program? %) (runner-can-install? state side eid % {:no-toast true})) (where-key runner))))
                   :async true
                   :cancel (when (= where "Stack") fail-to-find!)
                   :effect (effect (when (= where "Stack")
                                     (trigger-event state side :searched-stack)
                                     (shuffle! state side :deck))
                                   (wait-for [installed-card (runner-install state side (make-eid state {:source card})
                                                                             target {:ignore-all-cost true
                                                                                     :msg-keys {:install-source card
                                                                                                :display-origin true}})]
                                     (when-let [installed-card (when installed-card
                                                                 (->> (assoc-in installed-card [:special :test-run] true)
                                                                      (update! state side)))]
                                       (register-events
                                        state side installed-card
                                        [{:event :runner-turn-ends
                                          :duration :end-of-turn
                                          :req (req (get-in (find-latest state installed-card) [:special :test-run]))
                                          :msg (simple-msg
                                                {:effect/type :add-card-to-top-of-stack
                                                 :effect/card-str installed-card})
                                          :effect (effect (move state side (find-latest state installed-card) :deck {:front true}))}]))
                                     (effect-completed state side eid)))})
                card nil))}})

(defcard "The Maker's Eye"
  {:makes-run true
   :on-play (run-server-ability :rd)
   :events [{:event :successful-run
             :silent true
             :req (req (= :rd (target-server context))
                       this-card-run)
             :effect (effect (register-events
                              state side card [(breach-access-bonus :rd 2 {:duration :end-of-run})]))}]})

(defcard "The Noble Path"
  {:makes-run true
   :static-abilities [{:type :cannot-pay-net
                       :req (req run)
                       :value true}
                      {:type :cannot-pay-brain
                       :req (req run)
                       :value true}
                      {:type :cannot-pay-meat
                       :req (req run)
                       :value true}]
   :prevention [{:prevents :damage
                 :type :event
                 :max-uses 1
                 :mandatory true
                 :ability {:async true
                           :req (req
                                  run
                                    (same-card? card (get-in @state [:runner :play-area 0]))
                                    (preventable? context))
                           :condition :active
                           :msg (simple-msg
                                 (let [t (case (damage-type state)
                                           :meat :prevent-meat-damage
                                           (:brain :core) :prevent-core-damage
                                           :net :prevent-net-damage)]
                                   {:effect/type t
                                    :effect/count (:remaining context)}))
                           :effect (effect (prevent-damage state side eid :all))}}]
   :on-play {:async true
             :change-in-game-state {:req (req (or (seq (:hand runner))
                                                  (seq runnable-servers)))}
             :effect (effect (wait-for
                            (trash-cards state side (make-eid state eid) (:hand runner) {:cause-card card})
                            (continue-ability
                              state side
                              {:async true
                               :prompt (->msg-map :prompt_choose-a-server)
                               :choices (effect runnable-servers)
                               :msg (simple-msg
                                     :trash-all-cards-in-grip
                                     {:effect/type :make-a-run-on-preventing-all-damage
                                      :effect/server target})
                               :effect (effect (make-run state side eid target card))}
                              card nil)))}})

(defcard "The Price"
  {:on-play {:async true
             :change-in-game-state {:req (req (seq (:deck runner)))}
             :effect
             (effect
               (wait-for [trashed-cards (mill state :runner (make-eid state eid) :runner 4)]
                 (system-msg state side
                             (str "uses " (:title card) " to trash "
                                  (enumerate-cards trashed-cards)
                                  " from the top of the stack"))
                 (continue-ability
                   state side
                   {:prompt (->msg-map :prompt_choose-a-card-to-install)
                    :waiting-prompt true
                    :async true
                    :req (req (not (zone-locked? state :runner :discard)))
                    :choices (effect (cancellable (filter #(and (not (event? %))
                                                                (runner-can-pay-and-install? state side (assoc eid :source card) % {:cost-bonus -3})
                                                                (in-discard? (get-card state %))) trashed-cards)))
                    :effect (effect (let [card-to-install (first (filter #(and (= (:title target) (:title %)) (in-discard? (get-card state %))) trashed-cards))]
                                      (runner-install state side (assoc eid :source card)
                                                      card-to-install {:cost-bonus -3
                                                                       :msg-keys {:install-source card
                                                                                  :display-origin true}})))}
                   card nil)))}})

(defcard "The Price of Freedom"
  {:on-play {:additional-cost [(->c :connection 1)]
             :rfg-instead-of-trashing true
             :msg (simple-msg :prevent-corp-advancing-cards-next-turn)}
   :events [{:event :corp-turn-begins
             :duration :until-runner-turn-begins
             :effect (effect (register-turn-flag!
                               state side card :can-advance
                               (constantly false)))}]})

(defcard "Three Steps Ahead"
  {:on-play
   {:effect (effect (register-events
                      state side card
                      [{:event :runner-turn-ends
                        :automatic :gain-credits
                        :duration :end-of-turn
                        :unregister-once-resolved true
                        :msg (simple-msg
                              {:effect/type :gain-credits
                               :effect/count (* 2 (count (:successful-run runner-reg)))})
                        :async true
                        :effect (effect (gain-credits state side eid (* 2 (count (:successful-run runner-reg)))))}]))}})

(defcard "Tinkering"
  {:on-play
   {:prompt (->msg-map :prompt_choose-a-piece-of-ice)
    :choices {:card (every-pred ice? installed?)}
    :change-in-game-state {:req (req (some ice? (all-installed state :corp)))}
    :msg (simple-msg
          {:effect/type :ice-gains-barrier-code-gate-sentry-end-of-turn
           :effect/card-str target})
    :effect (effect (let [ice target]
                   (register-lingering-effect
                     state side card
                     {:type :gain-subtype
                      :duration :end-of-turn
                      :req (req (same-card? ice target))
                      :value ["Sentry" "Code Gate" "Barrier"]})
                   (register-lingering-effect
                     state side card
                     {:type :icon
                      :duration :end-of-turn
                      :req (req (same-card? ice target))
                      :value (make-icon "T" card)})))}})

(defcard "Trade-In"
  ;; TODO: look at me plz 👀
  {:on-play
   {:additional-cost [(->c :hardware 1)]
    :msg (simple-msg
          {:effect/type :gain-credits
           :effect/count (quot (:cost (cost-target eid :trash-hardware)) 2)})
    :async true
    :effect (effect (let [value (quot (:cost (cost-target eid :trash-hardware)) 2)]
                      (wait-for (gain-credits state :runner (make-eid state eid) value)
                        (continue-ability
                          state :runner
                          {:prompt "Choose a piece of hardware to add to the grip"
                           :choices (effect (filter hardware?
                                                    (:deck runner)))
                           :msg (simple-msg
                                 {:effect/type :add-card-from-stack-to-grip
                                  :effect/card-str target}
                                 :shuffle-stack)
                           :effect (effect (trigger-event state side :searched-stack)
                                           (shuffle! state side :deck)
                                           (move state side target :hand))}
                          card nil))))}})

(defcard "Traffic Jam"
  {:static-abilities [{:type :advancement-requirement
                       :value (effect (->> (:scored corp)
                                        (filter #(= (:title %) (:title target)))
                                        (count)))}]})

(defcard "Transfer of Wealth"
  {:on-play (run-server-ability :hq)
   :makes-run true
   :events [{:event :successful-run
             :interactive (effect true)
             :automatic :drain-credits
             :req (req this-card-run (= :hq (target-server context)))
             :msg (simple-msg
                   {:effect/type :take-tags
                    :effect/count 1}
                   (let [cc (min (:credit corp) 3)]
                     (when (pos? cc)
                       [{:effect/type :force-corp-lose-credits
                         :effect/credits cc}
                        {:effect/type :gain-credits
                         :effect/count (* 2 cc)}])))
             :async true
             :effect (effect (let [cc (min (:credit corp) 3)]
                               (if (pos? cc)
                                 (wait-for
                                   (gain-tags state :runner (make-eid state eid) 1 {:suppress-checkpoint true})
                                   (wait-for
                                     (lose-credits state :corp (make-eid state eid) cc)
                                     (wait-for
                                       (checkpoint state :runner (make-eid state eid))
                                       (gain-credits state :runner eid (* cc 2)))))
                                 (gain-tags state :runner eid 1))))}]})

(defcard "Tread Lightly"
  {:on-play (run-any-server-ability)
   :makes-run true
   :static-abilities [{:type :rez-cost
                       :req (req run (ice? target))
                       :value 3}]})

(defcard "Trick Shot"
  {:makes-run true
   :data {:counter {:credit 4}}
   :interactions {:pay-credits {:req (req run)
                                :type :credit}}
   :on-play {:async true
             :change-in-game-state {:req (req rd-runnable)}
             :effect (effect
                      (update! state side (assoc-in card [:special :run-eid] eid))
                      (make-run state side eid :rd card))}
   :events [{:event :successful-run
             :automatic :gain-credits
             :unregister-once-resolved true
             :silent true
             :req (req (= :rd (target-server context))
                            this-card-run
                            (= (get-in card [:special :run-eid :eid]) (get-in @state [:run :eid :eid])))
             :msg (simple-msg
                   {:effect/type :place-credits-on-self
                    :effect/credits 2}
                   {:effect/type :access-additional-in-rd
                    :effect/count 1})
             :async true
             :effect (effect
                       (register-events
                         state side card [(breach-access-bonus :rd 1 {:duration :end-of-run})])
                       (add-counter state side eid card :credit 2 {:placed true}))}
            {:event :run-ends
             :unregister-once-resolved true
             :req (req this-card-run)
             :prompt (->msg-map :prompt_choose-a-remote-server-to-run)
             :choices (effect (cancellable
                             (->> runnable-servers
                                  (map unknown->kw)
                                  (filter is-remote?)
                                  (map remote->name))))
             :msg (simple-msg
                   {:effect/type :make-a-run-on
                    :effect/server target})
             :async true
             :effect (effect (make-run state side eid target card))}]})

(defcard "Uninstall"
  {:on-play
   {:change-in-game-state {:req (req (some #(and (not (facedown? %))
                                                 (or (hardware? %) (program? %)))
                                           (all-installed state :runner)))}
    :choices {:card #(and (installed? %)
                          (not (facedown? %))
                          (or (hardware? %)
                              (program? %)))}
    :msg (simple-msg
          {:effect/type :add-card-to-grip
           :effect/title target})
    :effect (effect (move state side target :hand))}})

(defcard "Unscheduled Maintenance"
  {:events [{:event :corp-install
             :req (req (ice? (:card context)))
             :effect (effect (register-turn-flag!
                               state side card :can-install-ice
                               (fn [state side card]
                                 (if (ice? card)
                                   ((constantly false)
                                    (toast state :corp "Cannot install ice the rest of this turn due to Unscheduled Maintenance"))
                                   true))))}]
   :leave-play (effect (clear-turn-flag! state side card :can-install-ice))})

(defcard "Vamp"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [(successful-run-replace-breach
              {:target-server :hq
               :this-card-run true
               :ability {:cost [(->c :x-credits)]
                         :async true
                         :change-in-game-state {:req (req (pos? (x-cost-value eid)))}
                         :msg (simple-msg
                               {:effect/type :force-corp-lose-credits
                                :effect/credits (x-cost-value eid)})
                         :effect (effect (wait-for
                                        (lose-credits state :corp (make-eid state eid) (x-cost-value eid))
                                        (continue-ability state side (gain-tags-ability 1) card nil)))}})]})

(defcard "VRcation"
  {:on-play
   {:msg (simple-msg
          {:effect/type :draw-cards
           :effect/count 4}
          (when (pos? (:click runner))
            {:effect/type :lose-clicks
             :effect/count 1}))
    :change-in-game-state {:req (req (or (seq (:deck runner))
                                         (pos? (:click runner))))}
    :async true
    :effect (effect (when (pos? (:click runner))
                   (lose-clicks state :runner 1))
                 (draw state :runner eid 4))}})

(defcard "Wanton Destruction"
  {:makes-run true
   :on-play (run-server-ability :hq)
   :events [(successful-run-replace-breach
              {:target-server :hq
               :this-card-run true
               :ability
               {:prompt "How many [Click] do you want to spend?"
                :choices (effect (map str (range 0 (inc (:click runner)))))
                :msg (simple-msg
                      {:effect/type :force-corp-random-discard-from-hq
                       :effect/count (parse-long target)})
                :async true
                :effect (effect (let [n (str->int target)]
                               (wait-for [{:keys [msg]} (pay state :runner (make-eid state eid) card (->c :click n))]
                                         (system-msg state :runner msg)
                                         (trash-cards state :corp eid (take n (shuffle (:hand corp))) {:cause-card card}))))}})]})

(defcard "Watch the World Burn"
  (letfn [(rfg-card-event [burned-card]
            [{:event :pre-access-card
              :duration :end-of-game
              :req (req (same-card? :title burned-card (:accessed-card context)))
              :msg (simple-msg
                    {:effect/type :rfg-card
                     :effect/title burned-card})
              :effect (effect (move state :corp (:accessed-card context) :rfg))}])]
    {:makes-run true
     :on-play run-remote-server-ability
     :events [{:event :pre-access-card
               :req (req (not (agenda? (:accessed-card context)))
                              (:successful run))
               :once :per-run
               :msg (simple-msg
                     {:effect/type :rfg-card
                      :effect/title (:accessed-card context)})
               :effect (effect (move state :corp (:accessed-card context) :rfg)
                         (register-events state side card (rfg-card-event (:accessed-card context))))}]}))

(defcard "White Hat"
  {:on-play
   {:trace
    {:base 3
     :req (req (some #{:hq :rd :archives} (:successful-run runner-reg)))
     :unsuccessful (with-revealed-hand :corp {:event-side :corp :forced true}
                     {:prompt "Shuffle up to 2 cards into R&D"
                      :player :runner
                      :choices {:req (req (corp? target)
                                               (in-hand? target))
                                :max (effect (min 2 (count (:hand corp))))}
                      :msg (simple-msg
                            {:effect/type :shuffle-cards-into-rd
                             :effect/count (count targets)
                             :effect/titles (sort-by get-title targets)})
                      :effect (effect (doseq [t targets]
                                     (move state :corp t :deck))
                                   (shuffle! state :corp :deck))})}}})

(defcard "Wildcat Strike"
  {:on-play (choose-one-helper
              {:player :corp}
              [{:option "Runner gains 6 [Credits]"
                :ability {:msg (simple-msg
                                {:effect/type :force-runner-gain-credits
                                 :effect/credits 6})
                          :display-side :corp
                          :async true
                          :effect (effect (gain-credits state :runner eid 6))}}
               {:option "Runner draws 4 cards"
                :ability {:msg (simple-msg
                                {:effect/type :force-runner-draw-cards
                                 :effect/count 4})
                          :display-side :corp
                          :async true
                          :effect (effect (draw state :runner eid 4))}}])})

(defcard "Windfall"
  {:on-play
   {:async true
    :change-in-game-state {:req (req (seq (:deck runner)))}
    :effect (effect (shuffle! state side :deck)
                 (let [topcard (first (:deck (:runner @state)))
                       cost (:cost topcard)]
                   (wait-for (trash state side (make-eid state eid) topcard {:cause-card card})
                             (wait-for (gain-credits state side (make-eid state eid) (if (event? topcard) 0 cost))
                                       (system-msg state side
                                                   (str "shuffles the stack and trashes " (:title topcard)
                                                        (when-not (event? topcard)
                                                          (str " to gain " cost " [Credits]"))))
                                       (effect-completed state side eid)))))}})

(defcard "Window of Opportunity"
  (let [install-abi
        {:prompt (->msg-map :prompt_choose-a-program-or-piece-of-hardware-to-install)
         :waiting-prompt true
         :change-in-game-state {:silent true :req (req (seq (all-cards-in-hand* state :runner)))}
         :choices {:req (req (in-hand*? state target)
                             (or (hardware? target)
                                 (program? target))
                             (runner-can-pay-and-install? state side (assoc eid :source card) target))}
         :async true
         :effect (effect (runner-install state side (assoc eid :source card :source-type :runner-install) target {:msg-keys {:install-source card
                                                                                                                             :display-origin true}}))}]
    {:makes-run true
     :events [{:event :run
               :async true
               :unregister-once-resolved true
               :effect
               (effect (let [rezzed-targets
                             (filter #(and (ice? %)
                                           (= (first (:server target)) (second (get-zone %))))
                                     (all-active-installed state :corp))]
                         (if (seq rezzed-targets)
                           (continue-ability
                             state side
                             {:prompt "Choose a piece of ice protecting this server to derez"
                              :waiting-prompt true
                              :choices {:req (req (some #(same-card? % target) rezzed-targets))}
                              :async true
                              :effect
                              (effect (let [chosen-ice target]
                                        (register-events
                                          state side card
                                          [{:event :run-ends
                                            :duration :end-of-run
                                            :optional
                                            {:player :corp
                                             :waiting-prompt true
                                             :req (req (installed? (get-card state chosen-ice))
                                                       (not (rezzed? (get-card state chosen-ice))))
                                             :prompt (str "Rez " (card-str state chosen-ice) ", ignoring all costs?")
                                             :yes-ability {:async true
                                                           :effect
                                                           (effect (rez state :corp eid chosen-ice {:ignore-cost :all-costs}))}}}])
                                        (derez state side eid target)))}
                             card nil)
                           (effect-completed state side eid))))}]
     :on-play {:async true
               :prompt (->msg-map :prompt_choose-a-server)
               :choices (effect runnable-servers)
               :effect (effect (wait-for (resolve-ability state side (make-eid state eid) install-abi card nil)
                                         (make-run state side eid target card)))}}))
