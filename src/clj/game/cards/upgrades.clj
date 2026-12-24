(ns game.cards.upgrades
  (:require
   [clojure.string :as str]
   [com.noahbogart.cond-plus :refer [cond+]]
   [game.core.access :refer [access-bonus set-only-card-to-access
                             installed-access-trigger
                             steal-cost-bonus]]
   [game.core.bad-publicity :refer [lose-bad-publicity]]
   [game.core.board :refer [all-active-installed all-installed all-installed-corp card->server
                            get-remotes server->zone server-list server-list-exclude]]
   [game.core.card :refer [agenda? asset? can-be-advanced?
                           corp-installable-type? corp? get-card get-counters get-zone
                           has-subtype? ice? in-discard? in-hand? installed? operation? program? resource? rezzed?
                           runner? upgrade?]]
   [game.core.choose-one :refer [choose-one-helper]]
   [game.core.cost-fns :refer [install-cost rez-cost]]
   [game.core.costs :refer [total-available-credits]]
   [game.core.damage :refer [damage]]
   [game.core.def-helpers :refer [do-net-damage corp-rez-toast defcard draw-abi give-tags offer-jack-out
                                  reorder-choice take-credits take-all-credits-ability get-x-fn]]
   [game.core.drawing :refer [draw]]
   [game.core.effects :refer [register-lingering-effect]]
   [game.core.eid :refer [effect-completed get-ability-targets is-basic-advance-action? make-eid]]
   [game.core.engine :refer [dissoc-req pay register-default-events
                             not-used-once? register-events resolve-ability unregister-events]]
   [game.core.events :refer [first-event? first-run-event? no-event? turn-events run-event-count run-events]]
   [game.core.finding :refer [find-cid find-latest]]
   [game.core.flags :refer [clear-persistent-flag! is-scored? register-persistent-flag!
                            register-run-flag!]]
   [game.core.gaining :refer [gain-credits lose-clicks lose-credits]]
   [game.core.hand-size :refer [corp-hand-size+ update-hand-size]]
   [game.core.ice :refer [all-subs-broken? get-current-ice get-run-ices pump-ice resolve-subroutine!
                          unbroken-subroutines-choice update-all-ice update-all-icebreakers]]
   [game.core.installing :refer [corp-install swap-cards-async]]
   [jinteki.i18n :refer [->msg-map msg-type? msg-with-cost]]
   [game.core.moving :refer [mill move remove-from-currently-drawing
                             swap-cards swap-ice trash trash-cards]]
   [game.core.optional :refer [get-autoresolve set-autoresolve]]
   [game.core.payment :refer [can-pay? cost-value ->c x-cost-value]]
   [game.core.play-instants :refer [play-instant]]
   [game.core.prompts :refer [cancellable clear-wait-prompt]]
   [game.core.props :refer [add-counter add-prop set-prop]]
   [game.core.purging :refer [purge]]
   [game.core.revealing :refer [reveal]]
   [game.core.rezzing :refer [can-pay-to-rez? rez derez]]
   [game.core.runs :refer [end-run force-ice-encounter jack-out redirect-run
                           set-next-phase start-next-phase]]
   [game.core.say :refer [system-msg]]
   [game.core.servers :refer [central->zone from-same-server? in-same-server?
                              is-central? protecting-same-server? same-server?
                              target-server unknown->kw zone->name]]
   [game.core.shuffling :refer [shuffle! shuffle-my-deck!]]
   [game.core.tags :refer [gain-tags]]
   [game.core.threat :refer [threat-level]]
   [game.core.to-string :refer [card-str]]
   [game.core.toasts :refer [toast]]
   [game.core.update :refer [update!]]
   [game.macros :refer [continue-ability effect msg req wait-for]]
   [game.utils :refer :all]
   [jinteki.i18n :refer [simple-msg]]
   [jinteki.utils :refer :all]))

;; Helpers
(defn mobile-sysop-event
  ([] (mobile-sysop-event :corp-turn-ends))
  ([ev] (mobile-sysop-event ev nil))
  ([ev callback]
   {:event ev
    :skippable true
    :optional
    {:prompt (msg "Move " (:title card) " to another server?")
     :waiting-prompt true
     :yes-ability
     {:prompt (->msg-map :prompt_choose-a-server)
      :waiting-prompt true
      :choices (effect (server-list-exclude state [(second (:zone card))]))
      :msg (msg "move itself to " target)
      :async true
      :effect (effect (let [c (move state side card
                                 (conj (server->zone state target) :content))]
                     (unregister-events state side card)
                     (register-default-events state side c)
                     (wait-for (resolve-ability state side (make-eid state eid) callback c nil)
                               (effect-completed state side eid))))}}}))

(defn- can-smart-purge?
  [state]
  (and (get-in @state [:corp :properties :auto-purge])
       (not (#{"Acacia" "Fester" "Heliamphora"} (map :title (all-installed state :runner))))))

;; Card definitions

(defcard "Adrian Seis"
  {:events [(mobile-sysop-event)
            {:event :successful-run
             :interactive (effect true)
             :psi {:req (req this-server)
                   :not-equal {:msg (msg "prevent the Runner from accessing cards other than " (:title card))
                               :async true
                               :effect (effect (set-only-card-to-access state side card)
                                               (effect-completed state side eid))}
                   :equal {:msg (msg "prevent the Runner from accessing " (:title card))
                           :async true
                           :effect (effect (register-run-flag!
                                             state side card :can-access
                                             ;; prevent access of advanced card
                                             (fn [_ _ target] (not (same-card? target card))))
                                           (effect-completed state side eid))}}}]})

(defcard "Akitaro Watanabe"
  {:static-abilities [{:type :rez-cost
                       :req (req (ice? target) (protecting-same-server? card target))
                       :value -2}]})

(defcard "AMAZE Amusements"
  (let [ability
        {:event :run-ends
         :req (req (= (second (get-zone card)) (first (:server context))))
         :async true
         :effect (effect (if (:did-steal context)
                        (do (gain-tags state :corp eid 2)
                            (system-msg state :corp (str "uses " (:title card) " to give the Runner 2 tags")))
                        (effect-completed state side eid)))}]
  {:events [ability]
   :on-trash
   {:req (req run (= :runner side))
    :effect (effect (register-events
                      state side card
                      [(assoc ability
                              :req (effect (= (second (:previous-zone card)) (first (:server context))))
                              :duration :end-of-run)]))}}))

(defcard "Amazon Industrial Zone"
  {:events [{:event :corp-install
             :optional
             {:req (req (ice? (:card context))
                             (protecting-same-server? card (:card context))
                             (can-pay-to-rez? state side (assoc eid :source card)
                                              (:card context) {:cost-bonus -3}))
              :prompt "Rez ice with rez cost lowered by 3?"
              :yes-ability {:async true
                            :effect (effect (rez state side eid (:card context) {:cost-bonus -3}))}}}]})

(defcard "Angelique Garza Correa"
  {:expend {:req (req (threat-level 3 state))
            :cost [(->c :credit 1)]
            :msg "do 1 meat damage"
            :async true
            :effect (effect (damage state side eid :meat 1 {:card card}))}
   :on-access {:optional
               {:req (req (rezzed? card))
                :waiting-prompt true
                :prompt (effect {:msg/type :prompt_pay-credits-to-use-ability
                                 :msg/credits 2
                                 :msg/title card})
                :no-ability {:effect (effect (system-msg state side (str "declines to use " (:title card))))}
                :yes-ability {:async true
                              :cost [(->c :credit 2)]
                              :msg "do 2 meat damage"
                              :effect (effect (damage state side eid :meat 2 {:card card}))}}}})

(defcard "Anoetic Void"
  {:events [{:event :approach-server
             :interactive (effect true)
             :optional
             {:prompt "Pay 2 [Credits] and trash 2 cards from HQ to end the run?"
              :req (req (can-pay? state side eid card nil [(->c :credit 2) (->c :trash-from-hand 2)])
                             this-server)
              :yes-ability
              {:async true
               :msg (simple-msg {:effect/type :end-run})
               :cost [(->c :credit 2) (->c :trash-from-hand 2)]
               :effect (effect (end-run state side eid card))}}}]})

(defcard "Arella Salvatore"
  (let [select-ability
        {:prompt (->msg-map :prompt_choose-a-card-in-hq-to-install)
         :choices {:card #(and (corp-installable-type? %)
                               (in-hand? %)
                               (corp? %))}
         :async true
         :effect (effect (corp-install state :corp eid target nil {:ignore-all-cost true
                                                                :counters {:advance-counter 1}
                                                                :msg-keys {:install-source card
                                                                           :display-origin true}}))}]
    {:events [{:event :agenda-scored
               :req (req (= (:previous-zone (:card context)) (get-zone card)))
               :change-in-game-state {:silent true :req (req (seq (:hand corp)))}
               :interactive (effect (some corp-installable-type? (:hand corp)))
               :silent (effect (not-any? corp-installable-type? (:hand corp)))
               :async true
               :effect (effect (if (some corp-installable-type? (:hand corp))
                              (continue-ability state side select-ability card nil)
                              (effect-completed state side eid)))}]}))

(defcard "Ash 2X3ZB9CY"
  {:events [{:event :successful-run
             :interactive (effect true)
             :trace {:base 4
                     :req (req this-server)
                     :successful
                     {:msg "prevent the Runner from accessing cards other than Ash 2X3ZB9CY"
                      :effect (effect (set-only-card-to-access state side card))}}}]})

(defcard "Awakening Center"
  {:can-host (effect (ice? target))
   :abilities [{:action true
                :label "Host a piece of Bioroid ice"
                :cost [(->c :click 1)]
                :prompt "Choose a piece of Bioroid ice in HQ to host"
                :choices {:card #(and (ice? %)
                                      (has-subtype? % "Bioroid")
                                      (in-hand? %))}
                :msg "host a piece of Bioroid ice"
                :async true
                :effect (effect (corp-install state side eid target card {:ignore-all-cost true
                                                                       :msg-keys {:install-source card
                                                                                  :display-origin true}}))}]
   :events [{:event :pass-all-ice
             :optional
             {:req (req this-server
                             (some #(can-pay-to-rez? state side (assoc eid :source card)
                                                     % {:cost-bonus -7})
                                   (:hosted card)))
              :prompt "Rez and force the Runner to encounter a hosted piece of ice?"
              :waiting-prompt true
              :yes-ability
              {:async true
               :prompt "Choose a hosted piece of Bioroid ice to rez"
               :choices (effect (filter #(can-pay-to-rez? state side (assoc eid :source card)
                                                       % {:cost-bonus -7})
                                     (:hosted card)))
               :effect (effect (wait-for [{ice :card} (rez state side (make-eid state eid) target {:cost-bonus -7})]
                                 (register-events
                                  state side card
                                  [{:event :run-ends
                                    :duration :end-of-run
                                    :async true
                                    :req (req (get-card state ice))
                                    :effect (effect (trash state side eid (get-card state ice) {:cause-card card}))}])
                                 (system-msg state side (str "uses " (:title card) " to force the Runner to encounter " (card-str state ice)))
                                 (force-ice-encounter state side eid ice)))}
              :no-ability
              {:effect (effect (system-msg state side (str "declines to use " (:title card))))}}}]})

(defcard "Bamboo Dome"
  {:install-req (effect (filter #{"R&D"} targets))
   :abilities [{:action true
                :cost [(->c :click 1)]
                :change-in-game-state {:req (req (pos? (count (:deck corp))))}
                :async true
                :msg (msg (str "reveal " (enumerate-cards (take 3 (:deck corp))) " from the top of R&D"))
                :label "Add 1 card from top 3 of R&D to HQ"
                :waiting-prompt true
                :effect (effect
                          (wait-for
                            (reveal state side (make-eid state eid) (take 3 (:deck corp)))
                            (continue-ability
                              state side
                              {:prompt (->msg-map :prompt_choose-a-card-to-add-to-hq)
                               :async true
                               :choices (take 3 (:deck corp))
                               :not-distinct true
                               :msg "add 1 of the revealed cards to HQ"
                               :effect (effect (move state side target :hand)
                                               (continue-ability
                                                 state side (let [from (take 2 (get-in @state [:corp :deck]))]
                                                   (when (pos? (count from))
                                                     (reorder-choice :corp :runner from '() (count from) from)))
                                                 card nil))}
                              card nil)))}]})

(defcard "Ben Musashi"
  {:on-trash
   {:req (req (= :runner side)
                   (:run @state))
    :effect (effect (register-lingering-effect
                      state side card
                      {:type :steal-additional-cost
                       :duration :end-of-run
                       :req (req (or (= (get-zone target) (:previous-zone card))
                                     (= (central->zone (get-zone target))
                                        (butlast (:previous-zone card)))))
                       :value (effect (->c :net 2))}))}
   :static-abilities [{:type :steal-additional-cost
                       :req (req (or (in-same-server? card target)
                                     (from-same-server? card target)))
                       :value (effect (->c :net 2))}]})

(defcard "Bernice Mai"
  {:events [{:event :successful-run
             :interactive (effect true)
             :trace {:base 5
                     :req (req this-server)
                     :successful (give-tags 1)
                     :unsuccessful
                     {:async true
                      :msg "trash itself"
                      :effect (effect (trash state side eid card {:cause-card card}))}}}]})

(defcard "Bio Vault"
  {:install-req (effect (remove #{"HQ" "R&D" "Archives"} targets))
   :advanceable :always
   :abilities [{:label "End the run"
                :change-in-game-state {:req (req (:run @state))}
                :msg "end the run"
                :async true
                :cost [(->c :advancement 2) (->c :trash-can)]
                :effect (effect (end-run state side eid card))}]})

(defcard "Black Level Clearance"
  {:events [(choose-one-helper
              {:event :successful-run
               :interactive true
               :player :runner
               :req (req this-server)}
              [{:option {:msg/type :choice_suffer-core-damage
                         :msg/count 1}
                :ability {:msg "force the Runner to take 1 core damage"
                          :async true
                          :effect (effect (damage state :runner eid :brain 1 {:card card}))}}
               {:option (->msg-map :choice_jack-out)
                :ability {:msg "force the Runner to jack out"
                          :async true
                          :effect (effect (wait-for
                                            (jack-out state :runner (make-eid state))
                                            (wait-for
                                              (gain-credits state :corp (make-eid state eid) 5)
                                              (wait-for
                                                (draw state :corp (make-eid state eid) 1)
                                                (system-msg state :corp
                                                            (str "gains 5 [Credits] and draws 1 card. "
                                                                 "Black Level Clearance is trashed"))
                                                (trash state :corp eid card {:cause-card card})))))}}])]})

(defcard "Brasília Government Grid"
  {:events [{:event :rez
             :req (req (ice? (:card context))
                            this-server run
                            (some #(and (ice? %)
                                        (not (same-card? % (:card context))))
                                  (all-active-installed state :corp)))
             :async true
             :effect (effect
                       (let [rezzed-card (:card context)]
                         (continue-ability
                           state side
                           {:optional
                            {:prompt (str "Derez another piece of ice to give "
                                          (:title rezzed-card)
                                          " +3 strength for the remainder of the run?")
                             :waiting-prompt true
                             :once :per-turn
                             :yes-ability {:choices {:card #(and (ice? %)
                                                                 (rezzed? %)
                                                                 (not (same-card? % rezzed-card)))}
                                           :async true
                                           :effect (effect (wait-for (derez state side (make-eid state eid)
                                                                       (get-card state target)
                                                                       {:msg-keys
                                                                        {:and-then
                                                                         {:effect/type :give-strength-to-icebreaker-remainder-of-run
                                                                          :effect/card-str rezzed-card 
                                                                          :effect/bonus 3}}})
                                                             (pump-ice state side rezzed-card 3 :end-of-run)
                                                             (effect-completed state side eid)))}}}
                           card nil)))}]})

(defcard "Breaker Bay Grid"
  {:static-abilities [{:type :rez-cost
                       :req (req (in-same-server? card target))
                       :value -5}]})

(defcard "Bryan Stinson"
  {:abilities [{:action true
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :req (req (< (:credit runner) 6)
                               (pos? (count (filter #(and (operation? %)
                                                          (has-subtype? % "Transaction")) (:discard corp)))))
                :label "Play a transaction operation from Archives, ignoring all costs, and remove it from the game"
                :prompt "Choose a transaction operation to play"
                :msg (msg "play " (:title target) " from Archives, ignoring all costs, and removes it from the game")
                :choices (effect (cancellable (filter #(and (operation? %)
                                                         (has-subtype? % "Transaction")) (:discard corp)) :sorted))
                :async true
                :effect (effect (play-instant state side eid (-> target
                                                      (assoc :rfg-instead-of-trashing true)
                                                      (assoc-in [:special :rfg-when-trashed] true))
                                              {:no-additional-cost true
                                               :ignore-cost true}))}]})

(defcard "Calibration Testing"
  {:install-req (effect (remove #{"HQ" "R&D" "Archives"} targets))
   :abilities [{:label "Place 1 advancement counter on a card in this server"
                :async true
                :fake-cost [(->c :trash-can)]
                :effect (effect (continue-ability
                                  state side {:prompt (->msg-map :prompt_choose-a-card-in-this-server)
                                   :choices {:card #(in-same-server? % card)}
                                   :async true
                                   :msg (msg "place an advancement counter on " (card-str state target))
                                   :cost [(->c :trash-can)]
                                   :effect (effect (add-prop state side eid target :advance-counter 1 {:placed true}))}
                                  card nil))}]})

(defcard "Caprice Nisei"
  {:events [{:event :pass-all-ice
             :psi {:req (req this-server)
                   :not-equal {:msg "end the run"
                               :async true
                               :effect (effect (end-run state side eid card))}}}]})

(defcard "Cayambe Grid"
  (let [ability {:interactive (effect (->> (all-installed state :corp)
                                        (filter #(and (ice? %)
                                                      (same-server? card %)))
                                        count
                                        pos?))
                 :label "place 1 advancement counter (start of turn)"
                 :async true
                 :effect
                 (effect
                   (continue-ability
                     state side (when (->> (all-installed state :corp)
                                (filter #(and (ice? %)
                                              (same-server? card %)))
                                count
                                pos?)
                       {:prompt (str "Place 1 advancement counter on an ice protecting " (zone->name (second (get-zone card))))
                        :choices {:card #(and (ice? %)
                                              (same-server? % card))}
                        :msg (msg "place 1 advancement counter on " (card-str state target))
                        :async true
                        :effect (effect (add-prop state side eid target :advance-counter 1 {:placed true}))})
                     card nil))}]
    {:events [(assoc ability :event :corp-turn-begins)
              {:event :approach-server
               :interactive (effect true)
               :req (req this-server)
               :async true
               :effect
               (effect
                 (continue-ability
                   state side (let [cost (->> (get-run-ices state)
                                   (filter #(pos? (get-counters % :advancement)))
                                   count
                                   (* 2))]
                     (choose-one-helper
                       {:player :runner}
                       [{:option {:msg/type :choice_pay-credits
                                  :msg/credits cost}
                         :req (req (can-pay? state :runner eid card nil [(->c :credit cost)]))
                         :ability {:msg (str "force the Runner to pay " cost " [Credits]")
                                   :async true
                                   :effect (effect (wait-for [{:keys [msg]} (pay state :runner (make-eid state eid) card (->c :credit cost))]
                                                             (system-msg state :runner msg)
                                                             (effect-completed state side eid)))}}
                        {:option (->msg-map :choice_end-the-run)
                         :ability {:msg "end the run"
                                   :async true
                                   :effect (effect (end-run state side eid card))}}]))
                   card nil))}]
     :abilities [ability]}))

(defcard "ChiLo City Grid"
  {:events [(assoc (give-tags 1)
                   :event :successful-trace
                   :req (effect this-server))]})

(defcard "Code Replicator"
  {:abilities [{:label "Force the runner to approach the passed piece of ice again"
                :req (req this-server
                               (< run-position (count (get-run-ices state)))
                               (rezzed? (get-in (:ices (card->server state card)) [(:position run)])))
                :async true
                :effect (effect (wait-for
                               (trash state :corp (make-eid state eid) card {:cause-card card})
                               (swap! state update-in [:run :position] inc)
                               (set-next-phase state :approach-ice)
                               (update-all-ice state side)
                               (update-all-icebreakers state side)
                               (system-msg state :corp (str "trashes " (:title card) " to make the runner approach "
                                                            (:title (get-in (:ices (card->server state card)) [(:position run)]))
                                                            " again"))
                               (wait-for (resolve-ability state :runner (make-eid state eid) (offer-jack-out) card nil)
                                         (if (not (:ended (:end-run @state)))
                                           (start-next-phase state side eid)
                                           (effect-completed state side eid)))))}]})

(defcard "Cold Site Server"
  {:static-abilities [{:type :run-additional-cost
                       :req (req (= (:server (second targets)) (unknown->kw (get-zone card))))
                       :value (effect (repeat (get-counters card :power) [(->c :credit 1) (->c :click 1)]))}]
   :events [{:event :corp-turn-begins
             :automatic :last ;; for warm reception shenanigans
             :interactive (effect true)
             :req (req (pos? (get-counters card :power)))
             :msg "remove all hosted power counters"
             :async true
             :effect (effect (add-counter state side eid card :power (- (get-counters card :power)) nil))}]
   :abilities [{:action true
                :cost [(->c :click 1)]
                :keep-menu-open :while-clicks-left
                :msg "place 1 power counter on itself"
                :async true
                :effect (effect (add-counter state side eid card :power 1 nil))}]})

(defcard "Corporate Troubleshooter"
  {:abilities [{:label "Add strength to a rezzed piece of ice protecting this server"
                :cost [(->c :trash-can) (->c :x-credits)]
                :choices {:all true
                          :req (req (ice? target)
                                         (rezzed? target)
                                         (protecting-same-server? card target))}
                :msg (msg "add " (x-cost-value eid)
                          " strength to " (:title target))
                :effect (effect (pump-ice state side target (x-cost-value eid) :end-of-turn))}]})

(defcard "Crisium Grid"
  {:static-abilities [{:type :block-successful-run
                       :req (req this-server)
                       :value true}]})

(defcard "Cyberdex Virus Suite"
  (let [resolve-purge {:msg "purge virus counters"
                       :async true
                       :effect (effect (purge state side eid))}]
    {:flags {:rd-reveal (effect true)}
     :poison true
     :on-access {:async true
                 :effect (effect (continue-ability
                                state side
                                (if (can-smart-purge? state)
                                  resolve-purge
                                  {:optional
                                   {:waiting-prompt true
                                    :prompt (->msg-map :prompt_purge-virus-counters)
                                    :yes-ability resolve-purge}})
                                card nil))}
     :abilities [{:label "Purge virus counters"
                  :msg "purge virus counters"
                  :cost [(->c :trash-can)]
                  :async true
                  :effect (effect (purge state side eid))}]}))

(defcard "Daniela Jorge Inácio"
  (let [steal-cost {:type :steal-additional-cost
                    :req (req (or (in-same-server? card target)
                                  (from-same-server? card target)))
                    :value (effect (->c :add-random-from-hand-to-bottom-of-deck 2))}]
    {:static-abilities [steal-cost]
     :events [{:event :pre-access-card
               :req (req (rezzed? card)
                              (same-card? (:accessed-card context) card))
               ;; It would be lovely to instead use :trash-cost-bonus [(->c :add-random-from-hand-to-bottom-of-deck 2)]
               :effect
               (effect (register-run-flag!
                      state side
                      card :can-trash
                      (fn [state _ card]
                        (or (not (same-card? (:accessed-card context) card))
                            (can-pay? state :runner eid
                                      card nil [(->c :add-random-from-hand-to-bottom-of-deck 2)])))))}
              steal-cost]
     :on-trash {:async true
                :interactive (effect true)
                :req (req run (= :runner side))
                :msg "force the Runner to add 2 random cards from the grip to the bottom of the stack as additional cost to trash it"
                :effect
                (effect (wait-for (pay state :runner (make-eid state eid) card [(->c :add-random-from-hand-to-bottom-of-deck 2)])
                               (system-msg state :runner (:msg async-result))
                               (register-lingering-effect
                                 state side card
                                 (assoc steal-cost
                                        :req
                                        (effect (or (= (:previous-zone card)
                                                    (:zone target))
                                                 ;; special central-servers case
                                                 (= (central->zone (:zone target))
                                                    (butlast (:previous-zone card)))))
                                        :duration :end-of-run))
                               (effect-completed state side eid)))}}))

(defcard "Daruma"
  (let [choose-swap
        (fn [to-swap]
          {:prompt (str "Choose a card to swap with " (:title to-swap))
           :choices {:not-self true
                     :card #(and (corp? %)
                                 (not (or (operation? %)
                                          (ice? %)))
                                 (or (in-hand? %) ; agenda, asset or upgrade from HQ
                                     (installed? %)))} ; card installed in a server
           :cost [(->c :trash-can)]
           :msg (msg "swap " (card-str state to-swap)
                     " with " (card-str state target))
           :async true
           :effect (effect (swap-cards-async state side eid to-swap target))})
        ability
        {:optional
         {:waiting-prompt true
          :prompt (msg "Trash " (:title card) " to swap a card in this server?")
          :yes-ability
          {:async true
           :prompt "Choose a card in this server to swap"
           :choices {:req (req (installed? target)
                                    (in-same-server? card target))
                     :not-self true}
           :effect (effect (continue-ability state side (choose-swap target) card nil))}
          :no-ability {:effect (effect (clear-wait-prompt state :runner))}}}]
    {:events [{:event :approach-server
               :interactive (effect true)
               :req (req this-server)
               :async true
               :effect (effect (wait-for (resolve-ability state :corp (make-eid state eid) ability card nil)
                                      (continue-ability state :runner (offer-jack-out) card nil)))}]}))

(defcard "Dedicated Technician Team"
  {:recurring 2
   :interactions {:pay-credits {:req (req (= :corp-install (:source-type eid))
                                               (= (second (get-zone card))
                                                  (unknown->kw (:server (get-ability-targets eid)))))
                                :type :recurring}}})

(defcard "Defense Construct"
  {:advanceable :always
   :abilities [{:label "Add cards from Archives to HQ"
                :req (req run
                               (= (:server run) [:archives])
                               (pos? (get-counters card :advancement)))
                :cost [(->c :trash-can)]
                :show-discard true
                :choices {:max (effect (get-counters card :advancement))
                          :card #(and (corp? %)
                                      (not (:seen %))
                                      (in-discard? %))}
                :msg (msg "add " (quantify (count targets) "facedown card") " in Archives to HQ")
                :effect (effect (doseq [c targets]
                               (move state side c :hand)))}]})

(defcard "Disposable HQ"
  (letfn [(dhq [i n]
            {:req (req (pos? n))
             :prompt (->msg-map :prompt_choose-a-card-in-hq-to-add-to-the-bottom-of-rd)
             :choices {:card #(and (corp? %)
                                   (in-hand? %))}
             :async true
             :msg "add a card to the bottom of R&D"
             :effect (effect (move state side target :deck)
                             (continue-ability
                               state side (when (< i n)
                                 (dhq (inc i) n))
                               card nil))})]
    {:flags {:rd-reveal (effect true)}
     :on-access {:optional
                 {:waiting-prompt true
                  :prompt "Add cards from HQ to the bottom of R&D?"
                  :yes-ability
                  {:async true
                   :msg "add cards in HQ to the bottom of R&D"
                   :effect (effect (continue-ability
                                     state side (dhq 1 (count (:hand corp)))
                                     card nil))}}}}))

(defcard "Djupstad Grid"
  {:events [{:event :agenda-scored
             :req (req (= (:previous-zone (:card context)) (get-zone card)))
             :interactive (effect true)
             :async true
             :effect (effect (damage state side eid :brain 1 {:card card}))}]})

(defcard "Drone Screen"
  {:events [{:event :run
             :async true
             :trace {:base 3
                     :req (req this-server tagged)
                     :successful
                     {:msg "do 1 meat damage"
                      :async true
                      :effect (effect (damage state side eid :meat 1 {:card card
                                                           :unpreventable true}))}}}]})

(defcard "Embolus"
  (let [maybe-gain-counter {:once :per-turn
                            :async true
                            :label "Place 1 power counter (start of turn)"
                            :effect (effect
                                      (continue-ability
                                        state side {:optional
                                         {:prompt (msg "Pay 1 [Credit] to place 1 power counter on " (:title card) "?")
                                          :yes-ability {:effect (effect (add-counter state side eid card :power 1 nil))
                                                        :async true
                                                        :cost [(->c :credit 1)]
                                                        :msg "place 1 power counter on itself"}}}
                                        card nil))}
        etr {:req (req this-server run)
             :cost [(->c :power 1)]
             :msg "end the run"
             :async true
             :effect (effect (end-run state side eid card))}]
    {:derezzed-events [(assoc corp-rez-toast :event :runner-turn-ends)]
     :events [(assoc maybe-gain-counter :event :corp-turn-begins)
              {:event :successful-run
               :req (req (pos? (get-counters card :power)))
               :msg "remove 1 power counter from itself"
               :async true
               :effect (effect (add-counter state side eid card :power -1 nil))}]
     :abilities [maybe-gain-counter
                 etr]}))

(defcard "Experiential Data"
  {:static-abilities [{:type :ice-strength
                       :req (req (protecting-same-server? card target))
                       :value 1}]})

(defcard "Expo Grid"
  (let [ability {:req (req (some #(and (asset? %)
                                       (rezzed? %))
                                 (get-in corp (get-zone card))))
                 :msg "gain 1 [Credits]"
                 :once :per-turn
                 :automatic :gain-credits
                 :label "Gain 1 [Credits] (start of turn)"
                 :async true
                 :effect (effect (gain-credits state side eid 1))}]
    {:derezzed-events [(assoc corp-rez-toast :event :runner-turn-ends)]
     :events [(assoc ability :event :corp-turn-begins)]
     :abilities [ability]}))

(defcard "Forced Connection"
  {:flags {:rd-reveal (effect true)}
   :on-access {:interactive (effect true)
               :trace {:req (req (not (in-discard? card)))
                       :base 3
                       :successful (give-tags 2)}}})

(defcard "Flagship"
  (let [other-cards-accessed (fn [state card] (map :cid (filter #(not= (:cid (:accessed-card %)) (:cid card)) (apply concat (run-events state :runner :access)))))
        prevent-random {:type :disable-random-accesses
                        :value true
                        :req (req run this-server (seq (other-cards-accessed state card)))}
        prevent-installed {:type :disable-access-candidacy
                           :value true
                           :req (req run this-server
                                          (not (same-card? card target))
                                          (seq (other-cards-accessed state card)))}]
    {:static-abilities [{:type :block-successful-run
                         :req (req this-server)
                         :value true}
                        prevent-random
                        prevent-installed]
     :legal-zones (effect (filter #{"R&D" "HQ"} targets))
     :on-trash {:req (req run (= :runner side))
                :effect (effect
                          (let [c (:card context)]
                            (register-lingering-effect
                              state side (:card context)
                              {:type :disable-random-accesses
                               :value true
                               :duration :end-of-run
                               :req (req
                                      run
                                           (= (:server run) [(second (get-zone c))])
                                           (seq (other-cards-accessed state c)))})
                            (register-lingering-effect
                              state side (:card context)
                              {:type :disable-access-candidacy
                               :value true
                               :duration :end-of-run
                               :req (req run
                                              (= (:server run) [(second (get-zone c))])
                                              (seq (other-cards-accessed state c)))})))}}))

(defcard "Fractal Threat Matrix"
  {:events [{:event :subroutines-broken
             :req (req (:all-subs-broken context)
                            (protecting-same-server? card (:ice context)))
             :msg (msg (let [deck (:deck runner)]
                         (if (pos? (count deck))
                           (str "trash " (enumerate-cards (take 2 deck)) " from the stack")
                           "trash no cards from the stack (it is empty)")))
             :async true
             :effect (effect (mill state :corp eid :runner 2))}]})

(defcard "Ganked!"
  {:flags {:rd-reveal (effect true)}
   :on-access
   {:optional
    {:req (req (not (in-discard? card)))
     :waiting-prompt true
     :prompt (msg "Trash " (:title card) " to force the Runner to encounter a piece of ice?")
     :yes-ability
     {:async true
      :effect (effect (continue-ability
                     state side
                     (if (some #(and (ice? %) (rezzed? %) (protecting-same-server? card %))
                               (all-active-installed state :corp))
                       {:async true
                        :choices {:req (req (ice? target)
                                                 (installed? target)
                                                 (rezzed? target)
                                                 (protecting-same-server? card target))}
                        :msg (msg "force the Runner to encounter " (card-str state target))
                        :effect (effect
                                  ;; note - post-access events (like maw, aeneas informant)
                                  ;; need to fire before ganked does - same for corp side post-access events
                                  (let [target-card target]
                                    (register-events
                                      state side card
                                      [{:event :post-access-card
                                        :duration :end-of-run
                                        :unregister-once-resolved true
                                        :async true
                                        :effect (effect (force-ice-encounter state side eid target-card))}]))
                                  (trash state side eid (assoc card :seen true) {:unpreventable true :cause-card card}))}
                       {:async true
                        :msg "trash itself"
                        :effect (effect (trash state side eid (assoc card :seen true) {:unpreventable true :cause-card card}))})
                     card nil))}
     :no-ability {:effect (effect (system-msg state side (str "declines to use " (:title card))))}}}})

(defcard "Georgia Emelyov"
  {:events [{:event :unsuccessful-run
             :req (req (= (target-server target)
                          (second (get-zone card))))
             :async true
             :msg "do 1 net damage"
             :effect (effect (damage state side eid :net 1 {:card card}))}]
   :abilities [{:cost [(->c :credit 2)]
                :label "Move to another server"
                :async true
                :effect (effect (continue-ability
                                  state side {:prompt (->msg-map :prompt_choose-a-server)
                                   :choices (server-list state)
                                   :msg (msg "move to " target)
                                   :effect (effect (let [c (move state side card
                                                              (conj (server->zone state target) :content))]
                                                  (unregister-events state side card)
                                                  (register-default-events state side c)))}
                                  card nil))}]})

(defcard "Giordano Memorial Field"
  {:events [{:event :successful-run
             :interactive (effect true)
             :async true
             :req (req this-server)
             :effect (effect
                      (let [credit-cost (* 2 (count (:scored runner)))]
                        (continue-ability
                          state side
                          (choose-one-helper
                            {:player :runner}
                            [{:option {:msg/type :choice_pay-credits
                                       :msg/credits credit-cost}
                              :req (req (can-pay? state :runner eid card nil (->c :credit credit-cost)))
                              :ability {:msg (str "force the runner to pay " credit-cost " [Credits]")
                                        :async true
                                        :effect (effect (wait-for [{:keys [msg]} (pay state :runner (make-eid state eid) card (->c :credit credit-cost))]
                                                          (system-msg state :runner msg)
                                                          (effect-completed state side eid)))}}
                             {:option (->msg-map :choice_end-the-run)
                              :ability {:msg "end the run"
                                        :async true
                                        :effect (effect (end-run state :corp eid card))}}])
                          card nil)))}]})

(defcard "Heinlein Grid"
  {:abilities [{:req (req this-server)
                :label "Force the Runner to lose all [Credits] from spending or losing a [Click]"
                :msg (msg "force the Runner to lose all " (:credit runner) " [Credits]")
                :once :per-run
                :async true
                :effect (effect (lose-credits state :runner eid :all))}]})

(defcard "Helheim Servers"
  {:abilities [{:label "All ice protecting this server has +2 strength until the end of the run"
                :msg "increase the strength of all ice protecting this server until the end of the run"
                :req (req this-server
                               run
                               (pos? (count (:hand corp))))
                :cost [(->c :trash-from-hand 1)]
                :effect (effect (register-lingering-effect
                                  state side card
                                  {:type :ice-strength
                                   :duration :end-of-run
                                   :req (req (protecting-same-server? card target))
                                   :value 2})
                                (update-all-ice state side))
                :keep-menu-open :while-cards-in-hand}]})

(defcard "Henry Phillips"
  (letfn [(hp-gain-credits [state side eid n]
            (if (pos? n)
              (wait-for (gain-credits state :corp (make-eid state eid) 2)
                        (hp-gain-credits state side eid (dec n)))
              (effect-completed state side eid)))]
    {:events [{:event :subroutines-broken
               :req (req this-server tagged)
               :msg (msg "gain " (* 2 (count (:broken-subs context))) " [Credits]")
               :async true
               :effect (effect (hp-gain-credits state :corp eid (count (:broken-subs context))))}]}))

(defcard "Hired Help"
  (let [prompt-to-trash-agenda-or-etr
        (choose-one-helper
          {:player :runner}
          [{:option "Trash 1 scored agenda"
            :ability {:async true
                      :effect (effect (if (seq (:scored runner))
                                        (continue-ability state :runner
                                                          {:prompt "Choose an Agenda to trash"
                                                           :async true
                                                           :choices {:max 1
                                                                     :card #(is-scored? state side %)}
                                                           :effect (effect (wait-for (trash state side (make-eid state eid) target {:unpreventable true :cause-card card :cause :forced-to-trash})
                                                                                  (system-msg state :runner (str "trashes " (:title target)
                                                                                                                 " as an additional cost to initiate a run"))
                                                                                  (effect-completed state side eid)))}
                                                          card nil)
                                        (do (system-msg state :runner (str "cannot pay the additional cost from " (:title card)))
                                            (end-run state side eid card))))}}
           {:option (->msg-map :choice_end-the-run)
            :ability {:async true
                      :effect (effect (system-msg state :runner (str "declines to pay the additional cost from " (:title card)))
                                      (end-run state side eid card))}}])]
    {:events [{:event :run
               :async true
               :req (req this-server
                              (empty? (filter #{:hq} (:successful-run runner-reg))))
               :effect (effect (continue-ability state :runner prompt-to-trash-agenda-or-etr card nil))}]}))

(defcard "Hokusai Grid"
  {:events [(assoc (do-net-damage 1)
                   :event :successful-run
                   :req (effect this-server))]})

(defcard "Hype Machine"
  {:rez-cost-bonus (effect (if-not (and (no-event? state side :agenda-scored)
                                     (no-event? state side :agenda-stolen))
                          -6
                          0))
   :abilities [{:label "Place 1 advancement counter on a card in this server"
                :async true
                :prompt (->msg-map :prompt_choose-a-card-in-this-server)
                :choices {:req (req (in-same-server? card target))}
                :msg (msg "place an advancement counter on " (card-str state target))
                :cost [(->c :trash-can)]
                :effect (effect (add-prop state side eid target :advance-counter 1 {:placed true}))}]})

(defcard "Increased Drop Rates"
  {:flags {:rd-reveal (effect true)}
   :poison true
   :on-access (choose-one-helper
                {:interactive true
                 :player :runner}
                [{:option {:msg/type :choice_take-tags
                           :msg/count 1}
                  :ability {:msg "force the Runner to take 1 tag"
                            :async true
                            :effect (effect (gain-tags state side eid 1 {:unpreventable true}))}}
                 {:option "The Corp removes 1 bad publicity"
                  :ability {:msg "remove 1 bad publicity"
                            :effect (effect (lose-bad-publicity state :corp 1))}}])})

(defcard "Intake"
  {:flags {:rd-reveal (effect true)}
   :on-access {:interactive (effect true)
               :trace {:req (req (not (in-discard? card)))
                       :base 4
                       :label "add an installed program or virtual resource to the Grip"
                       :successful
                       {:waiting-prompt true
                        :prompt "Choose a program or virtual resource"
                        :choices {:card #(and (installed? %)
                                              (or (program? %)
                                                  (and (resource? %)
                                                       (has-subtype? % "Virtual"))))}
                        :msg (msg "move " (:title target) " to the Grip")
                        :async true
                        :effect (effect (move state :runner target :hand)
                                     (effect-completed state side eid))}}}})

(defcard "Isaac Liberdade"
  (let [ability {:interactive (effect true)
                 :req (req (some #(and (ice? %)
                                       (zero? (get-counters % :advancement))
                                       (same-server? card %))
                                 (all-installed-corp state)))
                 :prompt (->msg-map :prompt_choose-a-piece-of-ice-protecting-this-server)
                 :waiting-prompt true
                 :choices {:req (req (ice? target)
                                          (zero? (get-counters target :advancement))
                                          (same-server? target card))}
                 :msg (msg "place 1 advancement counter on " (card-str state target))
                 :async true
                 :effect (effect (add-prop state side eid target :advance-counter 1 {:placed true}))}]
    {:static-abilities [{:type :ice-strength
                         :req (req (ice? target)
                                        (= (card->server state card) (card->server state target)))
                         :value (effect (if (pos? (get-counters target :advancement)) 2 0))}]
     :events [(mobile-sysop-event :corp-turn-ends ability)]}))

(defcard "Jinja City Grid"
  (letfn [(install-ice [ice ices grids server]
            (let [remaining (remove-once #(same-card? % ice) ices)]
              {:async true
               :effect (effect (if (msg-type? server :choice_none)
                              (continue-ability state side (choose-ice remaining grids) card nil)
                              (wait-for
                                (reveal state side (make-eid state eid) ice)
                                (system-msg state side (str "reveals that they drew " (:title ice)))
                                (wait-for (corp-install state side (make-eid state eid) ice server {:cost-bonus -4
                                                                               :msg-keys {:install-source card
                                                                                          :known true
                                                                                          :display-origin true}})
                                          (remove-from-currently-drawing state side ice)
                                          (continue-ability
                                            state side
                                            (when-not (= 1 (count ices))
                                              (choose-ice remaining grids))
                                            card nil)))))}))
          (choose-grid [ice ices grids]
            (if (= 1 (count grids))
              (install-ice ice ices grids (-> (first grids) :zone second zone->name))
              {:async true
               :prompt (str "Choose a server to install " (:title ice))
               :choices (conj (mapv #(-> % :zone second zone->name) grids) (->msg-map :choice_none))
               :effect (effect (continue-ability state side (install-ice ice ices grids target) card nil))}))
          (choose-ice [ices grids]
            (when (seq ices)
              {:async true
               :prompt "Choose an ice to reveal and install"
               :choices (conj (mapv :title ices) (->msg-map :choice_none))
               :effect
               (effect (continue-ability
                         state side (when-not (msg-type? target :choice_none)
                           (choose-grid (some #(when (= target (:title %)) %) ices) ices grids))
                         card nil))}))]
    {:events [{:event :corp-draw
               ;; This prevents multiple Jinja from showing the "choose a server to install into" sequence
               :once :per-turn
               :once-key :jinja-city-grid-draw
               :async true
               :waiting-prompt true
               :req (req (not (find-cid (:cid card) (flatten (vals (get-in @state [:trash :trash-list]))))))
               :effect (effect (cond
                              ;; if ice were drawn, do the full routine
                              (some ice? corp-currently-drawing)
                              (let [ices (filter #(and (ice? %)
                                                       (get-card state %))
                                                 corp-currently-drawing)
                                    grids (filterv #(= (:title card) (:title %))
                                                   (all-active-installed state :corp))]
                                (continue-ability
                                  state side
                                  (when (not-empty ices)
                                    (choose-ice ices grids))
                                  card nil))
                              ;; else show a fake prompt so the runner can't infer that ice weren't drawn
                              :else
                              (continue-ability
                                state :corp
                                {:prompt "You did not draw any ice"
                                 :choices [(->msg-map :choice_carry-on)]
                                 :prompt-type :bogus}
                                card nil)))}
              {:event :post-corp-draw
               :effect (effect (swap! state dissoc-in [:per-turn :jinja-city-grid-draw]))}]}))

(defcard "K. P. Lynn"
  {:events [(choose-one-helper
              {:event :pass-all-ice
               :req (req this-server)
               :player :runner}
              [{:option {:msg/type :choice_take-tags
                         :msg/count 1}
                :ability {:msg "force the Runner to take 1 tag"
                          :async true
                          :effect (effect (gain-tags state :runner eid 1))}}
               {:option (->msg-map :choice_end-the-run)
                :ability {:msg "end the run"
                          :async true
                          :effect (effect (end-run state side eid card))}}])]})

(defcard "Keegan Lane"
  {:abilities [{:req (req this-server
                               (some? (first (filter program? (all-active-installed state :runner)))))
                :prompt (->msg-map :prompt_choose-a-program-to-trash)
                :label "Trash a program"
                :msg (msg "trash " (:title target))
                :choices {:card #(and (installed? %)
                                      (program? %))}
                :cost [(->c :tag 1) (->c :trash-can)]
                :async true
                :effect (effect (trash state side eid target {:cause-card card}))}]})

(defcard "Khondi Plaza"
  {:x-fn (effect (count (get-remotes state)))
   :recurring (get-x-fn)
   :interactions {:pay-credits {:req (req (= :rez (:source-type eid))
                                               (ice? target)
                                               (same-server? card target))
                                :type :recurring}}})

(defcard "La Costa Grid"
  (let [ability {:prompt (msg "Choose a card in " (zone->name (second (get-zone card))))
                 :label "Place 1 advancement counter (start of turn)"
                 :interactive (effect true)
                 :msg (msg-with-cost
                        {:effect/type :place-n-advancement-counters
                         :effect/count 1
                         :effect/card-str target})
                 :choices {:req (req (installed? target)
                                  (in-same-server? card target))}
                 :async true
                 :effect (effect (add-prop state side eid target :advance-counter 1 {:placed true}))}]
    {:legal-zones (effect (remove #{"HQ" "R&D" "Archives"} targets))
     :derezzed-events [corp-rez-toast]
     :flags {:corp-phase-12 (effect true)}
     :events [(assoc ability :event :corp-turn-begins)]
     :abilities [ability]}))

(defcard "Letheia Nisei"
  {:events [{:event :approach-server
             :interactive (effect true)
             :psi {:req (req this-server)
                   :once :per-run
                   :not-equal
                   {:optional
                    {:waiting-prompt true
                     :prompt (msg "Trash " (:title card) " to force the Runner to approach the outermost piece of ice?")
                     :autoresolve (get-autoresolve :auto-fire)
                     :yes-ability
                     {:async true
                      :msg "force the Runner to approach the outermost piece of ice"
                      :effect (effect (wait-for (trash state side (make-eid state eid) card {:unpreventable true :cause-card card})
                                             (redirect-run state side (zone->name (second (get-zone card))) :approach-ice)
                                             (continue-ability state :runner (offer-jack-out) card nil)))}}}}}]
   :abilities [(set-autoresolve :auto-fire "Letheia Nisei")]})

(defcard "Mahkota Langit Grid"
  {:recurring 2
   :interactions {:pay-credits {:req (req (= :rez (:source-type eid))
                                               (or (ice? target) (asset? target))
                                               (same-server? card target))
                                :type :recurring}}
   :static-abilities [{:type :trash-cost
                       :req (req (installed? target)
                                      (asset? target)
                                      (same-server? card target))
                       :value 2}]
   :on-trash  {:req (req (= :runner side)
                              (:run @state))
               :effect (effect
                         (register-lingering-effect
                           state side card
                           {:type :trash-cost
                            :duration :end-of-run
                            :req (req run
                                        (or (= (:previous-zone card)
                                               (:zone target))
                                            (= (central->zone (:zone target))
                                               (butlast (:previous-zone card))))
                                        (asset? target))
                            :value 2}))}})

(defcard "Malapert Data Vault"
  {:events [{:event :agenda-scored
             :interactive (effect true)
             :optional
             {:prompt "Search R&D for non-agenda card?"
              :req (req (= (:previous-zone (:card context)) (get-zone card)))
              :yes-ability {:prompt (->msg-map :prompt_choose-a-card)
                            :choices (effect (cancellable (filter #(not (agenda? %)) (:deck corp))
                                                       :sorted))
                            :msg (msg "reveal " (:title target) " from R&D and add it to HQ")
                            :async true
                            :cancel shuffle-my-deck!
                            :effect (effect (wait-for
                                           (reveal state side (make-eid state eid) target)
                                           (shuffle! state side :deck)
                                           (move state side target :hand)
                                           (effect-completed state side eid)))}}}]})

(defcard "Manegarm Skunkworks"
  (letfn [(pay-or-end-run [cost]
            {:async true
             :effect (effect (if (can-pay? state :runner eid card nil [cost])
                               (wait-for [{:keys [msg]} (pay state side (make-eid state eid) card cost)]
                                         (system-msg state side msg)
                                         (effect-completed state :runner eid))
                               (do (system-msg state :corp (str "uses " (:title card) " to end the run"))
                                   (end-run state :corp eid card))))})]
    {:events [(choose-one-helper
                {:event :approach-server
                 :interactive true
                 :player :runner
                 :req (req this-server)}
                [{:option "Spend [Click][Click]"
                  :req (req (can-pay? state :runner eid card nil [(->c :click 2)]))
                  :ability (pay-or-end-run (->c :click 2))}
                 {:option {:msg/type :choice_pay-credits
                           :msg/credits 5}
                  :req (req (can-pay? state :runner eid card nil [(->c :credit 5)]))
                  :ability (pay-or-end-run (->c :credit 5))}
                 {:option (->msg-map :choice_end-the-run)
                  :ability {:msg "end the run"
                            :async true
                            :effect (effect (end-run state :corp eid card))}}])]}))

(defcard "Manta Grid"
  {:events [{:event :run-ends
             :msg "gain a [Click] next turn"
             :req (req (:successful target)
                            (= (target-server target) (second (get-zone card)))
                            (or (< (:credit runner) 6) (zero? (:click runner))))
             :effect (effect (swap! state update-in [:corp :extra-click-temp] (fnil inc 0)))}]})

(defcard "Marcus Batty"
  {:abilities [{:label "Start a Psi game to resolve a subroutine"
                :cost [(->c :trash-can)]
                :psi {:req (req this-server)
                      :not-equal
                      {:prompt (->msg-map :prompt_choose-a-piece-of-ice)
                       :choices {:card #(and (ice? %)
                                             (rezzed? %))
                                 :all true}
                       :async true
                       :effect (effect
                                 (continue-ability
                                   state side (let [ice target]
                                     {:prompt "Choose a subroutine"
                                      :choices (effect (unbroken-subroutines-choice ice))
                                      :msg (msg "resolve the subroutine (\"[subroutine] "
                                                target "\") from " (:title ice))
                                      :async true
                                      :effect (effect (let [sub (first (filter #(= target (make-label (:sub-effect %))) (:subroutines ice)))]
                                                     (resolve-subroutine! state side eid ice (assoc sub :external-trigger true))))})
                                   card nil))}}}]})

(defcard "Mason Bellamy"
  {:events [{:event :end-of-encounter
             :req (req this-server
                            (seq (filter :broken (:subroutines (:ice context)))))
             :msg "force the Runner to lose [Click]"
             :effect (effect (lose-clicks state :runner 1))}]})

(defcard "Mavirus"
  (let [resolve-purge {:msg (msg "purge virus counters")
                       :async true
                       :effect (effect (wait-for
                                      (purge state side (make-eid state eid))
                                      (if (rezzed? card)
                                        (do
                                          (system-msg state side (str "uses " (:title card) " to do 1 net damage"))
                                          (damage state side eid :net 1 {:card card}))
                                        (effect-completed state side eid))))}]
    {:flags {:rd-reveal (effect true)}
     :poison true
     :on-access {:async true
                 :effect (effect (continue-ability
                                state side
                                (if (can-smart-purge? state)
                                  resolve-purge
                                  {:optional
                                   {:waiting-prompt true
                                    :prompt (->msg-map :prompt_purge-virus-counters)
                                    :yes-ability resolve-purge
                                    :no-ability {:async true
                                                 :effect (effect (system-msg state :corp (str "declines to use " (:title card)))
                                                              (if (rezzed? card)
                                                                (do
                                                                  (system-msg state side (str "uses " (:title card) " to do 1 net damage"))
                                                                  (damage state side eid :net 1 {:card card}))
                                                                (effect-completed state side eid)))}}})
                                card nil))}
     :abilities [{:label "Purge virus counters"
                  :msg "purge virus counters"
                  :cost [(->c :trash-can)]
                  :async true
                  :effect (effect (purge state side eid))}]}))

(defcard "Mercia B4LL4RD"
  {:events [{:event :corp-action-phase-ends
             :req (req (seq (:hand corp)))
             :prompt "Install an ice, paying 1 [Credits] less"
             :waiting-prompt true
             :choices {:card (every-pred ice? in-hand?)}
             :async true
             :effect (effect (wait-for
                               [moved-card (corp-install state side (make-eid state eid) target nil {:cost-bonus -1
                                                                                :msg-keys {:install-source card}})]
                               (update-hand-size state :corp)
                               (if moved-card
                                 (let [target-server (-> moved-card :zone second)
                                       target-zone [:servers target-server :content]
                                       target-name (zone->name target-server)]
                                   (if-not (same-server? moved-card card)
                                     (continue-ability
                                       state side
                                       {:msg (msg "move itself to " target-name)
                                        :effect (effect (unregister-events state side card)
                                                        (let [c (move state side card target-zone)]
                                                          (register-default-events state side c)))}
                                       card nil)
                                     (effect-completed state side eid)))
                                 (effect-completed state side eid))))}]})

(defcard "Midori"
  {:events [{:event :approach-ice
             :change-in-game-state {:req (req (seq (:hand corp)))}
             :optional
             {:req (req this-server)
              :once :per-run
              :prompt "Swap the piece of ice being approached with a piece of ice from HQ?"
              :yes-ability
              {:async true
               :prompt (->msg-map :prompt_choose-a-piece-of-ice)
               :choices {:card #(and (ice? %)
                                     (in-hand? %))}
               :msg (msg "swap " (card-str state current-ice)
                         " with a piece of ice from HQ")
               :effect (effect (wait-for (swap-cards-async state :corp (make-eid state eid) current-ice target)
                                      (continue-ability state :runner
                                                        (offer-jack-out)
                                                        card nil)))}}}]})

(defcard "Midway Station Grid"
  {:static-abilities [{:type :break-sub-additional-cost
                       :req (req ; The card is an icebreaker
                                      (has-subtype? (:card context) "Icebreaker")
                                      ; and is using a break ability
                                      (contains? (:ability context) :break)
                                      (pos? (count (:broken-subs (:ability context))))
                                      ; during a run on this server
                                      this-server)
                       :value (->c :credit 1)}]})

(defcard "Mitra Aman"
  {:events [{:event :approach-ice
             :skippable true
             :interactive (effect true)
             :optional {:req (req this-server)
                        :prompt "Trash Mitra Aman to gain 3 [Credits]?"
                        :waiting-prompt true
                        :yes-ability {:cost [(->c :trash-can 1)]
                                      :msg "gain 3 [Credits]"
                                      :async true
                                      :effect (effect (wait-for
                                                     (gain-credits state side (make-eid state eid) 3)
                                                     (continue-ability
                                                       state side
                                                       {:async true
                                                        :show-discard true
                                                        :prompt "Swap the approached ice with another ice?"
                                                        :choices {:card #(and (ice? %)
                                                                              (or (in-hand? %)
                                                                                  (in-discard? %)))}
                                                        :msg {:public (msg "swap " (card-str state (get-current-ice state)) " with " (card-str state target))
                                                              :corp (msg "swap " (card-str state (get-current-ice state) {:maybe-visible true}) " with " (card-str state target {:maybe-visible true}))}
                                                        :effect (effect
                                                                  (let [approached-ice (get-current-ice state)]
                                                                    (swap-cards-async state side eid approached-ice target)))}
                                                       card nil)))}}}]})

(defcard "Mr. Hendrik"
  (installed-access-trigger
    2
    {:async true
     ;; Adding a msg to print the ability's cost
     :msg "force the Runner to suffer a core damage or lose all remaining [Click]"
     :effect
     (effect (continue-ability state side
                               (choose-one-helper
                                 {:player :runner}
                                 [{:option {:msg/type :choice_suffer-core-damage
                                            :msg/count 1}
                                   :ability {:msg "do 1 core damage"
                                             :async true
                                             :effect (effect (damage state :corp eid :brain 1 {:card card}))}}
                                  {:option "Lose all remaining [Click]"
                                   :req (req (pos? (:click runner)))
                                   :ability {:msg "force the Runner to lose all remaining [Click]"
                                             :effect (effect (lose-clicks state :runner (:click runner)))}}])
                               card nil))}))

(defcard "Mumbad City Grid"
  {:events [{:event :pass-ice
             :req (req this-server (<= 2 (count run-ices)))
             :async true
             :effect
             (effect
               (continue-ability
                 state side (let [passed-ice (:ice context)]
                   {:prompt (msg "Choose a piece of ice to swap with " (:title target))
                    :choices {:req (req (installed? target)
                                             (ice? target)
                                             (= (target-server run) (second (get-zone target)))
                                             (not (same-card? target passed-ice)))}
                    :effect (effect (swap-ice state side target passed-ice))})
                 card nil))}]})

(defcard "Mumbad Virtual Tour"
  {:flags {:must-trash (effect (when installed true))}})

(defcard "Mwanza City Grid"
  ;; note - the 'unboost' and 'gain-creds' fns need to be tied to the access-boost fns,
  ;; otherwise we hit some edge cases where mwanza is trashed during access,
  ;; but another access is forced or credits are paid twice with something like
  ;; ganked into shiro or ganked into kitsune -nbkelly, 2022
  (let [mwanza-gain-creds
        {:event :end-breach-server
         :duration :end-of-run
         :silent (effect true)
         :async true
         :unregister-once-resolved true
         :effect (effect (if-let [accessed-cards (reduce + (vals (:cards-accessed target)))]
                        (do (system-msg state :corp
                                        (str "gains " (* 2 accessed-cards)
                                             " [Credits] from "(:title card)))
                            (gain-credits state :corp eid (* 2 accessed-cards)))
                        (effect-completed state side eid)))}
        unboost-access (fn [bonus-server]
                         {:event :end-breach-server
                          :duration :end-of-run
                          :req (req (= (:from-server target) bonus-server))
                          :unregister-once-resolved true
                          :effect (effect (access-bonus state :runner bonus-server -3))})
        boost-access-when-trashed (fn [bonus-server]
                                    {:event :breach-server
                                     :duration :end-of-run
                                     :req (req (= (:server context) bonus-server))
                                     :msg "force the runner to access 3 additional cards"
                                     :effect (effect (access-bonus state :runner bonus-server 3)
                                                  (register-events
                                                   state side
                                                   card
                                                   [mwanza-gain-creds
                                                    (unboost-access bonus-server)]))})
        boost-access-by-3 {:event :breach-server
                           :req (req (= (:server context) (second (get-zone card))))
                           :msg "force the Runner to access 3 additional cards"
                           :effect (effect (let [bonus-server (-> card :zone second)]
                                          (access-bonus state :runner bonus-server 3)
                                          (register-events
                                           state side
                                           card
                                           [mwanza-gain-creds
                                            (unboost-access bonus-server)])))}]
    {:install-req (effect (filter #{"HQ" "R&D"} targets))
     :events [boost-access-by-3]
     ;; if there is a run, mark mwanza effects to remain active until the run
     :on-trash  {:req (req (= :runner side)
                                (:run @state))
                 :effect (effect
                          (let [bonus-server (second (:previous-zone card))]
                            (register-events
                             state side
                             card
                             [(boost-access-when-trashed bonus-server)])))}}))

(defcard "Nanisivik Grid"
  {:events [{:event :approach-server
             :interactive (effect true)
             :prompt "Choose a facedown piece of ice in Archives"
             :waiting-prompt true
             :req (req this-server
                            ;; not filtering ice only so that we don't reveal valuable information
                            (seq (filter #(not (:seen %)) (:discard corp))))
             :show-discard true
             :choices {:card #(and (ice? %)
                                   (in-discard? %)
                                   (not (:seen %)))}
             :async true
             :msg (msg "reveal " (:title target) " from Archives")
             :effect
             (effect (wait-for (reveal state side (make-eid state eid) target)
                            (update! state side (assoc target :seen true))
                            (continue-ability
                              state side
                              (let [ice (get-card state target)]
                                {:async true
                                 :prompt (->msg-map :prompt_choose-a-subroutine-to-resolve)
                                 :choices (effect (unbroken-subroutines-choice ice))
                                 :msg (msg "resolve the subroutine (\"[subroutine] " target "\") from " (card-str state ice))
                                 :effect (effect (let [sub (first (filter #(= target (make-label (:sub-effect %))) (:subroutines ice)))]
                                                (continue-ability state side (:sub-effect sub) ice nil)))})
                              card nil)))}]})

(defcard "Navi Mumbai City Grid"
  {:static-abilities [{:type :prevent-paid-ability
                       :req (req (let [target-card (first targets)]
                                   (and run
                                        (= (:side target-card) "Runner")
                                        (= (target-server run) (second (get-zone card)))
                                        (not (has-subtype? target-card "Icebreaker")))))
                       :value true}]})

(defcard "NeoTokyo Grid"
  (let [only-ev
        (fn [state side ev no-ev card]
          (and (first-event? state side ev #(in-same-server? card (:card (first %))))
               (no-event? state side no-ev #(in-same-server? card (:card (first %))))))
        ng {:req (req (in-same-server? card (:card context))
                           (or (only-ev state side :advance :advancement-placed card)
                               (only-ev state side :advancement-placed :advance card)))
            :msg "gain 1 [Credits]"
            :async true
            :effect (effect (gain-credits state side eid 1))}]
    {:events [(assoc ng :event :advance)
              (assoc ng :event :advancement-placed)]}))

(defcard "Nihongai Grid"
  {:events [{:event :successful-run
             :interactive (effect true)
             :skippable true
             :optional
             {:req (req this-server
                             (or (< (total-available-credits state :runner eid card) 6)
                                 (< (count (:hand runner)) 2))
                             (not-empty (:hand corp))
                             (pos? (count (take 5 (:deck corp)))))
              :prompt {:msg/type :prompt_look-at-the-top-cards-of-rd
                       :msg/count 5}
              :yes-ability
              {:async true
               :msg "look at the top 5 cards of R&D"
               :effect
               (effect
                 (continue-ability
                   state side {:async true
                    :prompt "Choose a card in R&D"
                    :choices (take 5 (:deck corp))
                    :effect (effect
                              (continue-ability
                                state side (when-let [rdc target]
                                  {:prompt (->msg-map :prompt_choose-a-card-in-hq)
                                   :choices {:card in-hand?}
                                   :msg "swap a card from the top 5 cards of R&D with a card in HQ"
                                   :effect (effect (move state side rdc :hand)
                                                (move state side target :deck {:index (:index rdc)}))})
                                card nil))}
                   card nil))}}}]})

(defcard "Oaktown Grid"
  {:static-abilities [{:type :trash-cost
                       :req (req (in-same-server? card target))
                       :value 3}]})

(defcard "Oberth Protocol"
  {:additional-cost [(->c :forfeit)]
   :events [{:event :advance
             :req (req (same-server? card (:card context))
                            (= 1 (count (filter #(= (second (get-zone (:card %))) (second (get-zone card)))
                                                (map first (turn-events state side :advance))))))
             :msg (msg "place 1 additional advancement counter on " (card-str state (:card context)))
             :async true
             :effect (effect (add-prop state :corp eid (:card context) :advance-counter 1 {:placed true}))}]})

(defcard "Off the Grid"
  {:install-req (effect (remove #{"HQ" "R&D" "Archives"} targets))
   :static-abilities [{:type :cannot-run-on-server
                       :req (req (rezzed? card))
                       :value (effect [(second (get-zone card))])}]
   :events [{:event :successful-run
             :req (req (= :hq (target-server context)))
             :async true
             :msg "trash itself"
             :effect (effect (trash state :corp eid card {:cause-card card}))}]})

(defcard "Old Hollywood Grid"
  {:on-trash
   {:req (req (= :runner side)
                   (:run @state))
    :effect (effect (register-lingering-effect
                      state side card
                      {:type :cannot-steal
                       :duration :end-of-run
                       :req (req (not-any? #(= (:title target) (:title %))
                                                (:scored runner))
                                      (or (= (get-zone target)
                                             (:previous-zone card))
                                          (= (central->zone (get-zone target))
                                             (butlast (:previous-zone card)))))
                       :value true}))}
   :static-abilities [{:type :cannot-steal
                       :duration :end-of-run
                       :req (req (not-any? #(= (:title target) (:title %))
                                                (:scored runner))
                                      (or (in-same-server? card target)
                                          (from-same-server? card target)))
                       :value true}]})

(defcard "Overseer Matrix"
  (let [ability {:event :runner-trash
                 :once-per-instance true
                 :interactive (effect true)
                 :req (req (some #(and (corp? (:card %))
                                       (or (in-same-server? card (:card %))
                                           (from-same-server? card (:card %))))
                                 targets))
                 :waiting-prompt true
                 :prompt (->msg-map :prompt_how-many-credits-do-you-want-to-pay)
                 :choices {:number (effect (min (->> targets
                                                  (filter #(or (in-same-server? card (:card %))
                                                               (from-same-server? card (:card %))
                                                               (in-same-server? (assoc card :zone (:previous-zone card)) (:card %))))
                                                  count)
                                             (total-available-credits state :corp eid card)))}
                 :async true
                 :effect
                 (effect
                   (continue-ability
                     state side (let [n target]
                       (assoc (give-tags n) :cost [(->c :credit n)]))
                     card nil))}]
    {:on-trash {:silent (effect true)
                :req (req (= :runner side))
                :effect (effect (when run
                               (register-events
                                 state side card
                                 [(assoc ability :duration :end-of-run)])))}
     :events [ability]}))

(defcard "Panic Button"
  {:install-req (effect (filter #{"HQ"} targets))
   :abilities [(draw-abi 1 nil {:cost [(->c :credit 1)]
                                :keep-menu-open :while-credits-left
                                :req (req run (= (target-server run) :hq))})]})

(defcard "Perfect Recall"
  (let [ab {:req (req run)
            :choices {:req (req (corp? target)
                                     (in-hand? target))}
            :label "Reveal a card and prevent it being trashed or stolen this run"
            :msg (msg "reveal " (:title target) "from HQ and prevent the runner from stealing or trashing any copies of it this run")
            :async true
            :waiting-prompt true
            :effect (effect
                      (wait-for
                        (reveal state side (make-eid state eid) target)
                        (let [revealed-card target]
                          (register-lingering-effect
                            state side card
                            {:type :cannot-steal
                             :req (req (= (:title target) (:title revealed-card)))
                             :value true
                             :duration :end-of-run})
                          (register-lingering-effect
                            state side card
                            {:type :cannot-be-trashed
                             :req (req (= (:title target) (:title revealed-card))
                                            (= :runner side))
                             :value true
                             :duration :end-of-run}))
                        (effect-completed state side eid)))}]
    {:events (mapv
               #(merge {:async true :effect (effect (add-counter state side eid card :power 1))} %)
               [{:event :agenda-stolen
                 :req (req (= (:previous-zone (:card context)) (get-zone card)))}
                {:event :agenda-scored
                 :req (req (= (:previous-zone (:card context)) (get-zone card)))}])
     :on-rez {:silent (effect true)
              :async true
              :effect (effect (add-counter state side eid card :power 1))}
     :abilities [(assoc ab :cost [(->c :power 1)])]}))

(defcard "Port Anson Grid"
  {:on-rez {:msg "prevent the Runner from jacking out unless they trash an installed program"}
   :static-abilities [{:type :jack-out-additional-cost
                       :duration :end-of-run
                       :req (req this-server)
                       :value [(->c :program 1)]}]
   :events [{:event :run
             :req (req this-server)
             :msg "prevent the Runner from jacking out unless they trash an installed program"}]})

(defcard "Prisec"
  (installed-access-trigger
    2
    {:waiting-prompt true
     :msg "do 1 meat damage and give the Runner 1 tag"
     :async true
     :effect (effect (wait-for (damage state side (make-eid state eid) :meat 1 {:card card})
                            (gain-tags state :corp eid 1)))}))

(defcard "Product Placement"
  {:flags {:rd-reveal (effect true)}
   :on-access {:req (req (not (in-discard? card)))
               :msg "gain 2 [Credits]"
               :async true
               :effect (effect (gain-credits state :corp eid 2))}})

(defcard "Red Herrings"
  {:on-trash
   {:req (req (= :runner side)
                   (:run @state))
    :effect (effect (register-lingering-effect
                      state side card
                      {:type :steal-additional-cost
                       :duration :end-of-run
                       :req (req (or (= (get-zone target) (:previous-zone card))
                                     (= (central->zone (get-zone target))
                                        (butlast (:previous-zone card)))))
                       :value (effect (->c :credit 5))}))}
   :static-abilities [{:type :steal-additional-cost
                       :req (req (or (in-same-server? card target)
                                     (from-same-server? card target)))
                       :value (effect (->c :credit 5))}]})

(defcard "Reduced Service"
  {:static-abilities [{:type :run-additional-cost
                       :req (req (= (:server (second targets)) (unknown->kw (get-zone card))))
                       :value (effect (repeat (get-counters card :power) [(->c :credit 2)]))}]
   :events [{:event :successful-run
             :req (req (pos? (get-counters card :power))
                            (is-central? (:server context)))
             :msg "remove 1 hosted power counter"
             :async true
             :effect (effect (add-counter state side eid card :power -1 nil))}]
   :on-rez {:waiting-prompt true
            :prompt (->msg-map :prompt_how-many-credits-do-you-want-to-pay)
            :choices (effect (map str (range (inc (min 4 (get-in @state [:corp :credit]))))))
            :async true
            :effect (effect (let [spent (str->int target)]
                           (wait-for (add-counter state :corp (make-eid state eid) card :power spent nil)
                                     (system-msg state :corp (str "uses " (:title card) " to place "
                                                                  (quantify spent "power counter")
                                                                  " on itself"))
                                     (lose-credits state :corp eid spent))))}})

(defcard "Research Station"
  {:install-req (effect (filter #{"HQ"} targets))
   :static-abilities [(corp-hand-size+ 2)]})

(defcard "Ruhr Valley"
  {:static-abilities [{:type :run-additional-cost
                       :req (req (= (:server (second targets)) (unknown->kw (get-zone card))))
                       :value [(->c :click 1)]}]})

(defcard "Rutherford Grid"
  {:static-abilities [{:type :trace-base-strength
                       :req (req this-server)
                       :value 2}]})

(defcard "Ryon Knight"
  {:abilities [{:label "Do 1 core damage"
                :req (req this-server (zero? (:click runner)))
                :cost [(->c :trash-can)]
                :msg "do 1 core damage"
                :async true
                :effect (effect (damage state side eid :brain 1 {:card card}))}]})

(defcard "SanSan City Grid"
  {:static-abilities [{:type :advancement-requirement
                       :req (req (in-same-server? card target))
                       :value -1}]})

(defcard "Satellite Grid"
  {:on-rez {:effect (effect (doseq [c (:ices (card->server state card))]
                           (set-prop state side c :extra-advance-counter 1))
                         (update-all-ice state side))}
   :events [{:event :corp-install
             :req (req (ice? (:card context))
                            (protecting-same-server? card (:card context)))
             :effect (effect (set-prop state side (:card context) :extra-advance-counter 1))}]
   :leave-play (effect (doseq [c (:ices (card->server state card))]
                      (update! state side (dissoc c :extra-advance-counter)))
                    (update-all-ice state side))})

(defcard "Self-destruct"
  {:install-req (effect (remove #{"HQ" "R&D" "Archives"} targets))
   :abilities [{:async true
                :req (req this-server)
                :cost [(->c :trash-can)]
                :label "Trace X - Do 3 net damage"
                :effect (effect (let [serv (card->server state card)
                                   cards (concat (:ices serv) (:content serv))]
                               (wait-for (trash-cards state side (make-eid state eid) cards {:cause-card card})
                                         (continue-ability
                                           state side
                                           {:trace
                                            {:base (count cards)
                                             :successful
                                             {:async true
                                              :msg "do 3 net damage"
                                              :effect (effect (damage state side eid :net 3 {:card card}))}}}
                                           card nil))))}]})

(defcard "Shackleton Grid"
  (let [ev {:optional
            {:prompt {:msg/type :prompt_do-meat-damage
                      :msg/count 4}
             :waiting-prompt true
             :once :per-turn
             :req (req run this-server
                            (or (not (:card target))
                                (runner? (:card target))))
             :yes-ability {:async true
                           :msg "do 4 meat damage"
                           :effect (effect (damage state side eid :meat 4))}}}]
    {:events [(merge ev {:event :bad-publicity-spent})
              (merge ev {:event :spent-credits-from-card})]}))

(defcard "Shell Corporation"
  {:abilities
   [{:action true
     :cost [(->c :click 1)]
     :msg "place 3 [Credits]"
     :once :per-turn
     :async true
     :effect (effect (add-counter state side eid card :credit 3 nil))}
    (take-all-credits-ability {:cost [(->c :click 1)]
                               :action true
                               :once :per-turn})]})

(defcard "Signal Jamming"
  {:abilities [{:label "Cards cannot be installed until the end of the run"
                :msg "prevent cards being installed until the end of the run"
                :req (req this-server run)
                :cost [(->c :trash-can)]
                :effect (effect (register-run-flag! state side card :corp-lock-install (constantly true))
                                (register-run-flag! state side card :runner-lock-install (constantly true))
                                (toast state :runner "Cannot install until the end of the run")
                                (toast state :corp "Cannot install until the end of the run"))}]})

(defcard "Simone Diego"
  {:recurring 2
   :interactions {:pay-credits {:req (req (let [ab-target (:card (get-ability-targets eid))]
                                            (and (same-server? card ab-target)
                                                 (or (= :advance (:source-type eid))
                                                     (is-basic-advance-action? eid)))))
                                :type :recurring}}})

(defcard "Strongbox"
  {:on-trash
   {:req (req (= :runner side)
                   (:run @state))
    :effect (effect (register-lingering-effect
                      state side card
                      {:type :steal-additional-cost
                       :duration :end-of-run
                       :req (req (or (= (get-zone target) (:previous-zone card))
                                     (= (central->zone (get-zone target))
                                        (butlast (:previous-zone card)))))
                       :value (effect (->c :click 1))}))}
   :static-abilities [{:type :steal-additional-cost
                       :req (req (or (in-same-server? card target)
                                     (from-same-server? card target)))
                       :value (effect (->c :click 1))}]})

(defcard "Surat City Grid"
  {:events [{:event :rez
             :interactive (effect true)
             :optional
             {:req (req (let [target (:card context)]
                          (and (same-server? card target)
                               (not (same-card? target card))
                               (some #(and (not (rezzed? %))
                                           (not (agenda? %))
                                           (corp? %)
                                           (can-pay-to-rez? state side (assoc eid :source card) % {:cost-bonus -2}))
                                     (all-installed state :corp)))))
              :prompt "Rez another card paying 2 [Credits] less?"
              :yes-ability {:prompt "Choose a card to rez"
                            :choices {:req (req (not (rezzed? target))
                                                     (not (agenda? target))
                                                     (corp? target)
                                                     (installed? target)
                                                     (can-pay-to-rez? state side (assoc eid :source card) target {:cost-bonus -2}))}
                            :async true
                            :effect (effect (rez state side eid target {:cost-bonus -2}))}}}]})

(defcard "Tempus"
  {:flags {:rd-reveal (effect true)}
   :on-access {:interactive (effect true)
               :trace {:req (req (not (in-discard? card)))
                       :base 3
                       :successful
                       (choose-one-helper
                         {:player :runner}
                         [{:option "Lose [Click][Click]"
                           :req (req (<= 2 (:click runner)))
                           :ability {:msg "force the Runner to lose [Click][Click]"
                                     :effect (effect (lose-clicks state :runner 2))}}
                          {:option {:msg/type :choice_suffer-core-damage
                                    :msg/count 1}
                           :ability {:msg "force the Runner to suffer 1 core damage"
                                     :async true
                                     :effect (effect (damage state side eid :brain 1 {:card card}))}}])}}})

(defcard "The Holo Man"
  (let [is-boosted-fn?
        (fn [state side]
          (no-event? state side :corp-install #(= [:hand] (:previous-zone (:card (first %))))))
        abi
        {:action true
         :cost [(->c :click) (->c :credit 4)]
         :label "Place advancement counters on a card in or protecting this server"
         :once :per-turn
         :choices {:req (req (same-server? card target))}
         :msg {:public (msg "place " (if (is-boosted-fn? state side) 3 2) " advancement counters on "
                            (card-str state target))
               :corp (msg "place " (if (is-boosted-fn? state side) 3 2) " advancement counters on "
                          (card-str state target {:maybe-visible true}))}
         :async true
         :effect
         (effect (let [n (if (is-boosted-fn? state side) 3 2)]
                (add-prop state side eid target :advance-counter n {:placed true})))}]
    {:abilities [abi]
     :events [(mobile-sysop-event :corp-turn-begins)]}))

(defcard "The Red Room"
  {:legal-zones (effect (filter #{"R&D" "HQ" "Archives"} targets))
   :events [{:event :agenda-stolen
             :async true
             :effect (effect (add-counter state side eid card :power 1))
             :req (req (first-event? state side :agenda-stolen)
                            (no-event? state side :agenda-scored))}
            {:event :agenda-scored
             :async true
             :effect (effect (add-counter state side eid card :power 1))
             :req (req (first-event? state side :agenda-scored)
                            (no-event? state side :agenda-stolen))}]
   :abilities [{:cost [(->c :power 1)]
                :req (req run (not this-server))
                :async true
                :effect (effect (end-run state side eid card))
                :msg "End the run"}]})

(defcard "The Twins"
  {:events [{:event :pass-ice
             :optional
             {:req (req this-server
                             (rezzed? (:ice context))
                             (seq (filter #(same-card? :title % (:ice context)) (:hand corp))))
              :prompt (msg "Force the runner to encounter "
                           (:title current-ice) " again?")
              :yes-ability
              {:async true
               :prompt (msg "Choose a copy of " (:title current-ice) " in HQ")
               :choices {:req (req (in-hand? target)
                                        (ice? target)
                                        (same-card? :title current-ice target))}
               :msg (msg "reveal a copy of " (:title target) " from HQ, trash it and force the Runner to encounter it again")
               :effect (effect (wait-for
                              (reveal state side (make-eid state eid) target)
                              (wait-for (trash state side (make-eid state eid) (assoc target :seen true) {:cause-card card})
                                        (force-ice-encounter state side eid current-ice))))}}}]})

(defcard "Tori Hanzō"
  {:prevention [{:prevents :damage
                 :type :event
                 :max-uses 1
                 :prompt "Pay 2 [Credits] to do 1 core damage instead?"
                 :ability {:cost [(->c :credit 2)]
                           :msg "instead do 1 core damage"
                           :req (req (= :net (:type context))
                                          (= :corp (:source-player context))
                                          (first-run-event? state side :pre-damage-flag #(= :net (:type (first %))))
                                          (pos? (:remaining context)))
                           :effect (effect (swap! state update-in [:prevent :damage] merge {:type :brain :prevented 0 :count 1 :remaining 1 :source-card card}))}}]})

(defcard "Traffic Analyzer"
  {:events [{:event :rez
             :interactive (effect true)
             :trace {:base 2
                     :req (req (protecting-same-server? card (:card context))
                                    (ice? (:card context)))
                     :successful {:msg "gain 1 [Credits]"
                                  :async true
                                  :effect (effect (gain-credits state side eid 1))}}}]})

(defcard "Tranquility Home Grid"
  {:legal-zones (effect (remove #{"HQ" "R&D" "Archives"} targets))
   :events [(choose-one-helper
              {:event :corp-install
               :interactive true
               :req (req (or (asset? (:card context))
                                  (agenda? (:card context))
                                  (upgrade? (:card context)))
                              (in-same-server? card (:card context))
                              (first-event? state :corp :corp-install #(in-same-server? card (:card (first %)))))}
              [{:option {:msg/type :choice_gain-credits
                         :msg/credits 2}
                :ability {:msg "gain 2 [Credits]"
                          :async true
                          :effect (effect (gain-credits state side eid 2))}}
               {:option {:msg/type :choice_draw-cards
                         :msg/count 1}
                :ability {:msg "draw 1 card"
                          :async true
                          :effect (effect (draw state side eid 1))}}])]})

(defcard "Tucana"
  (let [ability {:interactive (effect true)
                 :optional
                 {:prompt (->msg-map :prompt_search-rd-for-a-piece-of-ice)
                  :waiting-prompt true
                  :req (req (= (:previous-zone (:card context)) (get-zone card)))
                  :yes-ability {:async true
                                :prompt "Choose a piece of ice to install and rez"
                                :waiting-prompt true
                                :choices (effect (cancellable (filter ice? (:deck corp)) true))
                                :msg (msg "install and rez " (card-str state target) ", paying a total of 3 [Credits] less")
                                :effect (effect (wait-for (corp-install state side (make-eid state eid) target nil {:install-state :rezzed :combined-credit-discount 3
                                                                                                                 :msg-keys {:install-source card
                                                                                                                            :display-origin true}})
                                                       (shuffle! state :corp :deck)
                                                       (system-msg state side (str "shuffles R&D"))
                                                       (effect-completed state side eid)))
                                :cancel shuffle-my-deck!}}}]
    {:legal-zones (effect (remove #{"HQ" "R&D" "Archives"} targets))
     :events [(assoc ability :event :agenda-stolen)
              (assoc ability :event :agenda-scored)]
     :on-trash
     {:req (req run (= :runner side))
      :effect (effect (register-events
                        state side card
                        [(-> ability
                             (assoc :event :agenda-stolen :duration :end-of-run)
                             (assoc-in [:optional :req] (effect (= (:previous-zone card) (:previous-zone (:card context))))))]))}}))

(defcard "Tyr's Hand"
  {:abilities [{:label "Prevent a subroutine on a piece of Bioroid ice from being broken"
                :req (req (= (butlast (get-zone current-ice)) (butlast (get-zone card)))
                               (has-subtype? current-ice "Bioroid"))
                :cost [(->c :trash-can)]
                :msg (msg "prevent a subroutine on " (:title current-ice) " from being broken")}]})

(defcard "Underway Grid"
  {:static-abilities [{:type :cannot-be-exposed
                       :req (req (same-server? card target))
                       :value true}
                      {:type :bypass-ice
                       :req (req (same-server? card target))
                       :value false}]})

(defcard "Valley Grid"
  {:events [{:event :subroutines-broken
             :req (req this-server (:all-subs-broken context))
             :msg "reduce the Runner's maximum hand size by 1 until the start of the next Corp turn"
             :effect (effect (register-lingering-effect
                               state side card
                               {:type :hand-size
                                :duration :until-corp-turn-begins
                                :req (req (= :runner side))
                                :value -1}))}]})

(defcard "Vladisibirsk City Grid"
  {:advanceable :always
   :abilities [{:cost [(->c :advancement 2)]
                :once :per-turn
                :prompt (msg "Choose an advanceable card in " (zone->name (second (get-zone card))))
                :label "Place 2 advancement counters (once per turn)"
                :msg {:public (msg "place 2 advancement counters on " (card-str state target))
                      :corp (msg "place 2 advancement counters on " (card-str state target {:maybe-visible true}))}
                :choices {:not-self true
                          :req (req (installed? target)
                                         (can-be-advanced? state target)
                                         (in-same-server? card target))}
                :async true
                :effect (effect (add-prop state side eid target :advance-counter 2 {:placed true}))}]})

(defcard "Vovô Ozetti"
   {:static-abilities [{:type :rez-cost
                        :req (req (or (ice? target)
                                           (threat-level 4 state))
                                       (= (card->server state card) (card->server state target)))
                        :value -2}]
    :events [(mobile-sysop-event)]})

(defcard "Warroid Tracker"
  (letfn [(wt [n]
            {:waiting-prompt true
             :prompt (->msg-map :prompt_choose-an-installed-card-to-trash)
             :async true
             :interactive (effect true)
             :player :runner
             :choices {:all true
                       :max n
                       :card #(and (runner? %)
                                   (installed? %))}
             :msg (msg "force the Runner to trash " (enumerate-cards targets))
             :effect (effect (trash-cards state :runner eid targets {:unpreventable true
                                                                  :cause-card card
                                                                  :cause :forced-to-trash}))})
          (ability []
            {:trace {:base 4
                     :successful
                     {:async true
                      :msg (msg (let [n (min 2 (count (all-installed state :runner)))]
                                  (str "force the runner to trash "
                                       (quantify n "installed card")
                                       (when (not (pos? n))
                                         "but there are no installed cards to trash"))))
                      :effect (effect (continue-ability
                                        state side (let [n (min 2 (count (all-installed state :runner)))]
                                          (when (pos? n)
                                            (wt n)))
                                        card nil))}}})]
    {:events [{:event :runner-trash
               :async true
               :once-per-instance true
               :req (req (some (fn [target]
                                 (and (corp? (:card target))
                                      (let [target-zone (get-zone (:card target))
                                            target-zone (or (central->zone target-zone) target-zone)
                                            warroid-zone (get-zone card)]
                                        (= (second warroid-zone)
                                           (second target-zone)))))
                               targets))
               :effect (effect (continue-ability state side (ability) card nil))}]}))

(defcard "Will-o'-the-Wisp"
  {:implementation "Doesn't restrict icebreaker selection"
   :events [{:event :successful-run
             :interactive (effect true)
             :optional
             {:req (req this-server
                             (some #(has-subtype? % "Icebreaker") (all-active-installed state :runner)))
              :waiting-prompt true
              :prompt (msg "Trash " (:title card) " to choose an icebreaker?")
              :yes-ability {:async true
                            :prompt "Choose an icebreaker used to break at least 1 subroutine during this run"
                            :choices {:card #(has-subtype? % "Icebreaker")}
                            :msg (msg "add " (:title target) " to the bottom of the stack")
                            :effect (effect (wait-for (trash state side (make-eid state eid) card {:cause-card card})
                                                   (move state :runner target :deck)
                                                   (effect-completed state side eid)))}}}]})

(defcard "Yakov Erikovich Avdakov"
  (letfn [(valid-target-fn [context card]
            (and (same-server? card (:card context))
                 (corp? (:card context))
                 (installed? (:card context))))]
    {:events [{:event :runner-trash
               :async true
               :once-per-instance false
               :interactive (effect true)
               :req (req (valid-target-fn context card))
               :msg "gain 2 [Credits]"
               :effect (effect (gain-credits state side eid 2))}
              {:event :corp-trash
               :interactive (effect true)
               :once-per-instance false
               :req (req (let [cause (:cause context)
                               cause-card (:cause-card context)]
                           (and (not= :corp-install (:source-type eid))
                                (or (corp? (:source eid))
                                    (= :ability-cost cause)
                                    (= :subroutine cause)
                                    (and (corp? cause-card)
                                         (not= cause :opponent-trashes))
                                    (and (runner? cause-card)
                                         (= cause :forced-to-trash)))
                                (valid-target-fn context card))))
               :async true
               :msg "gain 2 [Credits]"
               :effect (effect (gain-credits state side eid 2))}]}))

(defcard "ZATO City Grid"
  {:legal-zones (effect (remove #{"HQ" "R&D" "Archives"} targets))
   :static-abilities [{:type :gain-encounter-ability
                       :req (req (protecting-same-server? card target)
                                      (not (:disabled target)))
                       :value (effect {:async true
                                    :ability-name "ZATO City Grid"
                                    :interactive (effect true)
                                    :optional
                                    {:waiting-prompt true
                                     :prompt "Trash ice to fire a (printed) subroutine?"
                                     :yes-ability {:async true
                                                   :effect (effect (let [target-ice (:ice context)]
                                                                  (continue-ability
                                                                    state side
                                                                    (if (seq (filter :printed (:subroutines target-ice)))
                                                                      {:prompt (->msg-map :prompt_choose-a-subroutine-to-resolve)
                                                                       :choices (effect (unbroken-subroutines-choice target-ice))
                                                                       :cost [(->c :trash-can)]
                                                                       :msg (msg "resolve (\"[Subroutine] "
                                                                                 target "\")")
                                                                       :async true
                                                                       :effect (effect (let [sub (first (filter #(= target (make-label (:sub-effect %))) (:subroutines target-ice)))]
                                                                                      (resolve-subroutine! state side eid target-ice (assoc sub :external-trigger true))))}
                                                                      {:cost [(->c :trash-can)]
                                                                       :change-in-game-state {:req (req false)}})
                                                                    card nil)))}}})}]})
