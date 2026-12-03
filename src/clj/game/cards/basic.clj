(ns game.cards.basic
  (:require
   [game.core.agendas :refer [update-advancement-requirement]]
   [game.core.board :refer [all-active-installed installable-servers]]
   [game.core.card :refer [agenda? asset? event? get-card hardware? ice?
                           in-hand? operation? program? resource? upgrade?]]
   [game.core.def-helpers :refer [defcard in-hand*?]]
   [game.core.drawing :refer [draw use-bonus-click-draws!]]
   [game.core.eid :refer [complete-with-result effect-completed make-eid]]
   [game.core.effects :refer [get-effects]]
   [game.core.engine :refer [pay resolve-ability trigger-event]]
   [game.core.flags :refer [untrashable-while-resources?]]
   [game.core.gaining :refer [gain-credits]]
   [game.core.installing :refer [corp-can-pay-and-install? corp-install
                                 runner-can-pay-and-install? runner-install]]
   [game.core.moving :refer [trash]]
   [game.core.payment :refer [build-cost-string can-pay? merge-costs ->c]]
   [game.core.play-instants :refer [can-play-instant? play-instant]]
   [game.core.props :refer [add-prop]]
   [game.core.purging :refer [purge]]
   [game.core.runs :refer [make-run]]
   [game.core.say :refer [play-sfx system-msg]]
   [game.core.tags :refer [lose-tags]]
   [game.core.to-string :refer [card-str]]
   [game.macros :refer [effect msg req wait-for]]
   [game.utils :refer :all]
   [jinteki.i18n :refer [->msg-map msg-type? msg-with-cost simple-msg]]
   [jinteki.utils :refer :all]))
;; Card definitions

(defcard "Corp Basic Action Card"
  {:abilities [{:action true
                :label "Gain 1 [Credits]"
                :cost [(->c :click)]
                :msg (simple-msg {:effect/type :gain-credits :effect/count 1})
                :async true
                :effect (effect (wait-for (gain-credits state side (make-eid state eid) 1 {:action :corp-click-credit})
                                       (swap! state update-in [:stats side :click :credit] (fnil inc 0))
                                       (play-sfx state side "click-credit")
                                       (effect-completed state side eid)))}
               {:action true
                :label "Draw 1 card"
                :req (req (not-empty (:deck corp)))
                :cost [(->c :click)]
                :msg (simple-msg {:effect/type :draw-cards :effect/count 1})
                :async true
                :effect (effect (trigger-event state side :corp-click-draw {:card (-> @state side :deck (nth 0))})
                             (swap! state update-in [:stats side :click :draw] (fnil inc 0))
                             (play-sfx state side "click-card")
                             (draw state side eid 1))}
               {:action true
                :label "Install 1 agenda, asset, upgrade, or piece of ice from HQ"
                :async true
                :req (req (let [{target-card :card server :server} context]
                            (and (not-empty (:hand corp))
                                 (in-hand? target-card)
                                 (or (agenda? target-card)
                                     (asset? target-card)
                                     (ice? target-card)
                                     (upgrade? target-card))
                                 (if server
                                   (corp-can-pay-and-install?
                                     state side eid
                                     target-card server {:base-cost [(->c :click 1)]
                                                         :ignore-ice-cost true
                                                         :action :corp-click-install
                                                         :no-toast true})
                                   (some
                                     (fn [server]
                                       (corp-can-pay-and-install?
                                         state side eid
                                         target-card server {:base-cost [(->c :click 1)]
                                                             :ignore-ice-cost true
                                                             :action :corp-click-install
                                                             :no-toast true}))
                                     (installable-servers state target-card))))))
                :effect (effect (let [{target-card :card server :server} context]
                               (corp-install
                                 state side eid
                                 target-card server {:base-cost [(->c :click 1)]
                                                     :action :corp-click-install})))}
               {:action true
                :label "Play 1 operation"
                :async true
                :req (req (let [target-card (:card context)]
                            (and (not-empty (:hand corp))
                                 (in-hand? target-card)
                                 (operation? target-card)
                                 (can-play-instant? state :corp eid
                                                    target-card {:base-cost [(->c :click 1)]}))))
                :effect (effect (play-instant state :corp eid
                                           (:card context) {:base-cost [(->c :click 1)]}))}
               {:action true
                :label "Advance 1 installed card"
                :cost [(->c :click 1) (->c :credit 1)]
                :async true
                :msg (simple-msg {:effect/type :advance :effect/card-str (:card context)})
                :effect (effect (update-advancement-requirement state side (:card context))
                                (play-sfx state side "click-advance")
                                (add-prop state side eid (get-card state (:card context)) :advance-counter 1))}
               {:action true
                :label "Trash 1 resource if the Runner is tagged"
                :cost [(->c :click 1) (->c :credit 2)]
                :async true
                :req (req tagged)
                :prompt (->msg-map :prompt_choose-a-resource-to-trash)
                :msg (simple-msg {:effect/type :trash-card :effect/card-str target})
                ;; I hate that we need to modify the basic action card like this, but I don't think there's any way around it -nbkelly, '24
                :choices {:req (req (if (and (untrashable-while-resources? target)
                                                  (< (count (filter resource? (all-active-installed state :runner))) 2))
                                           true
                                           (not (untrashable-while-resources? target)))
                                         (resource? target)
                                         (let [additional-costs
                                               (->> (get-effects state side :basic-ability-additional-trash-cost target)
                                                    (concat (get-effects state side :additional-trash-cost target))
                                                    (into [])
                                                    (merge-costs))
                                               can-pay (can-pay? state side (make-eid state (assoc eid :additional-costs additional-costs)) target (:title target) additional-costs)]
                                           (or (empty? additional-costs) can-pay)))}
                :effect (effect
                          (let [additional-costs (merge-costs (get-effects state side :basic-ability-additional-trash-cost target))
                                cost-strs (build-cost-string additional-costs)
                                can-pay (can-pay? state side (make-eid state (assoc eid :additional-costs additional-costs)) target (:title target) additional-costs)]
                            (if (empty? additional-costs)
                              (trash state side eid target nil)
                              (wait-for (resolve-ability
                                          state side
                                          (let [target-card target]
                                            {:prompt (str "Pay the additional cost to trash " (:title target-card) "?")
                                             :choices [(when can-pay cost-strs) (->msg-map :choice_no)]
                                             :async true
                                             :effect (effect (if (msg-type? target :choice_no)
                                                            (do (system-msg state side (str "declines to pay the additional cost to trash " (:title target-card)))
                                                                (effect-completed state side eid))
                                                            (wait-for (pay state side (make-eid state
                                                                                                (assoc eid
                                                                                                       :additional-costs additional-costs
                                                                                                       :source-type :trash-card))
                                                                           nil additional-costs)
                                                                      (system-msg state side (str (:msg async-result) " as an additional cost to trash " (:title target-card)))
                                                                      (complete-with-result state side eid target))))})
                                          card targets)
                                        (if async-result
                                          (trash state side eid target nil)
                                          (effect-completed state side eid))))))}
               {:action true
                :label "Purge virus counters"
                :cost [(->c :click 3)]
                :msg (simple-msg {:effect/type :purge-virus-counters})
                :async true
                :effect (effect (play-sfx state side "virus-purge")
                             (purge state side eid))}]})

(defcard "Runner Basic Action Card"
  {:abilities [{:action true
                :label "Gain 1 [Credits]"
                :cost [(->c :click)]
                :msg (simple-msg {:effect/type :gain-credits :effect/count 1})
                :async true
                :effect (effect (wait-for (gain-credits state side (make-eid state eid) 1 {:action :runner-click-credit})
                                       (swap! state update-in [:stats side :click :credit] (fnil inc 0))
                                       (play-sfx state side "click-credit")
                                       (effect-completed state side eid)))}
               {:action true
                :label "Draw 1 card"
                :req (req (not-empty (:deck runner)))
                :cost [(->c :click)]
                :msg (simple-msg {:effect/type :draw-cards :effect/count 1})
                :async true
                :effect (effect (trigger-event state side :runner-click-draw {:card (-> @state side :deck (nth 0))})
                             (swap! state update-in [:stats side :click :draw] (fnil inc 0))
                             (play-sfx state side "click-card")
                             (draw state side eid (+ 1 (use-bonus-click-draws! state))))}
               {:action true
                :label "Install 1 program, resource, or piece of hardware from the grip"
                :async true
                :req (req (let [target-card (:card context)]
                            (and (in-hand*? state (get-card state target-card))
                                 (or (hardware? target-card)
                                     (program? target-card)
                                     (resource? target-card))
                                 (runner-can-pay-and-install?
                                   state :runner (assoc eid :source-type :runner-install)
                                   target-card {:base-cost [(->c :click 1)]}))))
                :effect (effect (runner-install
                               state :runner (dissoc eid :source-type)
                               (:card context) {:base-cost [(->c :click 1)]
                                                :no-toast true}))}
               {:action true
                :label "Play 1 event"
                :async true
                :req (req (let [target-card (:card context)]
                            (and (in-hand*? state (get-card state target-card))
                                 (event? target-card)
                                 (can-play-instant? state :runner (assoc eid :source-type :play)
                                                    target-card {:base-cost [(->c :click 1)]}))))
                :effect (effect (play-instant state :runner (assoc eid :source-type :play)
                                           (:card context) {:base-cost [(->c :click 1)]}))}
               {:action true
                :label "Run any server"
                :async true
                :effect (effect (make-run state side eid (:server context) nil {:click-run true}))}
               {:action true
                :label "Remove 1 tag"
                :cost [(->c :click 1) (->c :credit 2)]
                :msg (simple-msg {:effect/type :remove-tags :effect/count 1})
                :req (req tagged)
                :async true
                :effect (effect (play-sfx state side "click-remove-tag")
                                (lose-tags state side eid 1))}]})
