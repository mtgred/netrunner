(ns game.core.costs
  {:clj-kondo/ignore [:unused-binding]}
  (:require
   [game.core.bad-publicity :refer [bad-publicity-available gain-bad-publicity lose-bad-publicity]]
   [game.core.board :refer [all-active all-active-installed all-installed all-installed-runner-type]]
   [game.core.card :refer [active? agenda? corp? facedown? get-card get-counters get-zone hardware? has-subtype? ice? in-hand? installed? program? resource? rezzed? runner?]]
   [game.core.card-defs :refer [card-def]]
   [game.core.damage :refer [damage]]
   [game.core.effects :refer [any-effects is-disabled-reg?]]
   [game.core.eid :refer [complete-with-result make-eid]]
   [game.core.engine :refer [queue-event resolve-ability]]
   [game.core.flags :refer [is-scored?]]
   [game.core.gaining :refer [deduct lose]]
   [game.core.moving :refer [discard-from-hand flip-facedown forfeit mill move trash trash-cards]]
   [game.core.payment :refer [handler label payable? stealth-value value]]
   [game.core.pick-counters :refer [pick-credit-providing-cards pick-credit-reducers pick-virus-counters-to-spend]]
   [game.core.props :refer [add-counter add-prop]]
   [game.core.revealing :refer [reveal reveal-and-queue-event]]
   [game.core.rezzing :refer [derez]]
   [game.core.schemas :as schemas]
   [game.core.shuffling :refer [shuffle!]]
   [game.core.tags :refer [gain-tags lose-tags]]
   [game.core.to-string :refer [card-str]]
   [game.core.virus :refer [number-of-virus-counters]]
   [game.macros :refer [continue-ability effect req wait-for]]
   [game.utils :refer [enumerate-cards enumerate-str quantify same-card?]]
   [jinteki.i18n :refer [->msg-map msg-type?]]))

(defn- complete-payment [state side eid result]
  (let [payment (assoc result :paid/side side)]
    (schemas/assert payment schemas/Paid)
    (complete-with-result state side eid payment)))

(defn- can-forfeit? [card] (not (get-in card [:flags :cannot-forfeit])))

;; Click
(defmethod value :click [cost] (:cost/amount cost))
(defmethod label :click [cost]
  (->> (repeat "[Click]")
       (take (value cost))
       (apply str)))
(defmethod payable? :click
  [state side _ _ cost]
  (<= 0 (- (get-in @state [side :click]) (value cost))))
(defmethod handler :click
  [state side eid _card cost]
  (let [a (:action eid)
        idx (get-in eid [:source-info :ability-idx])
        source-abilities (get-in eid [:source :abilities])
        is-game-action? (when (and (= :ability (:source-type eid))
                                   (number? idx)
                                   (seq source-abilities))
                          (:action (nth source-abilities idx {})))
        source (get-in eid [:source])]
    (swap! state update-in [:stats side :lose :click] (fnil + 0) (value cost))
    (deduct state side [:click (value cost)])
    (queue-event state (if (= side :corp) :corp-spent-click :runner-spent-click)
                 {:action a
                  :is-game-action? is-game-action?
                  :stripped-source-card (select-keys source [:cid :title :type])
                  :value (value cost)
                  :ability-idx (:ability-idx (:source-info eid))})
              ;; sending the idx is mandatory to make wage workers functional
              ;; and so we can look through the events and figure out WHICH abilities were used
              ;; I don't think it will break anything
    (swap! state assoc-in [side :register :spent-click] true)
    (complete-payment state side eid
                      {:paid/msg (str "spends " (label cost))
                       :paid/type :click
                       :paid/value (value cost)})))

;; Lose Click
(defn lose-click-label
  [cost]
  (->> (repeat "[Click]")
       (take (value cost))
       (apply str)))
(defmethod value :lose-click [cost] (:cost/amount cost))
(defmethod label :lose-click [cost]
  (str "Lose " (lose-click-label cost)))
(defmethod payable? :lose-click
  [state side _ _ cost]
  (<= 0 (- (get-in @state [side :click]) (value cost))))
(defmethod handler :lose-click
  [state side eid _card cost]
  (swap! state update-in [:stats side :lose :click] (fnil + 0) (value cost))
  (deduct state side [:click (value cost)])
  (queue-event state (if (= side :corp) :corp-spent-click :runner-spent-click) {:value (value cost)})
  (swap! state assoc-in [side :register :spent-click] true)
  (complete-payment state side eid
                    {:paid/msg (str "loses " (lose-click-label cost))
                     :paid/type :lose-click
                     :paid/value (value cost)}))

(defn- all-active-pay-credit-cards
  [state side eid card]
  (filter #(when-let [pc (-> % card-def :interactions :pay-credits)]
             ;; All payment should be "inbetween" checkpoints
             ;; If there's ever some obscure issue with timing for this,
             ;; then we can always manually update the reg here
             ;; --nk, Apr 2024
             (when-not (is-disabled-reg? state %)
               (when (or (active? %) (-> % card-def :interactions :pay-credits :while-inactive))
                 (and (if (:req pc)
                        ((:req pc) state side eid % [card])
                        true)
                      (not (-> % card-def :interactions :pay-credits :cost-reduction))))))
          (distinct (concat (all-active state side) (all-installed state side)))))

(defn- all-active-reduce-credit-cards
  [state side eid card]
  (filter #(when-let [pc (-> % card-def :interactions :pay-credits)]
             ;; All payment should be "inbetween" checkpoints
             ;; If there's ever some obscure issue with timing for this,
             ;; then we can always manually update the reg here
             ;; --nk, Apr 2024
             (when-not (is-disabled-reg? state %)
               (when (or (active? %) (-> % card-def :interactions :pay-credits :while-inactive))
                 (and (if (:req pc)
                        ((:req pc) state side eid % [card])
                        true)
                      (-> % card-def :interactions :pay-credits :cost-reduction)))))
          (distinct (concat (all-active state side) (all-installed state side)))))

(defn- eligible-reduce-credit-cards
  [state side eid card]
  (filter
    #(case (-> % card-def :interactions :pay-credits :type)
       :recurring
       (pos? (get-counters (get-card state %) :recurring))
       :credit
       (pos? (get-counters (get-card state %) :credit))
       :custom
       ((-> % card-def :interactions :pay-credits :req) state side eid % [card]))
    (all-active-reduce-credit-cards state side eid card)))

(defn- eligible-pay-credit-cards
  [state side eid card]
  (filter
    #(case (-> % card-def :interactions :pay-credits :type)
       :recurring
       (pos? (get-counters (get-card state %) :recurring))
       :credit
       (pos? (get-counters (get-card state %) :credit))
       :custom
       ((-> % card-def :interactions :pay-credits :req) state side eid % [card]))
    (all-active-pay-credit-cards state side eid card)))

(defn total-available-credits
  [state side eid card]
  (if-not (any-effects state side :cannot-pay-credit)
    (+ (if-not (any-effects state side :cannot-pay-credits-from-pool)
         (get-in @state [side :credit])
         0)
       (bad-publicity-available state side)
       (->> (concat (eligible-pay-credit-cards state side eid card)
                    (eligible-reduce-credit-cards state side eid card))
            (map #(+ (get-counters % :recurring)
                     (get-counters % :credit)
                     (-> (card-def %) :interactions :pay-credits
                         ((fn [x] (let [cmt (:custom-amount x 0)]
                                    (if (fn? cmt)
                                      (cmt state side eid % nil)
                                      cmt)))))))
            (reduce +)))
    0))

(defn- eligible-pay-stealth-credit-cards
  [state side eid card]
  (filter #(has-subtype? % "Stealth") (eligible-pay-credit-cards state side eid card)))

(defn- total-available-stealth-credits
  [state side eid card]
  (->> (eligible-pay-stealth-credit-cards state side eid card)
       (map #(+ (get-counters % :recurring)
                (get-counters % :credit)
                (-> (card-def %) :interactions :pay-credits ((fn [x] (:custom-amount x 0))))))
       (reduce +)))

;; Credit
(defmethod value :credit [cost] (:cost/amount cost))
(defmethod stealth-value :credit [cost] (let [v (:cost/stealth cost)]
                                          (cond
                                            (= :all-stealth v) (value cost)
                                            v v
                                            :else 0)))
(defmethod label :credit [cost] (str (value cost) " [Credits]"))
(defmethod payable? :credit
  [state side eid card cost]
  (and (<= 0 (- (total-available-stealth-credits state side eid card) (stealth-value cost)))
       (<= 0 (- (value cost) (stealth-value cost)))
       (or (when-not (any-effects state side :cannot-pay-credits-from-pool) (<= 0 (- (get-in @state [side :credit]) (value cost))))
           (<= 0 (- (total-available-credits state side eid card) (value cost))))))
(defmethod handler :credit
  [state side eid card cost]
  (let [reducer-func #(eligible-reduce-credit-cards state side eid card)
        provider-func #(eligible-pay-credit-cards state side eid card)]
    (wait-for
      (resolve-ability state side (make-eid state eid) (pick-credit-reducers reducer-func eid (value cost) (stealth-value cost)) card nil)
      (let [updated-cost (max 0 (- (value cost) (or (:reduction async-result) 0)))]
        (cond
          (and (pos? updated-cost)
               (or (pos? (count (provider-func)))
                   (pos? (bad-publicity-available state side))))
          (wait-for (resolve-ability state side (make-eid state eid) (pick-credit-providing-cards provider-func eid updated-cost (stealth-value cost) (hash-map) nil {} (bad-publicity-available state side)) card nil)
                   (let [pay-async-result async-result]
                     (queue-event state (if (= side :corp) :corp-spent-credits :runner-spent-credits) {:value updated-cost})
                     (swap! state update-in [:stats side :spent :credit] (fnil + 0) updated-cost)
                     (complete-payment state side eid
                                       {:paid/msg (str "pays " (:msg pay-async-result))
                                        :paid/type :credit
                                        :paid/value (:number pay-async-result)
                                        :paid/targets (:targets pay-async-result)})))
          (pos? updated-cost)
          (do (lose state side :credit updated-cost)
              (queue-event state (if (= side :corp) :corp-spent-credits :runner-spent-credits) {:value updated-cost})
              (swap! state update-in [:stats side :spent :credit] (fnil + 0) updated-cost)
              (complete-payment state side eid
                                {:paid/msg (str "pays " updated-cost " [Credits]")
                                 :paid/type :credit
                                 :paid/value updated-cost}))
          :else
          (complete-payment state side eid
                            {:paid/msg "pays 0 [Credits]"
                             :paid/type :credit
                             :paid/value 0}))))))

;; X Credits - can take ':maximum' to specify a max number that can be paid
(defmethod value :x-credits [_] 0)
;We put stealth credits in the third slot rather than the empty second slot for consistency with credits
(defmethod stealth-value :x-credits [cost] (or (:cost/stealth cost) 0))
(defmethod label :x-credits [_] "X [Credits]")
(defmethod payable? :x-credits
  [state side eid card cost]
  (and (>= (total-available-credits state side eid card) (or (->> cost :cost/offset) 0))
       (<= (stealth-value cost) (total-available-stealth-credits state side eid card))))
(defmethod handler :x-credits
  [state side eid card cost]
  (let [offset (or (->> cost :cost/offset) 0)]
    (continue-ability
      state side
      {:async true
       :prompt (->msg-map :prompt_how-many-credits-do-you-want-to-spend)
       :choices {:minimum (if (pos? offset) offset 0)
                 ;; note: maximum is the max X value, rather than the max credit spend
                 ;; so max + offset is the max credit spend
                 :number (effect
                           (if-let [maximum (->> cost :cost/maximum)]
                             (min (total-available-credits state side eid card)
                                  (+ offset (if (fn? maximum)
                                              (maximum state side eid card nil)
                                              maximum)))
                             (total-available-credits state side eid card)))}
       :effect
       (effect
         (let [stealth-value (if (= -1 (stealth-value cost)) cost (stealth-value cost))
               cost target
               provider-func #(eligible-pay-credit-cards state side eid card)]
           (cond
             (and (pos? cost)
                  (pos? (count (provider-func))))
             (wait-for (resolve-ability state side (make-eid state eid) (pick-credit-providing-cards provider-func eid cost stealth-value) card nil)
                       (swap! state update-in [:stats side :spent :credit] (fnil + 0) cost)
                       (complete-payment state side eid
                                         {:paid/msg (str "pays " (:msg async-result))
                                          :paid/type :x-credits
                                          :paid/x-value (- (:number async-result)
                                                           offset)
                                          :paid/value (:number async-result)
                                          :paid/targets (:targets async-result)}))
             (pos? cost)
             (do (lose state side :credit cost)
                 (queue-event state (if (= side :corp) :corp-spent-credits :runner-spent-credits) {:value cost})
                 (swap! state update-in [:stats side :spent :credit] (fnil + 0) cost)
                 (complete-payment state side eid
                                   {:paid/msg (str "pays " cost " [Credits]")
                                    :paid/type :x-credits
                                    :paid/x-value (- cost offset)
                                    :paid/value cost}))
             :else
             (complete-payment state side eid
                               {:paid/msg "pays 0 [Credits]"
                                :paid/type :x-credits
                                :paid/x-value (- offset)
                                :paid/value 0}))))}
      card nil)))

;; Expend Helper - this is a dummy cost just for cost strings
(defmethod value :expend [cost] 1)
(defmethod label :expend [cost] "reveal from HQ and trash itself")
(defmethod payable? :expend
  [state side eid card cost]
  (in-hand? (get-card state card)))
(defmethod handler :expend
  [state side eid card cost]
  (reveal-and-queue-event state side [card])
  (wait-for (trash state :corp (make-eid state eid)
                   (assoc (get-card state card) :seen true) {:cause :ability-cost
                                                             :unpreventable true
                                                             :suppress-checkpoint true})
            (complete-payment state side eid
                              {:paid/msg (str "trashes " (:title card) " from HQ")
                               :paid/type :expend
                               :paid/value 1
                               :paid/targets [card]})))

;; Trash
(defmethod value :trash-can [cost] (:cost/amount cost))
(defmethod label :trash-can [cost] "[trash]")
(defmethod payable? :trash-can
  [state side eid card cost]
  (and (installed? (get-card state card))
       (= 1 (value cost))))
(defmethod handler :trash-can
  [state side eid card cost]
  (wait-for (trash state side (make-eid state eid) card {:cause :ability-cost
                                    :unpreventable true
                                    :suppress-checkpoint true})
            (complete-payment state side eid
                              {:paid/msg (str "trashes " (:printed-title card))
                               :paid/type :trash-can
                               :paid/value 1
                               :paid/targets [card]})))

;; like trash can, but does not fire trash can abilities
(defmethod value :trash-self [cost] (:cost/amount cost))
(defmethod label :trash-self [cost] "trash itself")
(defmethod payable? :trash-self
  [state side eid card cost]
  (and (installed? (get-card state card))
       (= 1 (value cost))))
(defmethod handler :trash-self
  [state side eid card cost]
  (wait-for (trash state side (make-eid state eid) card {:cause :ability-cost
                                    :unpreventable true
                                    :suppress-checkpoint true})
            (complete-payment state side eid
                              {:paid/msg (str "trashes " (:printed-title card))
                               :paid/type :trash-self
                               :paid/value 1
                               :paid/targets [card]})))

;; Forfeit
(defmethod value :forfeit [cost] (:cost/amount cost))
(defmethod label :forfeit [cost] (str "forfeit " (quantify (value cost) "Agenda")))
(defmethod payable? :forfeit
  [state side _eid _card cost]
  (<= 0 (- (count (filter can-forfeit? (get-in @state [side :scored]))) (value cost))))
(defmethod handler :forfeit
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "Agenda") " to forfeit")
     :async true
     :choices {:max (value cost)
               :all true
               :req (req (is-scored? state side target)
                              (can-forfeit? target))}
     :effect (effect (doseq [agenda targets]
                    ;; We don't have to await this because we're suppressing the
                    ;; checkpoint and forfeit makes all of the trashing unpreventable,
                    ;; meaning that there will be no potential for input. Once
                    ;; everything is queued, then we perform the actual checkpoint.
                    (forfeit state side (make-eid state eid) agenda {:msg false
                                                                     :suppress-checkpoint true}))
                  (complete-payment
                    state side eid
                    {:paid/msg (str "forfeits " (quantify (value cost) "agenda")
                                    " (" (enumerate-cards targets :sorted) ")")
                     :paid/type :forfeit
                     :paid/value (value cost)
                     :paid/targets targets}))}
    card nil))

;; ForfeitSelf
(defmethod value :forfeit-self [_cost] 1)
(defmethod label :forfeit-self [_cost] "forfeit this Agenda")
(defmethod payable? :forfeit-self
  [state side _eid card _cost]
  (is-scored? state side (get-card state card)))
(defmethod handler :forfeit-self
  [state side eid card _cost]
  (wait-for (forfeit state side (make-eid state eid) card {:msg false
                                                           :suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "forfeits " (:title card))
               :paid/type :forfeit-self
               :paid/value 1
               :paid/targets [card]})))

;; forfiet-or-trash-3-from-hand
(defmethod value :forfeit-or-trash-x-from-hand [cost] (:cost/amount cost))
(defmethod label :forfeit-or-trash-x-from-hand [cost] (str "forfeit an agenda or reveal and trash " (quantify (value cost) "card") " from hand"))
(defmethod payable? :forfeit-or-trash-x-from-hand
  [state side eid card cost]
  (or (<= 0 (- (count (get-in @state [side :hand])) (value cost)))
      (pos? (count (filter can-forfeit? (get-in @state [side :scored]))))))
(defmethod handler :forfeit-or-trash-x-from-hand
  [state side eid card cost]
  (let [hand (if (= :corp side) "HQ" "the grip")
        select-fn #(and ((if (= :corp side) corp? runner?) %) (in-hand? %))
        trash-x-cards {:prompt (str "Choose " (quantify (value cost) "card") " to reveal and trash")
                       :choices {:all true
                                 :max (value cost)
                                 :card select-fn}
                       :async true
                       :effect (effect (wait-for
                                         (reveal state side (make-eid state eid) targets)
                                         (wait-for
                                           [trashed-cards (trash-cards state side (make-eid state eid) (mapv #(assoc % :seen true) targets)
                                                                       {:unpreventable true
                                                                        :cause :ability-cost
                                                                        :suppress-checkpoint true})]
                                           (complete-payment
                                            state side eid
                                            {:paid/msg (str "reveals and trashes " (quantify (count trashed-cards) "card")
                                                            " (" (enumerate-cards targets :sorted) ")"
                                                            " from " hand)
                                             :paid/type (if (= :corp side) :reveal-trash-from-hq :reveal-trash-from-grip)
                                             :paid/value (count trashed-cards)
                                             :paid/targets trashed-cards}))))}
                forfeit-an-agenda {:prompt (->msg-map :prompt_choose-an-agenda-to-forfeit)
                                   :async true
                                   :choices {:max 1
                                             :all true
                                             :req (req (is-scored? state side target)
                                                            (can-forfeit? target))}
                                   :effect (effect (doseq [agenda targets]
                                                  (forfeit state side (make-eid state eid) agenda {:msg false
                                                                                                   :suppress-checkpoint true}))
                                                (complete-payment
                                                  state side eid
                                                  {:paid/msg (str "forfeits an agenda (" (enumerate-cards targets :sorted) ")")
                                                   :paid/type :forfeit
                                                   :paid/value 1
                                                   :paid/targets targets}))}]
    (continue-ability
      state side
      (cond
        (zero? (count (get-in @state [side :scored]))) trash-x-cards
        (> 0 (- (count (get-in @state [side :hand])) (value cost))) forfeit-an-agenda
        :else {:async true
               :prompt (->msg-map :prompt_choose-one)
               :choices ["Forfeit an Agenda"
                         (str "Reveal and trash " (value cost) " cards from " hand)]
               :effect (effect (continue-ability
                              state side
                              (if (= target "Forfeit an Agenda")
                                forfeit-an-agenda trash-x-cards)
                              card nil))})
      card nil)))

;; Gain tag
(defmethod value :gain-tag [cost] (:cost/amount cost))
(defmethod label :gain-tag [cost] (str "take " (quantify (value cost) "tag")))
(defmethod payable? :gain-tag
  ;; TODO - shouldn't actually be true if we're forced to avoid tags
  ;;  QuianjuPT, Jesminder, dorm-computer can do this -nbkelly, Jan '24
  [_ _ _ _ _]
  true)
(defmethod handler :gain-tag
  [state side eid card cost]
  (wait-for (gain-tags state side (make-eid state eid) (value cost) {:suppress-checkpoint true})
            (complete-payment state side eid
                              {:paid/msg (str "takes " (quantify (value cost) "tag"))
                               :paid/type :gain-tag
                               :paid/value (value cost)})))

;; Tag
(defmethod value :tag [cost] (:cost/amount cost))
(defmethod label :tag [cost] (str "remove " (quantify (value cost) "tag")))
(defmethod payable? :tag
  [state side eid card cost]
  (<= 0 (- (get-in @state [:runner :tag :base] 0) (value cost))))
(defmethod handler :tag
  [state side eid card cost]
  (wait-for (lose-tags state side (make-eid state eid) (value cost) {:suppress-checkpoint true})
            (complete-payment state side eid
                              {:paid/msg (str "removes " (quantify (value cost) "tag"))
                               :paid/type :tag
                               :paid/value (value cost)})))

;; X Tags
(defmethod value :x-tags [_] 0)
(defmethod label :x-tags [_] "remove X tags")
;; it is allowed to pay 0 tags
(defmethod payable? :x-tags
  [state side eid card cost]
  true)
(defmethod handler :x-tags
  [state side eid card cost]
  (if (<= (get-in @state [:runner :tag :base] 0) 0)
    (complete-payment
      state side eid
      {:paid/msg "removes 0 tags"
       :paid/type :tag
       :paid/value 0})
    (continue-ability
      state side
      {:async true
       :prompt "How many tags do you want to remove?"
       :choices {:number (effect (get-in @state [:runner :tag :base] 0))}
       :effect (effect (let [cost target]
                      (if (zero? target)
                        (complete-payment
                          state side eid
                          {:paid/msg "removes 0 tags"
                           :paid/type :tag
                           :paid/value 0})
                        (wait-for (lose-tags state side eid target {:suppress-checkpoint true})
                                  (complete-payment
                                    state side eid
                                    {:paid/msg (str "removes " (quantify cost "tag"))
                                     :paid/type :tag
                                     :paid/value cost})))))}
      card nil)))

;; Tag-or-bad-pub
(defmethod value :tag-or-bad-pub [cost] (:cost/amount cost))
(defmethod label :tag-or-bad-pub [cost] (str "remove " (quantify (value cost) "tag") " or take " (value cost) " bad publicity"))
(defmethod payable? :tag-or-bad-pub
  [state side eid card cost]
  true)
(defmethod handler :tag-or-bad-pub
  [state side eid card cost]
  (if-not (<= 0 (- (get-in @state [:runner :tag :base] 0) (value cost)))
    (wait-for (gain-bad-publicity state side (make-eid state eid) (value cost) {:suppress-checkpoint true})
              (complete-payment state side eid
                                {:paid/msg (str "gains " (value cost) " bad publicity")
                                 :paid/type :gain-bad-publicity
                                 :paid/value (value cost)}))
    (continue-ability
      state side
      {:prompt (->msg-map :prompt_choose-one)
       :choices [{:msg/type :choice_remove-tags
                  :msg/count (value cost)}
                 (str "Gain " (value cost) " bad publicity")]
       :async true
       :effect (effect (if (not (msg-type? target :choice_remove-tags))
                      (wait-for (gain-bad-publicity state side (make-eid state eid) (value cost) {:suppress-checkpoint true})
                                (complete-payment state side eid
                                                  {:paid/msg (str "gains " (value cost) " bad publicity")
                                                   :paid/type :bad-publicity
                                                   :paid/value (value cost)}))
                      (wait-for (lose-tags state side (make-eid state eid) (value cost) {:suppress-checkpoint true})
                                (complete-payment state side eid
                                                  {:paid/msg (str "removes " (quantify (value cost) "tag"))
                                                   :paid/type :tag
                                                   :paid/value (value cost)}))))}
      card nil)))

;; ReturnToHand
(defmethod value :return-to-hand [cost] 1)
(defmethod label :return-to-hand [cost] "return this card to your hand")
(defmethod payable? :return-to-hand
  [state side eid card cost]
  (active? (get-card state card)))
(defmethod handler :return-to-hand
  [state side eid card cost]
  (move state side card :hand)
  (complete-payment
    state side eid
    {:paid/msg (str "returns " (:title card)
                   " to " (if (= :corp side) "HQ" "[their] grip"))
     :paid/type (if (= :corp side) :return-to-hq :return-to-grip)
     :paid/value 1
     :paid/targets [card]}))

;; RemoveFromGame
(defmethod value :remove-from-game [cost] 1)
(defmethod label :remove-from-game [cost] "remove this card from the game")
(defmethod payable? :remove-from-game
  [state side eid card cost]
  (active? (get-card state card)))
(defmethod handler :remove-from-game
  [state side eid card cost]
  (let [c (move state side card :rfg)]
    (complete-payment
      state side eid
      {:paid/msg (str "removes " (:title card) " from the game")
       :paid/type :remove-from-game
       :paid/value 1
       :paid/targets [c]})))

;; RfgProgram
(defmethod value :rfg-program [cost] (:cost/amount cost))
(defmethod label :rfg-program [cost]
  (str "remove " (quantify (value cost) "installed program")
       " from the game"))
(defmethod payable? :rfg-program
  [state side eid card cost]
  (<= 0 (- (count (all-installed-runner-type state :program)) (value cost))))
(defmethod handler :rfg-program
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "program")
                  " to remove from the game")
     :choices {:all true
               :max (value cost)
               :card (every-pred installed? program? (complement facedown?))}
     :async true
     :effect (effect (doseq [t targets]
                    (move state side (assoc-in t [:persistent :from-cid] (:cid card)) :rfg))
                  (complete-payment
                    state side eid
                    {:paid/msg (str "removes " (quantify (value cost) "installed program")
                                   " from the game"
                                   " (" (enumerate-str (map #(card-str state %) targets)) ")")
                     :paid/type :rfg-program
                     :paid/value (value cost)
                     :paid/targets targets}))}
    card nil))

;; TrashOtherInstalledCard - this may NOT target the source card (itself), use :trash-installed instead
(defmethod value :trash-other-installed [cost] (:cost/amount cost))
(defmethod label :trash-other-installed [cost]
  (str "trash " (quantify (value cost) "installed card")))
(defmethod payable? :trash-other-installed
  [state side eid card cost]
  (<= 0 (- (count (filter #(not (same-card? card %)) (all-installed state side))) (value cost))))
(defmethod handler :trash-other-installed
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt {:msg/type :prompt_choose-installed-card-to-trash
              :msg/count (value cost)}
     :choices {:all true
               :max (value cost)
               :card #(and (installed? %)
                           (not (same-card? % card))
                           (if (= side :runner)
                             (runner? %)
                             (corp? %)))}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :suppress-checkpoint true
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "installed card")
                                             " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-installed
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

;; TrashInstalledCard - this may target the source card (itself)
(defmethod value :trash-installed [cost] (:cost/amount cost))
(defmethod label :trash-installed [cost]
  (str "trash " (quantify (value cost) "installed card")))
(defmethod payable? :trash-installed
  [state side eid card cost]
  (<= 0 (- (count (all-installed state side)) (value cost))))
(defmethod handler :trash-installed
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt {:msg/type :prompt_choose-installed-card-to-trash
              :msg/count (value cost)}
     :choices {:all true
               :max (value cost)
               :card #(and (installed? %)
                           (if (= side :runner)
                             (runner? %)
                             (corp? %)))}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :suppress-checkpoint true
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "installed card")
                                             " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-installed
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

;; TrashInstalledHardware
(defmethod value :hardware [cost] (:cost/amount cost))
(defmethod label :hardware [cost]
  (str "trash " (quantify (value cost) "installed piece") " of hardware"))
(defmethod payable? :hardware
  [state side eid card cost]
  (<= 0 (- (count (all-installed-runner-type state :hardware)) (value cost))))
(defmethod handler :hardware
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "installed piece") " of hardware to trash")
     :choices {:all true
               :max (value cost)
               :card (every-pred installed? hardware? (complement facedown?))}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :suppress-checkpoint true
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "installed piece")
                                             " of hardware"
                                             " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-hardware
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

;; TrashInstalledProgram
(defmethod value :program [cost] (:cost/amount cost))
(defmethod label :program [cost]
  (str "trash " (quantify (value cost) "installed program")))
(defmethod payable? :program
  [state side eid card cost]
  (<= 0 (- (count (all-installed-runner-type state :program)) (value cost))))
(defmethod handler :program
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "installed program") " to trash")
     :choices {:all true
               :max (value cost)
               :card (every-pred installed? program? (complement facedown?))}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :suppress-checkpoint true
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "installed program")
                                             " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-program
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

;; TrashInstalledResource
(defmethod value :resource [cost] (:cost/amount cost))
(defmethod label :resource [cost]
  (str "trash " (quantify (value cost) "installed resource")))
(defmethod payable? :resource
  [state side eid card cost]
  (<= 0 (- (count (all-installed-runner-type state :resource)) (value cost))))
(defmethod handler :resource
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "installed resource") " to trash")
     :choices {:all true
               :max (value cost)
               :card (every-pred installed? resource? (complement facedown?))}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :suppress-checkpoint true
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "installed resource")
                                             " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-resource
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

;; TrashInstalledConnection
(defmethod value :connection [cost] (:cost/amount cost))
(defmethod label :connection [cost]
  (str "trash " (quantify (value cost) "installed connection resource")))
(defmethod payable? :connection
  [state side eid card cost]
  (<= 0 (- (count (filter #(has-subtype? % "Connection") (all-active-installed state :runner))) (value cost))))
(defmethod handler :connection
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "installed connection resource") " to trash")
     :choices {:all true
               :max (value cost)
               :card (every-pred installed?
                                 resource?
                                 #(has-subtype? % "Connection")
                                 (complement facedown?))}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :suppress-checkpoint true
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "installed connection resource")
                                             " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-connection
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

;; TrashRezzedIce
(defmethod value :ice [cost] (:cost/amount cost))
(defmethod label :ice [cost]
  (str "trash " (quantify (value cost) "installed rezzed ice" "")))
(defmethod payable? :ice
  [state side eid card cost]
  (<= 0 (- (count (filter (every-pred installed? rezzed? ice?) (all-installed state :corp))) (value cost))))
(defmethod handler :ice
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "installed rezzed ice" "") " to trash")
     :choices {:all true
               :max (value cost)
               :card (every-pred installed? rezzed? ice?)}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :suppress-checkpoint true
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "installed rezzed ice" "")
                                             " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-ice
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

(defmethod value :bioroid-run-server [cost] (:cost/amount cost))
(defmethod label :bioroid-run-server [cost]
  (str "trash " (quantify (value cost) "rezzed Bioroid")))
(defmethod payable? :bioroid-run-server
  [state side eid card cost]
  (and (:run @state)
       (<= 0 (- (count (filter (every-pred installed? rezzed?
                                           (fn [x] (has-subtype? x "Bioroid"))
                                           (fn [x] (= (second (get-zone x)) (first (:server (:run @state))))))
                               (all-installed state :corp))) (value cost)))))
(defmethod handler :bioroid-run-server
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) " rezzed Bioroid" "") " to trash")
     :choices {:all true
               :max (value cost)
               :req (req (installed? target)
                              (rezzed? target)
                              (has-subtype? target "Bioroid")
                              (= (second (get-zone target)) (first (:server (:run @state)))))}
     :async true
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:cause :ability-cost
                                                             :unpreventable true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) " rezzed Bioroid" "")
                                              " (" (enumerate-str (map #(card-str state %) targets)) ")")
                               :paid/type :trash-bioroid
                               :paid/value (count async-result)
                               :paid/targets targets})))}
    card nil))

;; TrashFromDeck
(defmethod value :trash-from-deck [cost] (:cost/amount cost))
(defmethod label :trash-from-deck [cost]
  (str "trash " (quantify (value cost) "card") " from the top of your deck"))
(defmethod payable? :trash-from-deck
  [state side eid card cost]
  (<= 0 (- (count (get-in @state [side :deck])) (value cost))))
(defmethod handler :trash-from-deck
  [state side eid card cost]
  (wait-for (mill state side (make-eid state eid) side (value cost) {:suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "trashes " (quantify (count async-result) "card")
                             " from the top of "
                             (if (= :corp side) "R&D" "the stack"))
               :paid/type (if (= :corp side) :trash-from-rd :trash-from-stack)
               :paid/value (count async-result)
               :paid/targets async-result})))

;; TrashFromHand
(defmethod value :trash-from-hand [cost] (:cost/amount cost))
(defmethod label :trash-from-hand [cost]
  (str "trash " (quantify (value cost) "card") " from your hand"))
(defmethod payable? :trash-from-hand
  [state side eid card cost]
  (<= 0 (- (count (get-in @state [side :hand])) (value cost))))
(defmethod handler :trash-from-hand
  [state side eid card cost]
  (let [select-fn #(and ((if (= :corp side) corp? runner?) %)
                        (in-hand? %))
        hand (if (= :corp side) "HQ" "the grip")]
    (continue-ability
      state side
      {:prompt (str "Choose " (quantify (value cost) "card") " to trash")
       :choices {:all true
                 :max (value cost)
                 :card select-fn}
       :async true
       :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:unpreventable true :seen false :cause :ability-cost :suppress-checkpoint true})
                              (complete-payment
                                state side eid
                                {:paid/msg (str "trashes " (quantify (count async-result) "card")
                                               (when (and (= :runner side)
                                                          (pos? (count async-result)))
                                                 (str " (" (enumerate-str (map #(card-str state %) targets)) ")"))
                                               " from " hand)
                                 :paid/type (if (= :corp side) :trash-from-hq :trash-from-grip)
                                 :paid/value (count async-result)
                                 :paid/targets async-result})))}
      nil nil)))

;; RandomlyTrashFromHand
(defmethod value :randomly-trash-from-hand [cost] (:cost/amount cost))
(defmethod label :randomly-trash-from-hand [cost]
  (str "trash " (quantify (value cost) "card") " randomly from your hand"))
(defmethod payable? :randomly-trash-from-hand
  [state side eid card cost]
  (<= 0 (- (count (get-in @state [side :hand])) (value cost))))
(defmethod handler :randomly-trash-from-hand
  [state side eid card cost]
  (wait-for (discard-from-hand state side (make-eid state eid) side (value cost) {:suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "trashes " (quantify (count async-result) "card")
                              (when (= side :runner)
                                (str " (" (enumerate-cards async-result :sorted) ")"))
                             " randomly from "
                             (if (= :corp side) "HQ" "the grip"))
               :paid/type (if (= :corp side) :randomly-trash-from-hq :randomly-trash-from-grip)
               :paid/value (count async-result)
               :paid/targets async-result})))

;; RevealAndRandomlyTrashFromHand
(defmethod value :reveal-and-randomly-trash-from-hand [cost] (:cost/amount cost))
(defmethod label :reveal-and-randomly-trash-from-hand [cost]
  (str "trash " (quantify (value cost) "card") " randomly from your hand"))
(defmethod payable? :reveal-and-randomly-trash-from-hand
  [state side eid card cost]
  (<= 0 (- (count (get-in @state [side :hand])) (value cost))))
(defmethod handler :reveal-and-randomly-trash-from-hand
  [state side eid card cost]
  (let [to-trash (map #(assoc % :seen true) (take (value cost) (shuffle (get-in @state [side :hand]))))
        hand (if (= :corp side) "HQ" "the grip")]
    (wait-for (reveal state side (make-eid state eid) to-trash)
              (wait-for (trash-cards state side (make-eid state eid) to-trash
                                     {:unpreventable true :cause :ability-cost})
                        (complete-payment
                          state side eid
                          {:paid/msg (str "reveals and trashes " (quantify (count async-result) "card")
                                          " (" (enumerate-cards to-trash :sorted) ")"
                                          " from " hand)
                           :paid/type (if (= :corp side) :randomly-reveal-trash-from-hq :randomly-reveal-trash-from-grip)
                           :paid/value (count async-result)
                           :paid/targets async-result})))))

;; TrashEntireHand
(defmethod value :trash-entire-hand [cost] 1)
(defmethod label :trash-entire-hand [cost] "trash all cards in your hand")
(defmethod payable? :trash-entire-hand
  [state side eid card cost] true)
(defmethod handler :trash-entire-hand
  [state side eid card cost]
  (let [cards (get-in @state [side :hand])]
    (wait-for (trash-cards state side (make-eid state eid) cards {:unpreventable true :suppress-checkpoint true :cause :ability-cost})
              (complete-payment
                state side eid
                {:paid/msg (str "trashes all (" (count async-result) ") cards in "
                               (if (= :runner side) "[their] grip" "HQ")
                               (when (and (= :runner side)
                                          (pos? (count async-result)))
                                 (str " (" (enumerate-cards async-result :sorted) ")")))
                 :paid/type (if (= :corp side) :trash-all-cards-in-hq :trash-all-cards-in-grip)
                 :paid/value (count async-result)
                 :paid/targets async-result}))))

;; TrashHardwareFromHand
(defmethod value :trash-hardware-from-hand [cost] (:cost/amount cost))
(defmethod label :trash-hardware-from-hand [cost]
  (str "trash " (quantify (value cost) "piece") " of hardware in the grip"))
(defmethod payable? :trash-hardware-from-hand
  [state side eid card cost]
  (<= 0 (- (count (filter hardware? (get-in @state [:runner :hand]))) (value cost))))
(defmethod handler :trash-hardware-from-hand
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "piece") " of hardware to trash")
     :async true
     :choices {:all true
               :max (value cost)
               :card (every-pred hardware? in-hand?)}
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:unpreventable true :suppress-checkpoint true :cause :ability-cost})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "piece")
                                             " of hardware"
                                             " (" (enumerate-cards targets :sorted) ")"
                                             " from [their] grip")
                               :paid/type :trash-hardware-in-grip
                               :paid/value (count async-result)
                               :paid/targets async-result})))}
    nil nil))

;; TrashProgramFromHand
(defmethod value :trash-program-from-hand [cost] (:cost/amount cost))
(defmethod label :trash-program-from-hand [cost]
  (str "trash " (quantify (value cost) "program") " in the grip"))
(defmethod payable? :trash-program-from-hand
  [state side eid card cost]
  (<= 0 (- (count (filter program? (get-in @state [:runner :hand]))) (value cost))))
(defmethod handler :trash-program-from-hand
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "program") " to trash")
     :async true
     :choices {:all true
               :max (value cost)
               :card (every-pred program? in-hand?)}
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:unpreventable true :cause :ability-cost :suppress-checkpoint true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "program")
                                             " (" (enumerate-cards targets :sorted) ")"
                                             " from the grip")
                               :paid/type :trash-program-in-grip
                               :paid/value (count async-result)
                               :paid/targets async-result})))}
    nil nil))

;; TrashResourceFromHand
(defmethod value :trash-resource-from-hand [cost] (:cost/amount cost))
(defmethod label :trash-resource-from-hand [cost]
  (str "trash " (quantify (value cost) "resource") " in the grip"))
(defmethod payable? :trash-resource-from-hand
  [state side eid card cost]
  (<= 0 (- (count (filter resource? (get-in @state [:runner :hand]))) (value cost))))
(defmethod handler :trash-resource-from-hand
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "resource") " to trash")
     :async true
     :choices {:all true
               :max (value cost)
               :card (every-pred resource? in-hand?)}
     :effect (effect (wait-for (trash-cards state side (make-eid state eid) targets {:unpreventable true :cause :ability-cost :suppress-checkpoint true})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "trashes " (quantify (count async-result) "resource")
                                             " (" (enumerate-cards targets :sorted) ")"
                                             " from the grip")
                               :paid/type :trash-resource-in-hq
                               :paid/value (count async-result)
                               :paid/targets async-result})))}
    nil nil))

;; NetDamage
(defmethod value :net [cost] (:cost/amount cost))
(defmethod label :net [cost] (str "suffer " (value cost) " net damage"))
(defmethod payable? :net
  [state side eid card cost]
  (<= (value cost) (count (get-in @state [:runner :hand]))))
(defmethod handler :net
  [state side eid card cost]
  (wait-for (damage state side (make-eid state eid) :net (value cost) {:unpreventable true :card card :suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "suffers " (count async-result) " net damage")
               :paid/type :net
               :paid/value (count async-result)
               :paid/targets async-result})))

;; MeatDamage
(defmethod value :meat [cost] (:cost/amount cost))
(defmethod label :meat [cost] (str "suffer " (value cost) " meat damage"))
(defmethod payable? :meat
  [state side eid card cost]
  (<= (value cost) (count (get-in @state [:runner :hand]))))
(defmethod handler :meat
  [state side eid card cost]
  (wait-for (damage state side (make-eid state eid) :meat (value cost) {:unpreventable true :card card :suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "suffers " (count async-result) " meat damage")
               :paid/type :meat
               :paid/value (count async-result)
               :paid/targets async-result})))

;; BrainDamage
(defmethod value :brain [cost] (:cost/amount cost))
(defmethod label :brain [cost] (str "suffer " (value cost) " core damage"))
(defmethod payable? :brain
  [state side eid card cost]
  (<= (value cost) (count (get-in @state [:runner :hand]))))
(defmethod handler :brain
  [state side eid card cost]
  (wait-for (damage state side (make-eid state eid) :brain (value cost) {:unpreventable true :card card :suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "suffers " (count async-result) " core damage")
               :paid/type :core
               :paid/value (count async-result)
               :paid/targets async-result})))

;; ShuffleInstalledToDeck
(defmethod value :shuffle-installed-to-stack [cost] (:cost/amount cost))
(defmethod label :shuffle-installed-to-stack [cost]
  (str "shuffle " (quantify (value cost) "installed card") " into your deck"))
(defmethod payable? :shuffle-installed-to-stack
  [state side eid card cost]
  (<= 0 (- (count (all-installed state side)) (value cost))))
(defmethod handler :shuffle-installed-to-stack
  [state side eid card cost]
  (continue-ability
    state :runner
    {:prompt (str "Choose " (quantify (value cost) "installed card")
                  " to shuffle into " (if (= :corp side) "R&D" "the stack"))
     :choices {:max (value cost)
               :all true
               :card (every-pred installed? (if (= :corp side) corp? runner?))}
     :async true
     :effect (effect (let [cards (keep #(move state side % :deck {:shuffled true}) targets)]
                    (shuffle! state side :deck)
                    (complete-payment
                      state side eid
                      {:paid/msg (str "shuffles " (quantify (count cards) "card")
                                     (when (= :runner side)
                                       (str " (" (enumerate-cards cards :sorted) ")"))
                                     " into " (if (= :corp side) "R&D" "the stack"))
                       :paid/type (if (= :corp side) :shuffle-installed-to-rd :shuffle-installed-to-stack)
                       :paid/value (count cards)
                       :paid/targets cards})))}
    nil nil))

;; AddInstalledToBottomOfDeck
(defmethod value :add-installed-to-bottom-of-deck [cost] (:cost/amount cost))
(defmethod label :add-installed-to-bottom-of-deck [cost]
  (str "add " (quantify (value cost) "installed card") " to the bottom of your deck"))
(defmethod payable? :add-installed-to-bottom-of-deck
  [state side eid card cost]
  (<= 0 (- (count (all-installed state side)) (value cost))))
(defmethod handler :add-installed-to-bottom-of-deck
  [state side eid card cost]
  (let [deck (if (= :corp side) "R&D" "the stack")]
    (continue-ability
      state side
      {:prompt (str "Choose " (quantify (value cost) "installed card")
                    " to move to the bottom of " deck)
       :choices {:max (value cost)
                 :all true
                 :card (every-pred installed? (if (= :corp side) corp? runner?))}
       :async true
       :effect (effect
                 (let [cards (vec (keep #(move state side % :deck) targets))]
                   (complete-payment
                     state side eid
                     {:paid/msg (str "adds " (quantify (count cards) "installed card")
                                  " to the bottom of " deck
                                  " (" (enumerate-str (map #(card-str state %) targets)) ")")
                      :paid/type (if (= :corp side) :add-installed-to-bottom-of-rd :add-installed-to-bottom-of-stack)
                      :paid/value (count cards)
                      :paid/targets cards})))}
      nil nil)))

;; TurnHostedMatryoshkaFacedown
(defmethod value :turn-hosted-matryoshka-facedown [cost] (:cost/amount cost))
(defmethod label :turn-hosted-matryoshka-facedown [cost]
  (str "turn " (quantify (value cost) "hosted cop" "y" "ies") " of Matryoshka facedown"))
(defmethod payable? :turn-hosted-matryoshka-facedown
  [state side eid card cost]
  (<= (value cost)
      (count (filter #(and (not (facedown? %)) (= (:title %) "Matryoshka"))
                     (:hosted (get-card state card))))))
(defmethod handler :turn-hosted-matryoshka-facedown
  [state side eid card cost]
  (let [pred #(and (not (facedown? %)) (= (:title %) "Matryoshka"))
        selected (take (value cost) (filter pred (:hosted (get-card state card))))]
    (doseq [c selected]
      (flip-facedown state side c))
    (complete-payment
      state side eid
      {:paid/msg (str "turns "(quantify (value cost) "hosted cop" "y" "ies")
                      " of Matryoshka facedown")
       :paid/type :turn-hosted-matryoshka-facedown
       :paid/value (value cost)
       :paid/targets selected})))

;; AddRandomToBottom
(defmethod value :add-random-from-hand-to-bottom-of-deck [cost] (:cost/amount cost))
(defmethod label :add-random-from-hand-to-bottom-of-deck [cost]
  (str "add " (quantify (value cost) "random card") " to the bottom of your deck"))
(defmethod payable? :add-random-from-hand-to-bottom-of-deck
  [state side eid card cost]
  (<= (value cost) (count (get-in @state [side :hand]))))
(defmethod handler :add-random-from-hand-to-bottom-of-deck
  [state side eid card cost]
  (let [deck (if (= :corp side) "R&D" "the stack")
        hand (get-in @state [side :hand])
        chosen (take (value cost) (shuffle hand))]
    (doseq [c chosen]
      (move state side c :deck))
    (complete-payment
      state side eid
      {:paid/msg (str "adds " (quantify (value cost) "random card")
                     " to the bottom of " deck)
       :paid/type (if (= :corp side) :add-random-from-hand-to-bottom-of-rd :add-random-from-hand-to-bottom-of-stack)
       :paid/value (value cost)
       :paid/targets chosen})))

;; AddHostedToHQ
(defmethod value :hosted-to-hq [cost] (:cost/amount cost))
(defmethod label :hosted-to-hq [cost]
  (str "add " (quantify (value cost) "hosted card") " to HQ"))
(defmethod payable? :hosted-to-hq
  [state side eid card cost]
  (<= 0 (- (count (filter corp? (:hosted (get-card state card)))) (value cost))))
(defmethod handler :hosted-to-hq
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (quantify (value cost) "card") " hosted on " (:title card)
                  " to add to HQ")
     :choices {:max (value cost)
               :all true
               :req (req (corp? target)
                              (same-card? (:host target) card))}
     :async true
     :effect (effect (let [cards (keep #(move state :corp % :hand) targets)]
                    (complete-payment
                      state side eid
                      {:paid/msg (str "adds " (quantify (count cards) "hosted card")
                                      " to HQ (" (enumerate-cards cards :sorted) ")")
                       :paid/type :hosted-to-hq
                       :paid/value (count cards)
                       :paid/targets cards})))}
    card nil))

;; AnyAgendaCounter
(defmethod value :any-agenda-counter [cost] (:cost/amount cost))
(defmethod label :any-agenda-counter [cost] "any agenda counter")
(defmethod payable? :any-agenda-counter
  [state side eid card cost]
  (<= 0 (- (reduce + (map #(get-counters % :agenda) (get-in @state [:corp :scored]))) (value cost))))
(defmethod handler :any-agenda-counter
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt "Choose an agenda with a counter"
     :choices {:card #(and (agenda? %)
                           (is-scored? state side %)
                           (pos? (get-counters % :agenda)))}
     :async true
     :effect (effect (wait-for (add-counter state side (make-eid state eid) target :agenda (- (value cost)) {:suppress-checkpoint true})
                            (queue-event state :agenda-counter-spent {:value (value cost)})
                            (complete-payment
                              state side eid
                              {:paid/msg (str "spends "
                                              (quantify (value cost) "hosted agenda counter")
                                              " from on " (:title target))
                               :paid/type :agenda-counter
                               :paid/value (value cost)
                               :paid/targets [target]})))}
    nil nil))

;; AnyVirusCounter
(defmethod value :any-virus-counter [cost] (:cost/amount cost))
(defmethod label :any-virus-counter [cost]
  (str "any " (quantify (value cost) "virus counter")))
(defmethod payable? :any-virus-counter
  [state side eid card cost]
  (<= 0 (- (number-of-virus-counters state) (value cost))))
(defmethod handler :any-virus-counter
  [state side eid card cost]
  (wait-for [{:keys [msg number targets]} (resolve-ability state side (make-eid state eid) (pick-virus-counters-to-spend (value cost)) card nil)]
    (complete-payment
      state side eid
      {:paid/msg (str "spends " msg)
       :paid/type :virus-counter
       :paid/value number
       :paid/targets targets})))

;; AdvancementCounter
(defmethod value :advancement [cost] (:cost/amount cost))
(defmethod label :advancement [cost]
  (if (< 1 (value cost))
    (quantify (value cost) "hosted advancement counter")
    "hosted advancement counter"))
(defmethod payable? :advancement
  [state side eid card cost]
  (<= 0 (- (get-counters card :advancement) (value cost))))
(defmethod handler :advancement
  [state side eid card cost]
  (wait-for (add-prop state side (make-eid state eid) card :advance-counter (- (value cost)) {:placed true :suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "spends "
                              (quantify (value cost) "hosted advancement counter")
                              " from on " (:title card))
               :paid/type :advancement-counter
               :paid/value (value cost)
               :paid/targets [card]})))

;; AgendaCounter
(defmethod value :agenda [cost] (:cost/amount cost))
(defmethod label :agenda [cost]
  (if (< 1 (value cost))
    (quantify (value cost) "hosted agenda counter")
    "hosted agenda counter"))
(defmethod payable? :agenda
  [state side eid card cost]
  (<= 0 (- (get-counters card :agenda) (value cost))))
(defmethod handler :agenda
  [state side eid card cost]
  (wait-for (add-counter state side (make-eid state eid) card :agenda (- (value cost)) {:suppress-checkpoint true})
            (queue-event state :agenda-counter-spent {:value (value cost)})
            (complete-payment
              state side eid
              {:paid/msg (str "spends "
                              (quantify (value cost) "hosted agenda counter")
                              " from on " (:title card))
               :paid/type :agenda-couner
               :paid/value (value cost)
               :paid/targets [card]})))

;; PowerCounter
(defmethod value :power [cost] (:cost/amount cost))
(defmethod label :power [cost]
  (if (< 1 (value cost))
    (quantify (value cost) "hosted power counter")
    "hosted power counter"))
(defmethod payable? :power
  [state side eid card cost]
  (<= 0 (- (get-counters card :power) (value cost))))
(defmethod handler :power
  [state side eid card cost]
  (wait-for (add-counter state side (make-eid state eid) card :power (- (value cost)) {:suppress-checkpoint true})
            (complete-payment
              state side eid
              {:paid/msg (str "spends "
                              (quantify (value cost) "hosted power counter")
                              " from on " (:title card))
               :paid/type :power-counter
               :paid/value (value cost)
               :paid/targets [card]})))

;; XPowerCounter
(defmethod value :x-power-counter [_] 0)
(defmethod label :x-power-counter [_] "X hosted power counters")
(defmethod payable? :x-power-counter
  [state side eid card cost]
  (pos? (get-counters card :power)))
(defmethod handler :x-power-counter
  [state side eid card cost]
  (continue-ability
    state side
    {:async true
     :prompt "How many hosted power counters do you want to spend?"
     :choices {:number (effect (get-counters card :power))}
     :effect
     (effect (let [cost target]
            (wait-for (add-counter state side (make-eid state eid) card :power (- cost) {:suppress-checkpoint true})
                      (complete-payment
                        state side eid
                        {:paid/msg (str "spends "
                                       (quantify cost "hosted power counter")
                                       " from on " (:title card))
                         :paid/type :power-counter
                         :paid/value cost
                         :paid/targets [card]}))))}
    card nil))

;; VirusCounter
(defmethod value :virus [cost] (:cost/amount cost))
(defmethod label :virus [cost]
  (if (< 1 (value cost))
    (quantify (value cost) "hosted virus counter")
    "hosted virus counter"))
(defmethod payable? :virus
  [state side eid card cost]
  (<= 0 (- (+ (get-counters card :virus)
              (->> (all-active-installed state :runner)
                   (filter #(= "Hivemind" (:title %)))
                   (map #(get-counters % :virus))
                   (reduce +)))
           (value cost))))
(defmethod handler :virus
  [state side eid card cost]
  (if (pos? (->> (all-active-installed state :runner)
                 (filter #(= "Hivemind" (:title %)))
                 (keep #(get-counters % :virus))
                 (reduce +)))
    (wait-for [{:keys [msg number targets]} (resolve-ability state side (make-eid state eid) (pick-virus-counters-to-spend card (value cost)) card nil)]
      (complete-payment
        state side eid
        {:paid/msg (str "spends " msg)
         :paid/type :virus-counter
         :paid/value number
         :paid/targets targets}))
    (let [title (:title card)]
      (wait-for (add-counter state side (make-eid state eid) card :virus (- (value cost)) {:suppress-checkpoint true})
                (complete-payment
                  state side eid
                  {:paid/msg (str "spends "
                                  (quantify (value cost) "hosted virus counter")
                                  " from on " title)
                   :paid/type :virus-counter
                   :paid/value (value cost)
                   :paid/targets [card]})))))

;; DerezOtherHarmonic - this may NOT target the source card (itself)
(defmethod value :derez-other-harmonic [cost] (:cost/amount cost))
(defmethod label :derez-other-harmonic [cost]
  (str "derez " (value cost) " Harmonic ice"))
(defmethod payable? :derez-other-harmonic
  [state side eid card cost]
  (<= 0 (- (count (filter #(and (rezzed? %)
                                (has-subtype? % "Harmonic")
                                (not (same-card? card %)))
                          (all-active-installed state :corp))) (value cost))))
(defmethod handler :derez-other-harmonic
  [state side eid card cost]
  (continue-ability
    state side
    {:prompt (str "Choose " (value cost) " Harmonic ice to derez")
     :choices {:all true
               :max (value cost)
               :card #(and (rezzed? %)
                           (not (same-card? % card))
                           (has-subtype? % "Harmonic"))}
     :async true
     ;; TODO - once derez is async, fix this
     :effect (effect (wait-for
                    (derez state side (make-eid state eid) targets {:suppress-checkpoint true :no-msg true})
                    (complete-payment
                      state side eid
                      {:paid/msg (str "derezzes " (count targets)
                                      " Harmonic ice (" (enumerate-str (map #(card-str state %) targets)) ")")
                       :paid/type :derez-harmonic
                       :paid/value (count targets)
                       :paid/targets targets})))}
    card nil))
