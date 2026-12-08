(ns game.core.schemas
  "this must not pull in any game.core namespaces, it's gotta be standalone"
  (:refer-clojure :exclude [assert])
  (:require
   [clojure.string :as str]
   [clojure.test.check.generators :as gen]
   [malli.core :as m]
   [malli.error :as me]
   [malli.registry :as mr]
   [malli.util :as mu])
  #?(:cljs (:require-macros [game.core.schemas])))

(mr/set-default-registry!
  (merge
    (m/default-schemas)
    (mu/schemas)))

#?(:clj
   (defmacro assert
     "malli schema assert that throws an ex-info. schema comes last to allow for threading"
     [value schema]
     `(let [schema# ~schema
            value# ~value]
        (if (m/validate schema# value#)
          value#
          (let [msg# (->> (me/humanize (m/explain schema# value#))
                          (map pr-str)
                          (str/join \newline))]
            (throw (ex-info msg# {:schema '~(if (:ns &env) schema (symbol (resolve schema)))
                                  :value value#})))))))

;; engine schemas
(def non-neg-int
  (m/schema [:int {:min 0}]))

(def common-zones
  (m/schema
    [:cat {:gen/fmap vec}
     [:enum {:error/message "Invalid zone"}
      :deck :hand :discard
      :set-aside :play-area :scored :rfg :destroyed :host :onhost]]))

(def runner-zones
  (m/schema
    [:or common-zones
     [:cat {:gen/fmap vec}
      [:= :rig] [:enum :facedown :hardware :program :resource]]]))

(def corp-zones
  (m/schema
    [:or common-zones
     [:cat {:gen/fmap vec
            :registry {::central [:enum :archives :rd :hq]
                       ::remote [:keyword {:gen/gen (gen/fmap #(keyword (str "remote" %)) gen/nat)}]}}
      [:= :servers] [:or ::central ::remote] [:enum :content :ices]]]))

(def BaseCard
  (m/schema
   [:map
    [:abilities {:optional true} [:maybe [:sequential :map]]]
    [:cid [:or :string [:int {:min -1}]]]
    [:code :string]
    [:cycle_code :string]
    [:implementation {:optional true} [:maybe [:or :string [:= :full]]]]
    [:normalizedtitle :string]
    [:printed-title {:optional true} :string]
    [:set_code :string]
    [:side [:enum "Corp" "Runner"]]
    [:subtype [:maybe :string]]
    [:subtypes [:sequential :string]]
    [:title :string]]))

(defn optional-or-nil-keys
  [?schema]
  (let [mapper (fn [e] (-> e
                         (update 1 assoc :optional true)
                         (update 2 #(if (= :maybe (m/type %)) % (m/schema [:maybe %])))))]
    (mu/transform-entries ?schema #(map mapper %) nil)))

(def RawCard
  (m/schema
    (optional-or-nil-keys BaseCard)))

(def AgendaCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Agenda"]]
      [:agendapoints non-neg-int]
      [:side [:= "Corp"]]
      [:zone corp-zones]]]))

(def AssetCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Asset"]]
      [:cost non-neg-int]
      [:side [:= "Corp"]]
      [:trash non-neg-int]
      [:zone corp-zones]]]))

(def EventCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Event"]]
      [:cost non-neg-int]
      [:side [:= "Runner"]]
      [:zone runner-zones]]]))

(def HardwareCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Hardware"]]
      [:cost non-neg-int]
      [:side [:= "Runner"]]
      [:zone runner-zones]]]))

(def IceCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "ICE"]]
      [:cost non-neg-int]
      [:side [:= "Corp"]]
      [:strength non-neg-int]
      [:subtype :string]
      [:zone corp-zones]]]))

(def IdentityCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Identity"]]
      [:minimumdecksize non-neg-int]
      [:subtype :string]]]))

(def OperationCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Operation"]]
      [:cost non-neg-int]
      [:side [:= "Corp"]]
      [:zone corp-zones]]]))

(def ProgramCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Program"]]
      [:cost non-neg-int]
      [:memoryunits non-neg-int]
      [:side [:= "Runner"]]
      [:strength non-neg-int]
      [:zone runner-zones]]]))

(def ResourceCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Resource"]]
      [:cost non-neg-int]
      [:side [:= "Runner"]]
      [:zone runner-zones]]]))

(def UpgradeCard
  (m/schema
    [:merge BaseCard
     [:map
      [:type [:= "Upgrade"]]
      [:cost non-neg-int]
      [:side [:= "Corp"]]
      [:trash non-neg-int]
      [:zone corp-zones]]]))

(def CounterCard
  (m/schema
    [:map
     [:type [:= "Counter"]]
     [:cid [:or :string :int]]
     [:code :string]
     [:implementation {:optional true} [:maybe [:or :string [:= :full]]]]
     [:printed-title {:optional true} :string]
     [:side [:enum "Corp" "Runner"]]]))

(def Card
  (m/schema
    [:multi {:dispatch :type}
     ["Agenda" AgendaCard]
     ["Asset" AssetCard]
     ["Event" EventCard]
     ["Hardware" HardwareCard]
     ["ICE" IceCard]
     ["Identity" IdentityCard]
     ["Operation" OperationCard]
     ["Program" ProgramCard]
     ["Resource" ResourceCard]
     ["Upgrade" UpgradeCard]
     ["Counter" CounterCard]]))

(def Cost
  (m/schema
   [:map {:closed true}
    [:cost/type :keyword]
    [:cost/amount non-neg-int]
    [:cost/additional :boolean]
    [:cost/stealth [:maybe [:or non-neg-int [:enum :all-stealth]]]]
    [:cost/maximum [:maybe [:or non-neg-int fn?]]]
    [:cost/offset [:maybe non-neg-int]]
    [:cost/args [:maybe :map]]]))

(def PickCounters
  (m/schema
   [:map {:closed true}
    [:pick-counters/type [:enum :credit-pool :bad-publicity :card]]
    [:value non-neg-int]
    [:title {:optional true} :string]]))

(def payment-types
  [:add-installed-to-bottom-of-deck
   :add-random-from-hand-to-bottom-of-deck
   :advancement
   :agenda
   :any-agenda-counter
   :any-virus-counter
   :bioroid-run-server
   :brain
   :click
   :connection
   :credit
   :default
   :derez-other-harmonic
   :expend
   :forfeit
   :forfeit-or-trash-x-from-hand
   :forfeit-self
   :gain-tag
   :hardware
   :hosted-to-hq
   :ice
   :lose-click
   :meat
   :net
   :power
   :program
   :randomly-trash-from-hand
   :remove-from-game
   :resource
   :return-to-hand
   :reveal-and-randomly-trash-from-hand
   :rfg-program
   :shuffle-installed-to-stack
   :tag
   :tag-or-bad-pub
   :trash-can
   :trash-entire-hand
   :trash-from-stack
   :trash-from-grip
   :trash-from-rd
   :trash-from-hq
   :trash-hardware-from-hand
   :trash-installed
   :trash-other-installed
   :trash-program-from-hand
   :trash-resource-from-hand
   :trash-self
   :turn-hosted-matryoshka-facedown
   :virus
   :x-credits
   :x-power-counter
   :x-tags])

(def Paid
  (m/schema
   [:map {:closed true}
    [:paid/type [:keyword #_{:gen/elements payment-types}]]
    [:paid/side [:enum :corp :runner]]
    [:paid/msg {:optional true} :string]
    [:paid/value non-neg-int]
    [:paid/x-value {:optional true} non-neg-int]
    [:paid/targets {:optional true} [:maybe [:sequential [:or PickCounters Card RawCard]]]]]))

(def Eid
  (m/schema
   [:map {:closed true}
    [:eid non-neg-int]
    [:source {:optional true} [:maybe Card]]
    [:source-type {:optional true} :keyword]
    [:source-info {:optional true}
     [:maybe [:map {:closed true}
              [:ability-idx {:optional true} non-neg-int]
              [:ability-targets [:maybe [:sequential :any]]]]]]
    [:action {:optional true} [:maybe [:or :keyword :string]]]
    [:additional-costs {:optional true} [:maybe [:sequential Cost]]]
    [:cost-paid {:optional true} [:maybe [:map-of :keyword Paid]]]
    [:latest-payment-str {:optional true} [:maybe :string]]
    [:result {:optional true} :any]]))

(def Ability
  (m/schema
   [:schema {:registry
             {::msg-core [:or :string fn? [:enum :cost]]
              ::msg [:or
                     [:ref ::msg-core]
                     [:map
                      [:corp {:optional true} [:maybe [:ref ::msg-core]]]
                      [:runner {:optional true} [:maybe [:ref ::msg-core]]]]]
              ::cigs [:or fn?
                      [:map {:closed true}
                       [:req fn?]
                       [:silent {:optional true} [:maybe [:or :boolean fn?]]]
                       [:pay-cost {:optional true} [:maybe :boolean]]]]
              ::choices [:or fn?
                         [:enum :credit :counter]
                         [:sequential [:or Card :string [:map [:msg/type :keyword]] :nil]]
                         [:map
                          [:number fn?]
                          [:default {:optional true} fn?]]
                         [:map
                          [:card {:optional true} fn?]
                          [:req {:optional true} fn?]
                          [:all {:optional true} [:or :boolean fn?]]
                          [:min {:optional true} [:or non-neg-int fn?]]
                          [:max {:optional true} [:or non-neg-int fn?]]
                          [:not-self {:optional true} :boolean]]]
              ::waiting-prompt [:maybe [:or :boolean [:map [:msg/type :keyword]]]]
              ::prompt [:or :string [:map [:msg/type :keyword]] fn?]
              ::once [:maybe [:enum :per-turn :per-run :per-encounter]]
              ::ability
              [:map {:closed true}
               [:req {:optional true} [:maybe fn?]]
               [:effect {:optional true} [:maybe fn?]]
               [:cancel-effect {:optional true} [:maybe [:ref ::ability]]]
               [:msg {:optional true} [:maybe [:ref ::msg]]]
               [:implementation {:optional true} :string]
               [:eid {:optional true} Eid]
               [:ability-name {:optional true} :string]
               [:trash? {:optional true} :boolean]
               [:show-discard {:optional true} :boolean]
               [:show-opponent-discard {:optional true} :boolean]
               [:action {:optional true} :boolean]
               [:cost-label {:optional true} [:maybe [:or :string fn?]]]
               ;; icebreakers
               [:break-req {:optional true} fn?]
               [:break {:optional true} [:or non-neg-int fn?]]
               [:breaks {:optional true} [:set :string]]
               [:break-cost {:optional true} [:maybe [:or non-neg-int Cost [:sequential Cost]]]]
               [:auto-break-sort {:optional true} [:maybe non-neg-int]]
               [:break-cost-bonus {:optional true} [:maybe fn?]]
               [:pump {:optional true} non-neg-int]
               [:pump-bonus {:optional true} [:maybe fn?]]
               [:auto-pump-sort {:optional true} [:maybe non-neg-int]]
               [:auto-pump-ignore {:optional true} [:maybe :boolean]]
               [:heap-breaker-pump {:optional true} [:or non-neg-int :keyword]]
               [:heap-breaker-break {:optional true} [:or non-neg-int :keyword]]
               [:auto-break-creds-per-sub {:optional true} [:maybe non-neg-int]]
               ;; subroutine
               [:dynamic {:optional true} [:maybe :keyword]]
               [:fired {:optional true} [:maybe :boolean]]
               [:cost-bonus {:optional true} [:maybe [:or non-neg-int fn?]]]
               [:base-play-cost {:optional true} [:maybe [:or Cost [:sequential Cost]]]]
               [:play-cost-bonus {:optional true} [:maybe fn?]]
               [:condition {:optional true} :keyword]
               [:display-side {:optional true} [:enum :corp :runner]]
               [:change-in-game-state {:optional true} [:ref ::cigs]]
               [:automatic {:optional true} :keyword]
               [:rfg-instead-of-trashing {:optional true} :boolean]
               [:trash-after-resolving {:optional true} :boolean]
               [:unregister-once-resolved {:optional true} :boolean]
               [:once-per-instance {:optional true} :boolean]
               [:offer-bad-pub? {:optional true} [:maybe non-neg-int]]
               [:keep-menu-open {:optional true} [:or :keyword :boolean]]
               [:cost {:optional true} [:maybe [:sequential Cost]]]
               [:fake-cost {:optional true} [:maybe [:sequential Cost]]]
               [:label {:optional true} [:maybe [:or :string fn?]]]
               [:async {:optional true} true?]
               [:player {:optional true} [:enum :corp :runner]]
               [:prompt {:optional true} [:ref ::prompt]]
               [:prompt-type {:optional true} :keyword]
               [:waiting-prompt {:optional true} [:ref ::waiting-prompt]]
               [:card {:optional true} [:maybe Card]]
               [:cards {:optional true} [:sequential Card]]
               [:choices {:optional true} [:ref ::choices]]
               [:not-distinct {:optional true} :boolean]
               [:cancel {:optional true} [:maybe [:ref ::ability]]]
               [:interactive {:optional true} [:maybe [:or :boolean fn?]]]
               [:silent {:optional true} [:maybe [:or :boolean fn?]]]
               [:once {:optional true} [:maybe [:enum :per-turn :per-run :per-encounter]]]
               [:once-key {:optional true} :keyword]
               [:install-req {:optional true} fn?]
               [:legal-zones {:optional true} [:sequential :string]]
               [:makes-run {:optional true} :boolean]
               [:when-inactive {:optional true} :boolean]
               [:additional-ability {:optional true} [:maybe [:ref ::ability]]]
               [:location {:optional true} :keyword]
               [:source {:optional true} [:or :string :uuid]] ;; wtf
               [:cid {:optional true} :string] ;; wtf
               [:skippable {:optional true} :boolean]
               [:autoresolve {:optional true} [:or :boolean fn?]]
               [:optional {:optional true} [:ref ::optional]]
               [:psi {:optional true} [:ref ::psi]]
               [:trace {:optional true} [:ref ::trace]]]
              ::psi
              [:map {:closed true}
               [:req {:optional true} fn?]
               [:equal {:optional true} [:ref ::ability]]
               [:once {:optional true} [:ref ::once]]
               [:not-equal {:optional true} [:ref ::ability]]]
              ::trace
              [:map {:closed true}
               [:req {:optional true} fn?]
               [:label {:optional true} [:maybe :string]]
               [:msg {:optional true} [:ref ::msg]]
               [:base [:or non-neg-int fn?]]
               [:successful {:optional true} [:ref ::ability]]
               [:unsuccessful {:optional true} [:ref ::ability]]
               [:kicker {:optional true} [:ref ::ability]]
               [:kicker-min {:optional true} non-neg-int]]
              ::optional
              [:map {:closed true}
               [:req {:optional true} fn?]
               [:prompt [:ref ::prompt]]
               [:waiting-prompt {:optional true} [:ref ::waiting-prompt]]
               [:once {:optional true} [:ref ::once]]
               [:change-in-game-state {:optional true} [:ref ::cigs]]
               [:interactive {:optional true} [:maybe [:or :boolean fn?]]]
               [:player {:optional true} [:enum :corp :runner]]
               [:yes-ability {:optional true} [:ref ::ability]]
               [:no-ability {:optional true} [:ref ::ability]]
               [:end-effect {:optional true} fn?]
               [:autoresolve {:optional true} [:or :boolean fn?]]]}}
    [:ref ::ability]]))

;; i18n schemas
(def title
  (m/schema [:string #_{:gen/gen (gen/elements (keys @cards/all-cards))}]))

(def server
  (m/schema
    [:or
     [:string {:gen/gen (gen/one-of [(gen/elements ["Archives" "HQ" "R&D"])
                                     (gen/fmap #(str "Server " %) (gen/fmap inc gen/nat))])}]
     [:keyword {:gen/gen (gen/one-of [(gen/elements [:archives :hq :rd])
                                      (gen/fmap #(keyword (str "remote" %)) gen/nat)])}]]))

;; standalone
(def $username [:username :string])
(def $do-ability [:do-ability :string])
(def $payment [:payment :string])

;; map entry

(def $add-count [:add-count non-neg-int])
(def $bonus [:bonus non-neg-int])
(def $card-str [:card-str Card])
(def $card-str2 [:card-str2 Card])
(def $card-strs [:card-strs [:sequential {:gen/min 1} Card]])
(def $cards [:cards non-neg-int])
(def $choice [:choice :string])
(def $count [:count non-neg-int])
(def $credits [:credits non-neg-int])
(def $damage [:damage [:or :string :keyword]])
(def $discount [:discount non-neg-int])
(def $position [:position non-neg-int])
(def $seen [:seen [:sequential {:gen/min 1} [:or Card RawCard]]])
(def $server [:server server])
(def $server-n [:server-n non-neg-int])
(def $subroutines [:subroutines [:sequential :string]])
(def $title [:title [:or title Card RawCard]])
(def $title2 [:title2 [:or title Card RawCard]])
(def $titles [:titles [:sequential {:gen/min 1} [:or title Card RawCard]]])
(def $top-count [:top-count non-neg-int])
(def $turn [:turn non-neg-int])
(def $turns [:turns non-neg-int])
(def $unseen-cnt [:unseen-cnt non-neg-int])
(def $value [:value non-neg-int])

;; prompts
(def $card [:card :string])
(def $current [:current non-neg-int])
(def $max [:max non-neg-int])
(def $min [:min non-neg-int])
(def $total [:total non-neg-int])

(def effect-registry (atom {}))
(defn set-effect-ns
  [[k & args]]
  (into [(keyword "effect" (name k))] args))
(defn register-effect
  [kw & kvs]
  (let [schema (into [:map] (mapv set-effect-ns kvs))]
    (swap! effect-registry assoc kw (m/schema schema)))
  kw)

;; generic

(register-effect :do-nothing)
(register-effect :select $card-str)
(register-effect :play-card $title)
(register-effect :play-card-no-additional-costs $title)

;; trashing

(register-effect :trash-self)
(register-effect :trash-card $card-str)
(register-effect :trash-card-at-no-cost $card-str)
(register-effect :trash-n-cards $count)
(register-effect :trash-n-cards-from-hq $count)
(register-effect :trash-cards-from-hq $count $card-strs)
(register-effect :trash-cards $count $card-strs)
(register-effect :trash-accessed-card $title)
(register-effect :trash-all-cards-in-grip)
(register-effect :trash-all-agendas-by-type)
(register-effect :trash-all-assets-by-type)
(register-effect :trash-all-events-by-type)
(register-effect :trash-all-hardware-by-type)
(register-effect :trash-all-ice-by-type)
(register-effect :trash-all-operations-by-type)
(register-effect :trash-all-resource-by-type)
(register-effect :trash-all-upgrade-by-type)
(register-effect :trash-all-cards-in-server-at-no-cost $server)

;; credits

(register-effect :gain-credits $count)
(register-effect :corp-gains-credits $count)
(register-effect :runner-gains-credits $count)

;; drawing cards

(register-effect :draw-cards $count)

;; clicks

(register-effect :gain-clicks $count)
(register-effect :lose-clicks $count)

;; tags

(register-effect :avoid-tags $count)
(register-effect :give-tags $count)
(register-effect :take-tags $count)
(register-effect :remove-tags $count)
(register-effect :remove-all-tags $count)

;; runner shuffling

(register-effect :shuffle-grip-into-stack)
(register-effect :shuffle-grip-and-heap-into-stack)
(register-effect :shuffle-self-into-stack)
(register-effect :shuffle-cards-into-stack $count $titles)
(register-effect :shuffle-stack)

;; corp shuffling

(register-effect :shuffle-cards-in-server-into-rd $server)
(register-effect :shuffle-cards-into-rd $count $titles)

;; score area stuff

(register-effect :forfeit $title)
(register-effect :add-self-to-score-area $value)
(register-effect :give-bad-publicity $count)

;; moving cards

(register-effect :add-self-to-grip)
(register-effect :add-card-to-grip $title)
(register-effect :add-card-to-hq $card-str)
(register-effect :add-card-from-stack-to-grip $card-str)
(register-effect :add-card-to-top-of-stack $card-str)
(register-effect :add-card-to-bottom-of-stack $card-str)
(register-effect :add-card-to-top-of-rd $title)
(register-effect :add-card-to-bottom-of-rd $title)
(register-effect :add-cards-from-heap-to-grip $titles)
(register-effect :force-add-all-hq-cards-to-top-of-rd)
(register-effect :move-seen-unseen-into-grip $seen $unseen-cnt)
(register-effect :move-seen-into-grip $seen)
(register-effect :move-unseen-into-grip $unseen-cnt)
(register-effect :move-seen-unseen-into-hq $seen $unseen-cnt)
(register-effect :move-seen-into-hq $seen)
(register-effect :move-unseen-into-hq $unseen-cnt)

;; remove from the game (rfg)

(register-effect :rfg-card $title)

;; reveal

(register-effect :expose-card $title)
(register-effect :reveal-n-cards-in-hq $count)
(register-effect :reveal-cards-in-hq $count $titles)
(register-effect :reveal-cards-in-grip $count $titles)
(register-effect :reveal-top-of-stack $title)

(register-effect :disable-corp-id)
(register-effect :disable-runner-id)

;; turns

(register-effect :take-additional-turn)
(register-effect :reduce-corp-max-hand-size-bad-publicity)
(register-effect :reduce-corp-click-next-turn $count)

;; rearrange stuff

(register-effect :rearrange-installed-ice)
(register-effect :rearrange-top-n-cards-rd $count)
(register-effect :trash-or-rearrange-top-of-stack $count)
(register-effect :swap-two-ice-positions $card-str $card-str2)

;; advancement counters

(register-effect :advance $card-str)
(register-effect :place-n-advancement-counters $count $card-str)
(register-effect :remove-advancement-counters $count $card-str)
(register-effect :place-virus-counters $count $title)
(register-effect :purge-virus-counters)
(register-effect :charge-card $card-str $count)

(register-effect :place-credits-on-self $credits)
(register-effect :place-credits-on-self-for-trash-costs $credits)

(register-effect :look-at-top-cards-add-to-grip $top-count $add-count)

(register-effect :guess $choice)

(register-effect :reveal-copies-of-self $count)

;; forcing

(register-effect :force-take-bad-publicity $count)
(register-effect :force-trash-installed-ice $server)
(register-effect :force-corp-trash-top-of-rd $count)
(register-effect :force-corp-trash-additional-top-of-rd $count)
(register-effect :force-corp-rez $title)
(register-effect :force-corp-trash $title)
(register-effect :force-corp-pay-credits $credits)
(register-effect :force-corp-lose-credits $credits)
(register-effect :force-corp-draw-cards $count)
(register-effect :force-corp-discard-from-hq $count)
(register-effect :force-corp-random-discard-from-hq $count)

(register-effect :force-runner-draw-cards $count)
(register-effect :force-runner-gain-credits $credits)
(register-effect :force-runner-lose-credits $credits)

(register-effect :each-player-draws-cards $count)

;; runner installs

(register-effect :runner-install-card $title)

(register-effect :install-with-discount $title $discount)
(register-effect :install-from-grip $title)
(register-effect :install-from-grip-with-discount $title $discount)

(register-effect :install-from-stack $title)
(register-effect :install-from-stack-with-discount $title $discount)
(register-effect :install-program-from-heap)
(register-effect :install-program-from-stack)


;; hosting

(register-effect :host-self-as-condition-counter $card-str)
(register-effect :host-card-on-card $title $card-str)

;; rezzing

(register-effect :rez-card $card-str)
(register-effect :derez-card $card-str)
(register-effect :derez-cards $card-strs)

;; make a run

(register-effect :make-a-run)
(register-effect :make-a-run-on $server)
(register-effect :target-server $server)
(register-effect :target-no-server)
(register-effect :make-a-run-on-preventing-all-damage $server)
(register-effect :run-on-with-no-rezzed-ice $server)
(register-effect :rfg-to-make-a-run-on $title $server)

;; redirect run

(register-effect :redirect-run-to-archives)
(register-effect :redirect-run-to-hq)
(register-effect :redirect-run-to-rd)

;; end run

(register-effect :end-run)

;; icebreaker strength

(register-effect :give-strength-to-icebreaker-during-run $bonus $title)
(register-effect :give-strength-to-icebreaker-remainder-of-run $bonus $card-str)
(register-effect :give-strength-all-icebreakers-during-run $bonus)

;; ice

(register-effect :ice-gains-barrier-code-gate-sentry-end-of-turn $card-str)

(register-effect :bypass-ice $card-str)

(register-effect :prevent-run-ending)
(register-effect :prevent-ice-rezzed-during-run)
(register-effect :prevent-corp-rez-card-during-turn $card-str)
(register-effect :prevent-corp-rez-non-ice-on-runner-turn)
(register-effect :increase-rez-cost-first-unrezzed-approached-ice $credits)

;; prevention

(register-effect :prevent-core-damage $count)
(register-effect :prevent-net-damage $count)
(register-effect :prevent-meat-damage $count)

(register-effect :prevent-corp-advancing-cards-next-turn)

;; damage

(register-effect :do-meat-damage $value)
(register-effect :do-net-damage $value)
(register-effect :do-brain-damage $value)
(register-effect :do-core-damage $value)
(register-effect :suffer-meat-damage $value)
(register-effect :suffer-net-damage $value)
(register-effect :suffer-brain-damage $value)
(register-effect :suffer-core-damage $value)
(register-effect :prevent-damage-until-next-turn)

;; access

(register-effect :access-another-card)
(register-effect :access-card $card-str)
(register-effect :access-additional-in-hq $count)
(register-effect :access-additional-in-rd $count)
(register-effect :access-from-bottom-of-rd)

;; searching

(register-effect :search-stack-for-connection-resource)
(register-effect :search-stack-for-run-event)
(register-effect :search-stack-for-virtual-resource)

;; Specific card abilities

(register-effect :trash-all-installed-corp)
(register-effect :turn-all-installed-runner-facedown)
(register-effect :change-identity $title)

;; card strs

(register-effect :card-str-runner-seen $title)
(register-effect :card-str-runner-unknown)
(register-effect :card-str-runner-hosted-seen $title)
(register-effect :card-str-runner-hosted-unknown)

(register-effect :card-str-corp-seen $title)
(register-effect :card-str-corp-unknown)
(register-effect :card-str-corp-scored $title)
(register-effect :card-str-corp-rfg $title)
(register-effect :card-str-corp-play-area $title)
(register-effect :card-str-corp-destroyed $title)

(register-effect :card-str-corp-hosted-seen $title)
(register-effect :card-str-corp-hosted-known $title)
(register-effect :card-str-corp-hosted-unknown $server $server-n)
(register-effect :card-str-corp-hosted-unknown-no-server)
(register-effect :card-str-corp-installed-remote-seen $title $server-n)
(register-effect :card-str-corp-installed-remote-known $title $server-n)
(register-effect :card-str-corp-installed-remote-unknown $server-n)
(register-effect :card-str-corp-central-seen $title $server)
(register-effect :card-str-corp-central-known $title $server)
(register-effect :card-str-corp-central-unknown $server)
(register-effect :card-str-corp-installed-central-seen $title $server)
(register-effect :card-str-corp-installed-central-known $title $server)
(register-effect :card-str-corp-installed-central-unknown $server)
(register-effect :card-str-corp-installed-ice-seen $title $server $position $server-n)
(register-effect :card-str-corp-installed-ice-known $title $server $position $server-n)
(register-effect :card-str-corp-installed-ice-unknown $server $position $server-n)

(def EffectMsg
  (m/schema
   `[:multi {:dispatch :effect/type}
     ~@@effect-registry]))

;; payments
(def payment-registry (atom {}))
(defn set-payment-ns
  [[k & args]]
  (into [(keyword "payment" (name k))] args))

(defn register-payment
  [kw & kvs]
  (let [schema (into [:map] (mapv set-payment-ns kvs))]
    (swap! payment-registry assoc (name kw) (m/schema schema)))
  kw)

(register-payment :payment-click $value)
(register-payment :payment-lose-click $value)
(register-payment :payment-credit $value)
(register-payment :payment-x-credit $value)
(register-payment :payment-credit-pool $value)
(register-payment :payment-hosted-credit $value $title)
(register-payment :payment-bad-publicity $value)
(register-payment :payment-extend $title)
(register-payment :payment-trash-can)
(register-payment :payment-trash-self $title)
(register-payment :payment-forfeit $count $titles)
(register-payment :payment-gain-tags $count)
(register-payment :payment-tag $count)
(register-payment :payment-return-to-grip $title)
(register-payment :payment-return-to-hq $title)
(register-payment :payment-remove-from-game $title)
(register-payment :payment-rfg-program $count $titles)
(register-payment :payment-rfg-program $count $titles)
(register-payment :payment-trash-installed $count $titles)
(register-payment :payment-trash-hardware $count $titles)
(register-payment :payment-trash-program $count $titles)
(register-payment :payment-trash-resource $count $titles)
(register-payment :payment-trash-connection $count $titles)
(register-payment :payment-trash-ice $count $titles)
(register-payment :payment-trash-bioroid $count $titles)
(register-payment :payment-trash-from-stack $count)
(register-payment :payment-trash-from-rd $count)
(register-payment :payment-trash-from-grip $count $titles)
(register-payment :payment-trash-from-hq $count)
(register-payment :payment-reveal-trash-from-grip $count $titles)
(register-payment :payment-reveal-trash-from-hq $count $titles)
(register-payment :payment-randomly-trash-from-grip $count $titles)
(register-payment :payment-randomly-trash-from-hq $count)
(register-payment :payment-randomly-reveal-trash-from-grip $count $titles)
(register-payment :payment-randomly-reveal-trash-from-hq $count $titles)
(register-payment :payment-trash-all-cards-in-hq $count)
(register-payment :payment-trash-all-cards-in-grip $count $titles)
(register-payment :payment-trash-hardware-in-grip $count $titles)
(register-payment :payment-trash-program-in-grip $count $titles)
(register-payment :payment-trash-resource-in-grip $count $titles)
(register-payment :payment-meat $value)
(register-payment :payment-net $value)
(register-payment :payment-core $value)
(register-payment :payment-shuffle-installed-into-stack $count $titles)
(register-payment :payment-shuffle-installed-into-rd $count)
(register-payment :payment-add-installed-bottom-stack $count $titles)
(register-payment :payment-add-installed-bottom-rd $count $titles)
(register-payment :payment-add-random-from-hand-to-bottom-of-stack $count)
(register-payment :payment-add-random-from-hand-to-bottom-of-rd $count)
(register-payment :payment-hosted-to-hq $count $titles)
(register-payment :payment-any-agenda-counter $count $title)
(register-payment :payment-any-virus-counter $count $title)
(register-payment :payment-derez-harmonic $count $titles)

(def Payment
  (m/schema
      `[:multi {:dispatch :payment/type}
        ~@@payment-registry]))

(def Msg
  (m/schema
    [:map
     [:msg/type :keyword]]))

(def msg-registry (atom {}))
(defn set-msg-ns
  [[k & args]]
  (into [(keyword "msg" (name k))] args))
(defn register-msg
  [kw & kvs]
  (let [schema (into [:map] (mapv set-msg-ns kvs))]
    (swap! msg-registry assoc kw (mu/merge Msg schema)))
  kw)

(register-msg :msg_play-card)
(register-msg :msg_pay-play-card)
(register-msg :msg_use-card)
(register-msg :msg_pay-use-card)
(register-msg :msg_satisfy-card)

(register-msg :msg_make-a-run-on)
(register-msg :msg_make-a-run-on-ignoring-costs)
(register-msg :msg_bypass-ice $username $title)
(register-msg :msg_approach-ice $username $card-str)
(register-msg :msg_encounter-ice $username $card-str)
(register-msg :msg_pass-ice $username $card-str)
(register-msg :msg_continue $username)
(register-msg :msg_jack-out $username)
(register-msg :msg_approach-server $username $server)
(register-msg :msg_breach-server $username $server)

(register-msg :msg_access-card)
(register-msg :msg_access-card-unseen)
(register-msg :msg_pay-access-card)
(register-msg :msg_pay-access-card-unseen)
(register-msg :msg_access-archives)
(register-msg :msg_steal-agenda $username $title $value)

(register-msg :msg_advance)
(register-msg :msg_score-agenda $username $title $value)
(register-msg :msg_pay-score-agenda)

(register-msg :msg_increase-strength $username $title $value)
(register-msg :msg_pay-increase-strength)
(register-msg :msg_match-and-break-subroutines $username $title $value $title2)
(register-msg :msg_pay-match-and-break-subroutines)
(register-msg :msg_resolve-subroutines $username $title $count $subroutines)
(register-msg :msg_break-subroutines $username $title $count $title2 $subroutines)
(register-msg :msg_pay-break-subroutines)
(register-msg :msg_break-unbroken-subroutines $username $title $count $title2)
(register-msg :msg_pay-break-unbroken-subroutines)

(register-msg :msg_trash-damage $username $titles $damage)

(register-msg :msg_increase-trace-strength $username $payment $value)
(register-msg :msg_corp-start-of-turn $username $turn $credits $cards)
(register-msg :msg_corp-end-of-turn $username $turn $credits $cards)
(register-msg :msg_runner-start-of-turn $username $turn $credits $cards)
(register-msg :msg_runner-end-of-turn $username $turn $credits $cards)

(register-msg :msg_mandatory-start-of-turn-draw $username)

(register-msg :msg_no-further-actions $username)

(register-msg :msg_skip-discard-step $username)

(register-msg :msg_corp-discard-cards-from-hand-eot $username $cards)
(register-msg :msg_runner-discard-cards-from-hand-eot $username $cards)
(register-msg :msg_extra-turns-remaining $username $turns)

(register-msg :msg_tie)
(register-msg :msg_win $username)
(register-msg :msg_concede $username)
(register-msg :msg_win-decked $username)
(register-msg :msg_win-flatline $username)
(register-msg :msg_clear-win $username)

(register-msg :msg_mulligan-take $username)
(register-msg :msg_mulligan-keep $username)

(register-msg :msg_draw-cards $username $count)
(register-msg :msg_forfeit-agenda $username $title)
(register-msg :msg_trash-card $username $card-str)
(register-msg :msg_trash-cards $username $count $titles)

(register-msg :msg_derez-card $username $card-str)
(register-msg :msg_derez-cards $username $card-strs)
(register-msg :msg_rfg-card $username $card-str)
(register-msg :msg_rfg-n-cards-from-stack $username $count $card-strs)
(register-msg :msg_rfg-instead-of-trash-card $username $title)

(register-msg :waiting-corp-default)
(register-msg :waiting-runner-default)
(register-msg :waiting-trash-prevention-triggers)
(register-msg :waiting-pre-damage-triggers)
(register-msg :waiting-damage-triggers)
(register-msg :waiting-prevent-when-encountered)
(register-msg :waiting-prevent-run-ending)
(register-msg :waiting-prevent-jacking-out)
(register-msg :waiting-prevent-expose)
(register-msg :waiting-prevent-bad-publicity)
(register-msg :waiting-prevent-tags)

;; prompts
(register-msg :prompt_access-additional-card)
(register-msg :prompt_choose-a-card)
(register-msg :prompt_choose-a-card-in-archives)
(register-msg :prompt_choose-a-card-in-grip)
(register-msg :prompt_choose-a-card-in-heap)
(register-msg :prompt_choose-a-card-in-hq)
(register-msg :prompt_choose-a-card-in-hq-to-add-to-the-bottom-of-rd)
(register-msg :prompt_choose-a-card-in-hq-to-add-to-the-top-of-rd)
(register-msg :prompt_choose-a-card-in-hq-to-install)
(register-msg :prompt_choose-a-card-in-hq-to-trash)
(register-msg :prompt_choose-a-card-in-this-server)
(register-msg :prompt_choose-a-card-that-can-be-advanced)
(register-msg :prompt_choose-a-card-that-can-be-advanced-to-place-advancement-counter-on)
(register-msg :prompt_choose-a-card-to-access)
(register-msg :prompt_choose-a-card-to-access-you-must-access-all-cards)
(register-msg :prompt_choose-a-card-to-add-to-grip)
(register-msg :prompt_choose-a-card-to-add-to-hq)
(register-msg :prompt_choose-a-card-to-add-to-the-bottom-of-stack)
(register-msg :prompt_choose-a-card-to-add-to-the-top-of-rd)
(register-msg :prompt_choose-a-card-to-derez)
(register-msg :prompt_choose-a-card-to-install)
(register-msg :prompt_choose-a-card-to-install-facedown)
(register-msg :prompt_choose-a-card-to-install-from-archives)
(register-msg :prompt_choose-a-card-to-install-from-hq)
(register-msg :prompt_choose-a-card-to-move-next-onto-rd)
(register-msg :prompt_choose-a-card-to-trash)
(register-msg :prompt_choose-a-card-type)
(register-msg :prompt_choose-a-faceup-card)
(register-msg :prompt_choose-a-hosted-card)
(register-msg :prompt_choose-a-location-to-install $title)
(register-msg :prompt_choose-a-piece-of-hardware)
(register-msg :prompt_choose-a-piece-of-hardware-to-trash)
(register-msg :prompt_choose-a-piece-of-ice)
(register-msg :prompt_choose-a-piece-of-ice-protecting-this-server)
(register-msg :prompt_choose-a-piece-of-ice-to-install)
(register-msg :prompt_choose-a-piece-of-ice-to-install-from-hq)
(register-msg :prompt_choose-a-piece-of-ice-to-place-advancement-counter-on)
(register-msg :prompt_choose-a-piece-of-ice-to-trash)
(register-msg :prompt_choose-a-program-or-piece-of-hardware-to-install)
(register-msg :prompt_choose-a-program-to-host)
(register-msg :prompt_choose-a-program-to-install)
(register-msg :prompt_choose-a-program-to-trash)
(register-msg :prompt_choose-a-remote-server)
(register-msg :prompt_choose-a-remote-server-to-run)
(register-msg :prompt_choose-a-resource-to-trash)
(register-msg :prompt_choose-a-server)
(register-msg :prompt_choose-a-server-to-install-on $title)
(register-msg :prompt_choose-a-subroutine-to-resolve)
(register-msg :prompt_choose-a-trigger-to-resolve)
(register-msg :prompt_choose-an-ability-to-resolve)
(register-msg :prompt_choose-an-ability-to-resolve-remaining $count)
(register-msg :prompt_choose-an-agenda)
(register-msg :prompt_choose-an-agenda-to-add-to-the-bottom-of-rd)
(register-msg :prompt_choose-an-agenda-to-forfeit)
(register-msg :prompt_choose-an-event-to-play)
(register-msg :prompt_choose-an-ice-subtype)
(register-msg :prompt_choose-an-icebreaker)
(register-msg :prompt_choose-an-iced-server)
(register-msg :prompt_choose-an-installed-card)
(register-msg :prompt_choose-an-installed-card-to-place-advancement-counters-on-remaining $count)
(register-msg :prompt_choose-an-installed-card-to-trash)
(register-msg :prompt_choose-another-server-and-redirect-the-run)
(register-msg :prompt_choose-any-number-of-cards-in-hq-to-trash)
(register-msg :prompt_choose-any-number-of-rezzed-cards-to-trash)
(register-msg :prompt_choose-installed-card-to-trash $count)
(register-msg :prompt_choose-installed-runner-cards $count)
(register-msg :prompt_choose-one)
(register-msg :prompt_choose-one-choice-of $current $total)
(register-msg :prompt_choose-one-remaining $count)
(register-msg :prompt_choose-pieces-of-ice-to-swap)
(register-msg :prompt_choose-target $title)
(register-msg :prompt_choose-targets-at-least $count $title)
(register-msg :prompt_choose-targets-between $min $max $title)
(register-msg :prompt_choose-targets-exactly $count $title)
(register-msg :prompt_choose-targets-up-to $count $title)
(register-msg :prompt_choose-up-to-cards-in-hq-to-trash $count)
(register-msg :prompt_do-core-damage $count)
(register-msg :prompt_do-meat-damage $count)
(register-msg :prompt_draw-cards $count)
(register-msg :prompt_gain-click)
(register-msg :prompt_gain-credits $credits)
(register-msg :prompt_give-the-runner-tag)
(register-msg :prompt_how-many-advancement-counters-do-you-want-to-move)
(register-msg :prompt_how-many-advancement-counters-do-you-want-to-place)
(register-msg :prompt_how-many-cards-do-you-want-to-draw)
(register-msg :prompt_how-many-copies-do-you-want-to-reveal $title)
(register-msg :prompt_how-many-credits-do-you-want-to-move)
(register-msg :prompt_how-many-credits-do-you-want-to-pay)
(register-msg :prompt_how-many-credits-do-you-want-to-spend)
(register-msg :prompt_how-many-credits-do-you-want-to-store)
(register-msg :prompt_how-many-hosted-credits-do-you-want-to-take)
(register-msg :prompt_how-many-power-counters-do-you-want-to-place)
(register-msg :prompt_install $title)
(register-msg :prompt_install-a-program)
(register-msg :prompt_install-another-copy $title)
(register-msg :prompt_let-the-runner-gain-credits)
(register-msg :prompt_look-at-the-top-cards-of-rd $count)
(register-msg :prompt_make-another-run-on-rd)
(register-msg :prompt_move-to-the-bottom-of-rd $title)
(register-msg :prompt_move-where $title)
(register-msg :prompt_name-a-runner-card)
(register-msg :prompt_pay-credits-to-access-additional-card $credits)
(register-msg :prompt_pay-credits-to-gain-click $credits)
(register-msg :prompt_pay-credits-to-use-ability $credits $title)
(register-msg :prompt_place-power-counter-on $title)
(register-msg :prompt_place-virus-counter)
(register-msg :prompt_place-virus-counter-on $title)
(register-msg :prompt_purge-virus-counters)
(register-msg :prompt_remove-how-many-tags)
(register-msg :prompt_search-for-a-card)
(register-msg :prompt_search-rd-for-a-piece-of-ice)
(register-msg :prompt_search-rd-for-ice-to-install-protecting-a-remote-server)
(register-msg :prompt_shuffle-a-copy-back-into-stack $title)
(register-msg :prompt_spend-hosted-power-counter-to-access-additional-card)
(register-msg :prompt_swap-pieces-of-ice)
(register-msg :prompt_swap-with-another-ice $card)
(register-msg :prompt_take-bad-publicity $count)
(register-msg :prompt_the-top-card-of-rd-is $title)
(register-msg :prompt_the-top-card-of-the-stack-is $title)
(register-msg :prompt_top-cards-of-rd $count $titles)
(register-msg :prompt_top-cards-of-stack $count $titles)
(register-msg :prompt_trash $title)
(register-msg :prompt_trash-to-force-the-corp-to-trace $title)
(register-msg :prompt_trash-to-reduce-the-base-trace-strength $title)
(register-msg :prompt_which-position-to-install-in)
(register-msg :prompt_you-have-no-ice-in-rd)

;; prompt choices
(register-msg :choice_add-to-score-area $title)
(register-msg :choice_bottom-of-rd)
(register-msg :choice_bottom-of-stack)
(register-msg :choice_cancel)
(register-msg :choice_card-from-deck)
(register-msg :choice_card-from-hand)
(register-msg :choice_carry-on)
(register-msg :choice_done)
(register-msg :choice_draw-cards $count)
(register-msg :choice_end-the-run)
(register-msg :choice_everything-else)
(register-msg :choice_facedown-card-in-archives)
(register-msg :choice_gain-credits $credits)
(register-msg :choice_gain-credits-and-draw-cards $credits $count)
(register-msg :choice_i-want-to-start-over)
(register-msg :choice_install $title)
(register-msg :choice_jack-out)
(register-msg :choice_no)
(register-msg :choice_no-action)
(register-msg :choice_no-server)
(register-msg :choice_none)
(register-msg :choice_ok)
(register-msg :choice_pass-priority)
(register-msg :choice_pay-credits $credits)
(register-msg :choice_pay-to-access)
(register-msg :choice_pay-to-steal)
(register-msg :choice_pay-to-trash $count)
(register-msg :choice_remove-tags $count)
(register-msg :choice_roll-d6)
(register-msg :choice_spend-click)
(register-msg :choice_start-over)
(register-msg :choice_steal)
(register-msg :choice_suffer-core-damage $count)
(register-msg :choice_suffer-meat-damage $count)
(register-msg :choice_suffer-net-damage $count)
(register-msg :choice_take-tags $count)
(register-msg :choice_the-corp-trashes-a-program)
(register-msg :choice_top-of-rd)
(register-msg :choice_top-of-stack)
(register-msg :choice_trash $card)
(register-msg :choice_trash-an-installed-card)
(register-msg :choice_unrezzed-upgrade)
(register-msg :choice_yes)

(def MsgMap
  (m/schema
   `[:multi {:dispatch :msg/type}
     ~@@msg-registry]))
