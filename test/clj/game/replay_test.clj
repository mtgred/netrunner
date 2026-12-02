(ns game.replay-test
  (:require
   [cheshire.core :as json]
   [clojure.data :as data]
   [clojure.test :refer :all]
   [clojure.walk :refer [postwalk]]
   [differ.core :as differ]
   [game.core.diffs :refer [public-states trim-all-cards]]
   [game.replay :as sut]
   [game.test-framework :refer :all]
   [web.game :refer [serialize-edn]]))

(defn- wire [x] (trim-all-cards (postwalk serialize-edn x) :public))
(defn- stored [x] (json/parse-string (json/generate-string x) true))

(deftest coerce-history-test
  (testing "keyword values"
    (let [history {:active-player :corp
                   :corp {:keep :mulligan
                          :identity {:face :back :side "Corp" :implementation :full}
                          :prompt-state {:prompt-type :trace :player :corp :choices :credit}
                          :servers {:hq {:ices [{:zone [:servers :hq :ices]
                                                 :rezzed :this-turn
                                                 :previous-zone [:hand]
                                                 :hosted [{:zone [:onhost]
                                                           :host {:zone [:servers :hq :ices]}}]}]}}}
                   :run {:server [:remote1] :phase :approach-ice :next-phase :encounter-ice :no-action :runner}
                   :log [{:text {:side :corp
                                 :msg/type :msg_rez
                                 :msg/server :hq
                                 :msg/card-str {:zone [:servers :remote1 :content]}}}
                         {:text {:msg/server "Server 1"}}]}]
      (is (= history (sut/coerce-history (stored history))))))
  (testing "other types"
    (let [id #uuid "3795fc43-cfe7-48d6-b46e-1717b5e7bc7a"
          history {:prompt-state {:choices [{:uuid id}]}
                   :program [{:abilities [{:breaks #{"Barrier"}}]
                              :subroutines [{:source id} {:source :printed}]}]
                   :faces {:named-faces {"back" "Hoshiko Shiro: Mahou Shoujo"}}}]
      (is (= history (sut/coerce-history (stored history))))))
  (testing "diffs"
    (let [history [[{:corp {:hand [0 {:zone [0 :servers :+ :hq :+ :ices]}]}
                     :run {:server [0 :archives]}
                     :log [:+ {:text "hi"}]}
                    {:corp {:hand [1] :prompt-state 0} :run {:server [1]}}]]]
      (is (= history (sut/coerce-history (stored history))))))
  (testing "strings that stay strings"
    (let [history [{:corp {:keep false
                           :identity {:cid "e67aa403-0e8f-40df-a2b0-3184ad4431d1"
                                      :side "Corp" :type "Identity" :title "Custom Biotics"
                                      :implementation "Partially implemented"}
                           :toast [{:type "warning"}]
                           :prompt-state {:choices [{:value "Keep"} {:value "Mulligan"}]}}
                    :runner {:rig {:program [{:subtypes ["Icebreaker"]
                                              :abilities [{:choices "game.cards.programs$fn__1@2a"}]}]}}
                    :run {:no-action false}
                    :log [{:text {:msg/server "the root of HQ"}}]}]]
      (is (= history (sut/coerce-history (stored history)))))))

(deftest patch-test
  (testing "https://github.com/robinheghan/differ/issues/3"
    (let [old {:vec-or-string [{:num 0}]}
          new {:vec-or-string "a-string"}]
      (is (thrown? ClassCastException (differ/patch old (differ/diff old new))))
      (is (= new (sut/patch old (differ/diff old new))))))
  (testing "inside a vector"
    (let [old {:hand [{:title "Anthill Excavation Contract" :msg {:zone [:hand]}}]}
          new {:hand [{:title "Anthill Excavation Contract" :msg "a-string"}]}]
      (is (thrown? ClassCastException (differ/patch old (differ/diff old new))))
      (is (= new (sut/patch old (differ/diff old new))))))
  (testing "other removals still apply"
    (let [old {:a {:zone [:hand]} :b [1 2 3] :c {:d 1 :e 2}}
          new {:a "a-string" :b [1] :c {:d 1}}]
      (is (= new (sut/patch old (differ/diff old new)))))))

(deftest drop-replaced-removals-test
  (testing "drops a removal where the alteration is a scalar"
    (is (= {} (sut/drop-replaced-removals {:a {:zone [:hand]}} {:a "a-string"})))
    (is (= {} (sut/drop-replaced-removals {:a {:zone [:hand]}} {:a false}))))
  (testing "keeps a removal where the alteration is a collection, nil or absent"
    (is (= {:a {:b 0}} (sut/drop-replaced-removals {:a {:b 0}} {:a {:c 1}})))
    (is (= {:a {:b 0}} (sut/drop-replaced-removals {:a {:b 0}} {:a nil})))
    (is (= {:a 0 :b {:c 0}} (sut/drop-replaced-removals {:a 0 :b {:c 0}} {}))))
  (testing "in vectors, keeps the removed count and drops by index"
    (is (= [2 1 {:b 0}] (sut/drop-replaced-removals [2 0 {:zone [:hand]} 1 {:b 0}] [0 "a-string" 1 {:c 1}])))
    (is (= [] (sut/drop-replaced-removals [] [0 "a-string"]))))
  (testing "nested"
    (is (= {:corp {:prompt-state {}}}
           (sut/drop-replaced-removals {:corp {:prompt-state {:msg {:msg/title {:zone [:hand]}}}}}
                                       {:corp {:prompt-state {:msg "a-string"}}})))))

(def ^:private learn-to-play-game-spec
  "The decks of the 2026 Learn to Play script: https://nullsignal.games/blog/new-learn-to-play-resources/.
  The cards in the corp deck after Urtica Cipher are there to be able to finish the game quickly."
  {:corp {:identity "Weyland Consortium: Built to Last"
          :hand ["Hedge Fund" "Greenmail" "Maskirovka" "Top-Down Solutions"
                 "Anthill Excavation Contract"]
          :deck ["Tithe" "Offworld Office" "Karunā" "Doomscroll" "Whitespace" "Brân 1.0"
                 "Anthill Excavation Contract" "Sprint" "Urtica Cipher" "Hedge Fund"
                 "Send a Message" "Offworld Office"]}
   :runner {:identity "Zahya Sadeghi: Versatile Smuggler"
            :hand ["Devadatta Drone" "Telework Contract" "Wildcat Strike" "Ritual" "Jailbreak"]
            :deck ["Creative Commission" "Rising Tide" "Verbal Plasticity"]}
   :options {:dont-start-turn true}})

(defn- play-learn-to-play
  [state]
  (do-game state
    (stack-deck state :corp (get-in learn-to-play-game-spec [:corp :deck]))
    (stack-deck state :runner (get-in learn-to-play-game-spec [:runner :deck]))

    ;; Corp turn 1
    (start-turn state :corp)
    ;; Click 1: Play Hedge Fund
    (play-from-hand state :corp "Hedge Fund")
    ;; Click 2: Install Greenmail
    (play-from-hand state :corp "Greenmail" "New remote")
    ;; Click 3: Install Maskirovka protecting Greenmail
    (play-from-hand state :corp "Maskirovka" "Server 1")
    (is (= [9 3] [(:credit (get-corp)) (count (:hand (get-corp)))]) "Corp turn 1")
    (end-turn state :corp)

    ;; Runner turn 1
    (start-turn state :runner)
    ;; Click 1: Run Remote Server
    (run-on state :remote1)
    ;; - Fire Maskirovka subroutines
    (rez state :corp (get-ice state :remote1 0))
    (run-continue state)
    (fire-subs state (get-ice state :remote1 0))
    ;; Click 2: Play Jailbreak on R&D
    (play-from-hand state :runner "Jailbreak")
    (click-prompt state :runner "R&D")
    (run-continue-until state :success)
    ;; - Steal Offworld Office
    (click-prompt state :runner "Steal")
    (click-prompt state :runner "No action")
    ;; - Trigger Zahya
    (click-prompt state :runner "Yes")
    ;; Click 3: Install Telework Contract
    (play-from-hand state :runner "Telework Contract")
    ;; Click 4: Click Telework Contract
    (card-ability state :runner (get-resource state 0) 0)
    (is (= [9 4 2] [(:credit (get-runner)) (count (:hand (get-runner))) (:agenda-point (get-runner))])
        "Runner turn 1")
    (end-turn state :runner)

    ;; Corp turn 2
    (start-turn state :corp)
    ;; Click 1: Advance Greenmail
    ;; - Trigger BtL
    (click-advance state :corp (get-content state :remote1 0))
    ;; Click 2: Advance Greenmail
    (click-advance state :corp (get-content state :remote1 0))
    ;; - Score Greenmail, Gain 2 credits
    (score state :corp (get-content state :remote1 0))
    ;; Click 3: Play Top-Down Solutions
    (play-from-hand state :corp "Top-Down Solutions")
    ;; - Install Anthill Excavation Contract in Remote Server
    (click-card state :corp (find-card "Anthill Excavation Contract" (:hand (get-corp))))
    (click-prompt state :corp "Server 1")
    ;; - Install Whitespace protecting R&D
    (click-card state :corp "Whitespace")
    (click-prompt state :corp "R&D")
    (is (= [8 3 1] [(:credit (get-corp)) (count (:hand (get-corp))) (:agenda-point (get-corp))])
        "Corp turn 2")
    (end-turn state :corp)

    ;; Runner turn 2
    (start-turn state :runner)
    ;; Click 1: Click Telework Contract
    (card-ability state :runner (get-resource state 0) 0)
    ;; Click 2: Install Devadatta Drone
    (play-from-hand state :runner "Devadatta Drone")
    ;; Click 3: Run R&D
    (run-on state :rd)
    ;; - Fire Whitespace subroutines
    (rez state :corp (get-ice state :rd 0))
    (run-continue state)
    (fire-subs state (get-ice state :rd 0))
    (run-continue-until state :success)
    ;; - Access 2 with Devadatta
    (click-prompt state :runner "Yes")
    (click-prompt state :runner "No action")
    ;; - Trash Anthill
    (click-prompt state :runner "Pay 1 [Credits] to trash")
    ;; - Trigger Zahya
    (click-prompt state :runner "Yes")
    ;; Click 4: Draw 1 card
    (click-draw state :runner)
    (is (= [9 4] [(:credit (get-runner)) (count (:hand (get-runner)))]) "Runner turn 2")
    (end-turn state :runner)

    ;; Corp turn 3
    ;; - Rez Anthill
    (rez state :corp (get-content state :remote1 0))
    (start-turn state :corp)
    ;; Click 1: Gain 1 credit
    (click-credit state :corp)
    ;; Click 2: Install Doomscroll protecting HQ
    (play-from-hand state :corp "Doomscroll" "HQ")
    ;; Click 3: Install Tithe protecting R&D
    (play-from-hand state :corp "Tithe" "R&D")
    (is (= [7 3] [(:credit (get-corp)) (count (:hand (get-corp)))]) "Corp turn 3")
    (end-turn state :corp)

    ;; Runner turn 3
    (start-turn state :runner)
    ;; Click 1: Install Rising Tide
    (play-from-hand state :runner "Rising Tide")
    ;; Click 2: Run Remote Server
    (run-on state :remote1)
    (run-continue state)
    ;; - Fully break Maskirovka
    (auto-pump-and-break state (get-program state 1))
    (run-continue-until state :success)
    ;; - Trash Anthill
    (click-prompt state :runner "Pay 1 [Credits] to trash")
    ;; Click 3: Run HQ
    (run-on state :hq)
    ;; - Fire Doomscroll subroutines
    (rez state :corp (get-ice state :hq 0))
    (run-continue state)
    (fire-subs state (get-ice state :hq 0))
    (run-continue-until state :success)
    (click-prompt state :runner "No action")
    ;; - Trigger Zahya
    (click-prompt state :runner "Yes")
    ;; Click 4: Remove 1 tag
    (remove-tag state :runner)
    (is (= [2 2] [(:credit (get-runner)) (count (:hand (get-runner)))]) "Runner turn 3")
    (end-turn state :runner)

    ;; The script ends here, but we continue to finish the game.

    ;; Corp turn 4
    (start-turn state :corp)
    ;; Clicks 1,2,3: Gain 1 credit
    (take-credits state :corp)

    ;; Runner turn 4
    ;; Click 1: Click Telework Contract
    (card-ability state :runner (get-resource state 0) 0)
    ;; Click 2,3,4: Gain 1 credit
    (take-credits state :runner)

    ;; Corp turn 5
    ;; Clicks 1,2,3: Gain 1 credit
    (take-credits state :corp)

    ;; Runner turn 5
    ;; Clicks 1,2: Gain 1 credit
    (click-credit state :runner)
    (click-credit state :runner)
    ;; Click 3: Run R&D
    (run-on state :rd)
    ;; - Fire Tithe subroutines
    (rez state :corp (get-ice state :rd 1))
    (run-continue state)
    (fire-subs state (get-ice state :rd 1))
    (run-continue-until state :encounter-ice)
    ;; - Fire Whitespace subroutines
    (fire-subs state (get-ice state :rd 0))
    (run-continue-until state :success)
    ;; - Access 2 with Devadatta
    (click-prompt state :runner "Yes")
    ;; - Steal Send a Message
    (click-prompt state :runner "Steal")
    (click-prompt state :corp "Done")
    ;; - Steal Offworld Office
    (click-prompt state :runner "Steal")
    (is (= :runner (:winner @state)) "Runner wins on 7 points")))

(deftest replay-matches-the-live-game
  (do-game
    (new-game learn-to-play-game-spec)
    (play-learn-to-play state)
    (let [history (:history @state)
          replay (sut/coerce-history (stored history))]
      (testing "the replay history is the history the clients got"
        (is (= [nil nil] (take 2 (data/diff (wire history) replay)))))
      (testing "the replay ends in the state the server has"
        (is (= [nil nil] (take 2 (data/diff (wire (:hist-state (public-states state)))
                                            (reduce sut/patch replay))))))
      (testing "the replay viewer gets the coerced history"
        (is (= (rest replay)
               (:replay-diffs (sut/replay-init-state-from-history (stored {:history history}) 1))))))))

(deftest replay-jump-to-next-bug
  (let [s0 {:log []}
        s1 {:log [{:user "__system__" :text {:username "bob" :side :runner :raw-text "[!]bob uses a command: /bug"}}]}
        s2 (update s1 :log conj {:user "__system__" :text {:msg/type :msg_win :msg/username "bob"}})
        diffs [(differ/diff s0 s1) (differ/diff s1 s2)]
        deps {:app-state (atom {})
              :game-state (atom s0)
              :last-state (atom s0)
              :replay-side (atom :spectator)
              :replay-status (atom {:n 0 :diffs diffs})
              :replay-timeline (atom [{:state s0 :diffs diffs}
                                     {:state s2 :diffs []}])
              :load-notes (constantly nil)}]
    (sut/replay-jump-to-next-bug! deps)
    (is (= 1 (count (:log @(:game-state deps)))) "stops at the /bug line")))
