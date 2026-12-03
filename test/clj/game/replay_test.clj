(ns game.replay-test
  (:require
   [cheshire.core :as json]
   [clojure.data :as data]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer :all]
   [clojure.walk :refer [postwalk]]
   [differ.core :as differ]
   [game.core.diffs :refer [public-states]]
   [game.learn-to-play :as learn-to-play]
   [game.replay :as sut]
   [game.test-framework :refer :all]
   [web.game :refer [serialize-edn]]))

(defn- wire [x] (postwalk serialize-edn x))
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

(deftest replay-matches-the-live-game
  (do-game
    (new-game learn-to-play/game-spec)
    (learn-to-play/play state)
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

(deftest old-replays-still-play
  (doseq [file (sort (.listFiles (io/file "test/resources/replays")))]
    (testing (.getName file)
      (let [replay (json/parse-string (slurp file) true)
            {:keys [replay-diffs] :as init} (sut/replay-init-state-from-history replay 1)
            end (reduce sut/patch init replay-diffs)
            log (map (comp get-msg-text :text) (:log end))]
        (is (= :runner (:winner end)))
        (is (= 5 (:turn end)))
        (is (= 1 (get-in end [:corp :agenda-point])))
        (is (= 7 (get-in end [:runner :agenda-point])))
        (is (not-any? str/blank? log))
        (is (str/ends-with? (last log) "Runner wins the game."))))))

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
