(ns game.replay-test
  (:require
   [clojure.test :refer :all]
   [differ.core :as differ]
   [game.replay :as sut]))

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

