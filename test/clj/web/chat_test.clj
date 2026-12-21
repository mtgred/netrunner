(ns web.chat-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [web.chat :as chat]))

(def ^:private viewer {:username "viewer" :options {:blocked-users ["blocked"]}})

(def ^:private general
  {:messages [{:username "friend" :msg "1"}
              {:username "blocked" :msg "2"}
              {:username "blocker" :msg "3"}
              {:username "viewer" :msg "4"}
              {:username "deleted-account" :msg "5"}]
   :senders {"friend" {:username "friend" :options {:blocked-users ["someone"]}}
             "blocked" {:username "blocked"}
             "blocker" {:username "blocker" :options {:blocked-users ["viewer"]}}
             "viewer" viewer}})

(deftest users-see-the-messages-of-senders-they-may-see
  (is (= ["1" "4" "5"] (map :msg (#'chat/visible-messages general viewer)))
      "not of a sender they blocked, nor of one who blocked them")
  (is (= ["1" "2" "3" "4" "5"] (map :msg (#'chat/visible-messages general {:username "other"})))))

(deftest recent-messages-are-read-once
  (let [loads (atom [])
        recent #(:messages (#'chat/recent-messages nil %))]
    (with-redefs-fn {#'chat/load-recent (fn [_ channel]
                                          (swap! loads conj channel)
                                          {:messages [{:msg (str channel " " (count @loads))}]
                                           :senders {}
                                           :at (System/currentTimeMillis)})}
      (fn []
        (#'chat/forget-recent!)
        (is (= [{:msg "general 1"}] (recent "general") (recent "general")))
        (is (= ["general"] @loads))
        (testing "each channel has its own"
          (is (= [{:msg "america 2"}] (recent "america") (recent "america")))
          (is (= [{:msg "general 1"}] (recent "general"))))
        (testing "a write to a channel makes it read again"
          (#'chat/forget-recent! "general")
          (is (= [{:msg "general 3"}] (recent "general")))
          (is (= [{:msg "america 2"}] (recent "america"))))
        (testing "a delete makes all of them read again"
          (#'chat/forget-recent!)
          (is (= [{:msg "america 4"}] (recent "america"))))
        (testing "what is older than recent-ttl-ms is read again"
          (with-redefs-fn {#'chat/recent-ttl-ms -1}
            #(is (= [{:msg "america 5"}] (recent "america")))))
        (#'chat/forget-recent!)))))
