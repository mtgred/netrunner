(ns ^:eftest/synchronized web.pages.next.status-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [game.test-framework]
   [web.lobby :as lobby]
   [web.pages.next.layout :as layout]
   [web.pages.next.status :as status]
   [web.pages.next.test-helpers :refer [recording-sse]]
   [web.ws :as ws]))

(deftest every-page-of-a-user-has-the-status-stream
  (let [page #(str (:body (layout/page {:user %2} % identity [:div])))
        user {:username "carol" :options {}}]
    (is (re-find #"/next/status/stream" (page "/" user)))
    (is (re-find #"/next/status/stream" (page "/play" user)) "next to the lobby's or the board's")
    (is (re-find #"id=\"status\"" (page "/" nil)) "the top bar, for a signed-out user too")
    (is (not (re-find #"/next/status/stream" (page "/" nil))) "no stream without a user")
    (is (not (re-find #"/next/status/stream" (page "/play" {:username "anonymous-1" :anonymous true :options {}})))
        "nor for a signed-out visitor's replay")))

(deftest status-streams-get-the-top-bar-and-events
  (let [sent (atom [])]
    (swap! @#'status/streams assoc-in ["status-test" (recording-sse sent)] {:viewer {:username "status-test" :options {}}})
    (try
      (is (contains? (ws/all-uids) "status-test"))
      (testing "after a lobby list broadcast"
        (lobby/broadcast-lobby-list! [])
        (is (= 1 (count @sent)))
        (is (re-find #"id=\"status\"" (peek @sent))))
      (testing "after a change to the user's lobby"
        (ws/chsk-send! "status-test" [:lobby/state])
        (is (= 2 (count @sent)))
        (is (re-find #"id=\"status\"" (peek @sent))))
      (testing "an announcement"
        (ws/chsk-send! "status-test" [:lobby/toast {:message "Restart soon" :type "warning"}])
        (is (re-find #"Restart soon" (peek @sent))))
      (finally (swap! @#'status/streams dissoc "status-test")))))
