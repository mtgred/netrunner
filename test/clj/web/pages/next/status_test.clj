(ns web.pages.next.status-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [game.test-framework]
   [web.lobby :as lobby]
   [web.pages.next.layout :as layout]
   [web.pages.next.replay :as replay]
   [web.pages.next.status :as status]
   [web.pages.next.test-helpers :refer [one-at-a-time recording-sse]]
   [web.ws :as ws]))

(use-fixtures :each one-at-a-time)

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
      (testing "after a lobby list broadcast, at the next tick"
        (lobby/broadcast-lobby-list! [])
        (lobby/broadcast-lobby-list! [])
        (is (empty? @sent))
        (status/push-stale!)
        (is (= 1 (count @sent)))
        (is (re-find #"id=\"status\"" (peek @sent)))
        (status/push-stale!)
        (is (= 1 (count @sent)) "once for the broadcasts since the last tick"))
      (testing "not when the top bar is the one the stream has"
        (lobby/broadcast-lobby-list! [])
        (status/push-stale!)
        (ws/chsk-send! "status-test" [:lobby/state])
        (is (= 1 (count @sent))))
      (testing "at once after a change to the user's lobby or replay"
        (swap! @#'replay/sessions assoc "status-test" {})
        (ws/chsk-send! "status-test" [:lobby/state])
        (is (= 2 (count @sent)))
        (is (re-find #"id=\"status\"" (peek @sent))))
      (testing "an announcement"
        (ws/chsk-send! "status-test" [:lobby/toast {:message "Restart soon" :type "warning"}])
        (is (re-find #"Restart soon" (peek @sent))))
      (finally
        (swap! @#'replay/sessions dissoc "status-test")
        (swap! @#'status/streams dissoc "status-test")))))
