(ns web.pages.next.status-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [web.pages.next.ds :as ds]
   [web.pages.next.html :refer [html]]
   [web.pages.next.layout :as layout]
   [web.pages.next.replay :as replay]
   [web.pages.next.status :as status]
   [web.pages.next.test-helpers :refer [one-at-a-time with-lobbies with-sent]]
   [web.ws :as ws]))

(use-fixtures :each one-at-a-time)

(deftest every-page-of-a-user-has-the-status-stream
  (let [page #(str (:body (layout/document {:user %2} % [:div])))
        user {:username "carol" :options {}}]
    (is (re-find #"/next/status/stream" (page "/" user)))
    (is (re-find #"/next/status/stream" (page "/play" user)) "next to the lobby's or the board's")
    (is (re-find #"id=\"status\"" (page "/" nil)) "the top bar, for a signed-out user too")
    (is (not (re-find #"/next/status/stream" (page "/" nil))) "no stream without a user")))

(deftest status-streams-get-the-top-bar-and-events
  ;; Without formats the top bar counts no games, so only the test changes it.
  (with-sent status/stream-handler {:user {:username "status-test" :options {:visible-formats []}}}
    (fn [sent]
      (is (contains? (ws/all-uids) "status-test"))
      (is (re-find #"id=\"status\"" (peek @sent)) "the top bar, when it opens")
      (testing "not when the top bar is the one the stream has"
        (ds/push! :status)
        (ws/chsk-send! "status-test" [:lobby/state])
        (is (= 1 (count @sent))))
      (testing "but again after a while, as a sign of life"
        (with-redefs [status/beat-ms -1]
          (ds/push! :status))
        (is (= (first @sent) (peek @sent)))
        (is (= 2 (count @sent))))
      (testing "after a change to the user's lobby"
        (with-lobbies {"new" {:gameid "new" :started true :state (atom {}) :players [{:uid "status-test" :side "Corp" :user {:username "status-test"}}]}}
          #(ws/chsk-send! "status-test" [:lobby/state]))
        (is (= 3 (count @sent)))
        (is (re-find #"Leave Game" (peek @sent))))
      (testing "an announcement"
        (ws/chsk-send! "status-test" [:lobby/toast {:message "Restart soon" :type "warning"}])
        (is (re-find #"toast-warning.*Restart soon" (peek @sent))))
      (testing "a lobby sound"
        (ws/chsk-send! "status-test" [:lobby/notification "ting"])
        (is (re-find #"playSounds.*ting" (peek @sent))))
      (testing "a game that will time out"
        (ws/chsk-send! "status-test" [:game/timeout-soon "gameid"])
        (is (re-find #"toast-error.*Game will time out" (peek (pop @sent))))
        (is (re-find #"playSounds.*time-out.*0.5" (peek @sent))))
      (testing "a game error"
        (ws/chsk-send! "status-test" [:game/error])
        (is (re-find #"toast-error.*Internal Server Error" (peek @sent)))))))

(deftest every-page-of-a-player-keeps-them-in-their-game
  (let [beats? (fn [username] (some? (re-find #"/next/game/heartbeat" (html (status/status-bar {:user {:username username :options {}}})))))]
    (with-lobbies {"started" {:gameid "started" :started true :state (atom {}) :players [{:uid "beat-player" :side "Corp" :user {:username "beat-player"}}]}
                   "pending" {:gameid "pending" :players [{:uid "beat-waiting" :side "Corp" :user {:username "beat-waiting"}}]}}
      #(is (= [true false false] (map beats? ["beat-player" "beat-waiting" "beat-nobody"]))))))

(deftest a-replay-hides-the-buttons-of-the-game
  (with-lobbies {"live" {:gameid "live" :started true :state (atom {}) :players [{:uid "bar-player" :side "Corp" :user {:username "bar-player"}}]}}
    (fn []
      (let [user {:username "bar-player" :options {}}
            concede? #(some? (re-find #":concede" (html (status/status-bar {:user user :params %}))))
            {:keys [id]} (replay/start! nil user {:history [{}]} "local-replay" nil)]
        (is (not (concede? {:replay id})) "on its page")
        (is (concede? nil) "the others have them")))))
