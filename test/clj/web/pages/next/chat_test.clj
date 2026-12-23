(ns web.pages.next.chat-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [game.test-framework]
   [web.chat :as chat]
   [web.pages.next.chat :as next-chat]
   [web.pages.next.html :as html]
   [web.pages.next.prizes :as prizes]
   [web.pages.next.test-helpers :refer [answer one-at-a-time recording-sse unhandled-throws with-news]]))

(use-fixtures :each one-at-a-time unhandled-throws)

(def ^:private messages
  [{:_id "m1" :username "other" :emailhash "x" :pronouns "they" :msg "playing Hedge Fund" :channel "general"
    :date "2026-01-02T10:00:00Z"}
   {:_id "m2" :username "viewer" :emailhash "y" :msg "hi" :channel "general" :date "2026-01-02T10:01:00Z"}])

(def ^:private viewers
  {:logged-out nil
   :user {:username "viewer" :options {}}
   :mod {:username "mod" :ismoderator true :options {}}})

(defn- render [viewer]
  (with-redefs [chat/messages (fn [_ _ _] messages)]
    (with-news [{:date "2026-01-01T00:00:00Z" :item "News [credit]"}]
      #(html/html (#'next-chat/page {:user viewer :system/chat {}})))))

(deftest every-viewer-renders
  (doseq [[k viewer] viewers]
    (testing (name k)
      (is (string? (render viewer))))))

(deftest what-viewers-see
  (let [html (into {} (for [[k viewer] viewers] [k (render viewer)]))]
    (is (not (re-find #"playing" (:logged-out html))) "messages need an account")
    (is (re-find #"data-card-title=\"Hedge Fund\"" (:user html)) "card names can zoom")
    (is (re-find #"msg-m1" (:user html)) "messages have ids, to delete them")
    (is (re-find #"Block User" (:user html)))
    (is (not (re-find #"Delete Message" (:user html))))
    (is (re-find #"Delete Message" (:mod html)))
    (is (re-find #"Friday, Jan 2, 2026" (:user html)))))

(deftest handlers-answer-on-the-stream
  (let [sent (atom [])
        request {:user (:user viewers) :system/chat {}}
        streams @#'next-chat/streams
        act #(answer next-chat/act-handler request %)
        check (fn []
                (testing "a channel change sends the page"
                  (is (= {:status 204} (act {:action :channel :channel :america})))
                  (is (re-find #"id=\"chat-page\"" (peek @sent)))
                  (is (not (re-find #"msg-m1" (peek @sent)))))
                (testing "a blocked message sends a toast"
                  (is (= {:status 204} (answer next-chat/say-handler request {:msg "hi"})))
                  (is (re-find #"toast-warning" (peek @sent))))
                (testing "a blocked user sends a toast"
                  (is (= {:status 204} (act {:action :block :username "other"})))
                  (is (re-find #"Blocked user other" (peek @sent))))
                (is (= 3 (count @sent))))]
    (swap! streams assoc-in ["viewer" (recording-sse sent)] {:request request})
    (try
      (with-redefs-fn {#'chat/messages (fn [_ _ channel] (if (= "general" channel) messages []))
                       #'chat/say! (fn [& _] {:reason :rate-exceeded})
                       #'next-chat/block! (fn [_ _ username] ["success" (str "Blocked user " username)])}
        #(with-news [] check))
      (finally
        (swap! streams dissoc "viewer")
        (swap! @#'next-chat/pages dissoc "viewer")))))

(deftest prizes-renders
  (is (re-find #"Tournament Prizes" (html/html (#'prizes/page {:username "mod" :ismoderator true})))))

(deftest chat-events-send-the-page
  (let [sent (atom [])
        streams @#'next-chat/streams
        event! (fn [event]
                 (with-redefs [chat/messages (fn [_ _ _] messages)]
                   (with-news [] #(@chat/on-event event {:username "other"}))))]
    (swap! streams assoc-in ["viewer" (recording-sse sent)] {:request {:user (:user viewers) :system/chat {}}})
    (try
      (event! [:chat/message {:channel "america" :msg "elsewhere" :username "other"}])
      (is (empty? @sent) "not to a viewer of another channel")
      (doseq [event [[:chat/message {:channel "general" :msg "hi" :username "other"}]
                     [:chat/delete-msg {:_id "m1" :channel "general"}]
                     [:chat/delete-all {:username "other"}]]]
        (event! event))
      (is (= 3 (count @sent)))
      (is (every? #(re-find #"id=\"chat-page\"" %) @sent))
      (finally (swap! streams dissoc "viewer")))))
