(ns web.pages.next.chat-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [web.auth :as auth]
   [web.chat :as chat]
   [web.pages.next.chat :as next-chat]
   [web.pages.next.ds :as ds]
   [web.pages.next.html :as html]
   [web.pages.next.test-helpers :refer [answer on-page one-at-a-time unhandled-throws with-news with-sent]]))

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
      #(html/html (next-chat/page {:user viewer :system/chat {}})))))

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
  (let [request (on-page {:user (:user viewers) :system/chat {}})
        act #(answer next-chat/act-handler request %)
        check (fn [sent]
                (is (re-find #"msg-m1" (peek @sent)) "the page, when it opens")
                (testing "a channel change sends the page"
                  (is (= 204 (:status (act {:action :channel :channel :america}))))
                  (is (re-find #"message-list" (peek @sent)))
                  (is (not (re-find #"msg-m1" (peek @sent)))))
                (testing "a blocked message sends a toast"
                  (is (= {:status 204} (act {:action :say :msg "hi"})))
                  (is (re-find #"toast-warning" (peek @sent))))
                (testing "a blocked user sends a toast"
                  (is (= {:status 204} (act {:action :block :username "other"})))
                  (is (re-find #"Blocked user other" (peek @sent))))
                (is (= 4 (count @sent))))]
    (with-redefs-fn {#'chat/messages (fn [_ _ channel] (if (= "general" channel) messages []))
                     #'chat/say! (fn [& _] {:reason :rate-exceeded})
                     #'next-chat/block! (fn [_ _ username] ["success" (str "Blocked user " username)])}
      #(with-news [] (fn [] (with-sent next-chat/stream-handler request check))))))

(deftest the-chat-opens-in-the-channel-picked-last
  (let [active (fn [cookies]
                 (with-redefs [chat/messages (constantly [])]
                   (with-news [] #(second (re-find #"block-link active\"[^>]*>([^<]*)"
                                                   (html/html (next-chat/page (on-page {:user (:user viewers) :system/chat {} :cookies cookies}))))))))
        pick #(:cookies (answer next-chat/act-handler (on-page {:user (:user viewers)}) {:action :channel :channel %}))]
    (is (= "#general" (active nil)))
    (is (= "#français" (active (pick :français))))
    (is (nil? (pick :no-such-channel)))
    (is (= "#general" (active {"chat-channel" {:value "no-such-channel"}})))))

(deftest a-block-hides-the-user-in-the-open-chat
  (let [request (on-page {:user (:user viewers) :system/chat {}})]
    (with-redefs [auth/save-options! (constantly true)
                  chat/messages (fn [_ {:keys [options]} _]
                                  (remove #(some #{(:username %)} (:blocked-users options)) messages))]
      (with-news []
        (fn []
          (with-sent next-chat/stream-handler request
            (fn [sent]
              (answer next-chat/act-handler request {:action :block :username "other"})
              (is (re-find #"Blocked user other" (peek @sent)))
              (answer next-chat/act-handler (assoc-in request [:user :options :blocked-users] ["other"])
                      {:action :block :username "other"})
              (is (= 2 (count @sent)) "a second block does nothing")
              (ds/push! :chat)
              (is (not (re-find #"msg-m1" (peek @sent))) "at the next message")
              (is (re-find #"msg-m2" (peek @sent))))))))))
