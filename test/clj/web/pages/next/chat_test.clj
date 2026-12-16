(ns ^:eftest/synchronized web.pages.next.chat-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [game.test-framework]
   [web.chat :as chat]
   [web.data :as data]
   [web.pages.next.chat :as next-chat]
   [web.pages.next.html :as html]
   [web.pages.next.prizes :as prizes]
   [web.pages.next.test-helpers :refer [unhandled-throws]]))

(use-fixtures :each unhandled-throws)

(def ^:private messages
  [{:_id "m1" :username "other" :emailhash "x" :pronouns "they" :msg "playing Hedge Fund" :channel "general"
    :date "2026-01-02T10:00:00Z"}
   {:_id "m2" :username "viewer" :emailhash "y" :msg "hi" :channel "general" :date "2026-01-02T10:01:00Z"}])

(def ^:private viewers
  {:logged-out nil
   :user {:username "viewer" :options {}}
   :mod {:username "mod" :ismoderator true :options {}}})

(defn- render [viewer]
  (with-redefs [chat/messages (fn [_ _ _] messages)
                data/news (fn [_] [{:date "2026-01-01T00:00:00Z" :item "News [credit]"}])]
    (html/html (#'next-chat/page {:user viewer :system/chat {}}))))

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

(deftest prizes-renders
  (is (re-find #"Tournament Prizes" (html/html (#'prizes/page {:username "mod" :ismoderator true})))))
