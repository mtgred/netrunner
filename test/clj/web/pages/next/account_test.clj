(ns ^:eftest/synchronized web.pages.next.account-test
  (:require
   [clojure.test :refer [deftest is]]
   [game.test-framework]
   [hiccup2.core :as h]
   [views.account]
   [web.api-keys :as api-keys]
   [web.auth :as auth]
   [web.pages.next.account :as next-account]
   [web.pages.next.layout :as layout]))

(defn- render [user]
  (with-redefs [auth/email-handler (fn [_] {:status 200 :body {:email "me@example.com"}})
                api-keys/api-keys-handler (fn [_] {:status 200 :body [{:_id "k1" :api-key "key-1" :date "2026-01-02T10:00:00Z"}]})
                next-account/alt-info (fn [_] [])]
    (str (h/html (layout/expand (next-account/content {:user user}))))))

(deftest the-user-sees-their-settings
  (let [page (render {:username "viewer" :options {:pronouns "they" :corp-card-sleeve "ffg-card-back"
                                                   :blocked-users ["pest"] :card-colors "colorblind"}})]
    (is (re-find #"selected=\"\" value=\"they\"" page) "pronouns")
    (is (re-find #"selected=\"\" value=\"ffg-card-back\"" page) "card backs")
    (is (re-find #"pest" page) "blocked users")
    (is (re-find #"card-colors-colorblind" page) "the card colors preview")
    (is (re-find #"key-1" page) "API keys")
    (is (re-find #"data-bind=\"_acctDefaultPassword\"" page) "typed text is a signal")))

(deftest set-all-art-sets-what-each-card-has
  (let [cards [{:code "01001" :images {:en {:default {:stock "a" :wc2015 "b"}}}}
               {:code "01002" :images {:en {:default {:stock "c"}}}}]]
    (is (= {:01001 "wc2015" :01003 "prev"}
           (views.account/set-all-art {:01003 "prev"} cards "wc2015" :en :default)))
    (is (= {} (views.account/set-all-art {:01001 "wc2015"} cards "default" :en :default)))))
