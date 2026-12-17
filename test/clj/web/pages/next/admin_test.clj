(ns ^:eftest/synchronized web.pages.next.admin-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [game.test-framework]
   [web.admin]
   [web.data :as data]
   [web.pages.next.admin :as next-admin]
   [web.pages.next.html :as html]
   [web.pages.next.test-helpers :refer [answer unhandled-throws]]
   [web.pages.next.tournament]
   [web.pages.next.users :as next-users]
   [web.tournament]))

(use-fixtures :each unhandled-throws)

(defn- admin-page [user]
  (with-redefs [data/news (fn [_] [{:_id "n1" :date "2026-01-02T10:00:00Z" :item "News [credit]"}])
                web.admin/version-handler (fn [_] {:status 200 :body {:version "1.2"}})]
    (html/html (#'next-admin/page {:user user}))))

(defn- users-page [user]
  (with-redefs [web.admin/fetch-users (fn [_ _] {:success [{:_id "1" :username "amod" :ismoderator true}
                                                          {:_id "2" :username "anto" :tournament-organizer true}]})
                web.admin/fetch-ip-bans (fn [_ _] {:success [{:username "bad" :ip-address "1.2.3.4"}]})]
    (html/html (#'next-users/page nil user))))

(deftest admins-see-the-admin-page
  (is (re-find #"Site News" (admin-page {:username "a" :isadmin true})))
  (is (re-find #"value=\"1.2\"" (admin-page {:username "a" :isadmin true})))
  (is (not (re-find #"Site News" (admin-page {:username "m" :ismoderator true})))))

(deftest staff-see-the-users-page
  (let [page (users-page {:username "m" :ismoderator true})]
    (is (re-find #"amod" page))
    (is (re-find #"bad - 1.2.3.4" page))
    (is (re-find #"data-bind=\"_userIpLookup\"" page)))
  (is (not (re-find #"Moderators" (users-page {:username "u"})))))

(deftest only-staff-remove-users
  (let [remove-amod (fn [user]
                      (with-redefs [web.admin/fetch-users (fn [_ _] {:success []})
                                    web.admin/fetch-ip-bans (fn [_ _] {:success []})]
                        (some :toast (answer next-users/act-handler {:user user}
                                             {:action :remove-user :user-type :mods :username "amod"}))))]
    (is (= ["error" "Not allowed"] (remove-amod {:username "u"})))
    (with-redefs [web.admin/edit-user! (fn [_ _ data] {:success data})]
      (is (= ["success" "Removed amod"] (remove-amod {:username "m" :ismoderator true}))))))

(deftest organizers-see-the-tournament-page
  (with-redefs [web.tournament/tables (fn [] {:competitive-lobbies [{:gameid "g1" :title "Table 1" :time-extension 3
                                                                    :players [{:uid "c" :side "Corp"} {:uid "r" :side "Runner"}]}]
                                              :tournament-state {:source-uid "to" :round-end (cljc.java-time.instant/plus (cljc.java-time.instant/now) (cljc.java-time.duration/of-minutes 10))}})]
    (let [page (html/html (#'web.pages.next.tournament/page {:username "to" :tournament-organizer true}))]
      (is (re-find #"Table 1: 3" page) "the time extension")
      (is (re-find #"_tExt0&quot;:3" page) "the table signals")
      (is (re-find #"minutes and \d+ seconds remaining" page))
      (is (re-find #"button class=\"disabled\">Declare Round" page) "a round is underway"))
    (is (not (re-find #"Tournament Manager" (html/html (#'web.pages.next.tournament/page {:username "u"})))))))
