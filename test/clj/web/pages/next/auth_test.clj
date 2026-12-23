(ns web.pages.next.auth-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [web.auth :as auth]
   [web.pages.next.auth :as sut]
   [web.pages.next.test-helpers :refer [answer one-at-a-time]]
   [web.utils :refer [response]]))

(use-fixtures :each one-at-a-time)

(deftest session-cookie-is-for-the-whole-site
  (with-redefs [auth/login-handler (fn [_] (assoc (response 200 {:message "ok"}) :cookies {"session" {:value "token"}}))]
    (is (= [{:script "location.reload()" :cookies {"session" {:value "token" :path "/"}}}]
           (answer sut/login-handler {}))))
  (is (= "/" (get-in (answer sut/logout-handler {}) [0 :cookies "session" :path])) "signing out removes the same cookie"))

(deftest failed-login-shows-why
  (with-redefs [auth/login-handler (fn [_] (response 401 {:error "Invalid login or password"}))]
    (is (= [{:patch [:p.flash-message "Invalid login or password"] :selector "#login-form .flash-message"}]
           (answer sut/login-handler {})))))

(deftest sign-up-is-checked-first
  (is (= [{:patch [:p.flash-message "Passwords must match"] :selector "#register-form .flash-message"}]
         (answer sut/register-handler {:params {:email "a@b.test" :username "a" :password "x" :confirm-password "y"}}))))
