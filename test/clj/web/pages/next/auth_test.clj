(ns web.pages.next.auth-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [web.auth :as auth]
   [web.pages.next.auth :as sut]
   [web.pages.next.test-helpers :refer [one-at-a-time]]
   [web.utils :refer [response]]))

(use-fixtures :each one-at-a-time)

(deftest session-cookie-is-for-the-whole-site
  (with-redefs [auth/login-handler (fn [_] (assoc (response 200 {:message "ok"}) :cookies {"session" {:value "token"}}))]
    (let [{:keys [body cookies]} (sut/login-handler {})]
      (is (= "location.reload()" body))
      (is (= {"session" {:value "token" :path "/"}} cookies))))
  (is (= "/" (get-in (sut/logout-handler {}) [:cookies "session" :path])) "signing out removes the same cookie"))

(deftest failed-login-shows-why
  (with-redefs [auth/login-handler (fn [_] (response 401 {:error "Invalid login or password"}))]
    (let [{:keys [body headers]} (sut/login-handler {})]
      (is (= "#login-form .flash-message" (get headers "datastar-selector")))
      (is (re-find #"Invalid login or password" body)))))

(deftest sign-up-is-checked-first
  (let [{:keys [body]} (sut/register-handler {:params {:email "a@b.test" :username "a" :password "x" :confirm-password "y"}})]
    (is (re-find #"Passwords must match" body))))
