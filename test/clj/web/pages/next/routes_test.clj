(ns web.pages.next.routes-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [jinteki.i18n :as i18n]
   [reitit.ring :as ring]
   [web.pages.next.routes :as routes]
   [web.pages.next.test-helpers :refer [one-at-a-time]]))

(use-fixtures :each one-at-a-time)

(deftest pages-are-in-the-users-language
  (i18n/load-dictionary! "public/i18n")
  (let [handler (ring/ring-handler (routes/mpa-routes))
        welcome #(str (:body (handler {:request-method :get :uri "/next" :user %})))]
    (is (re-find #"Bem-vinde!" (welcome {:username "pt" :options {:language "pt"}})))
    (is (re-find #"Welcome!" (welcome {:username "en" :options {}})))
    (is (re-find #"Welcome!" (welcome nil)) "signed out")))
