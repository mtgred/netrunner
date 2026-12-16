(ns web.pages.next.routes-test
  (:require
   [clojure.test :refer [deftest is]]
   [jinteki.i18n :as i18n]
   [reitit.ring :as ring]
   [web.pages.next.routes :as routes]))

(deftest pages-are-in-the-users-language
  (i18n/load-dictionary! "public/i18n")
  (let [handler (ring/ring-handler (routes/mpa-routes))
        welcome #(str (:body (handler {:request-method :get :uri "/next" :user %})))]
    (is (re-find #"Bem-vinde!" (welcome {:username "pt" :options {:language "pt"}})))
    (is (re-find #"Welcome!" (welcome {:username "en" :options {}})))
    (is (re-find #"Welcome!" (welcome nil)) "signed out")))

(deftest status-stream-on-pages-but-play
  (let [handler (ring/ring-handler (routes/mpa-routes))
        page #(str (:body (handler {:request-method :get :uri % :user %2})))
        user {:username "carol" :options {}}]
    (is (re-find #"/next/status/stream" (page "/next" user)))
    (is (re-find #"id=\"status\"" (page "/next" nil)) "the top bar, for a signed-out user too")
    (is (not (re-find #"/next/status/stream" (page "/next" nil))) "no stream without a user")))
