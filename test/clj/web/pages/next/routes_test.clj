(ns web.pages.next.routes-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [jinteki.i18n :as i18n]
   [reitit.ring :as ring]
   [web.decks :as decks]
   [web.pages.next.ds :as ds]
   [web.pages.next.routes :as routes]
   [web.pages.next.test-helpers :refer [one-at-a-time with-news]]))

(use-fixtures :each one-at-a-time)

(deftest pages-are-in-the-users-language
  (i18n/load-dictionary! "public/i18n")
  (let [handler (ring/ring-handler (routes/mpa-routes))
        welcome (fn [user & [browser-language]]
                  (re-find #"Bem-vinde!|Welcome!"
                           (str (:body (handler {:request-method :get :uri "/next" :user user
                                                 :headers {"accept-language" browser-language}})))))
        [portuguese english nobody] [{:username "pt" :options {:language "pt"}} {:username "en" :options {:language "en"}} {:username "new"}]]
    (is (= ["Bem-vinde!" "Welcome!"] (map #(welcome % "fr") [portuguese english])))
    (is (= ["Bem-vinde!" "Bem-vinde!"] (map #(welcome % "pt-BR,pt;q=0.9,en;q=0.8") [nobody nil]))
        "the browser's, for a user who picked none and for a visitor")
    (is (= ["Welcome!" "Welcome!"] (map welcome [nobody nil])))))

(deftest dates-are-in-the-browsers-time-zone
  (let [handler (ring/ring-handler (routes/mpa-routes))
        date (fn [time-zone]
               (re-find #"Jan .*?\d\d:\d\d" (:body (handler {:request-method :get :uri "/next/chat" :headers {}
                                                            :cookies {"time-zone" {:value time-zone}}}))))]
    (with-news [{:date "2026-01-10T03:00:00Z" :item "News"}]
      (fn []
        (is (= ["Jan 9, 2026 - 22:00" "Jan 10, 2026 - 12:00"] (map date ["America/New_York" "Asia/Tokyo"])))
        (is (= (date nil) (date "no zone")) "else the server's")))))

(deftest each-load-is-a-page-of-its-own
  (let [handler (ring/ring-handler (routes/mpa-routes))
        [one two] (repeatedly #(handler {:request-method :get :uri "/next" :headers {}}))
        page-id #(second (re-find #"pageId&quot;:&quot;([^&]+)" (:body %)))]
    (is (some? (page-id one)))
    (is (not= (page-id one) (page-id two)))
    (is (= "no-store" (get-in one [:headers "Cache-Control"])) "or Back shows an old one")))

(defn- post
  "The status of the answer to an action on the page at uri. page-user is who the page was opened by."
  [uri action & [user page-user]]
  (:status ((ring/ring-handler (routes/mpa-routes))
            {:request-method :post :uri uri :user user
             :session {:ring.middleware.anti-forgery/anti-forgery-token "token"}
             :headers {"x-csrf-token" "token"}
             :body {:username (:username page-user) :data (ds/edn {:action action})}})))

(deftest a-page-of-somebody-else-loads-again
  (let [[alice bob] [{:username "alice"} {:username "bob"}]]
    (is (= 204 (post "/next/chat" :none alice alice)))
    (is (= 403 (post "/next/chat" :none alice nil)) "opened signed out, before a login in another tab")
    (is (= 403 (post "/next/chat" :none nil alice)) "signed out in another tab")
    (is (= 403 (post "/next/chat" :none bob alice)))))

(deftest a-visitor-can-look-around
  (let [statuses (fn [uri & actions] (map #(post uri %) actions))]
    (with-redefs [ds/respond (constantly {:status 200})
                  decks/user-decks (constantly [])]
      (is (= [200 200 401 401] (statuses "/next/lobby/act" :room :reload :create :format)))
      (is (= [200 200 401 401] (statuses "/next/deckbuilder" :deck-select :edit :save :confirm-delete)))
      (is (= [401 401] (statuses "/next/chat" :say :channel))))))
