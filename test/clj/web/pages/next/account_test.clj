(ns web.pages.next.account-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is use-fixtures]]
   [game.test-framework]
   [ring.middleware.cookies]
   [views.account]
   [web.api-keys :as api-keys]
   [web.auth :as auth]
   [web.pages.next.account :as next-account]
   [web.pages.next.html :as html]
   [web.pages.next.routes :as routes]
   [web.pages.next.test-helpers :refer [one-at-a-time unhandled-throws]]))

(use-fixtures :each one-at-a-time unhandled-throws)

(defn- render [user]
  (with-redefs [auth/email-handler (fn [_] {:status 200 :body {:email "me@example.com"}})
                api-keys/api-keys-handler (fn [_] {:status 200 :body [{:_id "k1" :api-key "key-1" :date "2026-01-02T10:00:00Z"}]})
                next-account/alt-info (fn [_] [])]
    (html/html (next-account/content {:user user}))))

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

(defn- sent-back
  "The request a browser sends after it gets cookies."
  [cookies]
  (let [[header] (get-in (ring.middleware.cookies/cookies-response {:cookies cookies}) [:headers "Set-Cookie"])]
    (ring.middleware.cookies/cookies-request {:headers {"cookie" (first (str/split header #";"))}})))

(deftest device-settings-stay-on-the-device
  (let [cookies (next-account/device-cookie {} {:sounds false :sounds-volume 20 :pronouns "they"})
        wrap #((#'routes/wrap-device-options identity) %)]
    (is (= "/" (get-in cookies ["device-options" :path])) "for every page")
    (is (= {:sounds false :sounds-volume 20} (next-account/device-options (sent-back cookies)))
        "only the device settings")
    (is (= {:sounds false :sounds-volume 70}
           (next-account/device-options (sent-back (next-account/device-cookie (sent-back cookies) {:sounds-volume 70}))))
        "a save keeps the others")
    (is (= {:sounds-volume 20} (next-account/device-options {:cookies {"device-options" {:value "{\"sounds\": \"no\", \"sounds-volume\": 20}"}}}))
        "an invalid value is dropped")
    (is (nil? (next-account/device-options {:cookies {"device-options" {:value "{not json"}}})))
    (is (= {:sounds false :language "pt"}
           (-> (assoc (sent-back cookies) :user {:username "carol" :options {:sounds true :language "pt"}}) wrap :user :options (select-keys [:sounds :language])))
        "over the account's")
    (is (nil? (:user (wrap (sent-back cookies)))) "a signed-out visitor stays signed out")))
