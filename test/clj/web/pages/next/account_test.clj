(ns web.pages.next.account-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is use-fixtures]]
   [ring.middleware.cookies]
   [views.account]
   [web.api-keys :as api-keys]
   [web.auth :as auth]
   [web.data :as data]
   [web.pages.next.account :as next-account]
   [web.pages.next.html :as html]
   [web.pages.next.test-helpers :refer [answer on-page one-at-a-time unhandled-throws]]))

(use-fixtures :each one-at-a-time unhandled-throws)

(defn- with-account [f]
  (with-redefs [auth/email-handler (fn [_] {:status 200 :body {:email "me@example.com"}})
                api-keys/api-keys-handler (fn [_] {:status 200 :body [{:_id "k1" :api-key "key-1" :date "2026-01-02T10:00:00Z"}]})
                data/alt-info (fn [_] [])]
    (f)))

(defn- render [user]
  (with-account #(html/html (next-account/page (on-page {:user user})))))

(deftest the-user-sees-their-settings
  (let [page (render {:username "viewer" :options {:pronouns "they" :corp-card-sleeve "ffg-card-back"
                                                   :blocked-users ["pest"] :card-colors "colorblind"}})]
    (is (re-find #"selected=\"selected\" value=\"they\"" page) "pronouns")
    (is (re-find #"selected=\"selected\" value=\"ffg-card-back\"" page) "card backs")
    (is (re-find #"style=\"max-width: 200px;\"" page) "their previews: the view has :maxWidth, as React takes it")
    (is (re-find #"pest" page) "blocked users")
    (is (re-find #"card-colors-colorblind" page) "the card colors preview")
    (is (re-find #"key-1" page) "API keys")
    (is (re-find #"data-bind=\"_acctDefaultPassword\"" page) "typed text is a signal")))

(deftest cancel-closes-the-email-dialog
  (let [request (on-page {:user {:username "viewer" :options {}}})
        dialog? (fn [data]
                  (let [[{:keys [page]}] (answer next-account/act-handler request data)]
                    (some? (re-find #"_acctEmail" (html/html page)))))]
    (with-account
      (fn []
        (is (dialog? {:action :change-email}))
        (is (dialog? {:action :email-blur :email "me@"}))
        (is (not (dialog? {:action :email-cancel})))
        (is (not (dialog? {:action :email-blur :email "me@"})) "the click on Cancel also sends the blur")))))

(deftest update-profile-saves-what-the-page-edits
  (let [saved (atom nil)
        request (on-page {:user {:username "saver" :options {:blocked-users ["pest"] :default-decks {:Corp {:standard "deck"}}}}})]
    (with-account
      (fn []
        (with-redefs [auth/update-profile-handler (fn [{options :body}] (reset! saved options) {:status 200})]
          (answer next-account/act-handler request
                  {:action :update-profile :typed {:custom-bg-url "https://example.com/bg.png"}}))
        (is (= "https://example.com/bg.png" (:custom-bg-url @saved)))
        (is (= ["pest"] (:blocked-users @saved)) "also when they signed in from another tab, which didn't open the page")
        (with-redefs [auth/update-profile-handler (fn [{options :body}] (reset! saved options) {:status 200})]
          (answer next-account/act-handler (assoc-in request [:user :options :default-decks :Corp :standard] "newer")
                  {:action :update-profile :typed {}}))
        (is (= {:Corp {:standard "newer"}} (:default-decks @saved)) "the account's, which the deck builder may have changed since")))))

(deftest a-signed-out-user-is-asked-to-log-in
  (is (= [:div {:data-init "@login()"}] (next-account/page {}))))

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
        wrap (next-account/wrap-device-options identity)]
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
