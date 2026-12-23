(ns web.pages.new.routes
  "The URLs of the /new pages."
  (:require
   [cljc.java-time.zone-id :as zone]
   [jinteki.i18n :as i18n]
   [jinteki.settings :as settings]
   [reitit.ring :as ring]
   [ring.middleware.anti-forgery :refer [wrap-anti-forgery]]
   [views.help :refer [help-page]]
   [views.landing :refer [landing]]
   [views.utils :refer [*time-zone*]]
   [web.auth :refer [wrap-authentication-required wrap-authorization-required]]
   [web.data :as data]
   [web.pages.new.about :as about]
   [web.pages.new.account :as account]
   [web.pages.new.admin :as admin]
   [web.pages.new.auth :as mpa-auth]
   [web.pages.new.cards :as cards]
   [web.pages.new.chat :as chat]
   [web.pages.new.deckbuilder :as deckbuilder]
   [web.pages.new.ds :as ds]
   [web.pages.new.game :as game]
   [web.pages.new.layout :as layout]
   [web.pages.new.lobby :as lobby]
   [web.pages.new.prizes :as prizes]
   [web.pages.new.replay :as replay]
   [web.pages.new.stats :as stats]
   [web.pages.new.status :as status]
   [web.pages.new.tournament :as tournament]
   [web.pages.new.users :as users]))

(defn- time-zone
  "The browser's time zone, which mpa.js puts in a cookie, else the server's."
  [{:keys [cookies]}]
  (try (zone/of (get-in cookies ["time-zone" :value]))
       (catch Exception _ (zone/system-default))))

(defn- wrap-locale
  "Renders in the user's language and card language, with dates in the browser's time zone. The browser
  has the language of a visitor, and of a user who never picked one."
  [handler]
  (fn [{:keys [user headers] :as request}]
    (let [language (settings/supported-language (re-find #"^[^,;]+" (str (get headers "accept-language"))))
          request (cond-> request user (update-in [:user :options] #(merge {:language language} %)))]
      (some->> (get-in user [:options :card-language]) (data/load-localized-cards! (:system/db request)))
      (binding [*time-zone* (time-zone request)]
        (i18n/in-language (or (:user request) {:options {:language language}})
          (handler request))))))

(defn- wrap-user-or
  "Runs handler for a signed-in user, and for a visitor who does one of actions, a set. After a login
  or a logout in another tab, the page is of somebody else: a 403 makes the browser load it again."
  [handler actions]
  (let [for-user (wrap-authentication-required handler)]
    (fn [{:keys [user] :as request}]
      (cond
        (not= (:username user) (:username (ds/signals request))) {:status 403}
        (contains? actions (:action (ds/data request))) (handler request)
        :else (for-user request)))))

(defn- page-route
  "The route of a page: GET shows (page request), and POST runs act-handler, for a signed-in user, and
  for a visitor who does one of visitor-actions."
  [route page & [act-handler visitor-actions]]
  [(layout/path route)
   (cond-> {:get #(layout/document % route (page %))}
     act-handler (assoc :post {:handler act-handler :middleware [[wrap-user-or visitor-actions]]}))])

(defn mpa-routes []
  (ring/router
    ["" {:middleware [account/wrap-device-options wrap-locale]}
     ["" {:middleware [wrap-anti-forgery]}
      (page-route "/" (fn [_] [landing]))
      (page-route "/chat" #'chat/page #'chat/act-handler)
      (page-route "/cards" #'cards/page #'cards/act-handler)
      (page-route "/deckbuilder" #'deckbuilder/page #'deckbuilder/act-handler deckbuilder/visitor-actions)
      (page-route "/play" #'game/page)
      (page-route "/help" (fn [_] (help-page)))
      (page-route "/account" #'account/page #'account/act-handler)
      (page-route "/stats" #'stats/page #'stats/act-handler)
      (page-route "/about" #'about/page)
      (page-route "/tournament" #'tournament/page #'tournament/act-handler)
      (page-route "/admin" #'admin/page (wrap-authorization-required #'admin/act-handler))
      (page-route "/users" #'users/page #'users/act-handler)
      (page-route "/prizes" #'prizes/page #'prizes/act-handler)
      ["/new"
       ["/cards/more" {:get #'cards/more-handler}]
       ["/replay/:gameid" {:get #'game/open-replay-handler}]
       ["/bug-report/:bugid" {:get #'game/open-replay-handler}]
       ["/auth"
        ["/login" {:post #'mpa-auth/login-handler}]
        ["/register" {:post #'mpa-auth/register-handler}]
        ["/forgot" {:post #'mpa-auth/forgot-handler}]
        ["/check" {:post #'mpa-auth/check-handler}]
        ["/logout" {:post #'mpa-auth/logout-handler}]]
       ["/chat/zoom" {:post #'chat/zoom-handler :middleware [wrap-authentication-required]}]
       ["/lobby/act" {:post #'lobby/act-handler :middleware [[wrap-user-or #{:room :reload}]]}]
       ["/lobby/replay" {:post #'lobby/replay-handler :middleware [wrap-authentication-required]}]
       ["/game" {:middleware [wrap-authentication-required]}
        ["/heartbeat" {:post #'game/heartbeat-handler}]
        ["/page" {:post #'game/page-handler}]
        ["/card" {:post #'game/card-handler}]
        ["/say" {:post #'game/say-handler}]
        ["/status" {:post #'game/status-handler}]
        ["/zoom" {:post #'game/zoom-handler}]
        ["/save-options" {:post #'game/save-options-handler}]
        ["/replay/act" {:post #'game/replay-act-handler}]
        ["/replay/new-game" {:post #'replay/new-game-handler}]
        ["/replay/annotations" {:get #'replay/annotations-handler}]]]]
     ;; The streams. The CSRF check would start a session, whose cookie a stream can't set.
     ["/new" {:middleware [wrap-authentication-required]}
      ["/status/stream" {:get #'status/stream-handler}]
      ["/chat/stream" {:get #'chat/stream-handler}]
      ["/lobby/stream" {:get #'lobby/stream-handler}]
      ["/game/stream" {:get #'game/stream-handler}]]]))
