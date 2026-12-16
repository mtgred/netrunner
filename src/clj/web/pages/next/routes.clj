(ns web.pages.next.routes
  (:require
   [jinteki.i18n :as i18n]
   [reitit.ring :as ring]
   [ring.middleware.anti-forgery :refer [wrap-anti-forgery]]
   [views.help :refer [help-page]]
   [views.landing :refer [landing]]
   [web.auth :as auth]
   [web.data :as data]
   [web.pages.next.about :as about]
   [web.pages.next.account :as account]
   [web.pages.next.admin :as admin]
   [web.pages.next.auth :as next-auth]
   [web.pages.next.cards :as cards]
   [web.pages.next.chat :as chat]
   [web.pages.next.deckbuilder :as deckbuilder]
   [web.pages.next.game :as game]
   [web.pages.next.layout :as layout]
   [web.pages.next.lobby :as lobby]
   [web.pages.next.prizes :as prizes]
   [web.pages.next.stats :as stats]
   [web.pages.next.tournament :as tournament]
   [web.pages.next.users :as users]))

(def pages
  {"/" (fn [_] [landing])
   "/chat" #'chat/content
   "/cards" #'cards/content
   "/deckbuilder" #'deckbuilder/content
   "/play" #'game/content
   "/help" (fn [_] (help-page))
   "/account" #'account/content
   "/stats" #'stats/content
   "/about" #'about/content
   "/tournament" #'tournament/content
   "/admin" #'admin/content
   "/users" #'users/content
   "/prizes" #'prizes/content})

(defn- next-path
  "TODO(spa removal): remove this and the navbar href arg"
  [route]
  (if (= "/" route) "/next" (str "/next" route)))

(defn- anonymous-viewer
  "Who a signed-out visitor watches replays as. No username is this long."
  []
  (let [id (str "anonymous-" (random-uuid))]
    {:_id id :username id :anonymous true :options {}}))

(defn- wrap-replay-viewer
  "Lets a signed-out visitor who opened a replay use the board: the :replay-viewer kept in their
  session stands in for a user."
  [handler]
  (fn [{:keys [user session] :as request}]
    (handler (cond-> request (and (nil? user) (:replay-viewer session)) (assoc :user (:replay-viewer session))))))

(defn- open-replay
  "Opens the request's replay, then the game page shows it. Else the game page says why not. A
  signed-out visitor watches as an anonymous viewer, as the SPA lets them."
  [{:keys [user session] :as request}]
  (let [viewer (or user (:replay-viewer session) (anonymous-viewer))
        request (assoc request :user viewer)]
    (cond-> (if-let [toast (game/open-replay! request)]
              (layout/page request "/play" next-path (game/content request) toast)
              {:status 302 :headers {"Location" "/next/play"}})
      (:anonymous viewer) (assoc :session (assoc session :replay-viewer viewer)))))

(defn- wrap-device-options
  "Adds to the user's options the settings the SPA keeps on the device, which /next keeps in a
  cookie."
  [handler]
  (fn [{:keys [user] :as request}]
    (let [device (when user (account/device-options request))]
      (handler (cond-> request device (update-in [:user :options] merge device))))))

(defn- wrap-language
  "Renders in the user's language and card language."
  [handler]
  (fn [{:keys [user] :as request}]
    (some->> (get-in user [:options :card-language]) (data/load-localized-cards! (:system/db request)))
    (i18n/in-language user (handler request))))

(defn mpa-routes []
  (ring/router
    (into ["" {:middleware [wrap-device-options wrap-language]}]
      (conj (vec (for [[route content] pages]
                   [(next-path route) {:get #(layout/page % route next-path (content %))
                                       :middleware (cond-> [wrap-anti-forgery] (= "/play" route) (conj wrap-replay-viewer))}]))
            ["/next/cards/page" {:get #'cards/page-handler}]
            ["/next/cards/select-art" {:post #(let [[request toast] (cards/save-art %)]
                                                (layout/page-with-toast request "/cards" next-path (cards/content request) toast))
                                       :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/deckbuilder/act" {:post #'deckbuilder/act-handler
                                      :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/prizes/act" {:post #'prizes/act-handler
                                 :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/auth" {:middleware [wrap-anti-forgery]}
             ["/login" {:post #'next-auth/login-handler}]
             ["/register" {:post #'next-auth/register-handler}]
             ["/forgot" {:post #'next-auth/forgot-handler}]
             ["/check" {:post #'next-auth/check-handler}]
             ["/logout" {:post #'next-auth/logout-handler :middleware [auth/wrap-authentication-required]}]]
            ["/next/chat/stream" {:get #'chat/stream-handler :middleware [auth/wrap-authentication-required]}]
            ["/next/chat" {:middleware [wrap-anti-forgery auth/wrap-authentication-required]}
             ["/say" {:post #'chat/say-handler}]
             ["/act" {:post #'chat/act-handler}]
             ["/zoom" {:post #'chat/zoom-handler}]]
            ["/next/account/act" {:post #'account/act-handler
                                  :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/admin/act" {:post #'admin/act-handler
                                :middleware [wrap-anti-forgery auth/wrap-authorization-required]}]
            ["/next/tournament/act" {:post #'tournament/act-handler
                                     :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/users/act" {:post #'users/act-handler
                                :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/stats/act" {:post #'stats/act-handler
                                :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/status/stream" {:get #'lobby/status-stream-handler :middleware [auth/wrap-authentication-required]}]
            ["/next/lobby/stream" {:get #'lobby/stream-handler :middleware [auth/wrap-authentication-required]}]
            ["/next/lobby" {:middleware [wrap-anti-forgery auth/wrap-authentication-required]}
             ["/page" {:post #'lobby/page-handler}]
             ["/formats" {:post #'lobby/formats-handler}]
             ["/join" {:post #'lobby/join-handler}]
             ["/create" {:post #'lobby/create-handler}]
             ["/replay" {:post #'lobby/replay-handler}]
             ["/command" {:post #'lobby/command-handler}]
             ["/mod" {:post #'lobby/mod-handler}]]
            ["/next/replay/:gameid" {:get open-replay :middleware [wrap-anti-forgery]}]
            ["/next/bug-report/:bugid" {:get open-replay :middleware [wrap-anti-forgery]}]
            ["/next/game/stream" {:get #'game/stream-handler :middleware [wrap-replay-viewer auth/wrap-authentication-required]}]
            ["/next/game" {:middleware [wrap-replay-viewer wrap-anti-forgery auth/wrap-authentication-required]}
             ["/say" {:post #'game/say-handler}]
             ["/action" {:post #'game/action-handler}]
             ["/card" {:post #'game/card-handler}]
             ["/menu" {:post #'game/menu-handler}]
             ["/status" {:post #'game/status-handler}]
             ["/page" {:post #'game/page-handler}]
             ["/zoom" {:get #'game/zoom-handler}]
             ["/replay/act" {:post #'game/replay-act-handler}]
             ["/replay/new-game" {:post #'game/replay-new-game-handler}]
             ["/replay/annotations" {:get #'game/replay-annotations-handler}]]))))
