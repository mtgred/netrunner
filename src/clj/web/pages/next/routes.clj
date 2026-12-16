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

(defn- open-replay
  "Opens the request's replay, then the game page shows it. Else the game page says why not."
  [request]
  (if-let [toast (game/open-replay! request)]
    (layout/page request "/play" next-path (game/content request) toast)
    {:status 302 :headers {"Location" "/next/play"}}))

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
                                       :middleware [wrap-anti-forgery]}]))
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
            ["/next/replay/:gameid" {:get open-replay :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/bug-report/:bugid" {:get open-replay :middleware [wrap-anti-forgery auth/wrap-authentication-required]}]
            ["/next/game/stream" {:get #'game/stream-handler :middleware [auth/wrap-authentication-required]}]
            ["/next/game" {:middleware [wrap-anti-forgery auth/wrap-authentication-required]}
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
