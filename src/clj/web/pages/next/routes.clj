(ns web.pages.next.routes
  (:require
   [clojure.string :as str]
   [reitit.ring :as ring]
   [ring.middleware.anti-forgery :refer [wrap-anti-forgery]]
   [views.help :refer [help-page]]
   [views.landing :refer [landing]]
   [web.auth :as auth]
   [web.pages.next.about :as about]
   [web.pages.next.account :as account]
   [web.pages.next.admin :as admin]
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

(defn- nyi [{uri :uri}]
  [:div.page-container
   [:div.panel.content-page.blue-shade
    [:h3 "Not yet implemented"]
    [:p [:a {:href (or (not-empty (str/replace-first uri #"^/next" "")) "/")} "Go to the current page"]]]])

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

(defn mpa-routes []
  (ring/router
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
          ["/next/lobby/stream" {:get #'lobby/stream-handler :middleware [auth/wrap-authentication-required]}]
          ["/next/lobby" {:middleware [wrap-anti-forgery auth/wrap-authentication-required]}
           ["/page" {:post #'lobby/page-handler}]
           ["/formats" {:post #'lobby/formats-handler}]
           ["/join" {:post #'lobby/join-handler}]
           ["/create" {:post #'lobby/create-handler}]
           ["/command" {:post #'lobby/command-handler}]
           ["/mod" {:post #'lobby/mod-handler}]]
          ["/next/game/stream" {:get #'game/stream-handler :middleware [auth/wrap-authentication-required]}]
          ["/next/game" {:middleware [wrap-anti-forgery auth/wrap-authentication-required]}
           ["/say" {:post #'game/say-handler}]
           ["/action" {:post #'game/action-handler}]
           ["/card" {:post #'game/card-handler}]
           ["/menu" {:post #'game/menu-handler}]
           ["/status" {:post #'game/status-handler}]
           ["/page" {:post #'game/page-handler}]
           ["/zoom" {:get #'game/zoom-handler}]])))
