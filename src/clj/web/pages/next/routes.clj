(ns web.pages.next.routes
  (:require
   [clojure.string :as str]
   [reitit.ring :as ring]
   [views.landing :refer [landing]]
   [web.pages.next.about :as about]
   [web.pages.next.cards :as cards]
   [web.pages.next.layout :as layout]))

(defn- nyi [{uri :uri}]
  [:div.page-container
   [:div.panel.content-page.blue-shade
    [:h3 "Not yet implemented"]
    [:p [:a {:href (or (not-empty (str/replace-first uri #"^/next" "")) "/")} "Go to the current page"]]]])

(def pages
  {"/" (fn [_] [landing])
   "/chat" nyi
   "/cards" #'cards/content
   "/deckbuilder" nyi
   "/play" nyi
   "/help" nyi
   "/account" nyi
   "/stats" nyi
   "/about" #'about/content
   "/tournament" nyi
   "/admin" nyi
   "/users" nyi
   "/prizes" nyi})

(defn- next-path
  "TODO(spa removal): remove this and the navbar href arg"
  [route]
  (if (= "/" route) "/next" (str "/next" route)))

(defn mpa-routes []
  (ring/router
    (conj (vec (for [[route content] pages]
                 [(next-path route) {:get #(layout/page % route next-path (content %))}]))
          ["/next/cards/page" {:get #'cards/page-handler}])))
