(ns web.pages.next.layout
  "The page shell of the /next pages.

  A data-ignore-morph region belongs to the browser: a morph of the page leaves it as it is. The
  server changes one only by its own selector (the log's new lines, the card zoom, toasts), and
  its set-up goes in data-init. data-preserve-attr names the attributes of an element that a morph
  keeps."
  (:require
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [hiccup2.core :as h]
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :refer [zoom-default zoom-max zoom-min zoom-step]]
   [ring.middleware.anti-forgery :as anti-forgery]
   [views.auth-menu :refer [auth-menu forgot-form login-form register-form]]
   [views.navbar :refer [navbar]]
   [web.app-state :as app-state]
   [web.pages.next.ds :as ds]
   [web.pages.next.html :refer [expand]]
   [web.pages.next.status :refer [status-bar]]
   [web.utils :refer [html-response]]
   [web.versions :refer [frontend-version]]))

(defn- css [server-mode]
  (if (= "dev" server-mode)
    "/css/netrunner.css"
    (str "/css/netrunner.css?v=" @frontend-version)))

(defn event-toast
  "The toast of an event the websocket sends a user, as the SPA shows it, if it has one: the args
  of ds/toast."
  [[id data]]
  (case id
    :lobby/toast [(:type data)
                  (let [{:keys [message]} data] (if (keyword? message) (tr [message]) message))
                  {:time-out 30000 :close-button true}]
    :lobby/timeout ["error" (tr [:lobby_closed-msg "Game lobby closed due to inactivity"])
                    {:time-out 0 :close-button true}]
    nil))

(defn modal
  "A Bootstrap modal with content, as reagent-modals shows it. A click outside it or Escape runs
  close, JS."
  [close content]
  [:<>
   [:div.modal-backdrop.fade.in]
   [:div.modal.fade.in {:style {:display "block"}
                        :tabindex "-1"
                        :role "dialog"
                        :data-on:click (str "evt.target === el && " close)
                        :data-on:keydown__window (str "evt.key === 'Escape' && " close)}
    [:div.modal-dialog
     [:div.modal-content content]]]])

(defn- script
  "The URL of mpa.js, with a version so that the browser fetches a changed one: the release's, or
  in dev the file's change time."
  [server-mode]
  (str "/lib/js/mpa.js?v=" (if (= "dev" server-mode)
                             (.lastModified (io/file "resources/public/lib/js/mpa.js"))
                             @frontend-version)))

(def ^:private datastar-url "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.5/bundles/datastar.js")

(def ^:private init-js
  (str "nr.init(" (json/generate-string {:zoomMin zoom-min :zoomMax zoom-max :zoomDefault zoom-default :zoomStep zoom-step}) ")"))

(defn- auth-on [element & [form field]]
  (case element
    :logout {:data-on:click (ds/post "/next/auth/logout")}
    :signup {:data-on:click "document.querySelector(\"input[name='email']\").focus()"}
    :submit {:data-on:submit__prevent (ds/post (str "/next/auth/" (name form)) nil {:contentType "'form'"})}
    :input (when (contains? #{[:register :email] [:register :username] [:forgot :email]} [form field])
             {:data-on:blur (ds/post "/next/auth/check" {:form form :field field :value (ds/js "el.value")})})
    :show {:data-toggle "modal" :data-target (str "#" (name form) "-form")}))

(defn page
  "The page of route with content, and the toast, if any, as the args of ds/toast."
  ([request route href content] (page request route href content nil))
  ([{viewer :user server-mode :system/server-mode :keys [session]} route href content toast]
   ;; A signed-out visitor watching a replay has a stand-in user, see wrap-replay-viewer. The top
   ;; bar shows their replay.
   (let [user (when-not (:anonymous viewer) viewer)
         viewer (or viewer (:replay-viewer session))]
     (html-response
       200
       (str
         (h/html
           (h/raw "<!DOCTYPE html>\n")
           [:html
            [:head
             [:meta {:charset "utf-8"}]
             [:meta {:name "viewport" :content "width=device-width, initial-scale=0.6, minimal-ui"}]
             [:link {:rel "apple-touch-icon" :href "/img/icons/jinteki_167.png"}]
             [:title "Jinteki"]
             [:link {:rel "stylesheet" :href "/lib/css/toastr.min.css"}]
             [:link {:rel "stylesheet" :href (css server-mode)}]
             [:script {:src (script server-mode)}]
             [:script (h/raw init-js)]
             [:style "@media (prefers-reduced-motion: no-preference) { @view-transition { navigation: auto; } }"]
             [:script {:type "module"} (h/raw (str "import * as datastar from '" datastar-url "'; nr.register(datastar)"))]]
            [:body
             [:div#sente-csrf-token {:style {:display "hidden"}
                                     :data-csrf-token (force anti-forgery/*anti-forgery-token*)}]
             [:div#main-content
              (expand
                [:<>
                 [:nav.topnav.blue-shade
                  [:div#left-menu [navbar {:user user} route href]]
                  [:div#right-menu [auth-menu user {:href href :on auth-on}]]
                  (status-bar viewer (some-> (:username user) app-state/uid->lobby))]
                 [:div#auth-forms
                  (when-not user
                    (let [ctx {:on auth-on}]
                      [:div (register-form ctx "") (login-form ctx "") (forgot-form ctx "")]))]
                 [:div#main
                  [:div.item content]]])]
             [:div#toast-container.toast-card {:data-ignore-morph ""} (some->> toast (apply ds/toast) expand)]
             ;; /play has the lobby's or the game's stream. This one closes in a hidden tab, to keep
             ;; within the browser's 6 connections to a site over HTTP/1.1.
             (when (and user (not= "/play" route))
               (ds/connect "/next/status/stream"))
             [:script {:src "https://code.jquery.com/jquery-2.1.1.min.js"}]
             [:script {:src "https://maxcdn.bootstrapcdn.com/bootstrap/3.2.0/js/bootstrap.min.js"}]]]))))))

(defn page-with-toast
  "page for Datastar to morph in, then the toast. Morphs skip the toasts' container, so toasts
  outlive them."
  [request route href content toast]
  (ds/respond request {:patch (h/raw (:body (page request route href content))) :toast toast}))
