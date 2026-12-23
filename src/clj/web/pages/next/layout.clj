(ns web.pages.next.layout
  "The document around a page: head, navbar, top bar, sign-in forms and toasts."
  (:require
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [hiccup2.core :as h]
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :refer [zoom-default zoom-max zoom-min zoom-step]]
   [ring.middleware.anti-forgery :as anti-forgery]
   [ring.util.response :refer [header]]
   [views.auth-menu :refer [auth-menu forgot-form login-form register-form]]
   [views.navbar :refer [navbar]]
   [web.pages.next.ds :as ds]
   [web.pages.next.html :refer [html]]
   [web.pages.next.status :refer [status-bar timeout-toast!]]
   [web.utils :refer [html-response]]
   [web.versions :refer [frontend-version]]))

(defn- css [server-mode]
  (if (= "dev" server-mode)
    "/css/netrunner.css"
    (str "/css/netrunner.css?v=" @frontend-version)))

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
                        :data-on:keydown__window (ds/by-key {"Escape" close})}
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

(defn path
  "Where the page of an SPA route is.
  TODO(spa removal): remove this and the navbar's href arg"
  [route]
  (if (= "/" route) "/next" (str "/next" route)))

(defn- auth-on [element & [form field]]
  (case element
    :logout {:data-on:click (ds/post "/next/auth/logout")}
    :signup {:data-on:click "document.querySelector(\"input[name='email']\").focus()"}
    :submit {:data-on:submit__prevent (ds/post-form (str "/next/auth/" (name form)))}
    :input (when (contains? #{[:register :email] [:register :username] [:forgot :email]} [form field])
             {:data-on:blur (ds/post "/next/auth/check" {:form form :field field :value (ds/js "el.value")})})
    :show {:data-toggle "modal" :data-target (str "#" (name form) "-form")}
    (ds/unhandled :auth element)))

(defn document
  "The HTML document of route, with page in it, and the toast, if any, as the args of ds/toast. Its
  signals go with each request of the page, see ds/page-state, replay/session and routes/wrap-user-or.
  The browser doesn't keep it: Back loads the page again."
  ([request route page] (document request route page nil))
  ([{:keys [user params] server-mode :system/server-mode :as request} route page toast]
   (header
     (html-response
       200
       (str
         "<!DOCTYPE html>\n"
         (html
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
            [:body {:data-signals {:pageId (str (random-uuid)) :username (:username user) :replay (:replay params)}}
             [:div#sente-csrf-token {:style {:display "hidden"}
                                     :data-csrf-token (force anti-forgery/*anti-forgery-token*)}]
             [:div#main-content
              [:nav.topnav.blue-shade
               [:div#left-menu [navbar {:user user} route path]]
               [:div#right-menu [auth-menu user {:href path :on auth-on}]]
               (status-bar request)]
              [:div#auth-forms
               (when-not user
                 (let [ctx {:on auth-on}]
                   [:div (register-form ctx "") (login-form ctx "") (forgot-form ctx "")]))]
              [:div#main
               [:div#page.item page]]]
             [:div#toast-container.toast-card {:data-ignore-morph ""}
              (some->> (or toast (timeout-toast! (:username user))) (apply ds/toast))]
             (when user
               [:<>
                (ds/connect "/next/status/stream")
                ;; mpa.js shows them.
                [:template#connection-lost
                 (ds/toast "error" (tr [:game_lost-connection "Lost connection to server. Reconnecting."]) {:time-out 0 :close-button true})]
                [:template#connection-back
                 (ds/toast "success" (tr [:game_reconnected-to-server "Reconnected to server"]))]])
             [:script {:src "https://code.jquery.com/jquery-2.1.1.min.js"}]
             [:script {:src "https://maxcdn.bootstrapcdn.com/bootstrap/3.2.0/js/bootstrap.min.js"}]]])))
     "Cache-Control" "no-store")))
