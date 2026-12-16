(ns web.pages.next.layout
  "The page shell of the /next pages, and their responses.

  A data-ignore-morph region belongs to the browser: a morph of the page leaves it as it is. The
  server changes one only by its own selector (the log's new lines, the card zoom, toasts), and
  its set-up goes in data-init. data-preserve-attr names the attributes of an element that a morph
  keeps."
  (:require
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [hiccup2.core :as h]
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :refer [zoom-default zoom-max zoom-min zoom-step]]
   [ring.middleware.anti-forgery :as anti-forgery]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [starfederation.datastar.clojure.brotli :as brotli]
   [views.auth-menu :refer [auth-menu forgot-form login-form register-form]]
   [views.navbar :refer [navbar]]
   [web.app-state :as app-state]
   [web.pages.next.ds :as ds]
   [web.pages.next.status :refer [status-bar]]
   [web.utils :refer [html-response]]
   [web.versions :refer [frontend-version]]))

(def ^:private unitless-css
  #{:animation-iteration-count :column-count :flex :flex-grow :flex-shrink :font-weight :line-height
    :opacity :order :orphans :widows :z-index :zoom})

(defn- css-value [k v]
  (if (number? v)
    (let [d (double v)
          n (if (== d (Math/rint d)) (str (long d)) (str d))]
      (if (or (zero? d) (unitless-css k) (str/starts-with? (name k) "--")) n (str n "px")))
    (name v)))

(defn- class-value [v]
  (cond
    (or (nil? v) (false? v)) nil
    (sequential? v) (not-empty (str/join " " (keep #(when % (name %)) v)))
    (keyword? v) (name v)
    :else (str v)))

(def ^:private attr-names
  "Attributes that React renders under another name."
  {:tab-index :tabindex :auto-complete :autocomplete :auto-focus :autofocus :read-only :readonly
   :max-length :maxlength :spell-check :spellcheck :html-for :for})

(defn- attr
  "The value React would render for the attribute, nil to drop it.
  TODO(spa removal): update existing attr values to plain hiccup and remove this."
  [k v]
  (cond
    (fn? v) nil
    (#{:key :ref} k) nil
    (= :class k) (class-value v)
    (and (= :style k) (map? v)) (not-empty (str/join " " (for [[sk sv] v :when (some? sv)]
                                                           (str (name sk) ": " (css-value sk sv) ";"))))
    (and (boolean? v) (or (#{:value :draggable} k) (re-find #"^(data|aria)-" (name k)))) (str v)
    :else v))

(defn- tag? [tag head]
  (and (keyword? head) (re-find (re-pattern (str "^" tag "(?:[#.]|$)")) (name head))))

(defn- select-option
  "Marks the option with value v as selected, as React does for a select's value."
  [v x]
  (cond
    (and (vector? x) (tag? "option" (first x)))
    (let [[head & args] x
          [attrs children] (if (map? (first args)) [(first args) (rest args)] [{} args])]
      (if (= (str v) (str (:value attrs)))
        (into [head (assoc attrs :selected "")] children)
        x))
    (seq? x) (map #(select-option v %) x)
    :else x))

(defn expand
  "Turns reagent hiccup into plain hiccup: calls fn components, splices :<> fragments, and renders
  attributes as React would.
  TODO(spa removal): either update views so we don't need this, or use a hiccup lib that doesn't need it."
  [x]
  (cond
    (vector? x)
    (let [[head & args] x]
      (cond
        (fn? head) (let [result (apply head args)]
                     (when (fn? result)
                       (throw (ex-info "Views must be form-1 components" {:component head})))
                     (expand result))
        (= :<> head) (map expand (cond-> args (map? (first args)) rest))
        (keyword? head) (let [[attrs children] (if (map? (first args))
                                                 [(first args) (rest args)]
                                                 [nil args])
                              value (when (tag? "select" head) (or (:value attrs) (:default-value attrs)))
                              attrs (cond-> attrs (tag? "select" head) (dissoc :value :default-value))]
                          (into (if attrs
                                  [head (into {} (keep (fn [[k v]] (some->> (attr k v) (vector (attr-names k k))))) attrs)]
                                  [head])
                                (cond->> (map expand children)
                                  (some? value) (map #(select-option value %)))))
        :else (mapv expand x)))
    (seq? x) (map expand x)
    :else x))

(defn- css [server-mode]
  (if (= "dev" server-mode)
    "/css/netrunner.css"
    (str "/css/netrunner.css?v=" @frontend-version)))

(defn html
  "Reagent hiccup as an HTML string."
  [x]
  (str (h/html (expand x))))

(defn fragment
  "Renders content alone, for Datastar to patch into the page: at selector, with mode, when given."
  ([content] (fragment content nil))
  ([content {:keys [selector mode]}]
   (cond-> (html-response 200 (html content))
     selector (assoc-in [:headers "datastar-selector"] selector)
     mode (assoc-in [:headers "datastar-mode"] mode))))

(defn toast
  "A toast like the SPA's toastr ones. type is success, info, warning or error. It goes after
  :time-out ms, 3000 by default, 0 to stay, and with :close-button has a close button."
  ([type content] (toast type content nil))
  ([type content {:keys [time-out close-button]}]
   [:div {:class (str "toast toast-" type)
          :aria-live (if (#{"success" "info"} type) "polite" "assertive")
          :data-time-out time-out
          :data-init "@toastShow()"
          :data-on:click "@toastHide()"}
    (when close-button
      [:button.toast-close-button {:type "button" :role "button"} "×"])
    [:div.toast-message content]]))

(defn event-toast
  "The toast of an event the websocket sends a user, as the SPA shows it, if it has one."
  [[id data]]
  (case id
    :lobby/toast (toast (:type data)
                        (let [{:keys [message]} data] (if (keyword? message) (tr [message]) message))
                        {:time-out 30000 :close-button true})
    :lobby/timeout (toast "error" (tr [:lobby_closed-msg "Game lobby closed due to inactivity"])
                          {:time-out 0 :close-button true})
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

(defn sse-response
  "hk-gen/->sse-response, brotli compressed when the browser accepts it."
  [request opts]
  (hk-gen/->sse-response
    request
    (assoc opts hk-gen/write-profile (if (re-find #"\bbr\b" (get-in request [:headers "accept-encoding"] ""))
                                       (brotli/->brotli-profile)
                                       hk-gen/basic-profile))))

(defn sse-once
  "An SSE response that runs (f sse), then closes. response has more :headers, such as cookies'."
  ([request f] (sse-once request nil f))
  ([request response f]
   (sse-response request (assoc (select-keys response [:headers]) hk-gen/on-open (fn [sse] (d*/with-open-sse sse (f sse)))))))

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
  "The page of route with content, and the toast, if any."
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
             [:div#toast-container.toast-card {:data-ignore-morph ""} (some-> toast expand)]
             ;; /play has the lobby's or the game's stream. This one closes in a hidden tab, to keep
             ;; within the browser's 6 connections to a site over HTTP/1.1.
             (when (and user (not= "/play" route))
               [:div {:data-init "@get('/next/status/stream', {retry: 'always', retryMaxCount: Infinity})"}])
             [:script {:src "https://code.jquery.com/jquery-2.1.1.min.js"}]
             [:script {:src "https://maxcdn.bootstrapcdn.com/bootstrap/3.2.0/js/bootstrap.min.js"}]]]))))))

(defn page-with-toast
  "page for Datastar to morph in, then toast appended to #toast-container. Morphs skip that
  container, so toasts outlive them."
  [request route href content toast]
  (sse-once
    request
    (fn [sse]
      (d*/patch-elements! sse (:body (page request route href content)))
      (d*/patch-elements! sse (html toast) {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))))
