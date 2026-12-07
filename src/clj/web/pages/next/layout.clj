(ns web.pages.next.layout
  (:require
   [clojure.string :as str]
   [hiccup2.core :as h]
   [jinteki.settings :refer [zoom-default zoom-max zoom-min zoom-step]]
   [ring.middleware.anti-forgery :as anti-forgery]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [starfederation.datastar.clojure.brotli :as brotli]
   [views.auth-menu :refer [auth-menu]]
   [views.navbar :refer [navbar]]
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

(def ^:private hide-toast
  "el.animate({opacity: [getComputedStyle(el).opacity, 0]}, 1000).finished.then(() => el.remove())")

(defn toast
  "A toast like the SPA's toastr ones. type is success, info, warning or error."
  [type content]
  [:div {:class (str "toast toast-" type)
         :aria-live "polite"
         :data-init (str "el.animate({opacity: [0, getComputedStyle(el).opacity]}, 300); setTimeout(() => "
                         hide-toast ", 3000)")
         :data-on:click hide-toast}
   [:div.toast-message content]])

(defn sse-response
  "hk-gen/->sse-response, brotli compressed when the browser accepts it."
  [request opts]
  (hk-gen/->sse-response
    request
    (assoc opts hk-gen/write-profile (if (re-find #"\bbr\b" (get-in request [:headers "accept-encoding"] ""))
                                       (brotli/->brotli-profile)
                                       hk-gen/basic-profile))))

(defn sse-once
  "An SSE response that runs (f sse), then closes."
  [request f]
  (sse-response request {hk-gen/on-open (fn [sse] (d*/with-open-sse sse (f sse)))}))

(def ^:private zoom-js
  "nr.zoom for the MPA: the device's zoom in localStorage, applied to <html>, and nrZoomControls(),
  which shows it in #zoom-controls. Runs in <head>, so the page shows zoomed."
  (str "window.nrZoomOf = () => { const z = parseFloat(localStorage.getItem('zoom')); "
       "return z >= " zoom-min " && z <= " zoom-max " ? z : " zoom-default " };\n"
       "window.nrApplyZoom = (f) => { const s = document.documentElement.style, c = document.documentElement.classList; "
       "if (f == " zoom-default ") { s.zoom = ''; s.removeProperty('--app-zoom'); c.remove('app-zoomed') } "
       "else { s.zoom = String(f); s.setProperty('--app-zoom', String(f)); c.add('app-zoomed') } };\n"
       "window.nrZoomControls = () => { const a = document.querySelectorAll('#zoom-controls a'), f = nrZoomOf(); "
       "if (a.length < 3) return; a[1].textContent = Math.round(f * 100) + '%'; "
       "[[a[0], f <= " zoom-min "], [a[2], f >= " zoom-max "]].forEach(([e, d]) => d ? e.className = 'disabled' : e.removeAttribute('class')) };\n"
       "window.nrSetZoom = (f) => { f = Math.min(" zoom-max ", Math.max(" zoom-min ", Math.round(f * 100) / 100)); "
       "localStorage.setItem('zoom', String(f)); nrApplyZoom(f); nrZoomControls() };\n"
       "window.nrZoomStep = " zoom-step ";\n"
       "nrApplyZoom(nrZoomOf());"))

(defn page
  [{user :user server-mode :system/server-mode} route href content]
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
          [:script (h/raw zoom-js)]
          [:style "@media (prefers-reduced-motion: no-preference) { @view-transition { navigation: auto; } }"]
          [:script {:type "module" :src "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.5/bundles/datastar.js"}]]
         [:body
          [:div#sente-csrf-token {:style {:display "hidden"}
                                  :data-csrf-token (force anti-forgery/*anti-forgery-token*)}]
          [:div#main-content
           (expand
             [:<>
              [:nav.topnav.blue-shade
               [:div#left-menu [navbar {:user user} route href]]
               [:div#right-menu [auth-menu user {}]]
               [:div#status]]
              [:div#auth-forms]
              [:div#main
               [:div.item content]]])]
          [:div#toast-container.toast-card {:data-ignore-morph ""}]
          [:script {:src "https://code.jquery.com/jquery-2.1.1.min.js"}]
          [:script {:src "https://maxcdn.bootstrapcdn.com/bootstrap/3.2.0/js/bootstrap.min.js"}]]]))))

(defn page-with-toast
  "page for Datastar to morph in, then toast appended to #toast-container. Morphs skip that
  container, so toasts outlive them."
  [request route href content toast]
  (sse-once
    request
    (fn [sse]
      (d*/patch-elements! sse (:body (page request route href content)))
      (d*/patch-elements! sse (html toast) {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))))
