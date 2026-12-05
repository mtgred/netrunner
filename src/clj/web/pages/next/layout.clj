(ns web.pages.next.layout
  (:require
   [hiccup2.core :as h]
   [ring.middleware.anti-forgery :as anti-forgery]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [starfederation.datastar.clojure.brotli :as brotli]
   [views.auth-menu :refer [auth-menu]]
   [views.navbar :refer [navbar]]
   [web.utils :refer [html-response]]
   [web.versions :refer [frontend-version]]))

(defn- attr
  "The value React would render for the attribute, nil to drop it.
  TODO(spa removal): update existing attr values to plain hiccup and remove this."
  [k v]
  (cond
    (fn? v) nil
    (#{:key :ref} k) nil
    (and (boolean? v) (re-find #"^(data|aria)-" (name k))) (str v)
    :else v))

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
        (= :<> head) (map expand args)
        (keyword? head) (let [[attrs children] (if (map? (first args))
                                                 [(first args) (rest args)]
                                                 [nil args])]
                          (into (if attrs
                                  [head (into {} (keep (fn [[k v]] (some->> (attr k v) (vector k)))) attrs)]
                                  [head])
                                (map expand children)))
        :else (mapv expand x)))
    (seq? x) (map expand x)
    :else x))

(defn- css [server-mode]
  (if (= "dev" server-mode)
    "/css/netrunner.css"
    (str "/css/netrunner.css?v=" @frontend-version)))

(defn fragment
  "Renders content alone, for Datastar to patch into the page."
  [content]
  (html-response 200 (str (h/html (expand content)))))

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

(defn- sse-response
  "hk-gen/->sse-response, brotli compressed when the browser accepts it."
  [request opts]
  (hk-gen/->sse-response
    request
    (assoc opts hk-gen/write-profile (if (re-find #"\bbr\b" (get-in request [:headers "accept-encoding"] ""))
                                       (brotli/->brotli-profile)
                                       hk-gen/basic-profile))))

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
  (sse-response
    request
    {hk-gen/on-open
     (fn [sse]
       (d*/patch-elements! sse (:body (page request route href content)))
       (d*/patch-elements! sse (str (h/html (expand toast))) {d*/selector "#toast-container" d*/patch-mode d*/pm-append})
       (d*/close-sse! sse))}))
