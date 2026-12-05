(ns web.pages.next.cards
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [jinteki.cards :as cards]
   [jinteki.settings :as settings]
   [monger.collection :as mc]
   [views.cardbrowser :as view]
   [web.pages.next.layout :as layout]))

(defn- app
  "What the card browser reads from the SPA's app-state."
  [{user :user db :system/db}]
  (let [all-cards (->> (vals @cards/all-cards)
                       (cards/insert-starter-ids)
                       (sort-by :code))]
    {:user user
     :options (merge (settings/defaults) (settings/filter-valid-settings (:options user)))
     :sets @cards/sets
     :cycles @cards/cycles
     :alt-info (cards/alt-info (mc/find-maps db "altarts"))
     :all-cards (into {} (map (juxt :title identity)) all-cards)
     :previous-cards (cards/generate-previous-cards all-cards)}))

(def ^:private signals
  "The state keys kept in Datastar signals, by signal name."
  {"searchQuery" :search-query
   "sortField" :sort-field
   "formatFilter" :format-filter
   "setFilter" :set-filter
   "sideFilter" :side-filter
   "factionFilter" :faction-filter
   "typeFilter" :type-filter})

(def ^:private signal (into {} (map (fn [[s k]] [k s])) signals))

(defn- assign
  "JS that sets the signals for the state keys in m."
  [m]
  (str/join "; " (for [[k v] m] (str "$" (signal k) " = " (json/generate-string v)))))

(defn- attrs [k]
  (case k
    :search-query {:data-bind "searchQuery"
                   :data-on:input (assign (merge (select-keys view/initial-state [:set-filter :type-filter :faction-filter])
                                                 {:sort-field "Faction"}))}
    :clear-search {:data-on:click (assign {:search-query ""})}
    :clear {:data-on:click (assign (select-keys view/initial-state (vals signals)))}
    {:data-bind (signal k)}))

(defn- root-attrs [state]
  {:data-signals__ifmissing (json/generate-string (-> (into {} (map (fn [[s k]] [s (k state)])) signals)
                                                      (assoc "page" (:page state))))})

(def ^:private list-attrs
  "On a child of the root, so it's set up after the signals and their first patch doesn't fetch."
  {:data-on-signal-patch__debounce.200ms "@get('/next/cards')"
   :data-on-signal-patch-filter (str "{include: /^(" (str/join "|" (keys signals)) ")$/}")
   :data-indicator "_loading"
   :data-on:scroll__throttle.100ms (str "!$_loading && el.scrollTop > el.scrollHeight - el.clientHeight - 600"
                                        " && ($page++, @get('/next/cards/page'))")})

(defn- request-state
  "The state from the request's signals. Values the view can't handle fall back to the initial ones."
  [{{:keys [datastar]} :params}]
  (let [values (some-> datastar (json/parse-string))
        state (reduce-kv (fn [state s k]
                           (let [v (get values s)]
                             (cond-> state (string? v) (assoc k v))))
                         view/initial-state
                         signals)
        page (get values "page")]
    (cond-> state
      (not (some #{(:sort-field state)} view/sort-fields)) (assoc :sort-field "Faction")
      (not (#{"All" "Corp" "Runner"} (:side-filter state))) (assoc :side-filter "All")
      (and (integer? page) (<= 1 page 1000)) (assoc :page page))))

(defn- browser [request state]
  (let [app (app request)]
    [view/card-browser (root-attrs state)
     [view/filters app state attrs]
     nil
     [view/card-list app state list-attrs #(vector view/card-view app state % {})]]))

(defn content [request]
  (browser request (request-state request)))


(defn page-handler
  "The cards of the state's page, appended to the list."
  [request]
  (let [app (app request)
        state (request-state request)]
    (-> (layout/fragment (for [card (drop (* view/page-size (dec (:page state))) (view/cards app state))]
                           [view/card-view app state card {}]))
        (assoc-in [:headers "datastar-selector"] "#cardbrowser .card-list")
        (assoc-in [:headers "datastar-mode"] "append"))))
