(ns web.pages.next.cards
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [game.core.initializing :refer [card-implemented]]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr-span]]
   [jinteki.settings :as settings]
   [monger.collection :as mc]
   [monger.result :refer [acknowledged?]]
   [ring.util.codec :refer [url-encode]]
   [web.app-state :as app-state]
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
                                                      (assoc "page" (:page state)
                                                             "selected" (:selected state)
                                                             "broken" (vec (:broken state)))))})

(def ^:private list-attrs
  "On a child of the root, so it's set up after the signals and their first patch doesn't fetch."
  {:data-on-signal-patch__debounce.200ms "@get('/next/cards')"
   :data-on-signal-patch-filter (str "{include: /^(" (str/join "|" (conj (keys signals) "broken")) ")$/}")
   :data-indicator "_loading"
   :data-on:scroll__throttle.100ms (str "!$_loading && el.scrollTop > el.scrollHeight - el.clientHeight - 600"
                                        " && ($page++, @get('/next/cards/page'))")})

(defn- request-state
  "The state from the request's signals. Values the view can't handle fall back to the initial ones."
  [{{:keys [datastar]} :params body :body}]
  (let [values (or (some-> datastar (json/parse-string))
                   (some-> body (update-keys name)))
        state (reduce-kv (fn [state s k]
                           (let [v (get values s)]
                             (cond-> state (string? v) (assoc k v))))
                         (assoc view/initial-state :selected "" :broken #{})
                         signals)
        {page "page" selected "selected" broken "broken"} values]
    (cond-> state
      (not (some #{(:sort-field state)} view/sort-fields)) (assoc :sort-field "Faction")
      (not (#{"All" "Corp" "Runner"} (:side-filter state))) (assoc :side-filter "All")
      (and (integer? page) (<= 1 page 1000)) (assoc :page page)
      (string? selected) (assoc :selected selected)
      (sequential? broken) (assoc :broken (set (filter string? (take 1000 broken)))))))

(defn- find-card
  "Looks in every card, so a selected card stays selected when filtered out, as in the SPA."
  [app k]
  (first (filter #(= k (view/card-key app %))
                 (view/cards app (assoc view/initial-state :page 1000)))))

(defn- with-selected-card [app state]
  (cond-> state
    (seq (:selected state)) (assoc :selected-card (find-card app (:selected state)))))

(defn- select-art
  "The click stops at the button and deselects the card, which in the SPA happens when it bubbles."
  [app]
  (fn [card]
    {:data-on:click__stop (str "$selected = ''; @post('/next/cards/select-art?card=" (url-encode (view/card-key app card)) "',"
                               " {headers: {'X-CSRF-Token': document.getElementById('sente-csrf-token').dataset.csrfToken}})")}))

(defn- render-card [app state]
  (fn [card]
    (let [k (json/generate-string (view/card-key app card))
          broken (str "$broken.includes(" k ") || ($broken = [...$broken, " k "])")]
      [view/card-view app state card
       {:text (when (or (= card (:selected-card state))
                        (contains? (:broken state) (view/card-key app card)))
                [view/card-as-text app (assoc card :implementation (card-implemented card)) true (select-art app)])
        :attrs {:data-on:click (str "$selected = $selected === " k " ? '' : " k "; @get('/next/cards')")}
        :img-attrs {:data-on:error broken
                    :data-init (str "el.complete && !el.naturalWidth && (" broken ")")}}])))

(defn- browser [request state]
  (let [app (app request)
        state (with-selected-card app state)]
    [view/card-browser (root-attrs state)
     [view/filters app state attrs]
     [view/art-info app state]
     [view/card-list app state list-attrs (render-card app state)]]))

(defn content [request]
  (browser request (request-state request)))

(defn page-handler
  "The cards of the state's page, appended to the list."
  [request]
  (let [app (app request)
        state (with-selected-card app (request-state request))]
    (-> (layout/fragment (map (render-card app state)
                              (drop (* view/page-size (dec (:page state))) (view/cards app state))))
        (assoc-in [:headers "datastar-selector"] "#cardbrowser .card-list")
        (assoc-in [:headers "datastar-mode"] "append"))))

(defn save-art
  "Saves the card's art as the user's alt art, like the SPA's Select Art. Returns the request with
  the user's new alt arts, and a toast."
  [{db :system/db {username :username :as user} :user {k :card} :params :as request}]
  (let [card (find-card (app request) k)
        alts (some->> card (view/alt-arts-with (get-in user [:options :alt-arts] {})))
        saved? (and card (acknowledged? (mc/update db "users" {:username username} {"$set" {"options.alt-arts" alts}})))]
    (when (and saved? (get-in @app-state/app-state [:users username]))
      (swap! app-state/app-state assoc-in [:users username :options :alt-arts] alts))
    [(cond-> request saved? (assoc-in [:user :options :alt-arts] alts))
     (if saved?
       (layout/toast "success" (tr-span [:card-browser_update-success "Updated Art"]))
       (layout/toast "error" (tr-span [:card-browser_update-failure "Failed to Update Art"])))]))
