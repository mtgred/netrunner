(ns web.pages.next.cards
  "The card browser. Unlike on the other pages its state is in the browser: the filters, the page and
  the selected card are signals that go with each request. A changed one gets the page again, and a
  scroll to the end gets the next cards."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [game.core.initializing :refer [card-implemented]]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr-span]]
   [jinteki.settings :as settings]
   [views.cardbrowser :as view]
   [web.auth :as auth]
   [web.data :as data]
   [web.pages.next.ds :as ds]))

(defn- app
  "The user, their options and the cards, as views.cardbrowser reads them."
  [{user :user db :system/db}]
  (let [all-cards (->> (vals @cards/all-cards)
                       (cards/insert-starter-ids)
                       (sort-by :code))]
    {:user user
     :options (settings/with-defaults (:options user))
     :sets @cards/sets
     :cycles @cards/cycles
     :alt-info (data/alt-info db)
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

(defn- attrs [side k]
  (case k
    :search-query {:data-bind "searchQuery"
                   :data-ignore-morph ""
                   :data-on:input (str "document.querySelector('.card-list').scrollTop = 0; "
                                       (assign (merge (select-keys view/initial-state [:set-filter :type-filter :faction-filter])
                                                      {:sort-field "Faction"})))}
    :clear-search {:data-on:click (assign {:search-query ""})}
    :clear {:data-on:click (assign (select-keys view/initial-state (vals signals)))}
    ;; The options depend on the side. A select that stays would show the one at the same place as the
    ;; last choice. A choice that the side doesn't have goes back to All.
    (:faction-filter :type-filter) {:id (str (signal k) side)
                                    :data-bind (signal k)
                                    :data-init (str "el.value || ($" (signal k) " = 'All')")}
    {:data-bind (signal k)}))

(defn- root-attrs [state]
  {:data-signals__ifmissing (-> (into {} (map (fn [[s k]] [s (k state)])) signals)
                                (assoc "page" (:page state)
                                       "selected" (:selected state)
                                       "broken" (vec (:broken state))))})

(def ^:private list-attrs
  "On a child of the root, so it's set up after the signals and their first patch doesn't fetch."
  {:data-on-signal-patch__debounce.200ms "@get('/next/cards')"
   :data-on-signal-patch-filter (str "{include: /^(" (str/join "|" (conj (keys signals) "broken")) ")$/}")
   :data-indicator "_loading"
   ;; A scroll to the end while a request runs gets the next cards after it.
   :data-on:scroll "$_atEnd = el.scrollTop > el.scrollHeight - el.clientHeight - 600"
   :data-effect "if ($_atEnd && !$_loading) { $_atEnd = false; $page++; @get('/next/cards/more') }"})

(defn- request-state
  "The state from the request's signals. Values the view can't handle fall back to the initial ones."
  [request]
  (let [{:keys [page selected broken] :as values} (ds/signals request)
        state (reduce-kv (fn [state s k]
                           (let [v (get values (keyword s))]
                             (cond-> state (string? v) (assoc k v))))
                         (assoc view/initial-state :selected "" :broken #{})
                         signals)]
    (cond-> state
      (not (some #{(:sort-field state)} view/sort-fields)) (assoc :sort-field "Faction")
      (not (#{"All" "Corp" "Runner"} (:side-filter state))) (assoc :side-filter "All")
      (and (integer? page) (<= 1 page 1000)) (assoc :page page)
      (string? selected) (assoc :selected selected)
      (sequential? broken) (assoc :broken (set (filter string? (take 1000 broken)))))))

(defn- card-key
  "The key of card in the signals: its code, what the file name of its image adds to that, like the
  -back of a flip card, and its art. Short, since the $broken ones go in the URL of every request,
  which can have 8 kB."
  [app {:keys [code art art-index] :as card}]
  (let [[_ file] (re-find #"([^/.]+)[.][^/]*$" (view/card-key app card))]
    (str code (str/replace file code "") art art-index)))

(defn- find-card
  "The card with key k. Looks in every card, so a selected card stays selected when filtered out."
  [app k]
  (first (filter #(= k (card-key app %))
                 (view/cards app (assoc view/initial-state :page 1000)))))

(defn- with-selected-card [app state]
  (cond-> state
    (seq (:selected state)) (assoc :selected-card (find-card app (:selected state)))))

(defn- select-art
  "The Select Art button's attrs, by card. The click deselects the card, and doesn't select it again."
  [app]
  (fn [card]
    {:data-on:click__stop (str "$selected = ''; " (ds/act :select-art {:card (card-key app card)}))}))

(defn- render-card [app state]
  (fn [card]
    (let [k (json/generate-string (card-key app card))
          broken (str "$broken.includes(" k ") || $broken.length > 400 || ($broken = [...$broken, " k "])")]
      [view/card-view app state card
       {:text (when (or (= card (:selected-card state))
                        (contains? (:broken state) (card-key app card)))
                [view/card-as-text app (assoc card :implementation (card-implemented card)) true (select-art app)])
        :attrs {:data-on:click (str "$selected = $selected === " k " ? '' : " k "; @get('/next/cards')")}
        :img-attrs {:data-on:error broken
                    :data-init (str "el.complete && !el.naturalWidth && (" broken ")")}}])))

(defn page [request]
  (let [app (app request)
        state (with-selected-card app (request-state request))]
    [view/card-browser (root-attrs state)
     [view/filters app state (partial attrs (:side-filter state))]
     [view/art-info app state]
     [view/card-list app state list-attrs (render-card app state)]]))

(defn more-handler
  "The cards of the state's page, appended to the list."
  [request]
  (let [app (app request)
        state (with-selected-card app (request-state request))]
    (ds/respond request {:patch (map (render-card app state)
                                     (drop (* view/page-size (dec (:page state))) (view/cards app state)))
                         :selector "#cardbrowser .card-list"
                         :mode :append})))

(defn act-handler
  "Saves the art of :card as the user's alt art for it."
  [{db :system/db {username :username :as user} :user :as request}]
  (let [card (find-card (app request) (:card (ds/data request)))
        alts (some->> card (view/alt-arts-with (get-in user [:options :alt-arts] {})))
        saved? (and card (auth/save-options! db username {:alt-arts alts}))]
    (ds/respond request {:page (page (cond-> request saved? (assoc-in [:user :options :alt-arts] alts)))
                         :toast (if saved?
                                  ["success" (tr-span [:card-browser_update-success "Updated Art"])]
                                  ["error" (tr-span [:card-browser_update-failure "Failed to Update Art"])])})))
