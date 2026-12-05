(ns web.pages.next.cards
  (:require
   [jinteki.cards :as cards]
   [jinteki.settings :as settings]
   [monger.collection :as mc]
   [views.cardbrowser :as view]))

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

(defn content [request]
  (let [app (app request)
        state view/initial-state]
    [view/card-browser {}
     [view/filters app state (constantly {})]
     nil
     [view/card-list app state {} #(vector view/card-view app state % {})]]))
