(ns web.data
  (:require
   [clojure.edn :as edn]
   [game.core.initializing :refer [card-implemented]]
   [jinteki.cards :as cards]
   [jinteki.i18n :as i18n]
   [monger.collection :as mc]
   [monger.query :as mq]
   [views.utils :as utils]
   [web.utils :refer [cached-response mongo-time-to-utc-string response]]
   [web.versions :refer [cards-version frontend-version]]))

(defn news [db]
  (let [data (mq/with-collection db (.getCollection db "news")
               (mq/find {})
               (mq/fields [:_id :item :date])
               (mq/sort (array-map :date -1)))]
    (mapv #(update % :date mongo-time-to-utc-string) data)))

(defn news-handler [{db :system/db}]
  (response 200 (news db)))

(defn- enriched-cards [db]
  (let [cards (mc/find-maps db "cards")]
    (mapv #(-> % (assoc :implementation (card-implemented %)) (dissoc :_id)) cards)))

(defn cards-handler [{db :system/db :as request}]
  (cached-response request
                   (str @frontend-version "-" @cards-version)
                   #(enriched-cards db)))

(defn- validate-lang
  [lang]
  (contains? #{"de" "es" "fr" "it" "ja" "ko" "pl" "zh-simp" "zh-trad"} lang))

(defn- localized-cards
  "The card translations to lang, a valid one."
  [db lang]
  (let [coll (case lang
               "zh-simp" "cards-zh-hans"
               "zh-trad" "cards-zh-hant"
               ; else
               (str "cards-" lang))]
    (mapv (fn [card] (dissoc card :_id)) (mc/find-maps db coll))))

(defn card-lang-handler [{db :system/db {lang :lang} :path-params :as request}]
  (if (validate-lang lang)
    (cached-response request
                     (str @frontend-version "-" @cards-version "-" lang)
                     #(localized-cards db lang))
    (response 200 {})))

(defn load-localized-cards!
  "Keeps the card translations to lang for tr-data on the JVM, once per cards version. By title,
  from the code of the title's latest printing, as the SPA merges them."
  [db lang]
  (when (and (validate-lang lang)
             (not= @cards-version (get-in @i18n/localized-cards [lang :version])))
    (let [by-code (into {} (map (juxt :code #(dissoc % :code))) (localized-cards db lang))]
      (swap! i18n/localized-cards assoc lang {:version @cards-version
                                              :cards (into {} (keep (fn [{:keys [title code]}]
                                                                      (when-let [l (by-code code)] [title l])))
                                                           (vals @cards/all-cards))}))))

(defn lang-handler [{{lang :lang} :path-params}]
  (if-let [content (i18n/get-content lang)]
    (response 200 (pr-str content))
    (response 200 {})))

(def ^:private with-flips
  (memoize (fn [all-cards]
             (let [all-cards (update-vals all-cards #(assoc % :implementation (card-implemented %)))]
               (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn cards-and-flips
  "The cards by title, each with its :implementation, and their flip sides as cards too."
  []
  (with-flips @cards/all-cards))

(def ^:private patterns-of
  (memoize (fn [cards-and-flips _card-language]
             (utils/card-patterns cards-and-flips))))

(defn card-patterns
  "The patterns that find card names in a text, for views.utils/render-message."
  []
  (patterns-of (cards-and-flips) i18n/*card-language*))

(defn alt-info [db]
  (cards/alt-info (mc/find-maps db "altarts")))

(defn alt-arts-handler [{db :system/db}]
  (response 200 (mapv #(dissoc % :_id) (mc/find-maps db "altarts"))))

(defn sets-handler [{db :system/db}]
  (response 200 (mapv #(dissoc % :_id) (mc/find-maps db "sets"))))

(defn mwl-handler [{db :system/db}]
  (response 200 (mapv #(dissoc % :_id) (mc/find-maps db "mwls"))))

(defn cycles-handler [{db :system/db}]
  (response 200 (mapv #(dissoc % :_id) (mc/find-maps db "cycles"))))

(defn donors [db]
  (->> (mc/find-maps db "donators")
       (mapv #(let [amount (:amount %)]
                (assoc % :amount (if (string? amount)
                                   (edn/read-string amount)
                                   amount))))
       (sort-by :amount >)
       (mapv #(let [username (:username %)]
                (if (empty? username)
                  (:name %)
                  username)))))

(defn donors-handler [{db :system/db}]
  (response 200 (donors db)))
