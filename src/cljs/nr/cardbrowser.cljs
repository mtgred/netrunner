(ns nr.cardbrowser
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljc.java-time.local-date :as ld]
   [cljs.core.async :refer [<! chan put!] :as async]
   [clojure.string :as s]
   [jinteki.cards :refer [all-cards] :as cards]
   [jinteki.utils :refer [get-image-path]]
   [nr.account]
   [nr.ajax :refer [GET]]
   [nr.appstate :refer [app-state]]
   [nr.local-storage :as ls]
   [nr.utils :refer [image-or-face
                     non-game-toast
                     set-scroll-top store-scroll-top
                     tr-non-game-toast]]
   [reagent.core :as r]
   [views.cardbrowser :as view]))

(defonce cards-channel (chan))

(declare generate-flip-cards)
(declare merge-localized-data)

(defn- format-card-key->string
  [format]
  (assoc format :cards
                (reduce-kv
                  (fn [m k v] (assoc m (name k) v))
                  {} (:cards format))))

;; Card data used to be cached in localStorage, but it outgrew Safari's 5MB quota.
;; The browser HTTP cache holds it instead now with version in the ETag headers.
;; Remove the old entry to free the quota it still occupies.
;; This line can be removed after v169 release.
(ls/remove! "cards")

(go (let [lang (get-in @app-state [:options :card-language] "en")
          latest-cards (:json (<! (GET "/data/cards")))
          localized-data (when (not= lang "en")
                           (:json (<! (GET (str "/data/cards/lang/" lang)))))
          cards (->> latest-cards
                     (cards/insert-starter-ids)
                     (merge-localized-data localized-data)
                     (sort-by :code))
          sets (:json (<! (GET "/data/sets")))
          cycles (:json (<! (GET "/data/cycles")))
          mwls (:json (<! (GET "/data/mwl")))
          latest-mwl (->> mwls
                          (map (fn [e] (update e :date-start ld/parse)))
                          (group-by #(keyword (:format %)))
                          (mapv (fn [[k, v]] [k (->> v
                                                     (sort-by :date-start)
                                                     (last)
                                                     (format-card-key->string))]))
                          (into {}))
          alt-info (->> (<! (GET "/data/cards/altarts"))
                        (:json)
                        (cards/alt-info))]
      (reset! cards/mwl latest-mwl)
      (reset! cards/sets sets)
      (reset! cards/cycles cycles)
      (swap! app-state assoc :sets sets :cycles cycles)
      (reset! all-cards (into {} (map (juxt :title identity) (sort-by :code cards))))
      (swap! app-state assoc
             :cards-loaded true
             :all-cards-and-flips (merge @all-cards (generate-flip-cards cards))
             :previous-cards (cards/generate-previous-cards cards)
             :alt-info alt-info)
      (put! cards-channel cards)))

(defn- merge-localized-data
  [localized-data cards]
  (let [localized-data-indexed (into {} (map (juxt :code identity) localized-data))]
    (map #(assoc % :localized (dissoc (localized-data-indexed (:code %)) :code))
         cards)))

(defn- expand-face [card names acc f]
  (let [flip (f (:faces card))
        updated (-> card
                    (assoc :title (:title flip)
                           :text (:text flip)
                           :title (get names f (:title flip))
                           :images (:images (f (:faces card))))
                    (dissoc :faces :flips :named-faces))]
    (conj acc updated)))

(defn- expand-one-flip [acc card]
  (let [faces (keys (:faces card))
        named-faces (:named-faces card {})]
    (reduce (partial expand-face card named-faces) acc faces)))

(defn- generate-flip-cards [cards]
  (let [flips (filter :faces cards)
        modified (reduce expand-one-flip [] flips)]
    (into {} (map (juxt :title identity) (sort-by :code modified)))))

(defn show-alt-art?
  "Is the current user allowed to use alternate art cards and do they want to see them?"
  ([] (show-alt-art? false))
  ([allow-all-users] (view/show-alt-art? @app-state allow-all-users)))

(defn image-url
  ([card] (image-url card false))
  ([card allow-all-users]
   (let [lang (get-in @app-state [:options :card-language] "en")
         res (get-in @app-state [:options :card-resolution] "default")
         alt-art (if (show-alt-art? allow-all-users)
                   (get-in @app-state [:options :alt-arts (keyword (:code card))] "stock")
                   "stock")
         art (if (sequential? alt-art) (first alt-art) alt-art)
         art-index (if (sequential? alt-art) (second alt-art) 0)
         images (image-or-face card)]
     (let [art-urls (get-image-path images (keyword lang) (keyword res) (keyword art))
           safe-index (min art-index (dec (count art-urls)))]
       (nth art-urls safe-index)))))

(defn- post-response [response]
  (if (= 200 (:status response))
    (let [new-alts (get-in response [:json :altarts] {})]
      (swap! app-state assoc-in [:user :options :alt-arts] new-alts)
      (tr-non-game-toast [:card-browser_update-success "Updated Art"] "success" nil))
    (tr-non-game-toast [:card-browser_update-failure "Failed to Update Art"] "error" nil)))

(defn- select-alt-art [card]
  (let [is-old-card (contains? card :future-version)
        art (:art card)
        code-kw (keyword (:future-version card (:code card)))
        alts (:alt-arts (:options @app-state))
        alt-index (get card :art-index 0)
        new-alts (cond
                   (keyword? art) (assoc alts code-kw [(name art) alt-index])
                   is-old-card (assoc alts code-kw (:code card))
                   :else (dissoc alts code-kw))]
    (swap! app-state assoc-in [:options :alt-arts] new-alts)
    (nr.account/post-options (partial post-response))))

(defn card-as-text
  [card show-extra-info]
  [view/card-as-text (assoc @app-state :all-cards @all-cards) card show-extra-info
   (fn [card] {:on-click #(select-alt-art card)})])

(defn handle-scroll [_ state]
  (let [$cardlist (js/$ ".card-list")
        height (- (.prop $cardlist "scrollHeight") (.prop $cardlist "clientHeight"))]
    (when (> (.scrollTop $cardlist) (- height 600))
      (swap! state update-in [:page] (fnil inc 0)))))

(defn- card-view [_ _]
  (let [cv (r/atom {:show-text false})]
    (fn [card state]
      [view/card-view @app-state @state card
       {:text (when (or (= card (:selected-card @state))
                        (:show-text @cv))
                [card-as-text card true])
        :attrs {:on-click #(do (.preventDefault %)
                               (if (= card (:selected-card @state))
                                 (swap! state dissoc :selected-card)
                                 (swap! state assoc :selected-card card)))}
        :img-attrs {:onError #(-> (swap! cv assoc :show-text true))
                    :onLoad #(-> % .-target js/$ .show)}}])))

(defn card-list-view [_ scroll-top]
  (r/with-let [!node-ref (r/atom nil)]
    (r/create-class
      {
       :display-name "card-list-view"
       :component-did-mount (fn [_] (set-scroll-top @!node-ref @scroll-top))
       :component-will-unmount (fn [_] (store-scroll-top @!node-ref scroll-top))
     :reagent-render
     (fn [state _]
       [view/card-list (assoc @app-state :all-cards @all-cards) @state
        {:ref #(reset! !node-ref %) :on-scroll #(handle-scroll % state)}
        (fn [card] [card-view card state])])})))

(defn handle-search [e state]
  (doseq [filter [:set-filter :type-filter :faction-filter]]
    (swap! state assoc filter "All"))
  (swap! state assoc :sort-field "Faction")
  (swap! state assoc :search-query (.. e -target -value)))

(defn- filter-attrs [state]
  (fn [k]
    (case k
      :search-query {:on-change #(handle-search % state)}
      :clear-search {:on-click #(swap! state assoc :search-query "")}
      :clear {:on-click #(swap! state assoc
                                :search-query ""
                                :sort-field "Faction"
                                :format-filter "All"
                                :set-filter "All"
                                :type-filter "All"
                                :side-filter "All"
                                :faction-filter "All")}
      {:value (get @state k)
       :on-change #(swap! state assoc k (.. % -target -value))})))

(defn- filters [state]
  [view/filters @app-state @state (filter-attrs state)])

(defn- art-info [state]
  [view/art-info @app-state @state])

(defn card-browser []
  (let [state (r/atom view/initial-state)
        scroll-top (atom 0)]

    (fn []
      [view/card-browser {}
       [filters state]
       [art-info state]
       [card-list-view state scroll-top]])))
