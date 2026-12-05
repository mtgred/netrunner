(ns nr.cardbrowser
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljc.java-time.local-date :as ld]
   [cljs.core.async :refer [<! chan put!] :as async]
   [clojure.string :as s]
   [jinteki.cards :refer [all-cards] :as cards]
   [jinteki.utils :refer [get-image-path slug->buildable-format slugify]]
   [nr.account :refer [alt-art-name]]
   [nr.ajax :refer [GET]]
   [nr.appstate :refer [app-state]]
   [nr.local-storage :as ls]
   [jinteki.i18n :refer [tr tr-data tr-format tr-set tr-type]]
   [nr.utils :refer [image-or-face
                     non-game-toast
                     set-scroll-top store-scroll-top
                     tr-non-game-toast]]
   [views.utils :refer [banned-span deck-points-card-span faction-icon influence-dots render-safe-html restricted-span rotated-span]]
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

(defn- text-class-for-status
  [status]
  (cond (:legal status) "legal"
        (:rotated status) "casual"
        (:banned status) "invalid"))

(defn card-as-text
  "Generate text html representation a card"
  [card show-extra-info]
  (let [title (tr-data :title card)
        icon (faction-icon (:faction card) title)
        uniq (when (:uniqueness card) "◆ ")
        subtypes (or (tr-data :keywords card)
                     (when (seq (:subtypes card))
                       (s/join " - " (tr-data :subtypes card)))
                     (tr-data :subtype card))
        impl (when (and (:implementation card)
                        (not (#{:full "full"} (:implementation card))))
               (:implementation card))]
    [:div
     [:h4 uniq title icon
      (when-let [influence (:factioncost card)]
        (when-let [faction (:faction card)]
           [:span.influence
            {:class (slugify faction)
             :title (str (tr [:card-browser_influence "Influence"] {:influence influence}))}
            (influence-dots influence)]))]
     (when-let [memory (:memoryunits card)]
       (if (< memory 3)
         [:div.anr-icon {:class (str "mu" memory)} ""]
         [:div.heading (tr [:card-browser_memory "Memory"] {:memory memory}) [:span.anr-icon.mu]]))
     (when-let [cost (:cost card)]
       [:div.heading (tr [:card-browser_cost "Cost"] {:cost cost})])
     (when-let [trash-cost (:trash card)]
       [:div.heading (tr [:card-browser_trash-cost "Trash cost"] {:trash-cost trash-cost})])
     (when-let [strength (:strength card)]
       [:div.heading (tr [:card-browser_strength "Strength"] {:strength strength})])
     (when-let [requirement (:advancementcost card)]
       [:div.heading (tr [:card-browser_advancement "Advancement requirement"] {:requirement requirement})])
     (when-let [agenda-point (:agendapoints card)]
       [:div.heading (tr [:card-browser_agenda-points "Agenda points"] {:points agenda-point})])
     (when-let [min-deck-size (:minimumdecksize card)]
       [:div.heading (tr [:card-browser_min-deck-size "Minimum deck size"] {:min-deck-size min-deck-size})])
     (when-let [influence-limit (:influencelimit card)]
       [:div.heading (tr [:card-browser_inf-limit "Influence limit"] {:inf-limit influence-limit})])

     (when impl
       [:div.heading (tr [:card-browser_implementation-note "Implementation note"] {:impl impl})])

     [:div.text.card-body
      [:p [:span.type (tr-type (:type card))]
       (if-not subtypes "" (str ": " subtypes))]
      [:pre (render-safe-html (tr-data :text (get @all-cards (:title card))))]

      (when show-extra-info
        [:<>
         [:div.formats
          (doall (for [[k name] (-> slug->buildable-format butlast)]
                   (let [status (get-in card [:format (keyword k)] "unknown")
                         c (text-class-for-status status)]
                     ^{:key k}
                     [:div.format-item {:class c} (tr-format name)
                      (cond (:banned status) [banned-span]
                            (:restricted status) [restricted-span]
                            (:rotated status) [restricted-span]
                            (:points status) (deck-points-card-span (:points status)))])))]

         [:div.pack
          (when-let [pack (tr-set (:setname card))]
            (when-let [number (:number card)]
              (str pack " " number
                   (when-let [art (:art card)]
                     (str " [" (alt-art-name art) "]")))))]
         (when (show-alt-art?)
           (if (view/selected-alt-art @app-state card)
             [:div.selected-alt (tr [:card-browser_selected-art "Selected Alt Art"])]
             (when (or (:art card) (:previous-versions card) (:future-version card))
               [:button.alt-art-selector
                {:on-click #(select-alt-art card)}
                (tr [:card-browser_select-art "Select Art"])])))])]]))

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

(defn art-info [state]
  (let [selected (r/cursor state [:selected-card])]
    (when (and @selected (:art @selected))
      (let [art (name (:art @selected))
            alts (:alt-info @app-state)
            info (first (filter #(= (:version %) art) alts))
            blurb (:artist-blurb info)
            about (:artist-about info)
            link (:artist-link info)]
        (when blurb
          [:div.panel.green-shade.artist-blurb
           [:h4 (tr [:card-browser_artist-info "Artist Info"])]
           [:div blurb]
           (when (and about (not= about blurb))
             [:div about])
           (when link
             [:a {:href link} (tr [:card-browser_more-info "More Info"])])])))))

(defn card-browser []
  (let [state (r/atom view/initial-state)
        scroll-top (atom 0)]

    (fn []
      [view/card-browser {}
       [filters state]
       [art-info state]
       [card-list-view state scroll-top]])))
