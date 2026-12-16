(ns views.cardbrowser
  "app is a map shaped like the SPA's app-state, plus :all-cards. state is the card browser's own
  state, like initial-state."
  (:require
   [clojure.string :as s]
   [jinteki.i18n :refer [clean-input tr tr-data tr-faction tr-format tr-set tr-side tr-type]]
   [jinteki.utils :refer [buildable-format->slug get-image-path image-or-face slug->buildable-format slugify]]
   [medley.core :refer [find-first]]
   [views.utils :refer [banned-span deck-points-card-span faction-icon influence-dots
                        render-safe-html restricted-span]]))

(def initial-state
  {:search-query ""
   :sort-field "Faction"
   :format-filter "All"
   :set-filter "All"
   :type-filter "All"
   :side-filter "All"
   :faction-filter "All"
   :page 1
   :decorate-card true
   :selected-card nil})

(defn show-alt-art?
  "Is the current user allowed to use alternate art cards and do they want to see them?"
  ([app] (show-alt-art? app false))
  ([app allow-all-users]
   (and (get-in app [:options :show-alt-art] true)
        (or allow-all-users
            (get-in app [:user :special] false)))))

(defn image-url
  "The image of card, in the alt art the user chose for it, when they may see alt arts."
  ([app card] (image-url app card false))
  ([app card allow-all-users]
   (let [lang (get-in app [:options :card-language] "en")
         res (get-in app [:options :card-resolution] "default")
         alt-art (if (show-alt-art? app allow-all-users)
                   (get-in app [:options :alt-arts (keyword (:code card))] "stock")
                   "stock")
         art (if (sequential? alt-art) (first alt-art) alt-art)
         art-index (if (sequential? alt-art) (second alt-art) 0)
         art-urls (get-image-path (image-or-face card) (keyword lang) (keyword res) (keyword art))
         safe-index (min art-index (dec (count art-urls)))]
     (nth art-urls safe-index))))

(defn- base-image-url
  "The default card image. Displays an alternate image if the card is specified as one."
  [app card]
   (let [lang (get-in app [:options :card-language] "en")
         res (get-in app [:options :card-resolution] "default")
         art (if (keyword? (:art card)) (:art card) :stock)
         art-index (get card :art-index 0)
         art-urls (get-image-path (:images card) (keyword lang) (keyword res) art)
         safe-index (min art-index (dec (count art-urls)))]
     (nth art-urls safe-index)))

(defn- alt-version-from-string
  "Given a string name, get the keyword version or nil"
  [app setname]
  (when-let [alt (find-first #(= setname (:name %)) (:alt-info app))]
    (keyword (:version alt))))

(defn- card-arts-for-key
  [app card key]
  (let [lang (get-in app [:options :card-language] "en")
        res (get-in app [:options :card-resolution] "default")]
    (if-let [arts (or (get-in card [:images (keyword lang) (keyword res) key])
                      (get-in card [:images (keyword lang) :default key])
                      (get-in card [:images :en (keyword res) key])
                      (get-in card [:images :en :default key]))]
      (vec (map-indexed (fn [idx item] (assoc card :art key :art-index idx)) arts))
      [(assoc card :art "" :art-index 0)])))

(defn- expand-alts
  [app only-version acc card]
   (let [lang (get-in app [:options :card-language] "en")
         res (get-in app [:options :card-resolution] "default")
         alt-versions (remove #{:prev} (map keyword (map :version (:alt-info app))))
         images (select-keys (merge (get-in (:images card) [(keyword lang) :default])
                                    (get-in (:images card) [(keyword lang) (keyword res)]))
                             alt-versions)
         alt-only (alt-version-from-string app only-version)
         filtered-images (cond
                           (= :prev alt-only) nil
                           alt-only (list alt-only)
                           :else (keys images))]
     (if (and filtered-images
              (show-alt-art? app true))
       (->> filtered-images
            (concat [""])
            (mapcat #(card-arts-for-key app card %))
            (map #(if (not= "" (:art %)) (dissoc % :previous-versions) %))
            (concat acc))
       (conj acc card))))

(defn- insert-alt-arts
  "Add copies of alt art cards to the list of cards. If `only-version` is nil, all alt versions will be added."
  [app only-version cards]
  (reduce (partial expand-alts app only-version) () (reverse cards)))

(defn- expand-flips
  [acc card]
  (if-let [faces (:faces card)]
    (let [named-faces (get card :named-faces {})]
      (->> (keys faces)
           (map #(assoc card
                        :images (get-in card [:faces % :images])
                        :title (get named-faces % (:title card))))
           (map #(dissoc % :faces :named-faces))
           (concat acc)))
    (conj acc card)))

(defn- insert-flip-arts
  "Add copies of cards that have multiple faces (eg. Hoshiko Shiro: Untold Protagonist)"
  [cards]
  (reduce expand-flips () (reverse cards)))

(defn- future-selected-alt-art [app card]
  (let [future-code (keyword (:future-version card))
        selected-alts (:alt-arts (:options app))
        selected-art (get selected-alts future-code)]
    (= (:code card) selected-art)))

(defn- previous-selected-alt-art [app card]
  (let [selected-alts (:alt-arts (:options app))
        selected-art (get selected-alts (keyword (:code card)))]
    (nil? selected-art)))

(defn- card-image-properties [card]
  (let [base-card-art (:art card)
        card-art (if (= "" base-card-art) :stock base-card-art)
        art-index (:art-index card)]
    [card-art art-index]))

(defn- desired-card-image-properties [app code]
  (let [selected-alts (:alt-arts (:options app))
        selected-alt (get selected-alts code [:stock 0])]
    (if (sequential? selected-alt)
      [(keyword (first selected-alt)) (second selected-alt)]
      [(keyword selected-alt) 0])))

;; Alts can be defined in a few different ways
;; Either as a string for legacy cards
;; Or as [alt-set index] for more recent alts
(defn selected-alt-art [app card]
  (cond (contains? card :future-version) (future-selected-alt-art app card)
        (contains? card :previous-versions) (previous-selected-alt-art app card)
        :else
        (let [curr-card-properties (card-image-properties card)
              code (keyword (:code card))
              desired-card-properties (desired-card-image-properties app code)]
          (= curr-card-properties desired-card-properties))))

;; Alts can only be set on the most recent version of a card
;; So if the card has a :future-version key, we apply the alt to
;; that card, setting the alt to the code of the old card.
(defn alt-arts-with
  "alts with card's art selected."
  [alts card]
  (let [is-old-card (contains? card :future-version)
        art (:art card)
        code-kw (keyword (:future-version card (:code card)))
        alt-index (get card :art-index 0)]
    (cond
      (keyword? art) (assoc alts code-kw [(name art) alt-index])
      is-old-card (assoc alts code-kw (:code card))
      :else (dissoc alts code-kw))))

(defn- text-class-for-status
  [status]
  (cond (:legal status) "legal"
        (:rotated status) "casual"
        (:banned status) "invalid"))

(defn- alt-art-name
  [app version]
  (let [alt (first (filter #(= (name version) (:version %)) (:alt-info app)))]
    (get alt :name "Official")))

(defn card-as-text
  "Generate text html representation a card. select-art returns the Select Art button's
  attributes for a card."
  [app card show-extra-info select-art]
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
      [:pre (render-safe-html (tr-data :text (get (:all-cards app) (:title card))))]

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
                     (str " [" (alt-art-name app art) "]")))))]
         (when (show-alt-art? app)
           (if (selected-alt-art app card)
             [:div.selected-alt (tr [:card-browser_selected-art "Selected Alt Art"])]
             (when (or (:art card) (:previous-versions card) (:future-version card))
               [:button.alt-art-selector
                (select-art card)
                (tr [:card-browser_select-art "Select Art"])])))])]]))

(defn types [side]
  (let [runner-types ["Identity" "Program" "Hardware" "Resource" "Event"]
        corp-types ["Agenda" "Asset" "ICE" "Operation" "Upgrade"]]
    (case side
      "All" (concat runner-types corp-types)
      "Runner" runner-types
      "Corp" (cons "Identity" corp-types))))

(defn factions [side]
  (let [runner-factions ["Anarch" "Criminal" "Shaper" "Adam" "Apex" "Sunny Lebeau"]
        corp-factions ["Jinteki" "Haas-Bioroid" "NBN" "Weyland Consortium" "Neutral"]]
    (case side
      "All" (concat runner-factions corp-factions)
      "Any Side" (concat runner-factions corp-factions)
      "Runner" (conj runner-factions "Neutral")
      "Corp" corp-factions
      (concat runner-factions corp-factions))))

(defn- filter-alt-art-cards [app cards]
  (let [lang (get-in app [:options :card-language] "en")
        res (get-in app [:options :card-resolution] "default")]
    (filter #(or (not-empty (dissoc (get-in (:images %) [(keyword lang) (keyword res)]) :stock))
                 (contains? % :future-version)
                 (contains? % :previous-versions))
            cards)))

(defn- filter-alt-art-set [app setname cards]
  (when-let [alt-key (alt-version-from-string app setname)]
    (if (= alt-key :prev)
      (filter #(or (contains? % :future-version) (contains? % :previous-versions)) cards)
      (let [lang (get-in app [:options :card-language] "en")
            res (get-in app [:options :card-resolution] "default")]
        (filter #(get-in (:images %) [(keyword lang) (keyword res) alt-key]) cards)))))

(defn- filter-cards [filter-value field cards]
  (if (= filter-value "All")
    cards
    (filter #(= (get % field) filter-value) cards)))

(defn- filter-format [fmt cards]
  (if (= "All" fmt)
    cards
    (let [fmt (keyword (get buildable-format->slug fmt))]
      (filter #(get-in % [:format fmt :legal]) cards))))

(defn filter-title [query cards]
  (if (empty? query)
    cards
    (let [lcquery (s/lower-case query)]
      (filter #(or (s/includes? (s/lower-case (:title %)) lcquery)
                   (s/includes? (s/lower-case (tr-data :title %)) lcquery)
                   (s/includes? (:normalizedtitle %) lcquery))
              cards))))

(def sort-fields ["Faction" "Name" "Type" "Influence" "Cost" "Set number"])

(defn- sort-field [fieldname]
  (case fieldname
    "Name" :title
    "Influence" (juxt :factioncost :side :faction :title)
    "Cost" (juxt :cost :title)
    "Faction" (juxt :side :faction :title)
    "Type" (juxt :side :type :faction :title)
    "Set number" :number))

(defn- selected-set-name [state]
  (-> (:set-filter state)
      (s/replace " Cycle" "")))

(def page-size 28)

(defn cards
  "The cards the list shows, in order."
  [app state]
  (let [selected (selected-set-name state)
        selected-cycle (slugify selected)
        combined-cards (concat (sort-by :code (vals (:all-cards app))) (:previous-cards app))
        [alt-filter cards] (cond
                             (= selected "All") [nil combined-cards]
                             (= selected "Alt Art") [nil (filter-alt-art-cards app combined-cards)]
                             (s/ends-with? (:set-filter state) " Cycle") [nil (filter #(= (:cycle_code %) selected-cycle) combined-cards)]
                             (not (some #(= selected (:name %)) (:sets app))) [selected (filter-alt-art-set app selected combined-cards)]
                             :else
                             [nil (filter #(= (:setname %) selected) combined-cards)])]
    (->> cards
         (filter-cards (:side-filter state) :side)
         (filter-cards (:faction-filter state) :faction)
         (filter-cards (:type-filter state) :type)
         (filter-format (:format-filter state))
         (filter-title (:search-query state))
         (insert-flip-arts)
         (insert-alt-arts app alt-filter)
         (sort-by (sort-field (:sort-field state)))
         (take (* (:page state) page-size)))))

(defn card-view
  "text shows instead of the image when given."
  [app state card {:keys [text attrs img-attrs]}]
  [:div.card-preview.blue-shade
   (merge {:class (when (:decorate-card state)
                    (cond (= (:selected-card state) card) "selected"
                          (and (show-alt-art? app) (selected-alt-art app card)) "selected-alt"))}
          attrs)
   (or text
       [:img (merge {:src (base-image-url app card)
                     :alt (tr-data :title card)}
                    img-attrs)])])

(defn card-key [app card]
  (str (base-image-url app card) "-" (:code card) "-" (get card :art :stock) "-" (get card :art-index 0)))

(defn card-list
  "render-card returns the view for one card."
  [app state attrs render-card]
  [:div.card-list attrs
   (doall
     (for [card (cards app state)]
       (with-meta (render-card card)
         {:key (card-key app card)})))])

(defn- query-builder [state attrs]
  (let [query (:search-query state)]
    [:div.search-box
     [:span.e.search-icon ""]
     (when-not (empty? query)
       [:span.e.search-clear (attrs :clear-search) ""])
     [:input.search (merge {:type "text"
                            :placeholder (tr [:card-browser-form_search-hint "Search cards"])
                            :value query}
                           (attrs :search-query))]]))

(defn- sort-by-builder [attrs]
  [:div
   [:h4 (tr [:card-browser-form_sort "Sort by"])]
   [:select (attrs :sort-field)
    (doall
     (for [field sort-fields]
       [:option {:value field
                 :key field}
        (tr [:card-browser-form_sort-by field] {:by (clean-input field)})]))]])

(defn- simple-filter-builder
  [title state-key options translator attrs]
  [:div
   [:h4 title]
   [:select (attrs state-key)
    (doall
      (for [option (cons "All" options)]
        ^{:key option}
        [:option {:value option
                  :key option}
         (translator option)]))]])

(defn- dropdown-builder
  [app state attrs]
  (let [cycles-list-all (map #(assoc % :name (str (:name %) " Cycle")
                                     :cycle_position (:position %)
                                     :position 0)
                             (:cycles app))
        cycles-list (filter #(not (= (:size %) 1)) cycles-list-all)
        sets-list (map #(if (not (or (:bigbox %)
                                     (= (:id %) (:cycle_code %))))
                          (assoc % :indent true)
                          %)
                       (:sets app))
        set-names (sort-by (juxt :cycle_position :position)
                           (concat cycles-list sets-list))
        alt-art-sets (delay
                       (->> (:alt-info app)
                            (sort-by :position)
                            (map #(assoc % :indent true))
                            (cons {:name "Alt Art"})))
        sets-to-display (if (show-alt-art? app true)
                          (concat set-names @alt-art-sets)
                          set-names)
        formats (-> buildable-format->slug keys butlast)]
    [:div
     [simple-filter-builder (tr [:card-browser-form_format "Format"])
      :format-filter formats tr-format attrs]
     [:div
      [:h4 (tr [:card-browser_set "Set"])]
      [:select (attrs :set-filter)
       (doall
        (for [{n :name indent :indent} (cons {:name "All"} sets-to-display)]
          ^{:key n}
          [:option {:value n :key n}
           (if indent
             (str "• " (tr-set n))
             (tr-set n))]))]]
     [simple-filter-builder (tr [:card-browser-form_side "Side"])
      :side-filter ["Corp" "Runner"] tr-side attrs]
     [simple-filter-builder (tr [:card-browser-form_faction "Faction"])
      :faction-filter (factions (:side-filter state)) tr-faction attrs]
     [simple-filter-builder (tr [:card-browser-form_type "Type"])
      :type-filter (types (:side-filter state)) tr-type attrs]]))

(defn- clear-filters [attrs]
  [:p [:button
       (merge {:key "clear-filters"} (attrs :clear))
       (tr [:card-browser_clear "Clear"])]])

(defn filters
  "attrs takes the name of an input, select or button (a state key, :clear-search or :clear) and
  returns the attributes that make it work."
  [app state attrs]
  [:div.blue-shade.panel.filters
   [query-builder state attrs]
   [sort-by-builder attrs]
   [dropdown-builder app state attrs]
   [clear-filters attrs]])

(defn art-info [app state]
  (let [selected (:selected-card state)]
    (when (and selected (:art selected))
      (let [art (name (:art selected))
            alts (:alt-info app)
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

(defn card-browser [attrs filters art-info card-list]
  [:div#cardbrowser.cardbrowser attrs
   [:div.cardbrowser-bg]
   [:div.card-info
    filters
    art-info]
   card-list])
