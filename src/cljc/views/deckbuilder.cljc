(ns views.deckbuilder
  "The deck builder. db is its state, with :user, :decks, :decks-loaded and :options, the selected
  :deck, :edit or :delete, the filters, :show-credit-cost and :show-mu-cost, :cleanup-mode with
  :selected-decks and :deleting, :zoom, :deck-edit (the decklist text) and :lookup (the card search:
  :query :quantity :selected).

  ctx's :on handles :new-deck side, :import-open, (:filter k), :reset-filters, :cleanup-start,
  (:deck-select deck), (:cleanup-toggle deck), (:cleanup-select-all decks), :cleanup-unselect-all,
  (:cleanup-delete-open n), :cleanup-cancel, (:zoom line), :edit, :delete, :copy, :clear-stats,
  (:toggle-default deck), :save, :cancel-edit, :confirm-delete, :cancel-delete, :show-mu-cost,
  :show-credit-cost, (:line-qty card delta), :deck-name, :format, :identity, :deck-edit, :notes,
  :lookup-form, :lookup-query, :lookup-qty, (:lookup-pick i title), :import-input, :import-submit,
  :modal-cancel and :cleanup-confirm. A button whose handler is nil shows disabled.
  ctx's :zoom-preview, when given, shows in place of the zoomed card when db has none."
  (:require
   [jinteki.decklist :as decklist :refer [format-status no-inf-cost?]]
   [jinteki.i18n :refer [tr tr-data tr-element tr-faction tr-format tr-side tr-sort-order tr-span tr-type]]
   [jinteki.utils :refer [INFINITY buildable-format->slug constructed-format? faction-label slug->buildable-format]]
   [jinteki.validator :as validator]
   [views.cardbrowser :refer [factions image-url]]
   [views.deck-status :refer [deck-status-span]]
   [views.lobby :refer [cond-button]]
   [views.utils :refer [alliance-dots banned-span deck-name deck-points-card-span default-deck? dots-html
                        influence-dot influence-dots mdy-date render-message restricted-span safe-divide]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn deck-stats-line [db deck]
  (when (and (:stats deck) (not= "none" (get-in db [:options :deckstats])))
    (let [stats (:stats deck)
          games (or (:games stats) 0)
          started (or (:games-started stats) 0)
          completed (or (:games-completed stats) 0)
          wins (or (:wins stats) 0)
          losses (or (:loses stats) 0)]
      [:p
       ; adding key :games to handle legacy stats before adding started vs completed
       "  "  [tr-span [:deck-builder_games "Games"] {:games (+ started games)}]
       " - " [tr-span [:deck-builder_completed "Completed"] {:completed (+ completed games)}]
       " - " [tr-span [:deck-builder_won "Won"] {:won wins :percent (safe-divide wins (+ wins losses))}]
       " - " [tr-span [:deck-builder_lost "Lost"] {:lost losses}]])))

(defn deck-entry [ctx db deck]
  (let [deck-id (:_id deck)
        cleanup-mode (:cleanup-mode db)
        selected? (contains? (:selected-decks db) deck-id)]
    [:div.deckline (merge {:key deck-id
                           :class (str (when (= deck-id (get-in db [:deck :_id])) "active ")
                                       (when (and cleanup-mode selected?) "selected"))}
                          (if cleanup-mode
                            (on ctx :cleanup-toggle deck)
                            (on ctx :deck-select deck)))
     (when cleanup-mode
       [:input.cleanup-checkbox {:type "checkbox"
                                 :checked selected?
                                 :read-only true}])
     [:img {:src (image-url db (:identity deck))
            :alt (get-in deck [:identity :title] "")}]
     [:span.float-right
      [deck-status-span deck]
      [:p (when (:date deck) (mdy-date (:date deck)))]]
     (when (default-deck? (:options db) deck)
       [:span.float-right.deck-default-star {:title (tr [:deck-builder_default "Default deck"])} "★ "])
     [:h4 (deck-name deck)]
     [:span (tr-data :title (:identity deck))]
     [deck-stats-line db deck]]))

(defn deck-collection
  [ctx db]
  (when-not (:edit db)
    (if (not (:decks-loaded db))
      [:div.deck-collection
       [tr-element :h4 [:deck-builder_loading-msg "Loading deck collection..."]]]
      (let [filtered-decks (decklist/filter-decks db (:decks db))
            n (count filtered-decks)]
        [:<>
         [:div.deck-count
          [:h4
           (if (decklist/filtered? db)
             (tr [:deck-builder_deck-count-filtered "Deck Count (filtered)"] {:cnt n})
             (tr [:deck-builder_deck-count "Deck Count"] {:cnt n}))
           (when-not (:cleanup-mode db)
             [:div.cleanup-link-container
              [:span.cleanup-link (on ctx :cleanup-start)
               (tr [:deck-builder_cleanup-decks "Cleanup decks..."])]])]]
         (into [:div.deck-collection (on ctx :deck-collection)]
               (for [deck (decklist/sort-decks (:sort-order db decklist/default-sort-order) filtered-decks)]
                 ^{:key (:_id deck)}
                 [deck-entry ctx db deck]))]))))

(defn card-influence-html
  "Returns hiccup-ready vector with dots for influence as well as rotated / restricted / banned symbols"
  [format card qty in-faction allied?]
  (let [influence (* (or (:factioncost card) 0) qty)
        card-status (format-status format card)
        banned (:banned card-status)
        restricted (:restricted card-status)
        rotated (:rotated card-status)
        points (:points card-status)]
    [:span " "
     (when (and (not banned) (not in-faction))
       [:span.influence {:key "influence"
                         :class (faction-label card)}
        (if allied?
          (alliance-dots influence)
          (influence-dots influence))])
     (if banned
       [banned-span]
       [:span {:key "restricted"}
        (when restricted [restricted-span])
        (when rotated [restricted-span])
        (when points (deck-points-card-span points))])]))

(defn deck-influence-html
  "Returns hiccup-ready vector with dots colored appropriately to deck's influence."
  [deck]
  (dots-html influence-dot (validator/influence-map deck)))

(defn card-cost-html
  [db card]
  (let [{:keys [show-credit-cost show-mu-cost edit]} db]
    (when (or show-credit-cost show-mu-cost)
      [:div.card-cost-wrapper
       [:span.card-cost {:class (when edit "edit")}
        (when show-mu-cost
          (when-let [mu (:memoryunits card)] [:div.cost-item (render-message nil (str mu "[mu] "))]))
        (when show-credit-cost
          (when-let [cost (:cost card)] [:div.cost-item (render-message nil (str cost "[credit]"))]))]])))

(defn line-name-span
  "The card of a line in the deck, with its influence."
  [ctx {:keys [identity cards format] :as deck} {:keys [qty card] :as line}]
  [:span (if-let [title (tr-data :title card)]
           (let [infaction (no-inf-cost? identity card)
                 card-status (format-status format card)
                 banned (:banned card-status)
                 rotated (:rotated card-status)
                 allied (validator/alliance-is-free? cards line)
                 valid (and (validator/allowed? card identity)
                            (validator/legal-num-copies? identity line)
                            (validator/singleton-agenda-valid? card identity cards))
                 modqty (if (validator/is-prof-prog? deck card)
                          (- qty 1)
                          qty)]
             [:span
              [:span (merge {:class (str "fake-link"
                                         (cond rotated " casual"
                                               banned " invalid"
                                               (not valid) " invalid"))}
                            (when (:setname card) (on ctx :zoom line)))
               title]
              [card-influence-html format card modqty infaction allied]])
           card)])

(defn line-span
  "Make the view of a single line in the deck - returns a span"
  [ctx deck {:keys [qty] :as line}]
  [:span qty "  " [line-name-span ctx deck line]])

(defn- build-deck-points-tooltip [deck]
  (let [fmt (keyword (:format deck))
        pointed-cards (->> (validator/filter-cards-by-legal-status deck :points)
                           (map #(assoc {} :title (get-in % [:card :title])
                                           :points (get-in % [:card :format fmt :points]))))]
    [:div.status-tooltip.blue-shade
     (doall (for [{:keys [title points]} (sort-by :title pointed-cards)]
              ^{:key title}
              [:div
               [:span.tick.fake-link title ": " points (deck-points-card-span nil)]]))]))

(defn deck-points-span [deck]
  (let [deck-points (validator/deck-point-count deck)
        point-limit (validator/format-point-limit (:format deck))]
    [:span.deck-status.shift-tooltip
     [:span [tr-span [:deck-builder_deck-points "Deck points"]] ": "]
     [:span {:class (if (> deck-points point-limit)
                      "invalid"
                      "legal")}
      deck-points]
     [:span "/" point-limit (deck-points-card-span nil)]
     (when (pos? deck-points)
       (build-deck-points-tooltip deck))]))

(defn decklist-header
  [ctx db deck cards]
  (let [id (:identity deck)]
    [:div.header
     [:img {:src (image-url db id)
            :alt (tr-data :title id)}]
     [:div.header-text
      [:h4 (merge {:class (str "fake-link"
                               (let [status (format-status (:format deck) id)]
                                 (cond (:rotated status) " casual"
                                       (:banned status) " invalid")))}
                  (on ctx :zoom {:card id :art (:art id) :id (:id id)}))
       (tr-data :title id)
       (let [status (format-status (:format deck) id)]
         (cond (:banned status) [banned-span]
               (:restricted status) [restricted-span]
               (:rotated status) [restricted-span]
               (:points status) (deck-points-card-span (:points status))))]
      (let [cnt (validator/card-count cards)
            min-count (validator/min-deck-size id)]
        [:div [tr-span [:deck-builder_card-count "cards"] {:cnt cnt}]
         " "
         (when (< cnt min-count)
           [:span.invalid [tr-span [:deck-builder_min-deck-size "minimum"] {:cnt min-count}]])])
      (let [inf (validator/influence-count deck)
            id-limit (validator/id-inf-limit id)]
        [:div [tr-span [:deck-builder_influence "Influence"]] ": "
         ;; we don't use valid? and mwl-legal? functions here, since it concerns influence only
         [:span {:class (if (> inf id-limit)
                          "invalid"
                          "legal")}
          inf]
         "/" (if (= INFINITY id-limit) "∞" id-limit)
         " "
         (when (pos? inf)
           (deck-influence-html deck))])
      (when (= (:side id) "Corp")
        (let [min-point (validator/min-agenda-points deck)
              points (validator/agenda-points deck)]
          ;; TODO - should these trs pass in the integer as a key?
          [:div [tr-span [:deck-builder_agenda-points "Agenda points"]] ": " points
           (when (< points min-point)
             [:span.invalid " (" [tr-span [:deck-builder_min "minimum"]] " " min-point ")"])
           (when (> points (inc min-point))
             [:span.invalid " (" [tr-span [:deck-builder_max "maximum"]] " " (inc min-point) ")"])]))
      (when (validator/format-point-limit (:format deck))
        [:div [deck-points-span deck]])
      [:div [deck-status-span deck true true false]]]]))

(defn decklist-contents
  [ctx db deck cards]
  [:div.cards
   (doall
     (for [group (sort-by first (group-by #(get-in % [:card :type]) cards))]
       ^{:key (or (first group) "Unknown")}
       [:div.group
        [:h4 (tr-type (or (first group) "Unknown")) " (" (validator/card-count (last group)) ")"]
        (doall
          (for [line (sort-by #(get-in % [:card :title]) (last group))]
            ^{:key (or (get-in line [:card :code]) line)}
            [:div.line
             (if (:edit db)
               [:span
                [:button.small (merge {:type "button"} (on ctx :line-qty (:card line) -1)) "-"]
                [:span {:key (get-in line [:card :code])} (:qty line) "  "]
                [:button.small (merge {:type "button"} (on ctx :line-qty (:card line) 1)) "+"]
                [line-name-span ctx deck line]]
               [line-span ctx deck line])
             [card-cost-html db (:card line)]]))]))])

(defn decklist-notes
  [deck]
  [:div.notes (:notes deck "")])

(defn edit-buttons
  [ctx]
  [:div.button-bar
   [:button (on ctx :save) [tr-span [:deck-builder_save "Save"]]]
   [:button (on ctx :cancel-edit) [tr-span [:deck-builder_cancel "Cancel"]]]])

(defn delete-buttons
  [ctx]
  [:div.button-bar
   [:button (on ctx :confirm-delete) [tr-span [:deck-builder_confirm-delete "Confirm Delete"]]]
   [:button (on ctx :cancel-delete) [tr-span [:deck-builder_cancel "Cancel"]]]])

(defn view-buttons
  [ctx db deck]
  [:div.button-bar
   [cond-button [tr-span [:deck-builder_edit "Edit"]]
    (when-not (:locked deck) (on ctx :edit))]
   [:button (on ctx :delete) [tr-span [:deck-builder_delete "Delete"]]]
   [:button (on ctx :copy) [tr-span [:deck-builder_copy "Copy"]]]
   (when (and (:stats deck)
              (not= "none" (get-in db [:options :deckstats])))
     [:button (on ctx :clear-stats)
      [tr-span [:deck-builder_clear-stats "Clear Stats"]]])
   (when (constructed-format? (:format deck))
     [cond-button
      (if (default-deck? (:options db) deck)
        [tr-span [:deck-builder_unset-default "Unset Default"]]
        [tr-span [:deck-builder_set-default "Set Default"]])
      (when (:_id deck) (on ctx :toggle-default deck))])])

(defn view-toggles
  [ctx db deck]
  [:div.decklist-view-options
   [tr-element :h4 [:deck-builder_view-options "View Options"]]
   (when (= (:side (:identity deck)) "Runner")
     [:div
      [:input (merge {:type "checkbox" :checked (boolean (:show-mu-cost db))}
                     (on ctx :show-mu-cost))]
      [tr-span [:deck-builder_show-memory-cost "Show Memory Cost"]]])
   [:div
    [:input (merge {:type "checkbox" :checked (boolean (:show-credit-cost db))}
                   (on ctx :show-credit-cost))]
    [tr-span [:deck-builder_show-credit-cost "Show Credit Cost"]]]])

(defn selected-panel
  [ctx db]
  [:div.decklist
   (let [deck (:deck db)
         cards (:cards deck)]
     (when deck
       [:div
        (cond
          (:edit db) [edit-buttons ctx]
          (:delete db) [delete-buttons ctx]
          :else [view-buttons ctx db deck])
        [:h3 (:name deck)]
        [decklist-header ctx db deck cards]
        [view-toggles ctx db deck]
        [decklist-contents ctx db deck cards]
        (when-not (:edit db)
          [decklist-notes deck])]))])

(defn deck-name-editor
  [ctx db]
  [:div
   [tr-element :h3 [:deck-builder_deck-name "Deck name"]]
   [:input.deckname
    (merge {:type "text"
            :placeholder (tr [:deck-builder_deck-name "Deck name"])
            :data-i18n-key :deck-builder_deck-name
            :value (get-in db [:deck :name])}
           (on ctx :deck-name))]])

(defn format-editor
  [ctx db]
  [:div
   [tr-element :h3 [:deck-builder_format "Format"]]
   [:select.format (merge {:value (get-in db [:deck :format] "standard")}
                          (on ctx :format))
    (doall
      (for [[k v] slug->buildable-format]
        ^{:key k}
        [:option {:value k} (tr-format v)]))]])

(defn identity-editor
  [ctx db]
  [:div
   [tr-element :h3 [:deck-builder_identity "Identity"]]
   [:select.identity (merge {:value (get-in db [:deck :identity :code] "")}
                            (on ctx :identity))
    (let [idents (decklist/side-identities (get-in db [:deck :identity :side]) (get-in db [:deck :format]))]
      (for [card (sort-by :display-name idents)]
        ^{:key (:display-name card)}
        [:option
         {:value (:code card)}
         (:display-name card)]))]])

(defn card-lookup
  [ctx db]
  (let [{:keys [query quantity selected]} (:lookup db)
        matches (when (seq query) (decklist/match (get-in db [:deck :identity]) query))
        exact-match (= (:title (first matches)) query)]
    [:div
     [tr-element :h3 [:deck-builder_add-cards "Add cards"]]
     [:form.card-search (on ctx :lookup-form)
      [:input.lookup (merge {:type "text"
                             :placeholder (tr [:deck-builder_card-name "Card name"])
                             :data-i18n-key :deck-builder_card-name
                             :value (or query "")}
                            (on ctx :lookup-query))]
      " x "
      [:input.qty (merge {:type "text"
                          :value (or quantity 3)}
                         (on ctx :lookup-qty))]
      [:button (let [disabled (empty? matches)]
                 {:disabled disabled
                  :class (when disabled "disabled")})
       [tr-span [:deck-builder_add-to-deck "Add to deck"]]]
      (when (and (seq query) (not exact-match))
        [:div.typeahead
         (doall (for [[i card] (map-indexed vector matches)
                      :let [title (tr-data :title card)]]
                  [:div (merge {:class (if (= i (or selected 0)) "selected" "")
                                :key title}
                               (on ctx :lookup-pick i (:title card)))
                   title]))])]]))

(defn edit-panel
  [ctx db]
  [:div.deckedit
   [deck-name-editor ctx db]
   [format-editor ctx db]
   [identity-editor ctx db]
   [card-lookup ctx db]
   [:div
    [:h3 [tr-span [:deck-builder_decklist "Decklist"]]
     [tr-element :span.small [:deck-builder_decklist-inst "(Type or paste a decklist, it will be parsed)"]]]]
   [:textarea (merge {:value (or (:deck-edit db) "")} (on ctx :deck-edit))]
   [:div
    [tr-element :h3 [:deck-builder_notes "Notes"]]]
   [:textarea.notes-edit
    (merge {:placeholder (tr [:deck-builder_deck-notes "Deck notes"])
            :data-i18n-key :deck-builder_deck-notes
            :value (or (get-in db [:deck :notes]) "")}
           (on ctx :notes))]])

(defn cleanup-buttons
  "The button bar for cleanup mode. decks are the ones Select All selects."
  [ctx db decks]
  (let [deleting (:deleting db)
        selected-count (count (get db :selected-decks #{}))
        has-selection (pos? selected-count)]
    [:div.button-bar.cleanup-button-bar
     [:button (merge {:disabled deleting} (when-not deleting (on ctx :cleanup-select-all decks)))
      (tr [:deck-builder_select-all "Select All"])]
     [:button (merge {:disabled deleting} (when-not deleting (on ctx :cleanup-unselect-all)))
      (tr [:deck-builder_unselect-all "Unselect All"])]
     [:button (merge {:class (when (or (not has-selection) deleting) "disabled")
                      :disabled (or (not has-selection) deleting)}
                     (when (and has-selection (not deleting)) (on ctx :cleanup-delete-open selected-count)))
      (cond
        deleting "Deleting..."
        has-selection (str (tr [:deck-builder_delete-selected "Delete Selected"]) " (" selected-count ")")
        :else (tr [:deck-builder_delete-selected "Delete Selected"]))]
     [:button (merge {:disabled deleting} (when-not deleting (on ctx :cleanup-cancel)))
      (tr [:deck-builder_cancel "Cancel"])]]))

(defn collection-buttons [ctx db]
  (let [enabled? (and (:user db) (:decks-loaded db) (not (:cleanup-mode db)))]
    [:div.button-bar
     [cond-button [tr-span [:deck-builder_new-corp "New Corp deck"]]
      (when enabled? (on ctx :new-deck "Corp"))]
     [cond-button [tr-span [:deck-builder_new-runner "New Runner deck"]]
      (when enabled? (on ctx :new-deck "Runner"))]
     [cond-button [tr-span [:deck-builder_import-button "Import deck"]]
      (when enabled? (on ctx :import-open))]]))

(defn- simple-filter-builder
  [ctx db state-key options translator]
  [:select.deckfilter-select (merge {:class (if-not (:decks-loaded db) "disabled" (name state-key))
                                     :value (get db state-key)}
                                    (on ctx :filter state-key))
   (doall
     (for [option options]
       [:option.deckfilter-option {:value option
                                   :key option}
        (translator option)]))])

(defn- filter-builder
  [ctx db]
  (let [formats (-> buildable-format->slug keys butlast)]
    [:div.deckfilter
     [:div.deckfilter-row
      (doall
        (for [[state-key options translator]
              [[:side-filter [decklist/all-sides-filter "Corp" "Runner"] tr-side]
               [:faction-filter (cons decklist/all-factions-filter (factions (:side-filter db))) tr-faction]
               [:format-filter (cons decklist/all-formats-filter formats) tr-format]]]
          ^{:key state-key}
          [simple-filter-builder ctx db state-key options translator]))
      [:button (merge {:class (if-not (:decks-loaded db) "disabled" "")}
                      (on ctx :reset-filters))
       [tr-span [:deck-builder_reset "Reset"]]]]
     [:div.deckfilter-row
      [:span.deckfilter-label [tr-span [:deck-builder_sort "Sort:"]]]
      [simple-filter-builder ctx db :sort-order decklist/all-sort-orders tr-sort-order]]]))

(defn- zoom-card-view [db card]
  (when-let [url (image-url db card)]
    [:div.card-preview.blue-shade
     [:img {:src url
            :alt (tr-data :title card)}]]))

(defn list-panel
  [ctx db]
  [:div.decks
   [collection-buttons ctx db]
   [filter-builder ctx db]
   (when (:cleanup-mode db)
     [cleanup-buttons ctx db (decklist/filter-decks db (:decks db))])
   [deck-collection ctx db]
   [:div {:class (when (:edit db) "edit")}
    (if-let [line (:zoom db)]
      [zoom-card-view db (decklist/add-params-to-card (:card line) (:id line) (:art line))]
      (:zoom-preview ctx))]])

(defn import-deck-modal [ctx]
  [:div
   [tr-element :h3 [:deck-builder_import-title "Enter a Public NRDB Deck ID or URL"]]
   [:p [:input.url (merge {:type "text"
                           :id "nrdb-input"
                           :data-i18n-key :deck-builder_import-placeholder
                           :placeholder (tr [:deck-builder_import-placeholder "NRDB ID"])}
                          (on ctx :import-input))]]
   [:p.float-right
    [cond-button [tr-span [:deck-builder_import "Import"]] (on ctx :import-submit)]
    [:button (on ctx :modal-cancel)
     [tr-span [:deck-builder_cancel "Cancel"]]]]])

(defn delete-confirm-modal
  "Asks to confirm deleting deck-count decks."
  [ctx deck-count]
  [:div
   [:h3 (tr [:deck-builder_confirm-delete-multiple] {:cnt deck-count})]
   [:p (tr [:deck-builder_cannot-be-undone "This cannot be undone."])]
   [:p.float-right
    [:button.delete (on ctx :cleanup-confirm)
     (tr [:deck-builder_delete "Delete"])]
    [:button (on ctx :modal-cancel)
     (tr [:deck-builder_cancel "Cancel"])]]])

(defn deck-builder
  [ctx db]
  [:div.container
   [:div.deckbuilder-bg]
   [:div.deckbuilder.blue-shade.panel
    [:div.viewport (merge {:class (cond (:edit db) "edit"
                                        (:delete db) "delete"
                                        :else "")}
                          (on ctx :viewport))
     [list-panel ctx db]
     [selected-panel ctx db]
     [edit-panel ctx db]]]])
