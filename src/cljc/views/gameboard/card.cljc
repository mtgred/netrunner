(ns views.gameboard.card
  "A card on the game board. ctx is what the board knows besides the card:
  - :side, the viewer's side, and :not-spectator?
  - :spectator-view-hidden?, when spectators may see hidden cards
  - :prompt-states, by side
  - :encounter-ice, :button-card (the card of the hovered prompt button) and :icon-hovered (a cid)
  - :options, the viewer's options, and :users, the players' users by side
  - :on, a fn of an element and its args that returns the element's handler attrs. It handles
    (:card card extra), (:card-zoom card), :card-img and (:card-icon cid)
  - :card-menus, a fn of ctx and a card that returns the card's menus"
  (:require
   [clojure.string :refer [join lower-case]]
   [game.core.card :refer [active? agenda? condition-counter? corp? facedown? faceup? get-counters
                           get-title has-subtype? ice? in-discard? operation? same-card?]]
   [jinteki.card-backs :as card-backs]
   [jinteki.cards :refer [all-cards]]
   [jinteki.i18n :refer [tr-data]]
   [jinteki.utils :refer [get-image-path image-or-face]]
   [views.utils :refer [on]]))

(defn card-side
  "The side of a card is \"Corp\" or \"Runner\", the side of a player is :corp or :runner."
  [card]
  (some-> (:side card) lower-case keyword))

(defn playable?
  "Checks whether a card or ability is playable"
  [action]
  (:playable action))

(defn- any-prompt-open?
  [ctx side]
  (if (= side :corp)
    (get-in ctx [:prompt-states :corp])
    (get-in ctx [:prompt-states :runner])))

(defn graveyard-highlight-card?
  [card]
  (and
    (in-discard? card)
    (or (agenda? card)
        (:poison card)
        (:highlight-in-discard card))))

(defn image-url
  ([ctx card] (image-url ctx card nil))
  ([{:keys [options users]} {:keys [code] :as card} {:keys [zoom?]}]
   (let [side (card-side card)
         lang (get options :card-language "en")
         res (get options :card-resolution "default")
         special-user (get-in users [side :special])
         special-wants-art (get-in users [side :options :show-alt-art])
         viewer-wants-art (and (:show-alt-art options)
                               (not (and zoom? (:pin-base-art options))))
         show-art (and special-user special-wants-art viewer-wants-art)
         art (if show-art
               (get-in users [side :options :alt-arts (keyword code)] "stock")
               "stock")
         card (if (or (:face card) (:images card)) card (get @all-cards (get-title card)))
         images (image-or-face card)]
     (if (sequential? art)
       (let [art-urls (get-image-path images (keyword lang) (keyword res) (keyword (first art)))
             safe-index (min (second art) (dec (count art-urls)))
             chosen-art (nth art-urls safe-index)]
         [chosen-art])
       (first (get-image-path images (keyword lang) (keyword res) (keyword art)))))))

(defn facedown-card-url
  [{my-side :side :keys [options users]} side]
  (let [display-options (or (:card-back-display options) "them")
        card-back (if (= side my-side)
                    (get-in users [my-side :options (if (= side :corp) :corp-card-sleeve :runner-card-sleeve)] "nsg-card-back")
                    (case display-options
                      "them" (get-in users [side :options (if (= side :corp) :corp-card-sleeve :runner-card-sleeve)] "nsg-card-back")
                      "me"   (get-in users [my-side :options (if (= side :corp) :corp-card-sleeve :runner-card-sleeve)] "nsg-card-back")
                      "ffg" "ffg-card-back"
                      "nsg" "nsg-card-back"
                      "nsg-card-back"))
        card-back (if (= card-back "") "nsg-card-back" card-back)
        maybe-image? (or (get-in card-backs/card-backs [(keyword card-back) :file]) "nsg")]
    (str "/img/card-backs/" (name side) "/" maybe-image?  ".png")))

(defn facedown-card
  "Image element of a facedown card"
  ([ctx side] (facedown-card ctx side [] nil))
  ([ctx side class-list alt-alt-text]
   (let [alt (if (nil? alt-alt-text)
               (str "Facedown " (name side) " card")
               alt-alt-text)
         tag (->> class-list
                  vec
                  (concat ["img" "card"])
                  (join ".")
                  keyword)]
     [tag {:src (facedown-card-url ctx side)
           :alt alt}])))

(defn card-img
  "Build an image of the card (is always face-up). Only shows the zoomed card image, does not do any interaction."
  [ctx {:keys [code] :as card}]
  (when code
    [:div.card-frame
     [:div.blue-shade.card (on ctx :card-zoom card)
      (when-let [url (image-url ctx card)]
        [:div
         [:span.cardname (get-title card)]
         [:img.card.bg (merge {:src url :alt (get-title card)}
                              (on ctx :card-img))]])]]))

(defn draw-facedown?
  "Returns true if the installed card should be drawn face down."
  [{:keys [host] :as card}]
  (or (facedown? card)
      (and (corp? card)
           (not (or (operation? card)
                    (condition-counter? card)
                    (faceup? card)
                    (= (:side host) "Runner"))))))

(declare show-distinct-cards)

(defn card-view
  ([ctx card] (card-view ctx card nil nil))
  ([ctx card flipped] (card-view ctx card flipped nil))
  ([{:keys [side not-spectator? spectator-view-hidden? prompt-states encounter-ice button-card icon-hovered options]
    :as ctx}
   {:keys [code counter subtypes strength current-strength selected hosted facedown card-target icon new ghost
           subtype-target flashback-fake-in-hand flashback-playable seen cid]
    card-side-str :side
    :as card}
   flipped disable-click]
   (let [title (get-title card)
         prompt-state (get prompt-states (card-side card))]
     [:div.card-frame.menu-container
      [:div.blue-shade.card (merge
                              {:class (str (cond
                                             (= cid icon-hovered) "icon-hovered"
                                             selected "selected"
                                             (contains? (into #{} (get-in prompt-state [:selectable])) cid) "selectable"
                                             (same-card? card button-card) "hovered"
                                             (same-card? card encounter-ice) "encountered"
                                             (and (not (any-prompt-open? ctx card-side-str)) (playable? card)) "playable"
                                             ghost "ghost"
                                             (and flashback-fake-in-hand flashback-playable seen) "playable flashback known"
                                             (and flashback-fake-in-hand flashback-playable) "playable flashback unknown"
                                             flashback-fake-in-hand "flashback"
                                             (graveyard-highlight-card? card) "graveyard-highlight"
                                             ;; specifically, don't show cards as 'new' during selection prompts, so they dont look like selectable cards (we're running out of colors)
                                             (and new (not (seq (get-in prompt-state [:selectable])))) "new"))
                               :tab-index (when (and (not disable-click)
                                                     (or (active? card)
                                                         (playable? card)))
                                            0)}
                              (on ctx :card card
                                  {:disable-click disable-click
                                   :draggable? (and not-spectator? (not disable-click) (not flashback-fake-in-hand))
                                   :zoom? (or (not (or (not code) flipped facedown))
                                              spectator-view-hidden?
                                              (= side (card-side card)))}))
       (if (and card-side-str (or (not code) flipped facedown))
         (let [facedown-but-known (or (not (or (not code) flipped facedown))
                                      spectator-view-hidden?
                                      (= side (card-side card)))
               alt-str (when facedown-but-known (str "Facedown " title))]
           [facedown-card ctx (card-side card) ["bg"] alt-str])
         (when-let [url (image-url ctx card)]
           [:div
            [:img.card.bg (merge {:src url :alt title}
                                 (on ctx :card-img))]]))
       [:span.cardname (tr-data :title (get @all-cards (:title card)))]
       [:div.counters
        (when counter
          (doall
           (map (fn [[type num-counters]]
                  (when (pos? num-counters)
                    (let [selector (str "div.darkbg." (lower-case (name type)) "-counter.counter")]
                      [(keyword selector) {:key type} num-counters])))
                (sort-by key counter))))
        (when (pos? (get-counters card :advancement))
          [:div.darkbg.advance-counter.counter {:key "adv"} (get-counters card :advancement)])]
       (when (and (or current-strength strength)
                  (or (ice? card)
                      (has-subtype? card "Icebreaker"))
                  (active? card))
         [:div.darkbg.strength (or current-strength strength)])
       (when (seq icon)
         [:div.icon-bar
          {:class "icon-bar"}
          (doall
            (for [[char source-cid color] icon]
              ^{:key [source-cid]}
              [:div.darkbg.icon
               (merge {:class color}
                      (on ctx :card-icon source-cid))
               char]))])
       (when card-target [:div.darkbg.card-target card-target])
       (when subtype-target [:div.darkbg.subtype-target subtype-target])
       (when (active? card)
         (let [server-card (get @all-cards title)]
           [:div.darkbg.additional-subtypes
            (join " - " (remove (into #{} (:subtypes server-card)) subtypes))]))]

      ((:card-menus ctx) ctx card)

      ;; hosted card
      (when (pos? (count hosted))
        [:div.hosted
         (if (and (not (or (ice? card)
                           (= :ices (last (:zone card)))))
                  (:stacked-cards options))
         ; stacked mode
           (let [distinct-hosted (vals (group-by get-title hosted))]
             (show-distinct-cards ctx distinct-hosted))

           (doall
            (for [card hosted]
              (let [flipped (draw-facedown? card)]
                ^{:key (:cid card)}
                [card-view ctx card flipped]))))])])))

(defn stacked-card-view
  [ctx cards]
  [:div.stacked
   (doall
     (for [c cards]
       (let [flipped (draw-facedown? c)]
         ^{:key (:cid c)} [:div.card-wrapper {:class (when (playable? c) "playable")}
                           [card-view ctx c flipped]])))])

(defn show-distinct-cards
  [ctx distinct-cards]
  (doall (apply concat (for [cards distinct-cards] ; apply concat for one-level flattening
                         (let [hosting (remove #(zero? (count (:hosted %))) cards) ; There are hosted cards on these
                               others (filter #(zero? (count (:hosted %))) cards)
                               facedowns (filter draw-facedown? others)
                               others (remove draw-facedown? others)]
                           [; Hosting
                            (for [c hosting]
                              ^{:key (:cid c)} [:div.card-wrapper {:class (when (playable? c) "playable")}
                                                [card-view ctx c (draw-facedown? c)]])
                            ; Facedown
                            (for [c facedowns]
                              ^{:key (:cid c)} [:div.card-wrapper {:class (when (playable? c) "playable")}
                                                [card-view ctx c true]])
                            ; Rest
                            (when (not-empty others)
                              (if (= 1 (count others))
                                (let [c (first others)
                                      flipped (draw-facedown? c)]
                                  ^{:key (:cid c)}
                                  [:div.card-wrapper {:class (when (playable? c) "playable")}
                                   [card-view ctx c flipped]])
                                [stacked-card-view ctx others]))])))))
