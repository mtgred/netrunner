(ns views.gameboard.zones
  "The zones of the game board: hands, decks, discards, servers, rig, scored areas and the smaller
  piles. Zones take ctx, see views.gameboard.card, plus:
  - :replay? and :replay-side, the side a replay is shown from
  - :local-replay?, a replay loaded from a file
  - :viewer-id, the id of the user the board is shown to
  - :hand-ordering, :natural (the default), :title or :type, by side
  and :on handles these elements, on top of the card's:
  - :drop-area server, :popup id, :popup-toggle id, :popup-close id msg shuffle? deck?
  - :deck side, :deck-shuffle side, :deck-show side, :hand-sort side"
  (:require
   [clojure.string :refer [join split]]
   [game.core.card :refer [asset? faceup? get-title program?]]
   [game.core.servers :refer [target-server zone->sort-key]]
   [jinteki.i18n :refer [tr tr-element tr-span]]
   [jinteki.utils :refer [str->int]]
   [views.gameboard.card :refer [card-img card-side card-view facedown-card graveyard-highlight-card?
                                 playable? show-distinct-cards]]
   [views.gameboard.stats :refer [stat-controls]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn remote->num [server]
  (-> server str (split #":remote") last str->int))

(defn remote->str-name [server]
  (let [num (remote->num server)]
   (tr [:game_server "Server"] {:num num})))

(defn get-remotes [servers]
  (->> servers
       (remove #(#{:hq :rd :archives} (first %)))
       (sort-by #(zone->sort-key (first %)))))

(defn- sort-archives
  [cards] (->> cards (sort-by get-title) (sort-by #(not (faceup? %)))))

(defn- sort-heap
  [cards] (sort-by get-title cards))

(defn- drop-area [ctx server hmap]
  (merge hmap (on ctx :drop-area server) {:data-server server}))

(defn label [cursor opts]
  (let [fn (or (:fn opts) count)
        classes (str (when (pos? (count cursor)) "darkbg ")
                     (:classes opts))]
    [:div.header {:class classes}
     (if (:tr-vec opts) [tr-span (:tr-vec opts) (:tr-params opts)] (:name opts))
     (when-not (:hide-cursor opts) (str " (" (fn cursor) ")"))]))

(defn- this-user?
  [ctx user]
  (= (:_id user) (:viewer-id ctx)))

(defn replay-opponent-hand?
  "Returns true when a hand belongs to the opponent in a player-side replay view."
  [replay? view-side hand-side]
  (and replay?
       (contains? #{:corp :runner} view-side)
       (not= view-side hand-side)))

(defn- build-hand-card-view
  [ctx hand size wrapper-class hide-cards?]
  [:div
   (doall
     (map-indexed
       (fn [i card]
         [:div {:key (or (:cid card) i)
                :class (str wrapper-class)
                :style {:left (when (< 1 size) (* (/ 320 (dec size)) i)) :z-index i}}
          (cond
            hide-cards?
            [facedown-card ctx (card-side card)]
            (:spectator-view-hidden? ctx)
            [card-view ctx (dissoc card :new :selected)]
            (:cid card)
            [card-view ctx card]
            :else
            [facedown-card ctx (card-side card)])])
       hand))])

(defn hand-view
  [ctx side hand hand-size hand-count popup popup-direction discard]
  (let [ordering (get-in ctx [:hand-ordering side] :natural)
        flashbacks (if discard (map #(assoc % :flashback-fake-in-hand true) (filter :flashback-playable discard))
                       [])
        printed-size (if (nil? hand-count) (count hand) hand-count)
        size (+ printed-size (count flashbacks))
        sorted-hand (case ordering
                      :natural hand
                      :title (sort-by :title hand)
                      :type (sort-by (juxt :type :title) hand))
        filled-hand (concat (map #(dissoc % :flashback) sorted-hand)
                            flashbacks
                            (repeat (- size (+ (count hand) (count flashbacks))) {:side (if (= :corp side) "Corp" "Runner")}))
        hide-cards? (replay-opponent-hand? (:replay? ctx) (:replay-side ctx) side)]
    [:div.hand-container
     [:div.hand-controls
      [:div.panel.blue-shade.hand
       (drop-area ctx (if (= :corp side) "HQ" "the Grip") {:class (when (> size 6) "squeeze")})
       [build-hand-card-view ctx filled-hand size "card-wrapper" hide-cards?]
       [label filled-hand {:name (if (= :corp side)
                                   [tr-span [:game_hq "HQ"]]
                                   [tr-span [:game_grip "Grip"]])
                           :fn (fn [_] (str printed-size "/" (:total hand-size)))}]]
      (when popup
        [:div.hand-controls
         [:div.panel.blue-shade.hand-expand
          (on ctx :popup-toggle [:hand side])
          "+"]
         [:div.panel.blue-shade.hand-sort
          (on ctx :hand-sort side)
          (case ordering
            :natural "#"
            :title "t"
            :type "y")]])]
     (when popup
       [:div.panel.blue-shade.popup (merge (on ctx :popup [:hand side]) {:class popup-direction})
        [:div
         [:a (on ctx :popup-close [:hand side] nil false false) [tr-span [:game_close "Close"]]]
         [tr-element :label [:game_card-count] {:cnt size}]
         (let [{:keys [total]} hand-size]
           (stat-controls ctx :hand-size [tr-element :div.hand-size [:game_max-hand "Max hand size"] {:total total}]))
         [build-hand-card-view ctx filled-hand size "card-popup-wrapper" hide-cards?]]])]))

(defn- melies-marker [identity server-name]
  (when (= (:melies-target identity) server-name)
    [:div.melies-marker "M"]))

(defn- identity-view [ctx render-side identity hand-count]
  (let [is-runner (= :runner render-side)
        hand-count-str (str " (" hand-count ")")
        title (if is-runner
                [:game_grip-count (str "Grip" hand-count-str)]
                [:game_hq-count (str "HQ" hand-count-str)])]
    [:div.blue-shade.identity
     [card-view ctx identity]
     [melies-marker identity "HQ"]
     [:div.header {:class "darkbg server-label"}
      ;; TODO - can the tr take in hand count?
      [tr-span title {:cnt hand-count}]]]))

(defn- deck-view [ctx render-side player-side identity deck deck-count]
  (let [is-runner (= :runner render-side)
        deck-count-number (if (nil? deck-count) (count deck) deck-count)
        tr-vec (if is-runner
                 [:game_stack-count (str "Stack (" deck-count-number ")")]
                 [:game_rnd-count (str "R&D (" deck-count-number ")")])
        title (tr (if is-runner [:game_stack "Stack"] [:game_rnd "R&D"]) {:cnt deck-count-number})]
    ;; deck-count is only sent to live games and does not exist in the replay
    [:div.deck-container (drop-area ctx title {})
     [:div.blue-shade.deck (when (and (= render-side player-side) (:not-spectator? ctx))
                             (on ctx :deck render-side))
      (when (pos? deck-count-number)
        [facedown-card ctx (card-side identity) ["bg"] nil])
      [melies-marker identity "R&D"]
      ;; todo - again, can we pass the server count into the tr?
      [:div.header {:class "darkbg server-label"}
       [tr-span tr-vec {:cnt deck-count-number}]]]
     (when (and (= render-side player-side) (not (:local-replay? ctx)))
       [:div.panel.blue-shade.menu (on ctx :popup [:deck-menu render-side])
        [:div (on ctx :deck-shuffle render-side)
         [tr-span [:game_shuffle "Shuffle"]]]
        [:div (on ctx :deck-show render-side)
         [tr-span [:game_show "Show"]]]])
     (when (and (= render-side player-side) (not (:local-replay? ctx)))
       [:div.panel.blue-shade.popup (on ctx :popup [:deck render-side])
        [:div
         [:a (on ctx :popup-close [:deck render-side] "stops looking at their deck" false true)
          [tr-span [:game_close "Close"]]]
         [:a (on ctx :popup-close [:deck render-side] "stops looking at their deck" true true)
          [tr-span [:game_close-shuffle "Close & Shuffle"]]]]
        (doall
          (for [card deck]
            ^{:key (:cid card)}
            [card-view ctx card]))])]))

(defn- discard-view-runner [ctx player-side discard]
  [:div.discard-container (drop-area ctx "Heap" {})
   [:div.blue-shade.discard (on ctx :popup-toggle [:discard :runner])
    (when-not (empty? discard)
      [card-view ctx (last discard) nil true])
    [:div.header {:class (str "server-label "
                              (if (some graveyard-highlight-card? discard)
                                "graveyard-highlight-bg"
                                "darkbg"))}
     [tr-span [:game_heap "Heap"] {:cnt (count discard)}]]]
   [:div.panel.blue-shade.popup (merge (on ctx :popup [:discard :runner])
                                       {:class (if (= player-side :runner) "me" "opponent")})
    [:div
     [:a (on ctx :popup-close [:discard :runner] nil false false)
      [tr-span [:game_close "Close"]]]]
    (doall
      (for [card (if (get-in ctx [:options :heap-sorted] false) (sort-heap discard) discard)]
        ^{:key (:cid card)}
        [card-view ctx card]))]])

(defn- discard-view-corp [ctx player-side identity discard]
  (let [draw-card #(if (faceup? %1)
                     [card-view ctx %1 nil %2]
                     (if (or (= player-side :corp)
                             (:spectator-view-hidden? ctx))
                       [:div.unseen [card-view ctx %1 nil %2]]
                       [facedown-card ctx :corp]))]
    [:div.discard-container (drop-area ctx "Archives" {})
     [:div.blue-shade.discard (on ctx :popup-toggle [:discard :corp])
      (when-not (empty? discard)
        [:<> {:key "discard"} (draw-card (last discard) true)])
      [melies-marker identity "Archives"]
      [:div.header {:class (str "server-label "
                                (if (some (if (or (= player-side :corp) (:spectator-view-hidden? ctx))
                                            graveyard-highlight-card?
                                            (every-pred graveyard-highlight-card? :seen))
                                          discard)
                                  "graveyard-highlight-bg"
                                  "darkbg"))}
       (let [total (count discard)
             face-up (count (filter faceup? discard))]
         [tr-span [:game_archives "Archives"]
          {:faceup face-up
           :facedown (- total face-up)}])]]
     [:div.panel.blue-shade.popup (merge (on ctx :popup [:discard :corp])
                                         {:class (if (= player-side :corp) "me" "opponent")})
      [:div
       [:a (on ctx :popup-close [:discard :corp] nil false false)
        [tr-span [:game_close "Close"]]]
       [:label (let [total (count discard)
                     face-up (count (filter faceup? discard))]
                 [tr-span [:game_face-down-count]
                  {:total total
                   :facedown (- total face-up)}])]]
      (doall
        (for [[idx c] (map-indexed vector (if (get-in ctx [:options :archives-sorted] false)
                                            (sort-archives discard)
                                            discard))]
          ^{:key idx}
          [:div (draw-card c false)]))]]))

(defn rfg-view
  "popup is the popup's id, nil for no popup."
  ([ctx cards tr-vec popup] (rfg-view ctx cards tr-vec popup nil))
  ([ctx cards tr-vec popup noclick]
   (when-not (empty? cards)
     (let [size (count cards)]
       [:div.panel.blue-shade.rfg (merge {:class (when (> size 2) "squeeze")}
                                         (when popup (on ctx :popup-toggle popup)))
        (doall
          (map-indexed (fn [i card]
                         [:div.card-wrapper {:key i
                                             :style {:left (when (> size 1) (* (/ 128 size) i))}}
                          [:div [card-view ctx card nil noclick]]])
                       cards))
        [label cards {:tr-vec tr-vec}]
        (when popup
          [:div.panel.blue-shade.popup (merge (on ctx :popup popup) {:class "opponent"})
           [:div
            [:a (on ctx :popup-close popup nil false false) [tr-span [:game_close "Close"]]]
            [tr-element :label [:game_card-count] {:cnt size}]]
           (doall
             (for [c cards]
               ^{:key (:cid c)}
               [card-view ctx c]))])]))))

(defn play-area-view [ctx user tr-vec cards]
  (let [size (count cards)]
    (when (pos? size)
      [:div.panel.blue-shade.rfg {:class (when (> size 2) "squeeze")}
       (doall
         (map-indexed (fn [i card]
                        [:div.card-wrapper {:key i
                                            :style {:left (when (> size 1) (* (/ 128 size) i))}}
                         (if (or (:seen card)
                                 (this-user? ctx user))
                           [card-view ctx card]
                           [facedown-card ctx (card-side card)])])
                      cards))
       [label cards {:tr-vec tr-vec}]])))

(defn scored-view [ctx scored agenda-point agenda-point-req me?]
  (let [size (count scored)
        ctrl (if me? (partial stat-controls ctx) (fn [key content] content))
        point-req agenda-point-req]
    [:div.panel.blue-shade.scored.squeeze
     (doall
       (map-indexed (fn [i card]
                      [:div.card-wrapper {:key i
                                          :style {:left (when (> size 1) (* (/ 128 (dec size)) i))}}
                       [:div [card-view ctx card]]])
                    scored))
     [label scored {:tr-vec [:game_scored-area "Scored Area"]}]
     [:div.stats-area
      (ctrl :agenda-point (if (= 7 point-req)
                            [tr-element :div [:game_agenda-count] {:agenda-point agenda-point}]
                            [tr-element :div [:game_agenda-count-with-req] {:agenda-point agenda-point
                                                                            :agenda-point-req point-req}]))]]))

(defn- run-arrow [run]
  (let [phase (:phase run)
        klass (cond
                (= :movement phase) "movement"
                (= :approach-ice phase) "approach"
                (= :encounter-ice phase) "encounter"
                :else "")]
    [:div.run-arrow [:div {:class klass}]]))

(defn- server-view
  ([ctx server] (server-view ctx server nil))
  ([ctx {:keys [key server central-view run]} opts]
   (let [content (:content server)
         ices (:ices server)
         run-pos (:position run)
         current-ice (when (and run (pos? run-pos) (<= run-pos (count ices)))
                       (nth ices (dec run-pos)))
         max-hosted (apply max 0 (map #(count (:hosted %)) ices))]
     [:div.server
      [:div.ices {:style {:width (when (pos? max-hosted)
                                   (+ 84 3 (* 42 (dec max-hosted))))}}
       (when-let [run-card (:source-card run)]
         [:div.run-card [card-img ctx run-card]])
       (doall
         (for [ice (reverse ices)]
           [:div.ice {:key (:cid ice)
                      :class (when (not-empty (:hosted ice)) "host")
                      ; Since CSS flex display does not work correctly on rotated objects
                      ; (and we're doing a lot of rotating in our front end), this hack is
                      ; necessary to align ice with hosted cards. -- lostgeek, 17.04.2021
                      :style {:left (when (not-empty (:hosted ice)) (* 21 (dec (count (:hosted ice)))))}}
            (let [flipped (not (:rezzed ice))]
              [card-view ctx ice flipped])
            (when (and current-ice (= (:cid current-ice) (:cid ice)))
              [run-arrow run])]))
       (when (and run (not current-ice))
         [run-arrow run])]
      [:div.content
       (when central-view
         central-view)
       (when (not-empty content)
         (doall
           (for [card content]
             (let [is-first (= card (first content))
                   flipped (not (faceup? card))]
               [:div.server-card {:key (:cid card)
                                  :class (str (when central-view "central ")
                                              (when (or central-view
                                                        (and (< 1 (count content)) (not is-first)))
                                                "shift"))}
                [card-view ctx card flipped]]))))
       (if central-view
         [label content (assoc opts :classes "server-label" :hide-cursor true)]
         [label content (assoc opts :classes "server-label" :hide-cursor true :name (str (tr [:game_server "Server"] {:num key})) :tr-vec [:game_server "Server"] :tr-params {:num key})])]])))

(defn- stacked-label [cursor similar-servers opts]
  (let [similar-server-names (->> similar-servers
                                  (map first)
                                  (map remote->str-name))
        full-server-names (cons (get-in opts [:opts :name]) similar-server-names)
        numbers (map #(second (split % #" ")) full-server-names)]
    [label full-server-names (assoc opts
                                        :classes "server-label"
                                        :name (str "Servers " (join ", " numbers))
                                        :tr-vec [:game_server "Server"]
                                        :tr-params {:num (join ", " numbers)}
                                        :hide-cursor true)]))

(defn- stacked-view [ctx {:keys [key server similar-servers central-view run]} opts]
  (let [content (apply conj
                       (:content server)
                       ; this unfolds all servers and picks the first item in it
                       ; since this creates a sequence, we need to apply it to conj
                       (map #(-> % second :content first) similar-servers))
        ices (:ices server)
        run-pos (:position run)
        current-ice (when (and run (pos? run-pos) (<= run-pos (count ices)))
                      (nth ices (dec run-pos)))]
    [:div.server
     [:div.ices
      (when-let [run-card (:source-card run)]
        [:div.run-card [card-img ctx run-card]])
      (when (and run (not current-ice))
        [run-arrow run])]
     [:div.content
      [:div.stacked
       (doall (for [card content]
                (let [is-first (= card (first content))
                      flipped (not (faceup? card))]
                  [:div.server-card {:key (:cid card)
                                     :class (str (when (and (< 1 (count content)) (not is-first))
                                                   "shift"))}
                   [card-view ctx card flipped]])))
       [stacked-label content similar-servers opts]]]]))

(defn- compare-servers-for-stacking [s1 s2]
  (let [ss1 (second s1)
        ss2 (second s2)]
    (and (= (-> ss1 :content first :normalizedtitle)
           (-> ss2 :content first :normalizedtitle))
      (not= s1 s2)
      (empty? (:ices ss1))
      (empty? (:ices ss2))
      (= 1 (count (:content ss1)))
      (= 1 (count (:content ss2)))
      (-> ss1 :content first asset?)
      (-> ss2 :content first asset?)
      (-> ss1 :content first :rezzed)
      (-> ss2 :content first :rezzed)
      (-> ss1 :content first :hosted empty?)
      (-> ss2 :content first :hosted empty?))))

(defn board-view-corp [ctx player-side identity deck deck-count hand hand-count discard servers run]
  (let [run-target (target-server run)
        side-class (if (= player-side :runner) "opponent" "me")
        hand-count-number (if (nil? hand-count) (count hand) hand-count)
        stacked-cards (get-in ctx [:options :stacked-cards] false)]
    [:div.outer-corp-board {:class [side-class
                                    (when (get-in ctx [:options :sides-overlap]) "overlap")]}
     [:div.corp-board {:class side-class}
      (doall
        (for [server (reverse (get-remotes servers))
              :let [[server-name content] server
                    num (remote->num server-name)
                    similar-servers (filter #(compare-servers-for-stacking server %) (get-remotes servers))
                    all-servers (conj similar-servers server)]
              :when (or (empty? similar-servers)            ; it is a normal server-view
                      (not stacked-cards) ; we're not in stacked mode
                      ; otherwise only show one view for the stacked remote
                      (< num (remote->num (first (first similar-servers)))))]
          (if (or (empty? similar-servers)
                (not stacked-cards))
            ^{:key num}
            [server-view ctx {:key num
                              :server content
                              :run (when (= server-name run-target) run)}
             {:opts {:name (remote->str-name (first server))}}]
            ^{:key num}
            [stacked-view ctx {:key num
                               :server content
                               :similar-servers similar-servers
                               :run (when
                                      (some #(= run-target (first %)) all-servers)
                                      run)}
             {:opts {:name (remote->str-name server-name)}}])))
      ^{:key "hq"}
      [server-view ctx {:key "hq"
                        :server (:hq servers)
                        :central-view [identity-view ctx :corp identity hand-count-number]
                        :run (when (= :hq run-target) run)}]
      ^{:key "rd"}
      [server-view ctx {:key "rd"
                        :server (:rd servers)
                        :central-view [deck-view ctx :corp player-side identity deck deck-count]
                        :run (when (= :rd run-target) run)}]
      ^{:key "archives"}
      [server-view ctx {:key "archives"
                        :server (:archives servers)
                        :central-view [discard-view-corp ctx player-side identity discard]
                        :run (when (= :archives run-target) run)}]]]))

(defn- ghost-card
  "recursively ghosts a card and all hosted cards"
  [card]
  (let [hosted (map ghost-card (:hosted card))]
    (assoc card :ghost true :hosted hosted)))

(defn- find-hosted-programs
  "finds all programs hosted on ice, and makes them have the 'ghost' key"
  [servers]
  (let [servers (concat [(:archives servers) (:rd servers) (:hq servers)] (map second (get-remotes servers)))
        ices (mapcat :ices servers)
        hosted (mapcat :hosted ices)
        hosted-programs (filter program? hosted)]
    (map ghost-card hosted-programs)))

(defn board-view-runner [ctx player-side identity deck deck-count hand hand-count discard rig run servers]
  (let [is-me (= player-side :runner)
        hand-count-number (if (nil? hand-count) (count hand) hand-count)
        centrals [:div.runner-centrals
                  [discard-view-runner ctx player-side discard]
                  [deck-view ctx :runner player-side identity deck deck-count]
                  [identity-view ctx :runner identity hand-count-number]]
        runner-f (if (and (not is-me)
                          (= "irl" (get-in ctx [:options :runner-board-order])))
                   reverse
                   seq)]
    [:div.runner-board {:class [(if is-me "me" "opponent")
                                (when (get-in ctx [:options :sides-overlap]) "overlap")]}
     (when-not is-me centrals)
     (let [hosted-programs (when (get-in ctx [:options :ghost-trojans])
                             (find-hosted-programs servers))]
       (doall
         (for [zone (runner-f [:program :hardware :resource :facedown])]
           ^{:key zone}
           [:div
            (if (get-in ctx [:options :stacked-cards] false)
                                        ; stacked mode
              (let [cards (get rig zone)
                    cards (if (= zone :program)
                            (concat cards hosted-programs)
                            cards)
                    distinct-cards (vals (group-by get-title cards))]
                (show-distinct-cards ctx distinct-cards))
                                        ; not in stacked mode
              (doall (for [c (if (= zone :program)
                               (concat (get rig zone) hosted-programs)
                               (get rig zone))]
                       ^{:key (:cid c)}
                       [:div.card-wrapper {:class (when (playable? c) "playable")}
                        [card-view ctx c]])))])))
       (when is-me centrals)]))
