(ns views.gameboard.stats
  "A player's stats panel. ctx is the board's, see views.gameboard.card and views.gameboard.zones,
  plus :stats-tab, :stats (the default) or :options, the tab of the viewer's own panel. :on also
  handles :stat-change key delta, :stats-tab tab and :gameplay-option key."
  (:require
   [clojure.string :refer [capitalize lower-case]]
   [jinteki.i18n :refer [tr-element tr-pronouns tr-span]]
   [views.avatar :refer [avatar]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn stat-controls
  "Create an overlay to increase/decrease a player attribute (e.g. credits)."
  ([ctx key content] (stat-controls ctx key 1 -1 content))
  ([ctx key increment decrement content]
   (if (:not-spectator? ctx)
     [:div.stat-controls
      content
      [:div.controls
       [:button.small (merge (on ctx :stat-change key decrement) {:type "button"}) "-"]
       [:button.small (merge (on ctx :stat-change key increment) {:type "button"}) "+"]]]
     content)))

(defn- stat-controls-for-side
  [ctx side]
  (if (= (:side ctx) side)
    (partial stat-controls ctx)
    (fn [key content] content)))

(defn- name-area
  [user]
  [:div.name-area [avatar user {:opts {:size 32}}]
   [:div.name-box
    [:div.username (:username user)]
    (if-let [pronouns (get-in user [:options :pronouns])]
      (let [pro-str (if (= "blank" pronouns) "" (tr-pronouns pronouns))]
        [:div.pronouns (lower-case pro-str)]))]])

(defn- display-memory
  ([ctx memory] (display-memory ctx memory false))
  ([ctx memory icon?]
   (let [ctrl (stat-controls-for-side ctx :runner)
         {:keys [available used]} memory
         unused (- available used)
         label (if icon? [:<> unused "/" available " " [:span.anr-icon.mu]]
                   [tr-span [:game_mu-count] {:unused unused :available available}])]
     (ctrl :memory [:div label (when (neg? unused) [:div.warning "!"])]))))

(defn- display-special-memory
  ([memory] (display-special-memory memory false))
  ([memory icon?]
   (when-let [only-for (->> (:only-for memory)
                            (filter #(pos? (:available (second %))))
                            (into {})
                            not-empty)]
     [:<>
      (doall
       (for [[mu-type {:keys [available used]}] only-for
             :let [unused (max 0 (- available used))
                   mu-type-name (capitalize (name mu-type))]]
         ^{:key mu-type-name}
         [:div (if icon? [:<> unused "/" available " " mu-type-name " " [:span.anr-icon.mu]]
                   [tr-span [:game_special-mu-count]
                    {:unused unused
                     :available available
                     :mu-type mu-type-name}])]))])))

(defn- runner-stats-area [ctx runner]
  (let [ctrl (stat-controls-for-side ctx :runner)
        {:keys [click credit run-credit bad-pub-credit memory link tag brain-damage]} runner
        base-credit (- credit run-credit)
        plus-run-credit (when (or (pos? run-credit) (pos? bad-pub-credit))
                          (str "+" (+ bad-pub-credit run-credit)))
        icons? (get-in ctx [:options :player-stats-icons] true)]
    [:div.stats-area
     (if icons?
       [:<>
        [:div.icon-grid
         (ctrl :click [:div click " " [:span.anr-icon.click]])
         (ctrl :credit [:div base-credit plus-run-credit " " [:span.anr-icon.credit]])
         [display-memory ctx memory true]
         (ctrl :link [:div link " " [:span.anr-icon.link]])]
        [display-special-memory memory true]]
       [:<>
        (ctrl :click [:div [tr-span [:game_click-count] {:click click}]])
        (ctrl :credit [:div (if (pos? run-credit)
                              [tr-span [:game_credit-count-with-run-credits]
                               {:credit credit
                                :run-credit run-credit}]
                              [tr-span [:game_credit-count] {:credit credit}])])
        [display-memory ctx memory]
        [display-special-memory memory]
        (ctrl :link [:div (str link " " [tr-span [:game_link-strength "Link Strength"]])])])
     (let [{:keys [base total is-tagged]} tag
           additional (- total base)
           show-tagged (or is-tagged (pos? total))]
       (ctrl :tag [:div (if (pos? additional)
                          [tr-span [:game_tag-count-additional]
                           {:base base
                            :additional additional
                            :total total}]
                          [tr-span [:game_tag-count] {:base base}])
                   (when show-tagged [:div.warning "!"])]))
     (ctrl
      :brain-damage
      [tr-element :div [:game_brain-damage "Core Damage"] {:dmg brain-damage}])]))

(defn- corp-stats-area [ctx corp]
  (let [ctrl (stat-controls-for-side ctx :corp)
        {:keys [click credit bad-publicity]} corp
        icons? (get-in ctx [:options :player-stats-icons] true)]
    [:div.stats-area
     (if icons?
       [:div.icon-grid
        (ctrl :click [:div click " " [:span.anr-icon.click]])
        (ctrl :credit [:div credit " " [:span.anr-icon.credit]])]
       [:<>
        (ctrl :click [tr-element :div [:game_click-count] {:click click}])
        (ctrl :credit [tr-element :div [:game_credit-count] {:credit credit}])])
     (let [{:keys [base additional]} bad-publicity]
       (ctrl :bad-publicity [:div (if-not (pos? additional)
                                    [tr-span [:game_bad-pub-count] {:base base}]
                                    [tr-span [:game_bad-pub-count-additional]
                                     {:base base
                                      :additional additional}])]))]))

(defn- stats-area [ctx player]
  (case (get-in player [:identity :side])
    "Runner" [runner-stats-area ctx player]
    "Corp" [corp-stats-area ctx player]))

(defn- really-my-side?
  [{:keys [side not-spectator?]} player-side]
  (and
    (= side (keyword (lower-case player-side)))
    not-spectator?))

(defn- tabs [ctx]
  [:div.panel-bot.selector.options-tabs
   [:div.tab
    [:a (merge {:key :stats} (on ctx :stats-tab :stats))
     [:label "Stats"]]]
   [:div.tab.right
    [:a (merge {:key :options} (on ctx :stats-tab :options))
     [:label "Gameplay Options"]]]])

(defn- render-player-panel
  [ctx player]
  [:<>
   (name-area (:user player))
   ;; note: react doesn't like defmulti much, and caches the first hit
   ;; when it redoes stats - so it needs a key to re-render if sides
   ;; change (ie playing a corp game after playing a runner game) - nbk
   ^{:key (get-in player [:identity :side])} [stats-area ctx player]])

(defn- gameplay-boolean
  [ctx player target-side key tr-key tr-text]
  (let [val (get-in player [:properties key] false)]
    (when (or (not target-side)
              (= target-side (:side ctx)))
      [:div [:label [:input (merge {:type "checkbox"
                                    :key key
                                    :checked val}
                                   (on ctx :gameplay-option key))]
             [tr-span [tr-key tr-text]]]])))

(defn- in-game-options
  [ctx player]
  [:div.in-game-options
   [tr-element :h4 [:gameplay-options_gameplay-options "General Gameplay Options"]]
   [gameplay-boolean ctx player nil :trash-like-cards :game_trash-like-cards "Offer to trash like cards"]
   [gameplay-boolean ctx player :corp :auto-purge :game_auto-purge-smart "CVS/Mavirus Auto-purge"]

   ;; Corp Side: auto-purge with mavirus/cvs
   [tr-element :h4 [:gameplay-options_timing-windows "Timing Windows"]]

   ;; corp perspective window forcing
   [gameplay-boolean ctx player :corp :force-phase-12-self :game_force-phase-12-self-corp "Corp pre-draw PAW"]
   [gameplay-boolean ctx player :corp :force-phase-12-opponent :game_force-phase-12-opponent-corp "Runner turn-begins PAW"]
   [gameplay-boolean ctx player :corp :force-post-discard-self :game_force-post-discard-self-corp "Corp post-discard PAW"]
   [gameplay-boolean ctx player :corp :force-post-discard-opponent :game_force-post-discard-opponent-corp "Runner post-discard PAW"]

   ;; runner perspective window forcing
   [gameplay-boolean ctx player :runner :force-phase-12-self :game_force-phase-12-self-runner "Runner turn-begins PAW"]
   [gameplay-boolean ctx player :runner :force-phase-12-opponent :game_force-phase-12-opponent-runner "Corp pre-draw PAW"]
   [gameplay-boolean ctx player :runner :force-post-discard-self :game_force-post-discard-self-runner "Runner post-discard PAW"]
   [gameplay-boolean ctx player :runner :force-post-discard-opponent :game_force-post-discard-opponent-runner "Corp post-discard PAW"]])

(defn stats-view
  [ctx player]
  (let [tab (:stats-tab ctx :stats)
        show-tabs? (really-my-side? ctx (get-in player [:identity :side]))]
    [:div.panel.blue-shade.stats {:class (when (:active player) "active-player")}
     (if-not show-tabs?
       [render-player-panel ctx player]

       [:<> (case tab
              :stats [render-player-panel ctx player]
              :options [in-game-options ctx player])
        [tabs ctx]])]))
