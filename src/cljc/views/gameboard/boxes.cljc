(ns views.gameboard.boxes
  "The start, decklists and end of game boxes over the board. ctx is the board's, see
  views.gameboard.card, plus :start-shown, :op-quote? (the start box shows the opponent's quote),
  :mulliganed, :flip-start-cards?, :display-decklists and :win-shown. :on also handles
  :start-ident op?, :start-card-flip i, :start-choice eid uuid mulligan?, :close-start-box,
  :decklist-card, :say message and :close-win-box."
  (:require
   [clojure.string :refer [capitalize]]
   [game.core.card :refer [get-title]]
   [jinteki.i18n :refer [tr-element tr-side tr-span]]
   [jinteki.preconstructed :refer [matchup-by-key]]
   [jinteki.utils :refer [other-side]]
   [views.end-of-game-stats :refer [build-game-stats]]
   [views.gameboard.card :refer [card-side facedown-card-url image-url]]
   [views.utils :refer [map-longest precon-decklist-links render-message]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn win-box [ctx gs]
  (when (and (:winner gs)
             (not (:win-shown ctx)))
    (let [winner (or (:winner gs) "-")
          winning-user (or (:winning-user gs) "-")
          turn (:turn gs)
          reason (capitalize (:reason gs))
          time (get-in gs [:stats :time :elapsed])
          args {:winner winning-user
                :side (name winner)
                :reason reason
                :turn turn}]
      [:div.win.centered.blue-shade
       [:div
        (case reason
          "Decked" [tr-span [:game_win-decked] args]
          "Flatline" [tr-span [:game_win-flatlined] args]
          "Concede" [tr-span [:game_win-conceded] args]
          "Claim" [tr-span [:game_win-claimed] args]
          "Agenda" [tr-span [:game_win-points] args]
          #_:else [tr-span [:game_win-other] args])]
       [tr-element :div [:game_time-taken] {:time time}]
       [:br]
       [build-game-stats (get-in gs [:stats :corp]) (get-in gs [:stats :runner])]
       (when (not= :spectator (:side gs))
         [:<>
          [:br]
          [:div {:class "end-of-game-buttons"}
           (when (= :corp (:side gs))
             [:button#rez-all (on ctx :say "/rez-all")
              [tr-span [:game_rez-all "Rez All"]]])
           [:button#reveal-hand (on ctx :say "/show-hand")
            [tr-span [:game_reveal-my-hand "Reveal My Hand"]]]]])
       [:button.win-right (merge (on ctx :close-win-box) {:type "button"}) "✘"]])))

(defn- in-game-decklists [ctx corp-list runner-list]
  (let [lists (map-longest list nil corp-list runner-list)
        is-divider? (fn [c] (= "divider" (second c)))
        card-qty (fn [c] (if (is-divider? c) "" (second c)))
        card-name (fn [c]
                    (if (is-divider? c)
                      [:div {:text-align "left"}
                       [:strong (render-message (:card-patterns ctx) (first c))]]
                      [:div (merge {:text-align "left"} (on ctx :decklist-card))
                       (render-message (:card-patterns ctx) (first c))]))]
    [:div
     [:table.decklists.table
      [:tbody
       [:tr.win.th
        [:td.win.th [tr-side "Corp"]] [:td.win.th]
        [:td.win.th [tr-side "Runner"]] [:td.win.th]]
       (doall (map-indexed
                (fn [i [corp runner]]
                  [:tr {:key i}
                   [:td (card-qty corp)] [:td (card-name corp)]
                   [:td (card-qty runner)] [:td (card-name runner)]])
                lists))]]]))

(defn decks-box
  "The open decklists. precon is the game's precon matchup key, if any."
  [ctx gs precon]
  (when (and (:display-decklists ctx)
             (:decklists gs))
    (let [corp-list (or (get-in gs [:decklists :corp]) {:- 1})
          runner-list (or (get-in gs [:decklists :runner]) {:- 1})]
      [:div.decklists.blue-shade
       [:br]
       (when-let [links (when precon (precon-decklist-links (matchup-by-key precon)))]
         [:p links])
       [in-game-decklists ctx corp-list runner-list]])))

(defn- start-button [ctx text enabled? & on-args]
  (if enabled?
    [:button (apply on ctx on-args) text]
    [:button.disabled text]))

(defn start-box [ctx gs me-side]
  (let [side (:side gs)
        {my-ident :identity my-user :user my-hand :hand prompt-state :prompt-state my-keep :keep me-quote :quote}
        (get gs me-side)
        {op-ident :identity op-user :user op-keep :keep op-quote :quote} (get gs (other-side me-side))]
    (when (and (not (:start-shown ctx))
               (:username op-user)
               (pos? (count my-hand)))
      (let [squeeze (< 5 (count my-hand))
            mulligan-prompt? (= :mulligan (:prompt-type prompt-state))
            eid (get-in gs [side :prompt-state :eid])
            uuid (fn [value] (:uuid (first (filter #(= value (:value %)) (:choices prompt-state)))))]
        [:div.win.centered.blue-shade.start-game
         [:div.box
          [:div.start-game.ident.column
           {:class (case my-keep :mulligan "mulligan-me" :keep "keep-me" "")}
           (when-let [url (image-url ctx my-ident)]
             [:img (merge {:src url :alt (get-title my-ident) :class (when-not (:op-quote? ctx) "selected")}
                          (on ctx :start-ident false))])]
          [:div.column.contestants
           [:div (:username my-user)]
           [:div.vs "VS"]
           [:div (:username op-user)]
           [:div.intro-blurb
            (if (:op-quote? ctx)
              (str "\"" op-quote "\"")
              (str "\"" me-quote "\""))]]
          [:div.start-game.ident.column
           {:class (case op-keep :mulligan "mulligan-op" :keep "keep-op" "")}
           (when-let [url (image-url ctx op-ident)]
             [:img (merge {:src url :alt (get-title op-ident) :class (when (:op-quote? ctx) "selected")}
                          (on ctx :start-ident true))])]]
         (when (not= :spectator side)
           [:div.start-hand
            [:div {:class (when squeeze "squeeze")}
             (doall (map-indexed
                      (fn [i {:keys [title] :as card}]
                        [:div.start-card-frame {:style (when squeeze
                                                         {:left (* (/ 610 (dec (count my-hand))) i)
                                                          :position "absolute"})
                                                :id (str "startcard" i)
                                                :key (str (:cid card) "-" i "-" (:mulliganed ctx))
                                                :class (when (:flip-start-cards? ctx) "flip")}
                         [:div.flipper
                          [:div.card-back
                           [:img.start-card {:src (facedown-card-url ctx (card-side my-ident))}]]
                          [:div.card-front
                           (when-let [url (image-url ctx card)]
                             [:div (on ctx :card-zoom card)
                              [:img.start-card (merge {:src url :alt title} (on ctx :card-img))]])]]
                         (on ctx :start-card-flip i)])
                      my-hand))]])
         [:div.mulligan
          (if (or (= :spectator side)
                  (and my-keep op-keep))
            (start-button ctx [tr-span (if (= :spectator side)
                                         [:game_close "Close"]
                                         [:game_start "Start Game"])]
                          true :close-start-box)
            [:<>
             (start-button ctx [tr-span [:game_keep "Keep"]]
                           mulligan-prompt? :start-choice eid (uuid "Keep") false)
             (start-button ctx [tr-span [:game_mulligan "Mulligan"]]
                           mulligan-prompt? :start-choice eid (uuid "Mulligan") true)])]
         [:br]
         [:button.win-right (merge (on ctx :close-start-box) {:type "button"}) "✘"]]))))
