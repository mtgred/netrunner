(ns views.pending-game
  "A lobby before its game starts, and the deck selection. room is the viewer's lobby: :user,
  :current-game, :decks and :options, which has :default-decks. ctx's :on handles :start, :leave,
  :swap, (:swap-side side), :select-deck-open, (:select-deck deck), :chat-list, :chat-input and
  :chat-send. A button whose handler is nil shows disabled."
  (:require
   [jinteki.i18n :refer [tr tr-element tr-element-with-embedded-content tr-side tr-span]]
   [jinteki.preconstructed :refer [matchup-by-key]]
   [jinteki.utils :refer [constructed-game?]]
   [jinteki.validator :refer [singleton-deck? trusted-deck-status]]
   [views.avatar :refer [avatar]]
   [views.cardbrowser :refer [image-url]]
   [views.deck-status :refer [deck-format-status-span]]
   [views.lobby :refer [cond-button]]
   [views.player-view :refer [player-view]]
   [views.utils :refer [deck-name default-deck? mdy-date precon-decklist-links]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn deck-valid-for-lobby?
  [deck {:keys [format singleton]} side]
  (and (= side (get-in deck [:identity :side]))
       (or (not singleton) (singleton-deck? deck))
       (or (= "casual" format)
           (get-in deck [:status (keyword format) :legal])
           (get-in (trusted-deck-status (assoc deck :format format)) [(keyword format) :legal])
           false)))

(defn- player-side [user players]
  (:side (some #(when (= (-> % :user :_id) (:_id user)) %) players)))

(defn select-deck-modal
  "The decks the user can choose from for the game, newest first, those in its format before."
  [ctx {:keys [user current-game decks] :as room}]
  (let [fmt (:format current-game)
        side (player-side user (:players current-game))
        matches-format? (fn [deck] (= (:format deck) fmt))
        by-date-desc (fn [decks] (reverse (sort-by :date decks)))
        legal-decks (filter #(deck-valid-for-lobby? % current-game side) decks)
        appropriate-decks (concat (by-date-desc (filter matches-format? legal-decks))
                                  (by-date-desc (remove matches-format? legal-decks)))]
    (if (seq appropriate-decks)
      [:div
       [tr-element :h3 [:lobby_select-title "Select your deck"]]
       [:div.deck-collection.lobby-deck-selector
        (doall
          (for [deck appropriate-decks]
            [:div.deckline (merge {:key (:_id deck)} (on ctx :select-deck deck))
             [:img {:src (image-url room (:identity deck))
                    :alt (get-in deck [:identity :title] "")}]
             [:div.float-right [deck-format-status-span deck fmt true]]
             (when (default-deck? (:options room) deck)
               [:span.float-right.deck-default-star {:title (tr [:deck-builder_default "Default deck"])} "★ "])
             [:h4 (:name deck)]
             [:div.float-right
              (mdy-date (:date deck))]
             [:p (get-in deck [:identity :title])]]))]]
      [:div
       [tr-element :h3 [:lobby_no-valid-decks "You do not have any decks that are valid for this format"]]
       [tr-element :h3 [:lobby_no-valid-decks-format (str "This lobby is for the " fmt " format")] {:format fmt}]
       [tr-element :h4 [:lobby_no-valid-decks-help "Please check the validity of your decklists and ensure you are queueing for a game of the appropriate format. If you are a new player and wish to play the learner decks, you need to create or join a game of the System Gateway format." {:format fmt}]]])))

(defn- first-user?
  "Is this user the first user in the game?"
  [players user]
  (= (-> players first :user :_id) (:_id user)))

(defn- start-button [ctx {:keys [user current-game]}]
  (let [players (:players current-game)]
    (when (first-user? players user)
      [cond-button [tr-span [:lobby_start "Start"]]
       (when (or (every? :deck players)
                 (not (constructed-game? current-game))
                 (= "chimera" (:format current-game)))
         (on ctx :start))])))

(defn- leave-button [ctx]
  [:button (on ctx :leave)
   [tr-span [:lobby_leave "Leave"]]])

(defn- swap-sides-button [ctx {:keys [user current-game]}]
  (let [players (:players current-game)]
    (when (first-user? players user)
      (if (< 1 (count players))
        [:button (on ctx :swap)
         [tr-span [:lobby_swap "Swap sides"]]]
        [:div.dropdown
         [:button.dropdown-toggle {:data-toggle "dropdown"}
          [tr-span [:lobby_swap "Swap sides"]]
          [:b.caret]]
         (into
           [:ul.dropdown-menu.blue-shade]
           (for [side ["Any Side" "Corp" "Runner"]]
             (let [is-player-side (= side (-> players first :side))]
               [:a.block-link
                (if is-player-side
                  {:style {:color "grey" :cursor "default"} :disabled true}
                  (on ctx :swap-side side))
                [:li (tr-side side)]])))]))))

(defn- precon-info-box [current-game]
  (when-let [precon (:precon current-game)]
    (let [matchup (matchup-by-key precon)]
      [:div.infobox.blue-shade
       [tr-element :p (:tr-desc matchup)]
       (when-let [links (precon-decklist-links matchup)]
         [:p links])])))

(defn- chimera-info-box [current-game]
  (when (= "chimera" (:format current-game))
    [:div.infobox.blue-shade
     (let [link [:a {:href "https://www.playchimera.net" :target "_blank"} "playchimera.net"]]
       [tr-element-with-embedded-content :p [:lobby_chimera-info [:span "Chimera is a format in which each player plays with randomly generated decklists. Visit " link " for more info on the rules and decisions behind the format."]] {:link link} nil])]))

(defn- singleton-info-box [current-game]
  (when (:singleton current-game)
    [:div.infobox.blue-shade
     [tr-element :p [:lobby_singleton-restriction "This lobby is running in singleton mode. This means decklists will be restricted to only those which do not contain any duplicate cards."]]]))

(defn default-deck-for-lobby
  [{:keys [current-game options decks]} side]
  (let [deck-id (get-in options [:default-decks (keyword side) (keyword (:format current-game))])
        deck (some #(when (= (:_id %) deck-id) %) decks)]
    (when (and deck (deck-valid-for-lobby? deck current-game side))
      deck)))

(defn- player-item [ctx {:keys [user current-game] :as room} player]
  (let [player-id (get-in player [:user :_id])
        this-player (= player-id (:_id user))
        side (:side player)
        can-select? (and (constructed-game? current-game)
                         this-player
                         (not (= side (tr-side "Any Side"))))]
    [:div {:key player-id}
     [player-view player (dissoc current-game :password)]
     (when-let [{:keys [status]} (:deck player)]
       [:span {:class (:status status)}
        [:span.label
         (if this-player
           (deck-name (:deck player) 25)
           [tr-span [:lobby_deck-selected "Deck selected"]])]])
     (when-let [deck (:deck player)]
       [:div.float-right [deck-format-status-span deck (:format current-game "standard") true]])
     (when can-select?
       [:span.fake-link.deck-load (on ctx :select-deck-open)
        [tr-span [:lobby_select-deck "Select Deck"]]])
     (when (and can-select?
                (not (:deck player)))
       (when-let [default (default-deck-for-lobby room side)]
         [:span.fake-link.deck-load (on ctx :select-deck default)
          [tr-span [:lobby_select-default-deck "Select Default Deck"]]]))]))

(defn- options-list [current-game]
  (let [{:keys [allow-spectator api-access password
                save-replay spectatorhands timer replay-id replay-timestamp]} current-game]
    [:<>
     [tr-element :h3 [:lobby_options "Options"]]
     [:ul.options
      (when allow-spectator
        [tr-element :li [:lobby_spectators "Allow spectators"]])
      (when timer
        [tr-element :li [:lobby_timer-set-for (str "Game timer set for " timer " minutes")] {:minutes timer}])
      (when spectatorhands
        [tr-element :li [:lobby_hidden "Make players' hidden information visible to spectators"]])
      (when password
        [tr-element :li [:lobby_password-protected "Password protected"]])
      (when save-replay
        [:<>
         [:li "🟢 "  [tr-span [:lobby_save-replay "Save replay"]]]
         [:div.infobox.blue-shade {:style {:display (if save-replay "block" "none")}}
          [tr-element :p [:lobby_save-replay-details "This will save a replay file of this match with open information (e.g. open cards in hand). The file is available only after the game is finished."]]
          [tr-element :p [:lobby_save-replay-unshared "Only your latest 15 unshared games will be kept, so make sure to either download or share the match afterwards."]]
          [tr-element :p [:lobby_save-replay-beta "BETA Functionality: Be aware that we might need to reset the saved replays, so make sure to download games you want to keep. Also, please keep in mind that we might need to do future changes to the site that might make replays incompatible."]]]])
      (when (and replay-id replay-timestamp)
        [:<>
         [tr-element :li [:lobby_replay-restoration "Replay Restoration"]]
         [:div.infobox.blue-shade
          {:style {:display (if (empty? replay-id) "none" "block")}}
          [tr-element :p [:lobby_replay_restoration_beta "BETA Functionality: This lobby will attempt to start the game at the selected game state in the replay."]]
          [tr-element :p [:lobby_replay_restoration_explanation "This feature is not able to fully restore game states. Expect certain functionality to be broken and needing manual fixing. Especially certain trigger contexts (e.g. whether the Runner has made a run last turn, whether a card has been trashed, ...) will be missing."]]
          [tr-element :p [:lobby_replay_restoration_deck_selection "You will need to select the exact decks that have been used in the replay."]]]])
      (when api-access
        [tr-element :li [:lobby_api-access "Allow API access to game information"]])]]))

(defn- spectator-list [current-game]
  (let [{:keys [allow-spectator spectators]} current-game]
    (when allow-spectator
      [:div.spectators
       [tr-element :h3 [:lobby_spectator-count "Spectators"] {:cnt (count spectators)}]
       (for [spectator spectators
             :let [_id (get-in spectator [:user :_id])]]
         ^{:key _id}
         [player-view spectator])])))

(defn lobby-chat [ctx messages]
  [:div.chat-box
   [tr-element :h3 [:lobby_chat "Chat"]]
   (into [:div.message-list (on ctx :chat-list)]
         (map
           (fn [{:keys [user text timestamp]}]
             (if (= user "__system__")
               [:div.system {:key timestamp} text]
               [:div.message {:key timestamp}
                [avatar user {:opts {:size 38}}]
                [:div.content
                 [:div.username (:username user)]
                 [:div text]]]))
           messages))
   [:div
    [:form.msg-box (on ctx :chat-send)
     [:input (merge {:placeholder (tr [:chat_placeholder "Say something..."])
                     :data-i18n-key :chat_placeholder
                     :type "text"}
                    (on ctx :chat-input))]
     [tr-element :button [:chat_send "Send"]]]]])

(defn pending-game [ctx {:keys [current-game] :as room}]
  (let [players (:players current-game)]
    [:div
     [:div.button-bar
      [start-button ctx room]
      [leave-button ctx]
      [swap-sides-button ctx room]]
     [:div.content
      [:h2 (:title current-game)]
      [precon-info-box current-game]
      [singleton-info-box current-game]
      [chimera-info-box current-game]
      (when-not (or (every? :deck players)
                    (not (constructed-game? current-game)))
        [tr-element :div.flash-message [:lobby_waiting "Waiting players deck selection"]])
      [:<>
       [tr-element :h3 [:lobby_players "Players"]]
       (into
         [:div.players]
         (map (fn [player] [player-item ctx room player])
              players))]
      [options-list current-game]
      [spectator-list current-game]
      [lobby-chat ctx (:messages current-game)]]]))
