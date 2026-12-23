(ns views.lobby
  "The lobby's game list. ctx's :on handles :filter, :format-toggle, :format-label, :room, :new-game, :reload,
  :load-replay, :game-row, :watch, :join, :rejoin, :game-title, :mod-action, :password-input, :password-submit,
  :password-cancel, and in the replay form :start-replay, :cancel-replay and :replay-file. :menu is the parent of a
  dropdown, which has the class open while the dropdown is. A button whose handler is nil shows disabled.
  lobby is the viewer's lobby: :user, :games, :room, :visible-formats, :current-game, :editing and
  :mod-menus, the gameids whose mod menu is open."
  (:require
   [cljc.java-time.duration :as duration]
   [cljc.java-time.instant :as inst]
   [cljc.java-time.temporal.chrono-unit :as chrono]
   [clojure.string :as str]
   [jinteki.i18n :refer [tr tr-element tr-format tr-room-type tr-span]]
   [jinteki.preconstructed :refer [matchup-by-key]]
   [jinteki.utils :refer [slug->format superuser? to?]]
   [views.player-view :refer [player-view]]
   [views.utils :refer [on]]))

(defn cond-button
  "A button with attrs, or a disabled one without them when attrs is nil."
  [text attrs]
  (if attrs
    [:button (merge {:key text} attrs) text]
    [:button.disabled {:key text} text]))

(defn filter-games
  [user games visible-formats]
  (if (= "tournament" (:room (first games)))
    games
    (let [is-visible #(or (contains? (get % :players) (:username user))
                          (contains? visible-formats (get % :format)))]
      (filter is-visible games))))

(defn can-watch? [user game current-game editing]
  (or (superuser? user)
      (and (:allow-spectator game)
           (not (or current-game editing)))))

(defn- watch-button
  [ctx user game current-game editing]
  (when (can-watch? user game current-game editing)
    (if-not (:spectatorhands game)
      [:button (on ctx :watch game nil)
       [tr-span [:lobby_watch "Watch"]]]
      [:span.split-button (on ctx :menu)
       [:button (on ctx :watch game nil)
        [tr-span [:lobby_watch "Watch"]]]
       [:button.dropdown-toggle {:data-toggle "dropdown"}
        [:b.caret]]
       [:ul.dropdown-menu.blue-shade
        [:a.block-link (on ctx :watch game "Corp")
         [tr-span [:lobby_corp-perspective "Corp Perspective"]]]
        [:a.block-link (on ctx :watch game "Runner")
         [tr-span [:lobby_runner-perspective "Runner Perspective"]]]
        [:a.block-link (on ctx :watch game nil)
         [tr-span [:lobby_both-perspective "Both"]]]]])))

(defn can-join? [user {:keys [room started players]} current-game editing]
  (if (= "tournament" room)
    (some #(= (:username user) (get-in % [:user :username])) players)
    (and (= 1 (count players))
         (not current-game)
         (not editing)
         (not started)
         (not (some #(= (:username user) (get-in % [:user :username])) players)))))

(defn- join-button [ctx user game current-game editing]
  (when (can-join? user game current-game editing)
    (if (and (some #(= "Any Side" (:side %)) (:players game))
             (not (:password game)))
      [:span.split-button (on ctx :menu)
       [:button (on ctx :join game nil)
        [tr-span [:lobby_join "Join"]]]
       [:button.dropdown-toggle {:data-toggle "dropdown"}
        [:b.caret]]
       [:ul.dropdown-menu.blue-shade
        [:a.block-link (on ctx :join game "Corp")
         [tr-span [:lobby_as-corp "As Corp"]]]
        [:a.block-link (on ctx :join game "Runner")
         [tr-span [:lobby_as-runner "As Runner"]]]]]
      [:button (on ctx :join game nil)
       [tr-span [:lobby_join "Join"]]])))

(defn can-rejoin? [user {:keys [started players original-players]} current-game editing]
  (and (= 1 (count players))
       (not current-game)
       (not editing)
       started
       (some #(= (:username user) (get-in % [:user :username])) original-players)))

(defn- rejoin-button [ctx user game current-game editing]
  (when (can-rejoin? user game current-game editing)
    [:button (on ctx :rejoin game)
     [tr-span [:lobby_rejoin "Rejoin"]]]))

(defn- mod-menu-popup [ctx user {room :room :as game}]
  (when (or (superuser? user) (to? user))
    (let [shift (if (= room "competitive")
                  [:div (on ctx :mod-action game :shift)
                   [tr-span [:lobby_shift-to-casual "Shift game to Casual lobby"]]]
                  [:div (on ctx :mod-action game :shift)
                   [tr-span [:lobby_shift-to-casual "shift game to Tournament lobby"]]])]
      [:div.ctrl-menu
       (if (superuser? user)
         [:div.panel.blue-shade.mod-menu
          [:div (on ctx :mod-action game :reset)
           [tr-span [:lobby_reset "Reset Game Name"]]]
          [:div (on ctx :mod-action game :delete)
           (tr [:lobby_delete "Delete Game"])]
          [:div (on ctx :mod-action game :cancel)
           [tr-span [:lobby_cancel "Cancel"]]]
          shift]
         [:div.panel.blue-shade.mod-menu
          shift])])))

(defn- game-title [ctx user game]
  [:h4 (merge (on ctx :game-title game)
              {:class (when (or (superuser? user) (to? user)) "clickable")})
   (when (:save-replay game) "🟢")
   (when (:password game)
     [:<> "[" [tr-span [:lobby_private "PRIVATE"]] "] "])
   (:title game)
   (let [c (count (:spectators game))]
     (when (pos? c)
       [:<> " (" [tr-span [:lobby_spectator-count] {:cnt c}] ")"]))])

(defn- precon-span [precon]
  (when precon
    [:span.format-precon ": " [tr-span (:tr-tag (matchup-by-key precon))]]))

(def descriptions
  {:pending-game_meta-deck "Looking For: Meta Decks"
   :pending-game_casual "Looking For: Casual Games"
   :pending-game_competitive "Looking For: Competitive Games"
   :pending-game_new-player "Looking To: Learn the game"})

(defn- description-span [description]
  (when (and description (not= description "new-game_default"))
    (let [k (keyword (str "pending-game_" (last (str/split (name description) #"_"))))]
      [:span.format-precon-deck-names {:class "game-description"}
       [tr-span [k (k descriptions)]]])))

(defn- precon-under-span [precon description]
  (cond
    precon [:span.format-precon-deck-names [tr-span (:tr-underline (matchup-by-key precon))]]
    description [description-span description]
    :else nil))

(defn- open-decklists-span [precon open-decklists]
  (when (and open-decklists (not precon))
    [:span.open-decklists " " [tr-span [:lobby_open-decklists-b "(open decklists)"]]]))

(defn game-format [{fmt :format singleton? :singleton precon :precon open-decklists :open-decklists
                    description :description}]
  [:div {:class "game-format"}
   [:span.format-label [tr-span [:lobby_format "Format"]] ":  "]
   [:span.format-type (tr-format (slug->format fmt "Unknown"))]
   [precon-span precon]
   (when singleton? [:span.format-singleton " " [tr-span [:lobby_singleton-b "(singleton)"]]])
   [open-decklists-span precon open-decklists]
   [precon-under-span precon description]])

(defn- time-since
  "Minutes since start."
  [start]
  (let [diff (duration/between start (inst/now))
        total-seconds (duration/get diff chrono/seconds)]
    (abs (quot total-seconds 60))))

(defn- game-time [game]
  (when (:started game)
    [:div.game-time [:span.game-time-emoji "⏰"] (str " " (time-since (:date game)) "m")]))

(defn- players-row [{players :players :as game}]
  (into
    [:div]
    (map
      (fn [player]
        ^{:key (:_id player)}
        [player-view player game])
      players)))

(defn game-row [ctx {:keys [user current-game editing mod-menus]} game]
  [:div.gameline (merge {:class (when (= (:gameid game) (:gameid current-game)) "active")}
                        (on ctx :game-row game))
   [watch-button ctx user game current-game editing]
   [join-button ctx user game current-game editing]
   [rejoin-button ctx user game current-game editing]
   [game-title ctx user game]
   (when (contains? mod-menus (:gameid game))
     [mod-menu-popup ctx user game])
   [game-format game]
   [game-time game]
   [players-row game]])

(def open-games-symbol "○")
(def closed-games-symbol "●")

(defn- room-tab
  [ctx {:keys [user games room visible-formats]} tab-room room-name]
  (let [room-games (filter #(= tab-room (:room %)) games)
        closed-count (count (filter :started (filter-games user room-games visible-formats)))
        open-count (- (count room-games) closed-count)]
    [:div.roomtab
     (if (= tab-room room)
       {:class "current"}
       (on ctx :room tab-room))
     [tr-span [(keyword (str "lobby_" room-name)) (str/capitalize room-name)] {:type room-name}]
     (str " (" open-count open-games-symbol " " closed-count closed-games-symbol ")")]))

(defn game-list [ctx {:keys [user games room visible-formats] :as lobby}]
  (let [filtered-games (filter-games user (filter #(= (:room %) room) games) visible-formats)]
    [:<>
     [:div.game-count
      [tr-element :h4 (if (= (count slug->format) (count visible-formats)) [:lobby_game-count] [:lobby_game-count-filtered]) {:cnt (count filtered-games)}]]
     [:div.game-list
      (if (empty? filtered-games)
        [tr-element :h4 [:lobby_no-games "No games"]]
        (doall
          (for [game filtered-games]
            ^{:key (:gameid game)}
            [game-row ctx lobby game])))]]))

(defn- format-toggle [ctx visible-formats slug]
  (let [id (str "filter-" slug)]
    [:div
     [:input.visible-formats (merge {:id id
                                     :type "checkbox"
                                     :checked (contains? visible-formats slug)}
                                    (on ctx :format-toggle slug))]
     [:label (merge {:for id} (on ctx :format-label))
      (-> slug slug->format tr-format)]]))

(defn- can-start? [{:keys [user games room current-game editing]}]
  (and (not (or current-game
                editing
                (= "tournament" room)))
       (->> games
            (mapcat :players)
            (filter #(= (-> % :user :_id) (:_id user)))
            empty?)))

(defn button-bar [ctx {:keys [visible-formats] :as lobby}]
  (let [start? (can-start? lobby)]
    [:div.button-bar
     [:div.rooms
      [:div#filter.dropdown (on ctx :filter)
       [:a.dropdown-toggle {:href "" :data-toggle "dropdown"}
        [tr-span [:lobby_filter "Filter"]]
        [:b.caret]]
       [:div.dropdown-menu.blue-shade
        (doall (for [[k] slug->format]
                 ^{:key k}
                 [format-toggle ctx visible-formats k]))]]
      [room-tab ctx lobby "casual" "casual"]
      [room-tab ctx lobby "competitive" "tournament"]]
     [:div.lobby-buttons
      [cond-button [tr-span [:lobby_new-game "New game"]] (when start? (on ctx :new-game))]
      [:button.reload-button (merge {:type "button"} (on ctx :reload))
       [tr-span [:lobby_reload "Reload list"]]]
      [cond-button [tr-span [:lobby_load-replay "Load replay"]] (when start? (on ctx :load-replay))]]]))

(defn password-prompt
  "Asks for the password of game before action, \"join\", \"watch\" or \"rejoin\". error-msg is
  an i18n key and its fallback."
  [ctx game action error-msg]
  [:div.password-prompt
   [:h3 (str (tr [:lobby_password-for "Password for"])
             " " (:title game))]
   [:p
    [:input.game-title (merge {:placeholder (tr [:lobby_password "Password"])
                               :data-i18n-key :lobby_password
                               :maxLength "30"}
                              (on ctx :password-input))]]
   [:p
    [:button (merge {:type "button"} (on ctx :password-submit))
     (tr-room-type action)]
    [:span.fake-link (on ctx :password-cancel)
     [tr-span [:lobby_cancel "Cancel"]]]]
   (when error-msg
     [tr-element :p.flash-message error-msg])])

(defn start-replay
  "The form that starts a replay from a file. flash? is whether to ask for a valid one."
  [ctx flash?]
  [:div
   [:div.button-bar
    [:button (merge {:type "button"} (on ctx :start-replay))
     [tr-span [:lobby_start-replay "Start replay"]]]
    [:button (merge {:type "button"} (on ctx :cancel-replay))
     [tr-span [:lobby_cancel "Cancel"]]]]
   (when flash?
     [:p.flash-message
      [tr-span [:lobby_replay-invalid-file "Select a valid replay file."]]])
   [:div [:input (merge {:field :file :type :file} (on ctx :replay-file))]]])
