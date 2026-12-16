(ns views.new-game
  "The new game form. form has the game's options as the viewer set them, and :flash-message.
  ctx's :on handles :create, :cancel, and (:field k kind) for each input, kind :text, :number,
  :checkbox or :select, or (:field k :radio value) for a radio button. The view renders the values."
  (:require
   [jinteki.i18n :refer [tr tr-element tr-format tr-side tr-span]]
   [jinteki.preconstructed :refer [all-matchups matchup-by-key]]
   [jinteki.utils :refer [descriptions slug->format]]
   [views.utils :refer [precon-decklist-links]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(def new-game-keys
  [:allow-spectator
   :api-access
   :description
   :format
   :password
   :room
   :save-replay
   :side
   :singleton
   :spectatorhands
   :precon
   :gateway-type
   :open-decklists
   :replay-id
   :replay-timestamp
   :timer
   :title])

(defn new-game-defaults
  "The form a user starts with in room, from their options."
  [{:keys [username options]} room]
  (let [casual? (= "casual" room)
        protected? (and casual? (:default-password-protect-casual options))]
    {:flash-message ""
     :format (or (:default-format options) "standard")
     :room room
     :side "Any Side"
     :gateway-type "Beginner"
     :precon "worlds-2012-a"
     :description (when casual? (:default-game-description options))
     :title (str username "'s game")
     :allow-spectator true
     :api-access false
     :password (when protected? (:default-password options ""))
     :protected protected?
     :save-replay (if casual? (:default-save-replay options) true)
     :singleton false
     :spectatorhands false
     :open-decklists false
     :timed false
     :timer nil}))

(defn form-error
  "The message for a form that can't be sent, if any."
  [{:keys [title protected password]}]
  (cond
    (empty? title) (tr [:lobby_title-error "Please fill a game title."])
    (and protected (empty? password)) (tr [:lobby_password-error "Please fill a password."])))

(defn- button-bar [ctx block-game-creation?]
  [:div.button-bar
   (let [text [tr-span [:lobby_create "Create"]]]
     (if block-game-creation?
       [:button.disabled {:key text :title (tr [:lobby_creation-paused "Game creation is currently paused for maintenance."])} text]
       [:button (merge {:key text} (on ctx :create)) text]))
   [:button (merge {:type "button"} (on ctx :cancel))
    [tr-span [:lobby_cancel "Cancel"]]]])

(defn- checkbox [ctx form k & {:as attrs}]
  [:input (merge {:type "checkbox" :checked (boolean (k form))} attrs (on ctx :field k :checkbox))])

(defn- title-section [ctx form]
  [:section
   [tr-element :h3 [:lobby_title "Title"]]
   [:input.game-title
    (merge {:value (:title form)
            :data-i18n-key :lobby_title
            :placeholder (tr [:lobby_title "Title"])
            :maxLength "100"}
           (on ctx :field :title :text))]])

(defn- side-section [ctx form]
  [:section
   [tr-element :h3 [:lobby_side "Side"]]
   (doall
     (for [option ["Any Side" "Corp" "Runner"]]
       ^{:key option}
       [:p
        [:label [:input (merge {:type "radio"
                                :name "side"
                                :value option
                                :checked (= (:side form) option)}
                               (on ctx :field :side :radio option))]
         (tr-side option)]]))])

(defn- gateway-constructed-choice [ctx form]
  [:div
   {:style {:display (if (= (:format form) "system-gateway") "block" "none")}}
   (for [[value k] [["Beginner" :lobby_gateway-format-beginner]
                    ["Intermediate" :lobby_gateway-format-intermediate]
                    ["Constructed" :lobby_gateway-format-constructed]]]
     ^{:key value}
     [:span [:label [:input (merge {:type "radio"
                                    :name "gateway-type"
                                    :value value
                                    :checked (= (:gateway-type form) value)}
                                   (on ctx :field :gateway-type :radio value))]
             [tr-span [k]]
             "    "]])])

(defn- precon-choice [ctx form]
  [:div
   {:style {:display (if (= (:format form) "preconstructed") "block" "none")}}
   (let [matchup (matchup-by-key (keyword (:precon form)))]
     [:span "Decks:     " (or (precon-decklist-links matchup)
                              (tr (:tr-underline matchup)))])
   [:div
    [:label "Match:    "]
    [:select.precon
     (merge {:value (or (:precon form) "worlds-2012-a")}
            (on ctx :field :precon :select))
     (doall
       (for [matchup (sort all-matchups)]
         ^{:key (name matchup)}
         [:option {:value (name matchup)} (tr (:tr-inner (matchup-by-key matchup)))]))]]])

(defn- format-section [ctx form]
  [:section
   [tr-element :h3 [:lobby_default-game-format "Default game format"]]
   [:select.format
    (merge {:value (or (:format form) "standard")}
           (on ctx :field :format :select))
    (doall
      (for [[k v] slug->format]
        ^{:key k}
        [:option {:value k} (tr-format v)]))]
   [:label
    [checkbox ctx form :singleton]
    [tr-span [:lobby_singleton "Singleton"]]]
   [gateway-constructed-choice ctx form]
   [precon-choice ctx form]
   [:div.infobox.blue-shade
    {:style {:display (if (= (:format form) "quick-draft") "block" "none")}}
    [:p (tr [:lobby_quick-draft "Quickly draft a deck to play against your opponent, using a smaller deck size and lower than normal agenda-point total."])]]
   [:div.infobox.blue-shade
    {:style {:display (if (:singleton form) "block" "none")}}
    [tr-element :p [:lobby_singleton-details "This will restrict decklists to only those which do not contain any duplicate cards. It is recommended you use the listed singleton-based identities."]]
    [tr-element :p [:lobby_singleton-example "1) Nova Initiumia: Catalyst & Impetus 2) Ampere: Cybernetics For Anyone"]]]])

(defn- description-section [ctx form]
  [:section
   [tr-element :h4 [:lobby_game-description "Game Description"]]
   [:select.description
    (merge {:value (or (:description form) :new-game_default)}
           (on ctx :field :description :select))
    (doall (for [[k v] descriptions]
             ^{:key k}
             [:option {:value k
                       :data-i18n-key k}
              (tr [k v])]))]])

(defn- toggle-hidden-info [ctx form]
  [:<>
   [:p
    [:label
     [checkbox ctx form :spectatorhands :disabled (not (:allow-spectator form))]
     [tr-span [:lobby_hidden "Make players' hidden information visible to spectators"]]]]
   [:div.infobox.blue-shade
    {:style {:display (if (:spectatorhands form) "block" "none")}}
    [tr-element :p [:lobby_hidden-details "This will reveal both players' hidden information to ALL spectators of your game, including hand and face-down cards."]]
    [tr-element :p [:lobby_hidden-password "We recommend using a password to prevent strangers from spoiling the game."]]]])

(defn- password-input [ctx form]
  [:<>
   [:p
    [:label
     [checkbox ctx form :protected]
     [tr-span [:lobby_password-protected "Password protected"]]]]
   (when (:protected form)
     [:p
      [:input.game-title (merge {:value (:password form)
                                 :data-i18n-key :lobby_password
                                 :placeholder (tr [:lobby_password "Password"])
                                 :maxLength "30"}
                                (on ctx :field :password :text))]])])

(defn- add-timer [ctx form]
  [:<>
   (when-not (= "casual" (:room form))
     [:p
      [:label
       [checkbox ctx form :timed]
       [tr-span [:lobby_timed-game "Start with timer"]]]])
   (when (:timed form)
     [:p
      [:input.game-title (merge {:type "number"
                                 :value (:timer form)
                                 :data-i18n-key :lobby_timer-length
                                 :placeholder (tr [:lobby_timer-length "Timer length (minutes)"])}
                                (on ctx :field :timer :number))]])
   [:div.infobox.blue-shade
    {:style {:display (if (:timed form) "block" "none")}}
    [tr-element :p [:lobby_timed-game-details "Timer is only for convenience: the game will not stop when timer runs out."]]]])

(defn- save-replay [ctx form]
  [:<>
   [:p
    [:label
     [checkbox ctx form :save-replay]
     "🟢 " [tr-span [:lobby_save-replay "Save replay"]]]]
   [:div.infobox.blue-shade
    {:style {:display (if (:save-replay form) "block" "none")}}
    [tr-element :p [:lobby_save-replay-details "This will save a replay file of this match with open information (e.g. open cards in hand). The file is available only after the game is finished."]]
    [tr-element :p [:lobby_save-replay-unshared "Only your latest 15 unshared games will be kept, so make sure to either download or share the match afterwards."]]
    [tr-element :p [:lobby_save-replay-beta "BETA Functionality: Be aware that we might need to reset the saved replays, so make sure to download games you want to keep. Also, please keep in mind that we might need to do future changes to the site that might make replays incompatible."]]]])

(defn- api-access [ctx form has-keys]
  [:<>
   [:p
    [:label
     [checkbox ctx form :api-access :disabled (not has-keys)]
     [tr-span [:lobby_api-access "Allow API access to game information"]]
     (when (not has-keys)
       [:<> " " [tr-span [:lobby_api-requires-key "(Requires an API Key in Settings)"]]])]]
   [:div.infobox.blue-shade
    {:style {:display (if (:api-access form) "block" "none")}}
    [tr-element :p [:lobby_api-access-details "This allows access to information about your game to 3rd party extensions. Requires an API Key to be created in Settings."]]]])

(defn- options-section [ctx form has-keys]
  [:section
   [tr-element :h3 [:lobby_options "Options"]]
   [:p
    [:label
     [checkbox ctx form :allow-spectator]
     [tr-span [:lobby_spectators "Allow spectators"]]]]
   [toggle-hidden-info ctx form]
   [:label
    [checkbox ctx form :open-decklists]
    [tr-span [:lobby_open-decklists "Open Decklists"]]]
   [password-input ctx form]
   [add-timer ctx form]
   [save-replay ctx form]
   [api-access ctx form has-keys]])

(defn new-game-form
  "has-keys is whether the user has an API key."
  [ctx form block-game-creation? has-keys]
  [:div
   [button-bar ctx block-game-creation?]
   (when-let [message (:flash-message form)]
     [:p.flash-message message])
   (when block-game-creation?
     [:div.infobox.blue-shade
      [:p
       {:style {:margin "10px 5px 10px 0px"}}
       (tr [:lobby_creation-paused "Game creation is currently paused for maintenance."])]])
   [:div.content
    [title-section ctx form]
    [side-section ctx form]
    [format-section ctx form]
    [description-section ctx form]
    [options-section ctx form has-keys]]])
