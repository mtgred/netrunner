(ns views.account
  "The account settings. state has :user, :s (the options as edited, with :email, :api-keys,
  :all-art-select, :block-user-input and :flash-message), :alt-info and :all-cards. ctx's :on
  handles (:set keyseq from), with from :checked, :value or :high-res, (:type keyseq) for text,
  (:bespoke grouping), :volume, :update-profile, :change-email, :block-input, :block-add,
  (:unblock username), :set-all-art, :reset-art, (:delete-api-key id) and :create-api-key."
  (:require
   [jinteki.card-backs :as card-backs]
   [jinteki.i18n :refer [tr tr-element tr-format tr-span]]
   [jinteki.settings :as settings]
   [jinteki.sounds :refer [bespoke-sounds]]
   [jinteki.utils :refer [descriptions get-image-path image-or-face slug->format]]
   [views.avatar :refer [avatar]]
   [views.utils :refer [card-colors-class card-colors-custom-style iso-ish-date valid-email?]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn- tr-option
  [tr-vec ref]
  {:name (tr tr-vec) :ref ref :data-i18n-key (first tr-vec)})

(def pronoun-list
  [["Unspecified" "none"]
   ["Any" "any"]
   ["Prefer not to say" "myodb"]
   ["[blank]" "blank"]
   ["They/them" "they"]
   ["She/her" "she"]
   ["She/it" "sheit"]
   ["She/they" "shethey"]
   ["He/him" "he"]
   ["He/it" "heit"]
   ["He/they" "hethey"]
   ["He/She/they" "heshe"]
   ["He/She" "heshe2"]
   ["It" "it"]
   ["Fae/faer" "faefaer"]
   ["Ne/nem" "ne"]
   ["Ve/ver" "ve"]
   ["Ey/em" "ey"]
   ["Ze/hir" "zehir"]
   ["Ze/zir" "zezir"]
   ["Xe/xem" "xe"]
   ["Xi/xir" "xi"]])

(def background-list
  [["Apex" "apex-bg"]
   ["Find The Truth" "find-the-truth-bg"]
   ["Freelancer" "freelancer-bg"]
   ["Monochrome" "monochrome-bg"]
   ["Mushin No Shin" "mushin-no-shin-bg"]
   ["Push Your Luck" "push-your-luck-bg"]
   ["Rumor Mill" "rumor-mill-bg"]
   ["The Root" "the-root-bg"]
   ["Traffic Jam" "traffic-jam-bg"]
   ["Worlds 2020" "worlds2020"]
   ["Custom BG (input URL below)" "custom-bg"]])

(def ^:private languages
  [{:name "English" :ref "en"}
   {:name "Spanish" :ref "es"}
   {:name "中文 (Simplified)" :ref "zh-simp"}
   {:name "中文 (Traditional)" :ref "zh-trad"}
   {:name "Français" :ref "fr"}
   {:name "Deutsch" :ref "de"}
   {:name "Italiano" :ref "it"}
   {:name "日本語" :ref "ja"}
   {:name "한국어" :ref "ko"}
   {:name "Polski" :ref "pl"}
   {:name "Português" :ref "pt"}
   {:name "Русский" :ref "ru"}
   {:name "Catalan" :ref "ca"}
   {:name "Igpay Atinlay" :ref "la-pig"}])

(defn- example-card-url
  [all-cards title]
  (when-let [card (get all-cards title)]
    (first (get-image-path (image-or-face card) :en :default :stock))))

(defn alt-art-name
  [alt-info version]
  (let [alt (first (filter #(= (name version) (:version %)) alt-info))]
    (get alt :name "Official")))

(defn set-all-art
  "alt-arts with every card that has art in lang and res set to it, or to the official art when
  art is default."
  [alt-arts cards art lang res]
  (reduce (fn [alt-arts card]
            (let [k (keyword (:code card))]
              (cond
                (not (and card (string? art))) alt-arts
                (= "default" art) (dissoc alt-arts k)
                (get-in card [:images lang res (keyword art)]) (assoc alt-arts k art)
                :else alt-arts)))
          alt-arts
          cards))

(defn- check
  "A checkbox for the option k."
  ([ctx s k label] (check ctx s k label nil))
  ([ctx s k label attrs]
   [:div
    [:label [:input (merge {:type "checkbox"
                            :value true
                            :checked (boolean (get s k))}
                           attrs
                           (on ctx :set [k] :checked))]
     [tr-span label]]]))

(defn- radio
  "A radio of the option k, for value."
  [ctx s k value content]
  [:label [:input (merge {:name (name k)
                          :type "radio"
                          :value value
                          :checked (= value (get s k))}
                         (on ctx :set [k] :value))]
   content])

(defn- select
  [ctx s k default options]
  [:select (merge {:value (get s k default)} (on ctx :set [k] :value))
   options])

(defn change-email
  "The change email form, in a modal. email is {:email :flash-message}, the desired one."
  [ctx current email]
  [:div
   [tr-element :h3 [:settings_email-title "Change email address"]]
   [:p.flash-message (:flash-message email)]
   [:form (on ctx :email-form)
    (when current
      [:p [tr-element :label.email [:settings_current-email "Current email"]] ": "
       [:input.email {:type "text"
                      :value current
                      :name "current-email"
                      :read-only true}]])
    [:p [tr-element :label.email [:settings_desired-email "Desired email"]] ": "
     [:input.email (merge {:type "text"
                           :data-i18n-key :settings_email-placeholder
                           :placeholder (tr [:settings_email-placeholder "Email address"])
                           :name "email"}
                          (on ctx :email-input))]]
    [:p.float-right
     (let [disabled (not (valid-email? (:email email)))]
       [:button (merge {:disabled disabled
                        :class (when disabled "disabled")}
                       (on ctx :email-update))
        [tr-span [:settings_update "Update"]]])
     [:button (on ctx :email-cancel)
      [tr-span [:settings_cancel "Cancel"]]]]]])

(defn- api-keys [ctx {:keys [api-keys]}]
  [:section
   [tr-element :h3 [:settings_api-keys "API Keys"]]
   [:div.news-box.panel.blue-shade
    [:ul.list
     (doall
       (for [d api-keys]
         [:li.news-item
          {:key (:_id d)}
          [:span
           [:button.delete (on ctx :delete-api-key (:_id d))
            [tr-span [:settings_delete-api-key "Delete"]]]]
          [:span.date
           (iso-ish-date (:date d))]
          [:span.title (:api-key d "")]]))]]
   [:button (on ctx :create-api-key)
    [tr-span [:settings_create-api-key "Create API Key"]]]])

(defn- card-colors-section [ctx s all-cards]
  (let [card-colors (:card-colors s "default")
        card-color-examples [[:hovered "hovered" "Sure Gamble" [:settings_card-colors-hovered "Hovered"]]
                             [:selectable "selectable" "Hedge Fund" [:settings_card-colors-selectable "Selectable / playable"]]
                             [:selected "selected" "Spin Doctor" [:settings_card-colors-selected "Selected"]]
                             [:poison "graveyard-highlight" "Mavirus" [:settings_card-colors-poison "Poison / agenda in Archives"]]
                             [:encountered "encountered" "Pharos" [:settings_card-colors-encountered "Encountered ice"]]]]
    [:section
     [tr-element :h3 [:settings_card-colors "Card state colors"]]
     [:div [tr-span [:settings_card-colors-help "Recolor the glow around cards to tell states apart more easily. Pick a colorblind-friendly preset or set your own colors."]]]
     (doall
       (for [[ref label] [["default" [:settings_card-colors-default "Default"]]
                          ["colorblind" [:settings_card-colors-colorblind "Colorblind-safe (Okabe-Ito palette)"]]
                          ["custom" [:settings_card-colors-custom "Custom"]]]]
         [:div.radio {:key ref}
          [:label [:input (merge {:type "radio"
                                  :name "card-colors"
                                  :value ref
                                  :checked (= card-colors ref)}
                                 (on ctx :set [:card-colors] :value))]
           [tr-span label]]]))
     [:div.card-colors-preview
      [:div.gameboard {:class (card-colors-class card-colors)
                       :style (card-colors-custom-style s)}
       (doall
         (for [[state cls title label] card-color-examples]
           [:div.example {:key (name state)}
            [:div.card {:class cls
                        :style (when-let [url (example-card-url all-cards title)]
                                 {:background-image (str "url(\"" url "\")")})}
             (when (= "custom" card-colors)
               [:input (merge {:type "color"
                               :title (tr label)
                               :value (get-in s [:card-custom-colors state] "#000000")}
                              (on ctx :set [:card-custom-colors state] :value))])]
            [:label [tr-span label]]]))]]]))

(defn- card-back-preview [s side label]
  (let [k (keyword (str (name side) "-card-sleeve"))]
    [:div
     {:style {:display "flex" :flexDirection "column" :alighItems "center" :margin "1rem"}}
     [:img {:src (str "/img/card-backs/" (name side) "/"
                      (get-in (card-backs/card-backs-for-side side (-> s :prizes :card-backs)) [(keyword (get s k "nsg-card-back")) :file])
                      ".png")
            :style {:maxWidth "200px"}
            :alt (str (if (= side :corp) "Corp" "Runner") " card back")}]
     [:div {:style {:marginTop "0.5rem" :textAlign "center"}} [tr-span label]]]))

(defn- card-back-select [ctx s side]
  [:select (merge {:value (get s (keyword (str (name side) "-card-sleeve")) "nsg-card-back")}
                  (on ctx :set [(keyword (str (name side) "-card-sleeve"))] :value))
   (doall
     (for [[k v] (card-backs/card-backs-for-side side (-> s :prizes :card-backs))]
       [:option {:value (name k) :key k}
        (tr [(keyword (str "card-backs_" (name k))) (:name v)])]))])

(defn- radio-options [ctx s k options wrapper]
  (doall (for [option options]
           [wrapper {:key (:name option)}
            (radio ctx s k (:ref option)
                   [:span {:data-i18n-key (:data-i18n-key option)} (:name option)])])))

(defn account-content [ctx {:keys [user s alt-info all-cards]}]
  [:div#profile-form.panel.blue-shade.content-page (on ctx :content)
   [tr-element :h2 [:nav_settings "Settings"]]
   [:form (on ctx :update-profile)
    [tr-element :button.float-right [:settings_update-profile "Update Profile"]]
    [:section
     [tr-element :h3 [:settings_email "Email"]]
     [:a (merge {:href ""} (on ctx :change-email))
      [tr-span [:settings_change-email "Change email"]]]]
    [:section
     [tr-element :h3 [:settings_avatar "Avatar"]]
     [avatar user {:opts {:size 38}}]
     [:a {:href "http://gravatar.com" :target "_blank"}
      [tr-span [:settings_change-avatar "Change on gravatar.com"]]]]
    [:section
     [tr-element :h3 [:settings_pronouns "Pronouns"]]
     (select ctx s :pronouns "none"
             (doall
               (for [[title ref] pronoun-list]
                 [:option {:value ref :key ref :data-i18n-key :pronouns :data-i18n-value title}
                  (tr [:pronouns title] {:pronoun ref})])))
     [:div [tr-span [:settings_pronouns-request "If your personal pronouns are not represented, you can request them"]] " "
      [:a {:href "https://github.com/mtgred/netrunner/issues"} [tr-span [:settings_pronouns-here "here"]]]]]
    [:section
     [tr-element :h3 [:settings_language "Language"]]
     (select ctx s :language "en"
             (doall
               (for [option languages]
                 [:option {:value (:ref option) :key (:ref option)} (:name option)])))
     [:div [tr-span [:settings_language-tip "Some languages are not fully translated yet. If you would like to help with translations, please contact us."]]]]

    [:section
     [tr-element :h3 [:settings_card-language "Card language"]]
     (select ctx s :card-language "en"
             (doall
               (for [option languages]
                 [:option {:value (:ref option) :key (:ref option)} (:name option)])))]

    [:section
     [tr-element :h3 [:settings_bespoke-sounds "Card-Specific Sounds"] {:sound "header"}]
     (doall
       (for [grouping (distinct (map :grouping (vals bespoke-sounds)))
             :let [group-name (name grouping)]]
         ^{:key grouping}
         [:div
          [:label [:input (merge {:type "checkbox"
                                  :value true
                                  :checked (boolean (get-in s [:bespoke-sounds grouping]))}
                                 (on ctx :bespoke grouping))]
           [tr-span [:settings_bespoke-sounds group-name] {:sound group-name}]]]))]

    [:section
     [tr-element :h3 [:settings_game-settings "Game Settings"]]
     [:div
      [tr-element :h4 [:lobby_default-game-format "Default game format"]]
      [:select.format (merge {:value (or (:default-format s) "standard")}
                             (on ctx :set [:default-format] :value))
       (doall
         (for [[k v] slug->format]
           ^{:key k}
           [:option {:value k :data-i18n-key k} (tr-format v)]))]]
     [:div
      [tr-element :h4 [:settings_default-game-description "Default game description in casual games"]]
      [:select.description (merge {:value (or (:default-game-description s) "new-game_default")}
                                  (on ctx :set [:default-game-description] :value))
       (doall
         (for [[k v] descriptions]
           ^{:key k}
           [:option {:value k :data-i18n-key k} (tr [k v])]))]]
     (check ctx s :default-password-protect-casual [:settings_default-password-protect-casual "Password protect by default in casual games"])
     [:div
      [tr-element :h4 [:settings_default-password "Default game password"]]
      [:input (merge {:type "text"
                      :maxLength "30"
                      :value (:default-password s "")}
                     (on ctx :type [:default-password]))]]
     (check ctx s :default-save-replay [:settings_default-save-replay "Save replays by default in casual games"])
     (check ctx s :auto-select-default-deck-casual [:settings_auto-select-default-deck-casual "Auto-select default deck in casual games"])
     (check ctx s :auto-select-default-deck-tournament [:settings_auto-select-default-deck-tournament "Auto-select default deck in tournament games"])]

    [:section
     [tr-element :h3 [:settings_gameplay-settings "Gameplay Settings"]]
     (check ctx s :pass-on-rez [:settings_pass-on-rez "Pass priority when rezzing ice"])]

    [:section
     [tr-element :h3 [:settings_chat-messages "Chat messages"]]
     [tr-element :p [:settings_chat-messages-note "These messages are sent in-game from the Messages menu below the chat input."]]
     (doall
       (for [i (range (count settings/default-chat-messages))]
         ^{:key i}
         [:div
          [:input (merge {:type "text"
                          :maxLength settings/chat-message-max-length
                          :style {:width "50%"}
                          :value (get-in s [:chat-messages i] "")}
                         (on ctx :type [:chat-messages i]))]]))]

    [:section
     [tr-element :h3 [:settings_layout-options "Layout options"]]
     (check ctx s :stacked-cards [:settings_stacked-cards "Card stacking (on by default)"])
     (check ctx s :ghost-trojans [:settings_ghost-trojans "Display ghosts for hosted programs"])
     (check ctx s :display-encounter-info [:settings_display-encounter-info "Always display encounter info"])
     (check ctx s :log-timestamps [:settings_toggle-log-timestamps "Show log timestamps"])
     (check ctx s :archives-sorted [:settings_sort-archives "Sort Archives"])
     (check ctx s :heap-sorted [:settings_sort-heap "Sort Heap"])

     [:br]
     [tr-element :h4 [:settings_runner-layout "Runner layout from Corp perspective"]]
     [:div
      [:div.radio
       (radio ctx s :runner-board-order "jnet"
              [tr-span [:settings_runner-classic "Runner rig layout is classic jnet (Top to bottom: Programs, Hardware, Resources)"]])]
      [:div.radio
       (radio ctx s :runner-board-order "irl"
              [tr-span [:settings_runner-reverse "Runner rig layout is reversed (Top to bottom: Resources, Hardware, Programs)"]])]]

     [:br]
     [tr-element :h4 [:settings_log-player-highlight "Log player highlight"]]
     [:div
      [:div.radio
       (radio ctx s :log-player-highlight "blue-red"
              [tr-span [:settings_log-player-highlight-red-blue "Corp: Blue / Runner: Red"]])]
      [:div.radio
       (radio ctx s :log-player-highlight "none"
              [tr-span [:settings_log-player-highlight-none "None"]])]]
     [:br]
     [tr-element :h4 [:settings_tactile-cards "Tactile cards"]]
     [:div
      (check ctx s :card-unplayable-fade-out [:settings_card-unplayable-fade-out "Fade out unplayable cards"])
      (check ctx s :card-hover-movement [:settings_card-hover-movement "Responsive cards in hand"])]]

    [:section
     [tr-element :h3 [:settings_background "Game board background"]]
     (doall (for [[title slug] background-list]
              [:div.radio {:key slug}
               (radio ctx s :background slug [tr-span [:settings_bg title] {:slug slug}])]))
     [:div [:input (merge {:type "text"
                           :hidden (not= (:background s) "custom-bg")
                           :value (:custom-bg-url s)}
                          (on ctx :type [:custom-bg-url]))]]]

    (card-colors-section ctx s all-cards)

    [:section
     [tr-element :h3 [:settings_corp-card-sleeve "Corp card backs"]]
     (card-back-select ctx s :corp)
     [tr-element :h3 [:settings_runner-card-sleeve "Runner card backs"]]
     (card-back-select ctx s :runner)
     [:div [tr-span [:settings_card-backs-tip "You can earn more card backs by placing well in select online tournaments. If you're an artist with art that you think would make for a good card back, please feel free to contact us"]]]
     [:div {:style {:display "flex" :justifyContent "center"}}
      (card-back-preview s :corp [:settings_corp-card-back "Corp card back"])
      (card-back-preview s :runner [:settings_runner-card-back "Runner card back"])]

     [tr-element :h3 [:settings_card-back-display "Display Opponent Card backs"]]
     (radio-options ctx s :card-back-display
                    [(tr-option [:settings_card-backs-their-choice "Their Choice"] "them")
                     (tr-option [:settings_card-backs-my-choice "My Choice"] "me")
                     (tr-option [:settings_card-backs-ffg "FFG Card Back"] "ffg")
                     (tr-option [:settings_card-backs-nsg "NSG Card Back"] "nsg")]
                    :div.radio)]

    [:section
     [tr-element :h3 [:settings_card-preview-zoom "Card preview zoom"]]
     (radio-options ctx s :card-zoom
                    [(tr-option [:settings_card-image "Card Image"] "image")
                     (tr-option [:settings_card-text "Card Text"] "text")]
                    :div.radio)
     [:br]
     (check ctx s :pin-base-art [:settings_pin-base-art "Zoomed cards always use base art"] {:name "pin-base-art" :value nil})
     [:br]
     (check ctx s :pin-zoom [:settings_pin-zoom "Keep zoomed cards on screen"] {:name "pin-zoom" :value nil})
     [:br]
     (check ctx s :zoom-last-played-or-rezzed [:settings_zoom-last-played-or-rezzed "Zoom the most recently rezzed or played card"] {:name "zoom-last-played-or-rezzed" :value nil})]

    [:section
     [tr-element :h3 [:settings_game-stats " Game Win/Lose statistics "]]
     (radio-options ctx s :gamestats
                    [(tr-option [:settings_always "Always"] "always")
                     (tr-option [:settings_comp-only "Competitive Lobby Only"] "competitive")
                     (tr-option [:settings_none "None"] "none")]
                    :div)]

    [:section
     [tr-element :h3 [:settings_deck-stats " Deck statistics "]]
     (radio-options ctx s :deckstats
                    [(tr-option [:settings_always "Always"] "always")
                     (tr-option [:settings_comp-only "Competitive Lobby Only"] "competitive")
                     (tr-option [:settings_none "None"] "none")]
                    :div)]

    [:section {:id "alt-art"}
     [tr-element :h3 [:settings_alt-art "Alt arts"]]
     (check ctx s :show-alt-art [:settings_show-alt "Show alternate card arts"] {:name "show-alt-art" :value nil})
     [:br]
     (when (and (:special user) (:show-alt-art s) alt-info)
       [:div {:id "my-alt-art"}
        [:div {:id "set-all"}
         [tr-span [:settings_set-all "Set all cards to"]] ": "
         [:select (merge {:value (:all-art-select s)} (on ctx :set [:all-art-select] :value))
          (doall (for [t (map :version alt-info)]
                   (when (not= "prev" t)
                     [:option {:value t :key t} (alt-art-name alt-info t)])))]
         [:button (merge {:type "button"} (on ctx :set-all-art))
          [tr-span [:settings_set "Set"]]]]
        [:div.reset-all
         (let [disabled (empty? (:alt-arts s))]
           [:button (merge {:type "button"
                            :disabled disabled
                            :class (if disabled "disabled" "")}
                           (on ctx :reset-art))
            [tr-span [:settings_reset "Reset All to Official Art"]]])]])]

    [:section
     [tr-element :h3 [:settings_blocked "Blocked users"]]
     [:div
      [:input (merge {:value (:block-user-input s)
                      :type "text"
                      :data-i18n-key :settings_user-name
                      :placeholder (tr [:settings_user-name "User name"])}
                     (on ctx :block-input))]
      [:button.block-user-btn (merge {:type "button"
                                      :name "block-user-button"}
                                     (on ctx :block-add))
       [tr-span [:settings_block "Block user"]]]]
     (doall (for [bu (:blocked-users s)]
              [:div.line {:key bu}
               [:button.small.unblock-user (merge {:type "button"} (on ctx :unblock bu)) "X"]
               [:span.blocked-user-name (str "  " bu)]]))]

    [:section
     [tr-element :h3 [:settings_device-specific "Device-specific settings"]]
     [tr-element :p [:settings_device-specific-note "These settings are stored locally on this device and do not sync across devices."]]

     [tr-element :h4 [:settings_sounds "Sounds"]]
     (check ctx s :lobby-sounds [:settings_enable-lobby-sounds "Enable lobby sounds"])
     (check ctx s :sounds [:settings_enable-game-sounds "Enable game sounds"])
     [:div [tr-span [:settings_volume "Volume"]]
      [:input (merge {:type "range"
                      :min 1 :max 100 :step 1
                      :value (:sounds-volume s)
                      :disabled (not (or (:sounds s) (:lobby-sounds s)))}
                     (on ctx :volume))]]

     [tr-element :h4 [:settings_layout-device "Device Layout"]]
     (check ctx s :player-stats-icons [:settings_player-stats-icons "Use icons for player stats"])
     (check ctx s :sides-overlap [:settings_sides-overlap "Runner and Corp board may overlap"])
     (check ctx s :labeled-cards [:settings_label-faceup-cards "Label face up cards"])
     (check ctx s :labeled-unrezzed-cards [:settings_label-unrezzed-cards "Label unrezzed cards"])

     [tr-element :h4 [:settings_card-images "Card images"]]
     [:div
      [:label [:input (merge {:type "checkbox"
                              :name "use-high-res"
                              :checked (= "high" (:card-resolution s))}
                             (on ctx :set [:card-resolution] :high-res))]
       [tr-span [:settings_high-res "Enable high-resolution card images"]]]]

     [tr-element :h4 [:settings_connection "Connection"]]
     (check ctx s :disable-websockets [:settings_disable-websockets "Disable websockets - requires browser refresh after clicking Update Profile [Not Recommended!]"]
            {:name "disable-websockets" :value nil})]

    (api-keys ctx s)

    [:section
     [:span.flash-message (:flash-message s)]]]])

(defn account-page [ctx state]
  [:div.page-container
   [:div.account-bg]
   (account-content ctx state)])
