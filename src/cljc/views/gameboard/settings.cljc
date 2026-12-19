(ns views.gameboard.settings
  "The settings tab of the right pane. ctx has the :options, and :on handles :save-options,
  :reset-pane-size and :set-option key from, which sets the option key from the input's :checked,
  its :value, or for :high-res, \"high\" when checked and \"default\" otherwise."
  (:require
   [jinteki.i18n :refer [tr-element tr-span]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn settings-pane [ctx]
  [:div.settings
   [:section
    [:button (on ctx :save-options) [tr-span [:ingame-settings_save "Save"]]]
    [:button (on ctx :reset-pane-size) [tr-span [:ingame-settings_reset-log-size "Reset log size"]]]]
   [:section
    [tr-element :h4 [:ingame-settings_card-stacking "Card settings"]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :stacked-cards])}
                            (on ctx :set-option :stacked-cards :checked))]
      [tr-span [:ingame-settings_stack-cards "Stack cards"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :ghost-trojans])}
                            (on ctx :set-option :ghost-trojans :checked))]
      [tr-span [:ingame-settings_ghost-trojans "Display hosted trojans in rig"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :display-encounter-info])}
                            (on ctx :set-option :display-encounter-info :checked))]
      [tr-span [:ingame-settings_display-encounter-info "Always display encounter info"]]]]]

   [:section
    [tr-element :h4 [:ingame-settings_game-settings "Gameplay Settings"]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :pass-on-rez])}
                            (on ctx :set-option :pass-on-rez :checked))]
      [tr-span [:ingame-settings_pass-on-rez "Pass priority when rezzing ice"]]]]]

   [:section
    [tr-element :h4 [:ingame-settings_card-sorting "Sorting"]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :archives-sorted])}
                            (on ctx :set-option :archives-sorted :checked))]
      [tr-span [:ingame-settings_sort-archives "Sort Archives"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :heap-sorted])}
                            (on ctx :set-option :heap-sorted :checked))]
      [tr-span [:ingame-settings_sort-heap "Sort Heap"]]]]]

   [:section
    [tr-element :h4 [:ingame-settings_runner-board-order "Runner board order"]]
    (doall (for [option [{:name [:ingame-settings_runner-classic "classic"] :ref "jnet"}
                         {:name [:ingame-settings_runner-reverse "reversed"] :ref "irl"}]]
             [:div.radio {:key (:name option)}
              [:label [:input (merge {:type "radio"
                                      :name "runner-board-order"
                                      :value (:ref option)
                                      :checked (= (get-in ctx [:options :runner-board-order]) (:ref option))}
                                     (on ctx :set-option :runner-board-order :value))]
               [tr-span (:name option)]]]))]
   [:section
    [tr-element :h4 [:ingame-settings_log-timestamps "Log timestamps"]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :log-timestamps])}
                            (on ctx :set-option :log-timestamps :checked))]
      [tr-span [:ingame-settings_log-timestamps-toggle "Show log timestamps"]]]]]


   [:section
    [tr-element :h4 [:ingame-settings_card-back-display "Display Opponent Card backs"]]
    (doall (for [option [{:name [:settings_card-backs-their-choice "Their Choice"] :ref "them"}
                         {:name [:settings_card-backs-my-choice "My Choice"] :ref "me"}
                         {:name [:settings_card-backs-ffg "FFG Card Back"] :ref "ffg"}
                         {:name [:settings_card-backs-nsg "NSG Card Back"] :ref "nsg"}]]
             [:div.radio {:key (:name option)}
              [:label [:input (merge {:type "radio"
                                      :name "card-back-display"
                                      :value (:ref option)
                                      :checked (= (get-in ctx [:options :card-back-display]) (:ref option))}
                                     (on ctx :set-option :card-back-display :value))]
               [tr-span (:name option)]]]))]

   [:section
    [tr-element :h4 [:ingame-settings_preview-zoom "Card preview zoom"]]
    (doall (for [option [{:name [:ingame-settings_card-image "Card Image"] :ref "image"}
                        {:name [:ingame-settings_card-text "Card Text"] :ref "text"}]]
             [:div.radio {:key (:name option)}
              [:label [:input (merge {:type "radio"
                                      :name "card-zoom"
                                      :value (:ref option)
                                      :checked (= (get-in ctx [:options :card-zoom]) (:ref option))}
                                     (on ctx :set-option :card-zoom :value))]
               [tr-span (:name option)]]]))

    [:div
     [:label [:input (merge {:type "checkbox"
                             :name "pin-base-art"
                             :checked (get-in ctx [:options :pin-base-art] false)}
                            (on ctx :set-option :pin-base-art :checked))]
      [tr-span [:settings_pin-base-art "Zoomed cards always use base art"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :name "pin-zoom"
                             :checked (get-in ctx [:options :pin-zoom])}
                            (on ctx :set-option :pin-zoom :checked))]
      [tr-span [:settings_pin-zoom "Keep zoomed cards on screen"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :name "zoom-last-played-or-rezzed"
                             :checked (get-in ctx [:options :zoom-last-played-or-rezzed])}
                            (on ctx :set-option :zoom-last-played-or-rezzed :checked))]
      [tr-span [:settings_zoom-last-played-or-rezzed "Zoom the most recently rezzed or played card"]]]]]


   [:section
    [tr-element :h4 [:ingame-settings_alt-art "Alt arts"]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :name "show-alt-art"
                             :checked (get-in ctx [:options :show-alt-art])}
                            (on ctx :set-option :show-alt-art :checked))]
      [tr-span [:ingame-settings_show-alt "Show alternate card arts"]]]]]

   [:section
    [tr-element :h4 [:ingame-settings_device-specific "Device-specific settings"]]
    [tr-element :p [:ingame-settings_device-specific-note "These settings are stored locally and do not sync."]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :labeled-unrezzed-cards])}
                            (on ctx :set-option :labeled-unrezzed-cards :checked))]
      [tr-span [:ingame-settings_label-unrezzed-cards "Label unrezzed cards"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :labeled-cards])}
                            (on ctx :set-option :labeled-cards :checked))]
      [tr-span [:ingame-settings_label-faceup-cards "Label face up cards"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :value true
                             :checked (get-in ctx [:options :sides-overlap])}
                            (on ctx :set-option :sides-overlap :checked))]
      [tr-span [:ingame-settings_sides-overlap "Runner and Corp may overlap"]]]]
    [:div
     [:label [:input (merge {:type "checkbox"
                             :name "use-high-res"
                             :checked (= "high" (get-in ctx [:options :card-resolution]))}
                            (on ctx :set-option :card-resolution :high-res))]
      [tr-span [:ingame-settings_high-res "Enable high resolution card images"]]]]]])
