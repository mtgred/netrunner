(ns views.gameboard.replay
  "A replay's timeline and controls, and its annotation panes. ctx's :on handles :timeline, the
  timeline's attrs, :jump n, :speed delta, :step-backward, :log-backward, :play-pause, :log-forward,
  :step-forward, :start-new-game and :share-timestamp, in the notes pane :notes-turn, :notes-click
  and :note-type type, and in the shared pane :refresh-annotations,
  :load-annotations i, :delete-annotations i, :publish-annotations, :annotations-file,
  :load-annotations-file, :save-annotations-file and :clear-annotations. ctx's :local-date is a fn
  from a date in ms to the date the browser shows."
  (:require
   [clojure.string :as s]
   [jinteki.i18n :refer [tr tr-element tr-span]]
   [views.utils :refer [on render-icons]]))

(defn- step-symbol [step-type]
  (case step-type
    :start-of-game "↠"
    :start-of-turn-corp "C"
    :start-of-turn-runner "R"
    :end-of-game "🎉"
    :undo-click "⮌"
    :undo-turn "⮰"
    :run "🏃"
    :install "▼"
    :draw [:div.symbol]
    :credit (render-icons "[credit]")
    :advance "A"
    :purge "🚨"
    :click (render-icons "[click]")
    "?"))

(defn replay-panel
  "timeline is game.replay's, status its replay-status: the step :n, :autoplay and :annotations.
  link is the link to this point when the replay is shared, and show-link? whether it shows."
  [ctx timeline {:keys [n autoplay annotations]} {:keys [link show-link?]}]
  [:div.replay.panel.blue-shade
   [:div#timeline (on ctx :timeline)
    (doall
      (for [[i {step-type :type turn :turn state :state}] (map-indexed vector timeline)]
        (let [annotation (get-in annotations [:clicks (keyword (str i))])]
          ^{:key (str "step-" i)}
          [:div.step {:class [(:active-player state) (when (= i n) "active-step") (name step-type)]}
           [:div.step-label (merge {:data-turn turn
                                    :title (s/replace (s/capitalize (subs (str step-type) 1)) #"-" " ")
                                    :class [(when (= i n) "active-step-label")
                                            (when (= :start-of-turn-corp step-type) :annotated-before)
                                            step-type
                                            (when annotation :annotated-after)
                                            (when annotation :notes-icon)
                                            (when annotation (:type annotation))]}
                                   (on ctx :jump i))
            (step-symbol step-type)]])))]
   [:div.controls
    [:button.small (merge {:type "button" :title "Decrease Playback speed (-)"} (on ctx :speed -200)) "-"]
    [:button.small (merge {:type "button" :title "Increase Playback speed (+)"} (on ctx :speed 200)) "+"]
    [:button.small (merge {:type "button" :title "Rewind one click (Ctrl + ← )"} (on ctx :step-backward)) "⏮︎"]
    [:button.small (merge {:type "button" :title "Rewind one log entry (←)"} (on ctx :log-backward)) "⏪︎"]
    [:button.small (merge {:type "button" :title (if autoplay "Pause (Space)" "Play (Space)")} (on ctx :play-pause))
     (if autoplay "⏸ " "▶ ")]
    [:button.small (merge {:type "button" :title "Forward to next log entry (→)"} (on ctx :log-forward)) "⏩︎"]
    [:button.small (merge {:type "button" :title "Forward one click (Ctrl + → )"} (on ctx :step-forward)) "⏭︎"]]
   (when link
     [:div.sharing
      [:input {:style {:display (if show-link? "inline" "none")}
               :type "text" :read-only true
               :value link}]
      [:button (on ctx :start-new-game) [tr-span [:replay_start-new-game "Start new game at this point"]]]
      [:button (on ctx :share-timestamp) [tr-span [:replay_share-timestamp "Share timestamp"]]]])])

(defn notes-pane
  "The textareas of the notes of this turn and click, and the note types. They hold ctx's :notes,
  its :turn and :click, else handlers fill them."
  [ctx selected-note-type]
  (letfn [(buttons [types]
            (for [icon types]
              ^{:key (str "notes-icon-" icon)}
              [:div (merge {:class ["notes-icon" icon (when (= icon selected-note-type) "selected")]
                            :title (s/capitalize (subs (str icon) 1))}
                           (on ctx :note-type icon))]))]
    [:div.notes
     [:div.turn [:textarea#notes-turn (merge {:placeholder (tr [:annotations_turn-placeholder "Notes for this turn"])
                                              :data-i18n-key :annotations_turn-placeholder}
                                             (on ctx :notes-turn))
                 (:turn (:notes ctx))]]
     [:div.notes-icons
      (buttons [:none])
      [:div.notes-separator]
      (buttons [:blunder :mistake :inaccuracy :good :brilliant])
      [:div.notes-separator]
      (buttons [:a :b :c :d])]
     [:div.click [:textarea#notes-click (merge {:placeholder (tr [:annotations_click-placeholder "Notes for this click"])
                                                :data-i18n-key :annotations_click-placeholder}
                                               (on ctx :notes-click))
                  (:click (:notes ctx))]]]))

(defn notes-shared-pane
  "remote is the published annotations, each with :username, :date and :deletable. local? is
  whether the replay came from a file, which has none."
  [ctx local? remote]
  [:div.notes-shared
   (when-not local?
     [:div.remote-annotations
      [:h4 [tr-span [:annotations_available-annotations "Available annotations"]] " "
       [:button.small (merge {:type "button"} (on ctx :refresh-annotations)) "⟳"]]
      (if (empty? remote)
        [tr-span [:annotations_no-published-annotations "No published annotations."]]
        [:ul
         (doall
           (for [[i anno] (map-indexed vector remote)]
             ^{:key (str "annotation-" i)}
             [:li
              [:a (on ctx :load-annotations i) (:username anno)]
              " - " ((:local-date ctx) (:date anno)) " "
              (when (:deletable anno)
                [:button.small (merge {:type "button"} (on ctx :delete-annotations i)) "X"])]))])
      [:div.button-row
       [:button (merge {:type "button"} (on ctx :publish-annotations))
        [tr-span [:annotations_publish "Publish"]]]]
      [:hr]])
   [tr-element :h4 [:annotations_import-local "Import local annotation file"]]
   [:input (merge {:type :file} (on ctx :annotations-file))]
   [:div.button-row
    [:button (merge {:type "button"} (on ctx :load-annotations-file))
     [tr-span [:annotations_load-local "Load"]]]
    [:button (merge {:type "button"} (on ctx :save-annotations-file))
     [tr-span [:annotations_save-local "Save"]]]
    [:button (merge {:type "button"} (on ctx :clear-annotations))
     [tr-span [:annotations_clear "Clear"]]]]])
