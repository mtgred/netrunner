(ns views.tournament
  "The tournament manager, for tournament organizers. state has :user, :active-round (the round
  underway), :tables (the competitive lobbies as edited), :committed (as last loaded), :settings
  (the round to declare) and :announce (the typed announcement). ctx's :on handles
  (:setting keyseq), :declare, :conclude, :refresh, :commit, (:excluded idx), (:time-extension idx),
  :announce-input and :announce; :declare, :conclude and :announce give nil when they can't be
  clicked. ctx's :countdown is the element that counts down to a round's end."
  (:require
   [cljc.java-time.duration :as duration]
   [cljc.java-time.instant :as inst]
   [cljc.java-time.temporal.chrono-unit :as chrono]
   [clojure.string :as str]
   [views.lobby :refer [cond-button]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(def default-settings
  {:reporting {:self-reporting false
               :self-reporting-url "https://tournaments.nullsignal.games/"}
   :round-start {:alert true
                 :one-minute-warning true
                 :start-in 5}
   :round {:time-in-round 40
           :time-expiry-text "TIME IN ROUND"
           :time-expiry-rules-text "Time has been called. The active player finishes their turn, then the opposing player takes a turn. If the game has not concluded by the end of that turn, then the game is decided on agenda points."
           :explain-time-resolution true
           :twenty-minute-warning false
           :five-minute-warning true
           :one-minute-warning false}})

(defn- check-helper
  [ctx settings keyseq label]
  [:div [:label [:input (merge {:type "checkbox" :value true :checked (get-in settings keyseq true)}
                               (on ctx :setting keyseq))]
         label]])

(defn- minutes-helper
  [ctx settings keyseq label-pre label-post]
  [:div [:label
         label-pre
         [:input (merge {:type "number" :min 0 :step 1 :style {:width "10ch"}
                         :value (get-in settings keyseq 5)}
                        (on ctx :setting keyseq))]
         label-post]])

(defn- dividerlabel
  [text]
  [:div {:style {:display "flex" :align-items "center" :margin "12px 0"}}
   [:div {:style {:flex "1" :height "1px" :background "#ccc"}}]
   [:span {:style {:margin "0 8px"}} text]
   [:div {:style {:flex "1" :height "1px" :background "#ccc"}}]])

(defn- text-helper
  [ctx settings keyseq label]
  [:div [:label label
         [:input (merge {:type "text" :style {:width "100%"}
                         :value (get-in settings keyseq "placeholder")}
                        (on ctx :setting keyseq))]]])

(defn- timer-management
  [ctx {:keys [settings]}]
  [:div
   [:h3 "Set up a round"]
   [:form
    [:fieldset
     [:legend "Reporting"]
     [check-helper ctx settings [:reporting :self-reporting] "Encourage self-reporting?"]
     [text-helper ctx settings [:reporting :self-reporting-url] "Link for reporting: "]]
    [:fieldset
     [:legend "Round start"]
     [check-helper ctx settings [:round-start :alert] "Inform players about round start?"]
     [check-helper ctx settings [:round-start :one-minute-warning] "Inform players 1 minute before round start?"]
     [minutes-helper ctx settings [:round-start :start-in] "Round starts in " " minutes"]]
    [:fieldset
     [:legend "Round properties"]
     [minutes-helper ctx settings [:round :time-in-round] "Round is " " minutes long"]
     [text-helper ctx settings [:round :time-expiry-text] "Time call: "]
     [check-helper ctx settings [:round :explain-time-resolution] "Explain resolution when calling time in round (text below)?"]
     [text-helper ctx settings [:round :time-expiry-rules-text] "Time rules explainer: "]
     [dividerlabel "Warnings"]
     [check-helper ctx settings [:round :twenty-minute-warning] "Give players a 20-minute warning (half-way for 40 minute rounds)"]
     [check-helper ctx settings [:round :five-minute-warning] "Give players a 5-minute warning"]
     [check-helper ctx settings [:round :one-minute-warning] "Give players a 1-minute warning"]]]
   [:p]
   (cond-button "Declare Round" (on ctx :declare))
   (cond-button "Conclude Round" (on ctx :conclude))
   [:p]])

(defn- tournament-lobbies-container
  [ctx {:keys [tables]}]
  [:div
   [:h3 "Tournament lobbies"]
   [:div "Here you can load all lobbies in the competitive channel, set time extensions on specific lobbies, and exclude lobbies from timers and announcements."]
   [:p]
   [:div [:button (merge {:type "button"} (on ctx :refresh))
          "Refresh State"]
    [:button (merge {:type "button"} (on ctx :commit))
     "Commit Changes"]]
   [:p]
   [:table {:style {:border-collapse "collapse"
                    :text-align "center"
                    :width "100%"}}
    [:thead
     [:tr
      (for [h ["Lobby name" "Corporation" "Runner" "Excluded?" "Time ext (min)"]]
        ^{:key h} [:th {:style {:border "1px solid #ccc" :padding "4px"}} h])]]
    [:tbody
     (doall
       (for [[idx {:keys [gameid title corp runner excluded? time-extension]}] (map-indexed vector tables)]
         ^{:key gameid}
         [:tr
          [:td title]
          [:td corp]
          [:td runner]
          [:td [:input (merge {:type "checkbox"
                               :checked (if excluded? true false)}
                              (on ctx :excluded idx))]]
          [:td [:input (merge {:type "number"
                               :min 0
                               :step 1
                               :value (or time-extension 0)
                               :style {:width "10ch"}}
                              (on ctx :time-extension idx))]]]))]]])

(defn split-players [competitive-lobbies]
  (mapv (fn [lobby]
          (let [corp   (first (filter #(= (:side % nil) "Corp")   (:players lobby)))
                runner (first (filter #(= (:side % nil) "Runner") (:players lobby)))]
            (-> lobby
                (assoc :corp (:uid corp "-") :runner (:uid runner "-"))
                (dissoc :players))))
        competitive-lobbies))

(defn time-until
  "[minutes seconds] from now to end."
  [end]
  (let [now (inst/now)
        diff (duration/between now end)
        total-seconds (duration/get diff chrono/seconds)
        minutes (quot total-seconds 60)
        seconds (abs (rem total-seconds 60))]
    [minutes seconds]))

(defn countdown-text [[minutes seconds]]
  (str minutes " minutes and " seconds " seconds remaining until the round ends"))

(defn- active-round-section [ctx {:keys [active-round committed]}]
  [:div
   [:h3 "Active Round"]
   (if-not active-round
     [:div "There is no currently active round. Set one up below."]
     [:div
      [:ul {:style {:list-style "disc"
                    :padding-left "20px"}}
       [:li (str (:source-uid active-round) " declared the round")]
       [:li ((:countdown ctx) (:round-end active-round))]
       (when (:round-20m-warning active-round) [:li "There is a 20m warning"])
       (when (:round-5m-warning active-round) [:li "There is a 5m warning"])
       (when (:round-1m-warning active-round) [:li "There is a 1m warning"])
       (when-let [u (:report-match active-round)] [:li (str "Players will be asked to report at: " u)])]])
   [:h3 "Actions Taken"]
   (let [excluded (filter :excluded? committed)
         extensions (filter #(pos? (:time-extension % 0)) committed)]
     [:div
      (when (seq excluded)
        [:div "Excluded tables: " (str/join ", " (map :title excluded))])
      (when (seq extensions)
        [:div
         "Time extensions:"
         [:ul {:style {:list-style "disc"
                       :padding-left "20px"}}
          (doall
            (for [{:keys [gameid title time-extension]} extensions]
              ^{:key (str gameid "-" time-extension " minutes")}
              [:li (str title ": " time-extension)]))]])])
   [:p]
   [:div [:button (merge {:type "button"} (on ctx :refresh))
          "Refresh State"]]
   [:p]])

(defn- announce-section [ctx {:keys [announce]}]
  [:div
   [:h3 "Announcements"]
   [:fieldset
    [:legend "Announce"]
    [:div [:label "Make an announcement to all non-excluded tournament lobbies"
           [:input (merge {:type "text" :style {:width "100%"}
                           :value (or announce "")}
                          (on ctx :announce-input))]]]
    (cond-button "Announce" (on ctx :announce))]])

(defn tournament-page [ctx {:keys [user] :as state}]
  [:div.container
   [:div.about-bg]
   (when (:tournament-organizer user)
     [:div.container.panel.blue-shade.content-page
      [:h1 "Tournament Manager"]
      [:hr] [announce-section ctx state]
      [:hr] [active-round-section ctx state]
      [:hr] [timer-management ctx state]
      [:hr] [tournament-lobbies-container ctx state]])])
