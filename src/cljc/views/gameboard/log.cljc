(ns views.gameboard.log
  "The game log. ctx has :options (:log-timestamps, :log-player-highlight), :replay?, :users by
  side, :card-patterns from views.utils/card-patterns, :log-time, a fn from a message's timestamp to
  the time the log shows, like \"[1:59:31]\", and :on, which handles :log-messages, the attrs of the
  messages list, :indicate-action, :show-decklists, :command-menu, :message-menu, and for the chat
  completions :completions, :completion-match i completion and :completion i completion."
  (:require
   [clojure.string :as string]
   [jinteki.i18n :refer [tr tr-span]]
   [jinteki.utils :refer [command-info]]
   [views.avatar :refer [avatar]]
   [views.utils :refer [player-highlight-class render-message render-player-highlight]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn- log-entry [{:keys [options users card-patterns log-time]} {:keys [user text timestamp]}]
  (let [time (when (:log-timestamps options) (log-time timestamp))]
    (if (= user "__system__")
      [:div.system
       (render-message card-patterns (render-player-highlight text
                                                              (get-in users [:corp :username])
                                                              (get-in users [:runner :username])
                                                              time))]
      [:div.message
       [avatar user {:opts {:size 38}}]
       [:div.content
        (if time
          [:div.timestamp-wrapper
           [:div.username (:username user)]
           [:div.timestamp time]]
          [:div.username (:username user)])
        [:div (render-message card-patterns text)]]])))

(defn log-entries [ctx log]
  (for [{:keys [timestamp] :as entry} log]
    ^{:key timestamp} [log-entry ctx entry]))

(defn log-messages [ctx log]
  (into [:div.messages (merge {:class [(when (:replay? ctx) "panel-bottom")
                                       (player-highlight-class (get-in ctx [:options :log-player-highlight]))]
                               :aria-live "polite"}
                              (on ctx :log-messages))]
        (log-entries ctx log)))

(defn indicate-action [ctx not-spectator?]
  (when not-spectator?
    [:button.indicate-action (merge (on ctx :indicate-action) {:key "Indicate action"})
     [tr-span [:game_indicate-action "Indicate paid ability"]]]))

(defn show-decklists [ctx open-decklists?]
  (when open-decklists?
    [:button.show-decklists (merge (on ctx :show-decklists) {:key "Show Decklists"})
     [tr-span [:game_show-decklists "Show/Hide decklists"]]]))

(defn command-menu-button [ctx not-spectator?]
  (when not-spectator?
    [:button.command-menu-button (merge (on ctx :command-menu)
                                        {:key "Command menu"
                                         :title (tr [:game_command-menu "Commands"])})
     "/"]))

(defn message-menu-button [ctx not-spectator?]
  (when not-spectator?
    [:button.message-menu-button (merge (on ctx :message-menu) {:key "Messages"})
     (tr [:game_chat-messages "Messages"])]))

(def ^:private commands (distinct (map :name command-info)))

(def ^:private command-info-map
  (->> command-info
       (map (fn [info] [(:name info) (select-keys info [:has-args :usage :help])]))
       (into {})))

(def ^:private common-commands
  (->> command-info (filter :common?) (map :name) distinct sort))

(defn- index-of
  "clojure.string/index-of, but a nil value finds \"null\" on the JVM too, as JS indexOf does."
  [s value from]
  #?(:clj (string/index-of s (if (nil? value) "null" (str value)) from)
     :cljs (string/index-of s value from)))

(defn fuzzy-match-score
  "Matches if all characters in input appear in target in order.
  Score is sum of matched indices, lower is a better match. Scoring is case insensitive.
  Unicode NFKD normalization (see https://www.unicode.org/reports/tr15/) is also used to allow fuzzy matching against composite unicode glyphs.
    e.g. Poétrï decomposes to [ P o e <accent> t r i <umlaut> ]
  TODO: some cards use 1337, which we could account for too (e.g. D4v1d)"
  [input target]
  (let [normalize #?(:clj #(java.text.Normalizer/normalize % java.text.Normalizer$Form/NFKD)
                     :cljs #(.normalize % "NFKD"))
        input  (-> input  string/lower-case normalize)
        target (-> target string/lower-case normalize)]
    (loop [curr-input (first input)
           rest-input (rest input)
           target-index (index-of target curr-input 0)
           score target-index]
      (when target-index
        (if (not (seq rest-input))
          score
          (let [next-index (index-of target (first rest-input) (inc target-index))]
            (recur
              (first rest-input)
              (rest rest-input)
              next-index
              (+ score (or next-index 0)))))))))

(defn find-matches
  ([potential-matches pattern]
     (->> potential-matches
       (map (fn [target] {:match target :score (fuzzy-match-score pattern target)}))
       (filter :score)
       (sort-by :score)
       (take 10)
       (map :match))))

(defn autosend?
  "Whether choosing the completion sends it: commands with args don't."
  [completion]
  (not (and (contains? command-info-map completion)
            (some? (get-in command-info-map [completion :has-args])))))

(defn command-completions [input]
  (mapv (fn [match] {:completion-text match
                     :display-text (get-in command-info-map [match :usage])})
        (if (= input "/")
          common-commands
          (find-matches commands input))))

(defn message-completions
  "The chat messages menu: each completion's :message is what choosing it says."
  [chat-messages]
  (mapv (fn [msg] {:display-text msg :message msg})
        (remove string/blank? chat-messages)))

(defn- card-completions [cards side full-input card-input pred]
  (let [cardnames (->> cards
                       (filter (fn [[_ card-info]]
                                 (case side
                                   :corp (= (:side card-info) "Corp")
                                   :runner (= (:side card-info) "Runner"))))
                       (filter (fn [[_ card-info]] (pred card-info)))
                       keys)]
    (mapv (fn [match] {:completion-text (string/replace full-input card-input match) :display-text match})
          (find-matches cardnames card-input))))

(defn input-completions
  "What the chat input completes input with, as {:source :completions}, or nil. cards are the
  cards by title, side the viewer's. Only commands have a :source."
  [input cards side]
  (let [starts-with? #(string/starts-with? input %)]
    (cond
      (starts-with? "/summon ") {:completions (card-completions cards side input (string/replace input #"/summon " "") any?)}
      (starts-with? "/replace-id ") {:completions (card-completions cards side input (string/replace input #"/replace-id " "")
                                                                    #(= "Identity" (:type %)))}
      (starts-with? "/") {:source :commands :completions (command-completions input)})))

(defn completions
  "The chat completions menu, with the completion at highlight highlighted."
  [ctx completions highlight]
  (when (seq completions)
    [:div.command-matches-container.panel.blue-shade (on ctx :completions)
     [:ul.command-matches
      (doall (map-indexed
               (fn [i {:keys [completion-text display-text] :as completion}]
                 [:li.command-match (merge {:key (or completion-text display-text)
                                            :class (when (= i highlight) "highlight")}
                                           (on ctx :completion-match i completion))
                  [:span (on ctx :completion i completion)
                   display-text]])
               completions))]]))
