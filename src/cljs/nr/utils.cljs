(ns nr.utils
  (:require
   ["@js-joda/locale_en-us" :as js-joda-locale]
   [cljc.java-time.format.date-time-formatter :as formatter]
   [cljc.java-time.zoned-date-time :as zdt]
   [cljc.java-time.zone-id :as zone]
   [clojure.string :refer [join] :as s]
   [jinteki.i18n :refer [build-msg tr tr-span tr-data]]
   [goog.object :as gobject]
   [goog.string :as gstring]
   [goog.string.format]
   [nr.appstate :refer [app-state]]
   [reagent.dom :as rd]
   [reagent.dom.server :as rdom-server]
   [views.utils :refer [regex-escape render-input render-icons]]))

;; Shared function options
(defn toastr-options
  "Function that generates the correct toastr options for specified settings"
  [options]
  (js-obj "closeButton" (:close-button options false)
          "debug" false
          "newestOnTop" false
          "progressBar" false
          "positionClass" "toast-card"
          ;; preventDuplicates - identical toasts don't stack when the property is set to true.
          ;; Duplicates are matched to the previous toast based on their message content.
          "preventDuplicates" (:prevent-duplicates options true)
          "onclick" nil
          "showDuration" 300
          "hideDuration" 1000
          ;; timeOut - how long the toast will display without user interaction
          "timeOut" (:time-out options 3000)
          ;; extendedTimeOut - how long the toast will display after a user hovers over it
          "extendedTimeOut" (:time-out options 1000)
          "showEasing" "swing"
          "hideEasing" "linear"
          "showMethod" "fadeIn"
          "hideMethod" "fadeOut"
          "tapToDismiss" (:tap-to-dismiss options true)))

(defn non-game-toast
  "Display a toast warning with the specified message."
  ([msg toast-type] (non-game-toast msg toast-type nil))
  ([msg toast-type options]
   (set! (.-options js/toastr) (toastr-options options))
   (let [f (aget js/toastr toast-type)]
     (f msg))))

(defn tr-non-game-toast
  "Display a toast warning with the specified translation vector."
  ([tr-vec toast-type] (tr-non-game-toast tr-vec toast-type nil))
  ([tr-vec toast-type options] (tr-non-game-toast tr-vec nil toast-type options))
  ([tr-vec tr-params toast-type options]
   (set! (.-options js/toastr) (toastr-options options))
   (let [f (aget js/toastr toast-type)
         msg (rdom-server/render-to-string (tr-span tr-vec tr-params))]
     (f msg))))

(defn scroll-to-bottom!
  "Scrolls an element to the bottom of its content. Does nothing when el is nil."
  [el]
  (when el
    (set! (.-scrollTop el) (.-scrollHeight el))))

(defn map-longest
  [f default & colls]
  (lazy-seq
    (when (some seq colls)
      (cons
        (apply f (map #(if (seq %) (first %) default) colls))
        (apply map-longest f default (map rest colls))))))

(defn card-patterns-impl
  "A sequence of card pattern pairs consisting of a regex, used to match a card
  name in text, and the span fragment that should replace it"
  []
  (letfn [(span-of [title tr-title] [:span {:class "fake-link" :data-card-title title} (or tr-title title)])]
    (distinct (concat
     (->> (:all-cards-and-flips @app-state)
          (vals)
          (remove :replaced_by)
          (filter :title)
          (map (fn [c] [(:title c) (span-of (:title c) (tr-data :title c))]))
          (sort-by (comp count str first) >))
     (->> (:all-cards-and-flips @app-state)
          (vals)
          (remove :replaced_by)
          (filter :title)
          (map (fn [c] [(tr-data :title c) (span-of (:title c) (tr-data :title c))]))
          (sort-by (comp count str first) >))))))

(def card-patterns-memo (memoize card-patterns-impl))
(defn card-patterns [] (card-patterns-memo (:cards-loaded @app-state)))

(defn contains-card-pattern-impl
  "A card pattern regex, used to match a card name in text to check if the rest
  of the text should be tested as one pass is far faster than 1500 passes"
  []
  (re-pattern
    (->> (:all-cards-and-flips @app-state)
         (vals)
         (filter #(not (:replaced_by %)))
         (map (fn [k] (join "|" (map regex-escape (distinct [(:title k) (tr-data :title k)])))))
         (join "|"))))

(def contains-card-pattern-memo (memoize contains-card-pattern-impl))
(defn contains-card-pattern [] (contains-card-pattern-memo (:cards-loaded @app-state)))

(def special-patterns
  (letfn [(regex-of [icon-code] (re-pattern (str "(?i)" (regex-escape icon-code))))]
    (->> {"[hr]" [:hr]
          "[br]" [:br]
          "[!]" [:div.smallwarning "!"]}
      (map (fn [[k v]] [(regex-of k) v]))
      (sort-by (comp count str first) >))))

(defn render-cards
  "Render all cards in a given text or HTML fragment input"
  [input]
  (render-input input (card-patterns)))

(defn render-specials
  "Render all special codes in a given text or HTML fragment input"
  [input]
  (render-input input special-patterns))

(defn render-message
  "Render icons, cards and special codes in a message"
  [input]
  (render-specials (render-icons (render-cards input))))

(defn wrap-timestamp
  [element timestamp]
  (if (some? timestamp)
    [:div.timestamp-wrapper-system element [:span.timestamp.timestamp-system timestamp]]
    element))

(defn- player-highlight-patterns-impl [corp runner timestamp]
  (letfn [(regex-of [player-name] (re-pattern (str "^" (regex-escape player-name))))]
    (->> {corp (wrap-timestamp [:span.corp-username corp] timestamp)
          runner (wrap-timestamp [:span.runner-username runner] timestamp)}
         (filter (fn [[k _]] (not-empty k)))
         (mapcat (fn [[k v]] [[(regex-of k) v]
                              [(regex-of (str "[!]" k)) [:<> [:div.smallwarning "!"] v]]]))
         (sort-by (comp count str first) >))))
(def player-highlight-patterns (memoize player-highlight-patterns-impl))

(defn render-player-highlight
  ([message corp runner] (render-player-highlight message corp runner nil))
  ([message corp runner timestamp]
  (render-input message (player-highlight-patterns corp runner timestamp))))

(defn player-highlight-option-class []
  (when (= "blue-red" (get-in @app-state [:options :log-player-highlight]))
    "log-player-highlight-red-blue"))

(defn card-colors-class
  [palette]
  (when (= "colorblind" palette)
    "card-colors-colorblind"))

(defn card-colors-custom-style
  "Inline style map of card-state CSS custom properties when using the custom palette."
  [{:keys [card-colors card-custom-colors]}]
  (when (= "custom" card-colors)
    (into {} (map (fn [[k v]] [(str "--card-" (name k)) v])) card-custom-colors)))

(defn cond-button
  "Conditional button component. Renders enabled/disabled button based on condition.
  Accepts optional attributes map to merge into button element."
  ([text cond f]
   (cond-button text cond f nil))
  ([text cond f attrs]
   (if cond
     [:button (merge {:on-click f :key text} attrs) text]
     [:button.disabled (merge {:key text} attrs) text])))

(defn precon-decklist-links
  "Links to the published decklists of a precon matchup, when it has them"
  [{:keys [corp runner]}]
  (when (and (:decklist corp) (:decklist runner))
    [:span
     [:a {:href (:decklist corp) :target "_blank"} (:name corp)]
     " vs. "
     [:a {:href (:decklist runner) :target "_blank"} (:name runner)]]))

(defn checkbox-button [on-text off-text on-cond f]
  (if on-cond
    [:button.on {:on-click f :key on-text} on-text]
    [:button.off {:on-click f :key off-text} off-text]))

(defn focus-on-mount
  "Reagent :ref callback that focuses the element once it mounts. Pass it as a stable
   var, never as an inline fn, so React only invokes it once on mount instead of every render."
  [el]
  (when el (.focus el)))

(defn tristate-button [on-text off-text on-cond disable-cond f]
  (let [text (if on-cond on-text off-text)]
    (if disable-cond
      [:button.disabled {:key text} text]
      (if on-cond
        [:button.on {:on-click f :key text} text]
        [:button.off {:on-click f :key text} text]))))

(defn notnum->zero
  "Converts a non-positive-number value to zero.  Returns the value if already a number"
  [input]
  (if (pos? (int input)) input 0))

(defn safe-divide
  "Divide two numbers iff the second number is positive"
  [num1 num2]
  (if (pos? num2) (/ (double num1) (double num2)) 0.0))

(defn num->percent
  "Converts an input number to a percent of the second input number for display"
  [num1 num2]
  (if (zero? num2)
    "0"
    (gstring/format "%.0f" (* 100 (float (/ num1 num2))))))

(defn set-scroll-top
  "Set the scrollTop parameter of a DOM node"
  [node scroll-top]
  (when node
    (set! (.-scrollTop node) scroll-top)))

(defn store-scroll-top
  "Store the scrollTop parameter of a DOM node in an atom"
  [node scroll-top-atom]
  (when node
    (let [h (.-scrollTop node)]
      (reset! scroll-top-atom h))))

(defn image-or-face [card]
  (cond
    (:images card) (:images card)
    (:face card) (get-in card [:faces (:face card) :images])
    :else (get-in card [:faces :front :images])))

(defn time-span-string [delta]
  (let [days (Math/floor (/ delta (* 60 60 24)))
        delta (mod delta (* 60 60 24))
        hours (Math/floor (/ delta (* 60 60)))
        delta (mod delta (* 60 60))
        minutes (Math/floor (/ delta (* 60)))
        delta (mod delta 60)
        seconds (Math/floor delta)]
    (cond
      (pos? days) (str days " days, " hours " hours")
      (pos? hours) (str hours " hours, " minutes " minutes")
      (pos? minutes) (str minutes " minutes, " seconds " seconds")
      :else (str seconds " seconds"))))

(def mdy-formatter
  (-> (formatter/of-pattern "MMM d YYYY")
      (formatter/with-locale
        (some-> (gobject/get js-joda-locale "Locale")
                (gobject/get "US")))))

(def day-word-with-time-formatter
  (-> (formatter/of-pattern "EEEE, MMM d, YYYY - HH:mm")
      (formatter/with-locale
        (some-> (gobject/get js-joda-locale "Locale")
                (gobject/get "US")))))

(def ISO-ish-formatter
  (-> (formatter/of-pattern "YYYY-MM-dd, HH:mm")
      (formatter/with-locale
        (some-> (gobject/get js-joda-locale "Locale")
                (gobject/get "US")))))

(defn format-zoned-date-time
  "Formats a date string with trailing Z"
  [formatter date]
    (formatter/format formatter (zdt/parse date)))

(defn format-date-time
  "Formats a date time string into a local time string"
  [formatter date]
  (try
    (let [parsed (zdt/parse date)
          default-zone (zone/system-default)
          local-time (zdt/with-zone-same-instant parsed default-zone)]
      (formatter/format formatter local-time))
    (catch js/Object e "dunno")))
