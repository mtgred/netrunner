(ns views.utils
  (:require
   #?(:cljs ["@js-joda/locale_en-us" :as js-joda-locale])
   #?(:clj [clojure.core.memoize :as memo])
   [cljc.java-time.format.date-time-formatter :as formatter]
   [cljc.java-time.zone-id :as zone]
   [cljc.java-time.zoned-date-time :as zdt]
   [clojure.string :as str :refer [join]]
   #?(:cljs [goog.object :as gobject])
   [jinteki.i18n :refer [build-msg tr tr-data]]))

(defn on
  "The handlers of an element of a view, as attributes: (on ctx :save) or (on ctx :card card).
  A view only names its elements. Each frontend says what they do, in the :on fn of the ctx it
  gives the view: the SPA answers with React handlers, a /next page with Datastar attributes. nil
  is an element with no handlers."
  [ctx & args]
  (apply (:on ctx) args))

(defn deck-name
  ([deck] (deck-name deck 40))
  ([deck limit]
   (when-let [deck-name (:name deck)]
     (str (str/trim (subs deck-name 0 (min limit (count deck-name))))
          (when (< limit (count deck-name)) "...")))))

(defn valid-email? [email]
  (let [pattern #"[a-z0-9!#$%&'*+/=?^_`{|}~-]+(?:\.[a-z0-9!#$%&'*+/=?^_`{|}~-]+)*@(?:[a-z0-9](?:[a-z0-9-]*[a-z0-9])?\.)+[a-z0-9](?:[a-z0-9-]*[a-z0-9])?"]
    (and (string? email)
         (re-matches pattern (str/lower-case email)))))

(defn notnum->zero
  "A positive number as it is, anything else as zero."
  [input]
  (if (and (number? input) (pos? input)) input 0))

(defn default-deck?
  "Whether deck is the default one of its side and format in the user's options."
  [options deck]
  (let [side (keyword (get-in deck [:identity :side]))
        fmt (keyword (:format deck))]
    (= (:_id deck) (get-in options [:default-decks side fmt]))))

(defn- us-formatter [pattern]
  (-> (formatter/of-pattern pattern)
      (formatter/with-locale #?(:clj java.util.Locale/US
                                :cljs (some-> (gobject/get js-joda-locale "Locale")
                                              (gobject/get "US"))))))

(def ^:private mdy-formatter (us-formatter "MMM d YYYY"))

(def ^:private day-word-with-time-formatter (us-formatter "EEEE, MMM d, YYYY - HH:mm"))

#?(:clj
   (def ^:dynamic *time-zone*
     "The time zone of the dates on a page that the server renders."
     (zone/system-default)))

(defn- local-date
  "date, a zoned date time text, by formatter in the browser's time zone."
  [formatter date]
  (try
    (formatter/format formatter (zdt/with-zone-same-instant (zdt/parse date) #?(:clj *time-zone* :cljs (zone/system-default))))
    (catch #?(:clj Exception :cljs js/Object) _ "dunno")))

(defn mdy-date
  "date as MMM d YYYY, see local-date."
  [date]
  (local-date mdy-formatter date))

(def ^:private iso-ish-formatter (us-formatter "YYYY-MM-dd, HH:mm"))

(defn iso-ish-date
  "date as YYYY-MM-dd, HH:mm, see local-date."
  [date]
  (local-date iso-ish-formatter date))

(defn day-word-date
  "date as EEEE, MMM d, YYYY - HH:mm, see local-date."
  [date]
  (local-date day-word-with-time-formatter date))

(defn card-colors-class
  [palette]
  (when (= "colorblind" palette)
    "card-colors-colorblind"))

(defn card-colors-custom-style
  "Inline style map of card-state CSS custom properties when using the custom palette."
  [{:keys [card-colors card-custom-colors]}]
  (when (= "custom" card-colors)
    (into {} (map (fn [[k v]] [(str "--card-" (name k)) v])) card-custom-colors)))

(defn precon-decklist-links
  "Links to the published decklists of a precon matchup, when it has them"
  [{:keys [corp runner]}]
  (when (and (:decklist corp) (:decklist runner))
    [:span
     [:a {:href (:decklist corp) :target "_blank"} (:name corp)]
     " vs. "
     [:a {:href (:decklist runner) :target "_blank"} (:name runner)]]))

(defn map-longest
  [f default & colls]
  (lazy-seq
    (when (some seq colls)
      (cons
        (apply f (map #(if (seq %) (first %) default) colls))
        (apply map-longest f default (map rest colls))))))

(defn bounded-memoize
  "memoize, but on the JVM it keeps only the n most recently used results, since the server renders
  for every user and game."
  [n f]
  #?(:clj (memo/lru f :lru/threshold n)
     :cljs (memoize f)))

;; Dot definitions
(def zws "\u200B")                  ; zero-width space for wrapping dots
(def influence-dot (str "●" zws))   ; normal influence dot
(def banned-dot (str "✘" zws))      ; on the banned list
(def restricted-dot (str "🦄" zws)) ; on the restricted list
(def alliance-dot (str "○" zws))    ; alliance free-inf dot
(def rotated-dot (str "↻" zws))     ; on the rotation list
(def deck-points-dot (str "❖" zws)) ; costs deck points

(defn banned-span []
  [:span.invalid {:title (tr [:card-browser_removed "Removed"])} " " banned-dot])

(defn restricted-span []
  [:span {:title (tr [:card-browser_restricted "Restricted"])} " " restricted-dot])

(defn rotated-span []
  [:span.casual {:title (tr [:card-browser_rotated "Rotated"])} " " rotated-dot])

(defn deck-points-card-span [points]
  [:span.legal {:title (when points
                         (str (tr [:deck-builder_deck-points "Deck points"]) ": " points))}
   " " deck-points-dot])

(defn- make-dots
  "Returns string of specified dots and number. Uses number for n > 20"
  [dot n]
  (if (<= 20 n)
    (str n dot)
    (join (conj (repeat n dot) ""))))

(defn influence-dots
  "Returns a string with UTF-8 full circles representing influence."
  [num]
  (make-dots influence-dot num))

(defn alliance-dots
  [num]
  (make-dots alliance-dot num))

(defn dots-html
  "Make a hiccup-ready vector for the specified dot and cost-map (influence or mwl)"
  [dot cost-map]
  (for [factionkey (sort (keys cost-map))]
    ^{:key factionkey}
    [:span.influence {:class (name factionkey)} (make-dots dot (factionkey cost-map))]))

(defn faction-icon
  [faction id]
  (letfn [(icon-span [css-faction]
            [:span.faction-icon {:class css-faction
                                 :title (str faction " - " id)}])]
    (case faction
      "Adam" (icon-span "adam")
      "Anarch" (icon-span "anarch")
      "Apex" (icon-span "apex")
      "Criminal" (icon-span "criminal")
      "Haas-Bioroid" (icon-span "hb")
      "Jinteki" (icon-span "jinteki")
      "NBN" (icon-span "nbn")
      "Shaper" (icon-span "shaper")
      "Sunny Lebeau" (icon-span "sunny")
      "Weyland Consortium" (icon-span "weyland")
      "Neutral" [:span.side ""]
      [:span.side "(Unknown)"])))

(defn regex-escape
  "Escape characters in a string which have special meanings in regexes"
  [string]
  (let [special-chars ".*+?[](){}^$"
        escaped-chars (map #(str "\\" %) special-chars)
        regex-escape-smap (zipmap special-chars escaped-chars)]
    (->> string
         (replace regex-escape-smap)
         (reduce str))))

(def icon-patterns
  "A sequence of icon pattern pairs consisting of an regex, used to match icon
  codes, and the span fragment that should replace it"
  (letfn [(span-of [icon] [:span {:class (str "anr-icon " icon) :title (str " " icon) :aria-label (str icon) :role "img" }])
          (regex-of [icon-code] (re-pattern (str "(?i)" (regex-escape icon-code))))]
    (->> {"[credit]" "credit"
          "[credits]" "credit"
          "[c]" "credit"
          "[recurring credit]" "recurring-credit"
          "[recurring credits]" "recurring-credit"
          "[recurring-credit]" "recurring-credit"
          "[recurring-credits]" "recurring-credit"
          "[click]" "click"
          "[clicks]" "click"
          "1[memory unit]" "mu1"
          "1[mu]" "mu1"
          "2[memory unit]" "mu2"
          "2[mu]" "mu2"
          "3[memory unit]" "mu3"
          "3[mu]" "mu3"
          "[memory unit]" "mu"
          "[mu]" "mu"
          "[link]" "link"
          "[l]" "link"
          "[subroutine]" "subroutine"
          "[trash]" "trash"
          "[t]" "trash"
          "[adam]" "adam"
          "[anarch]" "anarch"
          "[apex]" "apex"
          "[criminal]" "criminal"
          "[hb]" "haas-bioroid"
          "[haas-bioroid]" "haas-bioroid"
          "[jinteki]" "jinteki"
          "[nbn]" "nbn"
          "[shaper]" "shaper"
          "[sunny]" "sunny"
          "[weyland]" "weyland-consortium"
          "[weyland-consortium]" "weyland-consortium"}
      (map (fn [[k v]] [(regex-of k) (span-of v)]))
      (sort-by (comp count str first) >))))

(defn replace-in-element
  "Given a string element, split that string on `regex`, then replace the
  matches removed by split with `replacement`. The replacement is performed by
  interleaving `replacement`s into the context and dropping the last one as
  interleave always weaves in excess"
  [element [regex replacement]]
  (if (string? element)
    (let [context #?(:clj (.split ^java.util.regex.Pattern regex ^String element -1)
                     :cljs (.split element regex))
          replacements (repeat replacement)]
      (->> (interleave context replacements)
           (drop-last)
           (filter not-empty)))
    [element]))

(defn replace-in-fragment
  "Map `replace-in-element` over each element of a fragment, and concatenate
  each returned fragment to flatten the sequence"
  [fragment substitution]
  (reduce concat (map #(replace-in-element % substitution) fragment)))

(defn set-react-key
  "Given a reagent-style HTML element, set the :key attribute of the element"
  [n elem]
  (let [head (first elem)
        attr (if (map? (second elem)) (second elem) {})
        tail (if (map? (second elem)) (drop 2 elem) (drop 1 elem))]
  (into [] (concat [head (merge attr {:key n})] tail))))

(defn render-fragment-impl
  "Run replacements for each [regex replacement] pair in patterns over a
  fragment, and index each HTML element in the return fragment with the :key
  attribute as required by React"
  [fragment patterns]
  (let [counter (atom 0)
        set-next-key (fn [elem] (set-react-key (do (swap! counter inc) @counter) elem))]
    (->> (reduce replace-in-fragment fragment patterns)
         (map #(if (vector? %)
                 (set-next-key %)
                 %))
         (into []))))

(def render-fragment
  "render-fragment-impl, for the logs of about 110 games: a line has up to 4 results of about 1 KB,
  and a board has its whole log."
  (bounded-memoize 100000 render-fragment-impl))

(defn render-input
  "Sanitize inputs into fragments before processing them with render-fragment"
  [input patterns]
  (cond
    (map? input)
    (if-let [raw (:raw-text input)]
      [:<> raw]
      (render-fragment [:<> (or (build-msg input) (some-> (:msg/type input) name))] patterns))
    (not (or (string? input) (vector? input)))
    [:<>]
    :else
    (let [fragment (if (string? input) [:<> input] input)]
      (render-fragment fragment patterns))))

(defn render-icons
  "Render all icons in a given text or HTML fragment input"
  [input]
  (render-input input icon-patterns))

(defn card-patterns
  "A sequence of card pattern pairs consisting of a regex, used to match a card
  name in text, and the span fragment that should replace it. cards is by title."
  [cards]
  (letfn [(span-of [title tr-title] [:span {:class "fake-link" :data-card-title title} (or tr-title title)])
          (pattern-of [title] #?(:clj (re-pattern (java.util.regex.Pattern/quote title)) :cljs title))]
    (mapv (fn [[title span]] [(pattern-of title) span])
     (distinct (concat
     (->> (vals cards)
          (remove :replaced_by)
          (filter :title)
          (map (fn [c] [(:title c) (span-of (:title c) (tr-data :title c))]))
          (sort-by (comp count str first) >))
     (->> (vals cards)
          (remove :replaced_by)
          (filter :title)
          (map (fn [c] [(tr-data :title c) (span-of (:title c) (tr-data :title c))]))
          (sort-by (comp count str first) >)))))))

(def special-patterns
  (letfn [(regex-of [icon-code] (re-pattern (str "(?i)" (regex-escape icon-code))))]
    (->> {"[hr]" [:hr]
          "[br]" [:br]
          "[!]" [:div.smallwarning "!"]}
      (map (fn [[k v]] [(regex-of k) v]))
      (sort-by (comp count str first) >))))

(defn render-message
  "Render icons, cards and special codes in a message"
  [card-patterns input]
  (-> input
      (render-input card-patterns)
      (render-icons)
      (render-input special-patterns)))

(defn- wrap-timestamp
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
(def ^:private player-highlight-patterns (bounded-memoize 10000 player-highlight-patterns-impl))

(defn render-player-highlight
  ([message corp runner] (render-player-highlight message corp runner nil))
  ([message corp runner timestamp]
  (render-input message (player-highlight-patterns corp runner timestamp))))

(defn player-highlight-class [option]
  (when (= "blue-red" option)
    "log-player-highlight-red-blue"))

#?(:clj
   (defn- split-with-groups
     "Like JS String.split with a regex: the text between matches, with each match's groups in
     between."
     [pattern text]
     (let [m (re-matcher pattern text)]
       (loop [parts [] start 0]
         (if (.find m)
           (recur (into (conj parts (subs text start (.start m)))
                        (map #(.group m (int %)) (range 1 (inc (.groupCount m)))))
                  (.end m))
           (conj parts (subs text start)))))))

(defn- apply-single-tag
  "Split text on <tag-name>content</tag-name> pairs. Returns a vector of
  surrounding text and [tag-kw (render-fn content)] elements."
  [tag-name tag-kw render-fn text]
  (let [pattern (re-pattern (str "(?s)<" tag-name ">(.*?)</" tag-name ">"))
        parts #?(:clj (split-with-groups pattern text)
                 :cljs (vec (.split text pattern)))]
    (loop [result [] parts parts is-content false]
      (if (empty? parts)
        result
        (let [part (first parts)]
          (recur
            (cond
              is-content  (conj result [tag-kw (render-fn part)])
              (seq part)  (conj result part)
              :else       result)
            (rest parts)
            (not is-content)))))))

(defn- expand-tag
  "Expand a single html tag and render the content"
  [tag-name tag-kw segs]
  (mapcat #(if (string? %) (apply-single-tag tag-name tag-kw render-icons %) [%]) segs))

(defn render-safe-html
  "Convert a safe subset of HTML tags found in card text to Reagent elements,
  applying icon rendering to all text segments. Only handles the four tags
  present in NetrunnerDB card data: <strong>, <em>, <ul>, <li>."
  [text]
  (when (string? text)
    (->> (apply-single-tag "ul" :ul #(into [:ul] (apply-single-tag "li" :li render-icons %)) text)
         (expand-tag "strong" :strong)
         (expand-tag "em" :em)
         (map #(if (string? %) (render-icons %) %))
         (into [:<>]))))
