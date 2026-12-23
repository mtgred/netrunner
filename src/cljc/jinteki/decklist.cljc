(ns jinteki.decklist
  "Decklists as the deck builder has them: parsing text to cards, looking cards up, editing the
  cards of a deck, and filtering and sorting a deck collection."
  (:require
   [clojure.string :as str]
   [jinteki.cards :refer [all-cards insert-starter-ids]]
   [jinteki.i18n :refer [tr tr-data]]
   [jinteki.utils :refer [INFINITY buildable-format->slug safe-divide str->int]]
   [jinteki.validator :as validator]))

(defn- in-format
  "What card has about format. The server's cards don't have the marks of the starter identities."
  [card format]
  (get-in (first (insert-starter-ids [card])) [:format (keyword format)]))

(defn- format-status-impl
  [format card]
  (or (in-format card format) "unknown"))

(def format-status (fnil format-status-impl :standard {}))

(defn identical-cards?
  [cards]
  (let [name (:title (first cards))]
    (every? #(= (:title %) name) cards)))

(defn no-inf-cost?
  [identity card]
  (or (= (:faction card) (:faction identity))
      (= 0 (:factioncost card))
      (= INFINITY (validator/id-inf-limit identity))))

(defn take-best-card
  "Returns a non-rotated card from the list of cards or a random rotated card from the list"
  [cards]
  (let [non-rotated (filter #(not (:rotated %)) cards)]
    (if (not-empty non-rotated)
      (first non-rotated)
      (first cards))))

(defn filter-title [query cards]
  (if (empty? query)
    cards
    (let [lcquery (str/lower-case query)]
      (filter #(or (str/includes? (str/lower-case (:title %)) lcquery)
                   (str/includes? (str/lower-case (tr-data :title %)) lcquery)
                   (str/includes? (:normalizedtitle %) lcquery))
              cards))))

(defn filter-exact-title [query cards]
  (filter #(or (= (str/lower-case (:title % "")) query)
               (= (:normalizedtitle %) query))
          cards))

(defn lookup
  "Lookup the card title (query) looking at all cards on specified side"
  [side card]
  (let [id (:id card)
        cards (filter #(= (:side %) side) (vals @all-cards))
        first-id (first (filter #(= id (:code %)) cards))]
    (if (and id first-id)
      first-id
      (let [q (str/lower-case (:title card ""))
            exact-matches (filter-exact-title q cards)]
        (if (not-empty exact-matches)
          (take-best-card exact-matches)
          (loop [i 2
                 matches cards]
            (let [subquery (subs q 0 (min i (count q)))]
              (cond
                (zero? (count matches))
                card

                (or (= (count matches) 1) (identical-cards? matches))
                (take-best-card matches)

                (<= i (count (:title card)))
                (recur (inc i) (filter-title subquery matches))

                :else
                card))))))))

(defn build-identity-name
  [title setname]
  (if setname
    (str title " (" setname ")")
    title))

(defn parse-identity
  "Parse an id to the corresponding card map"
  [{:keys [side title setname]}]
  (if (empty? title)
    {:display-name "Missing Identity"}
    (let [card (or (@all-cards title) (lookup side {:title title}))]
      (assoc card :display-name (build-identity-name (tr-data :title card) setname)))))

(defn add-params-to-card
  "Add art and id parameters to a card hash"
  [card id art]
  (-> card
      (assoc :art art)
      (assoc :id id)))

(defn- clean-param
  "Parse card parameter key value pairs from a string"
  [param]
  (if (and param
           (= 2 (count param)))
    (let [[k v] (map str/trim param)
          allowed-keys ["id" "art"]]
      (if (some #{k} allowed-keys)
        [(keyword k) v]
        nil))
    nil))

(defn- param-reducer
  [acc param]
  (if param
    (assoc acc (first param) (second param))
    acc))

(defn- add-params
  "Parse a string of parameters and add them to a map"
  [result params-str]
  (if params-str
    (let [params-groups (str/split params-str #"\,")
          params-all (map #(str/split % #":") params-groups)
          params-clean (map #(clean-param %) params-all)]
      (reduce param-reducer result params-clean))
    result))

(defn parse-line
  "Parse a single line of a deck string"
  [line]
  (let [clean (str/trim line)
        [_ qty-str card-name card-params] (re-matches #"(\d+)[^\s]*\s+(([^\[]+)|(\[(.*)\]))" clean)
        qty (when qty-str #?(:clj (parse-long qty-str) :cljs (str->int qty-str)))]
    (if (and qty card-name)
      (let [result (assoc {} :qty qty :card (str/trim card-name))]
        (add-params result card-params))
      nil)))

(defn- parse-meta-line
  "Parse a ;; key: value metadata line. Returns [keyword value] or nil."
  [line]
  (when-let [[_ k v] (re-matches #";;\s*(identity|identity-code|title|notes)\s*:\s*(.+)" (str/trim line))]
    [(keyword k) (str/trim v)]))

(defn- line-reducer
  "Reducer function to parse lines in a deck string"
  [acc line]
  (if-let [card (parse-line line)]
    (update acc :cards conj card)
    (if-let [[k v] (parse-meta-line line)]
      (assoc-in acc [:meta k] v)
      acc)))

(defn deck-string->list
  "Turn a raw deck string into a map of {:cards [...] :meta {...}}"
  [deck-string]
  (reduce line-reducer {:cards [] :meta {}} (str/split-lines deck-string)))

(defn collate-deck
  "Takes a list of {:qty n :card title} and returns list of unique titles and summed n for same title"
  [card-list]
  ;; create a backing map of title to {:qty n :card title}
  (letfn [(duphelper [currmap line]
            (let [title (:card line)
                  curr-qty (get-in currmap [title :qty] 0)
                  line (update line :qty #(+ % curr-qty))]
              (assoc currmap title line)))]
    (vals (reduce duphelper {} card-list))))

(defn lookup-deck
  "Takes a list of {:qty n :card title} and looks up each title and replaces it with the corresponding cardmap"
  [side card-list]
  (let [card-list (collate-deck card-list)]
    ;; lookup each card and replace title with cardmap, excluding identities
    (->> card-list
         (map #(assoc % :card (lookup side (assoc % :title (:card %)))))
         (remove #(= (:type (:card %)) "Identity")))))

(defn process-cards-in-deck
  "Process the raw deck from the database into a more useful format"
  [deck]
  (if (:parsed? deck)
    deck
    (let [cards (lookup-deck (:side (:identity deck)) (:cards deck))]
      (assoc deck :cards cards :parsed? true))))

(defn- add-deck-name
  [all-titles card]
  (let [card-title (:title card)
        indexes (keep-indexed #(if (= %2 card-title) %1 nil) all-titles)
        dups (> (count indexes) 1)
        display-title (tr-data :title card)
        setname (:setname card)]
    (if dups
      (assoc card :display-name (str display-title " (" setname ")"))
      (assoc card :display-name display-title))))

(defn- insert-params
  "Add card parameters into the string representation"
  [card]
  (let [id (:id card)
        art (:art card)]
    (if (or id art)
      (str " ["
           (when id (str "id: " id))
           (when (and id art) ", ")
           (when art (str "art: " art))
           "]")
      "")))

(defn deck->str
  "The deck's cards as decklist text."
  [cards]
  (str/join "\n"
            (for [line cards]
              (str (:qty line) " "
                   (get-in line [:card :title])
                   (insert-params line)))))

(defn legal-in-format
  [card format]
  (or (= "casual" format)
      (:legal (in-format card format))))

(defn side-identities [side format]
  (let [cards (->> (vals @all-cards)
                   (filter #(and (= (:side %) side)
                                 (= (:type %) "Identity")
                                 (legal-in-format % format))))
        all-titles (map :title cards)
        add-deck (partial add-deck-name all-titles)]
    (map add-deck cards)))

(defn change-format
  "The deck in new-format, with the side's first identity there when its own isn't legal in it."
  [deck new-format]
  (let [deck (assoc deck :format new-format)]
    (if (legal-in-format (:identity deck) new-format)
      deck
      (if-let [new-id (first (sort-by :title (side-identities (get-in deck [:identity :side]) new-format)))]
        (assoc deck :identity new-id)
        deck))))

(defn new-deck
  "A new deck to edit, with the side's first identity in the format when id is nil."
  ([side] (new-deck side (tr [:deck-builder_new-deck "New Deck"]) "standard" [] nil))
  ([side name format cards id]
   {:name name
    :cards cards
    :parsed? true
    :identity (or id (first (sort-by :title (side-identities side format))))
    :format format
    :new true}))

(defn name-copy [deck]
  (let [deckname (:name deck)
        suffix (tr [:deck-builder_deck-copy-suffix "copy"])
        pattern (re-pattern (str "(.*)\\-" suffix "(\\d*)$"))]
    (if-let [[_ basename num] (re-find pattern deckname)]
      (str basename "-" suffix (if (str/blank? num) 1 (-> num str->int inc)))
      (str deckname "-" suffix))))

(defn copy-deck [deck]
  (new-deck (:side (:identity deck)) (name-copy deck) (:format deck) (:cards deck) (:identity deck)))

(defn distinct-by [f coll]
  (letfn [(step [xs seen]
            (lazy-seq (when-let [[x & more] (seq xs)]
                        (let [k (f x)]
                          (if (seen k)
                            (step more seen)
                            (cons x (step more (conj seen k))))))))]
    (step coll #{})))

(defn match
  "The first 10 cards the identity allows whose title has query."
  [identity query]
  (->> (vals @all-cards)
       (filter #(validator/allowed? % identity))
       (distinct-by :title)
       (filter-title query)
       (take 10)))

(defn chosen-match
  "The card of matches whose title is query, else the one at selected."
  [matches query selected]
  (or (some #(when (= query (:title %)) %) matches)
      (nth matches selected nil)))

(defn update-decklist-cards
  "cards with edit's :qty more of its :card, between 0 and the card's limit."
  [cards identity edit]
  (let [card (:card edit)
        max-qty (:deck-limit card 3)
        cards (vec cards)
        match? (fn [idx item]
                 (when (= (str/lower-case (get-in item [:card :title] ""))
                          (str/lower-case (:title card "")))
                   idx))
        existing-line-idx (first (keep-indexed match? cards))
        existing-line (when existing-line-idx
                        (nth cards existing-line-idx))
        new-qty (+ (or (:qty existing-line) 0) (:qty edit))
        draft-id (validator/draft-id? identity)]
    (vec
      (cond
        (and existing-line-idx
             (not draft-id)
             (> new-qty max-qty))
        (update cards existing-line-idx assoc :qty max-qty)

        (and existing-line-idx
             (not (pos? new-qty)))
        (concat (subvec cards 0 existing-line-idx)
                (subvec cards (inc existing-line-idx)))

        existing-line-idx
        (update cards existing-line-idx assoc :qty new-qty)

        (pos? new-qty)
        (concat cards [{:qty new-qty
                        :card card}])

        :else
        cards))))

(defn add-cards
  "deck with qty, a string, of the card titled title, or nil when qty isn't a number."
  [deck title qty]
  (let [qty (some->> qty str/trim (re-find #"^-?\d{1,9}") parse-long)
        card (first (filter #(= title (:title %)) (match (:identity deck) title)))
        best-card (when card (lookup (:side card) card))]
    (when (and qty best-card)
      (update deck :cards update-decklist-cards (:identity deck)
              {:qty (min qty (:deck-limit best-card 3)) :card best-card}))))

(defn- lookup-identity-by-code
  "Look up an identity card by card code and side. Returns nil if not found or not an identity."
  [side code]
  (first (filter #(and (= (:code %) code) (= (:type %) "Identity") (= (:side %) side))
                 (vals @all-cards))))

(defn- lookup-identity-by-title
  "Look up an identity card by title for the given side.
   Supports partial/substring matching like card lookup. Returns nil if no unique match."
  [side title]
  (let [idents (filter #(and (= (:side %) side) (= (:type %) "Identity"))
                       (vals @all-cards))
        q (str/lower-case title)
        exact (filter-exact-title q idents)]
    (if (not-empty exact)
      (take-best-card exact)
      (loop [i 2
             matches idents]
        (let [subquery (subs q 0 (min i (count q)))]
          (cond
            (zero? (count matches)) nil
            (or (= (count matches) 1) (identical-cards? matches)) (take-best-card matches)
            (<= i (count title)) (recur (inc i) (filter-title subquery matches))
            :else nil))))))

(defn parse-deck-string
  "Parses a deck string. Returns {:cards [...] :identity <card-or-nil> :title <str-or-nil> :notes <str-or-nil>}"
  [side deck-string]
  (let [{:keys [cards meta]} (deck-string->list deck-string)
        parsed-cards (lookup-deck side cards)
        found-identity (or (when-let [c (:identity-code meta)]
                             (lookup-identity-by-code side c))
                           (when-let [t (:identity meta)]
                             (lookup-identity-by-title side t)))]
    {:cards parsed-cards
     :identity found-identity
     :title (:title meta)
     :notes (:notes meta)}))

(defn apply-deck-string
  "deck with the cards of text, and the identity, name and notes its ;; lines give."
  [deck text]
  (let [{:keys [cards identity title notes]} (parse-deck-string (get-in deck [:identity :side]) text)]
    (cond-> (assoc deck :cards cards)
      identity (assoc :identity (assoc identity :display-name (build-identity-name (tr-data :title identity) (:setname identity))))
      title (assoc :name title)
      notes (assoc :notes notes))))

(defn deck-for-db
  "deck as the deck handlers take it: cards and identity by title."
  [deck]
  (let [cards (for [card (:cards deck)
                    :when (get-in card [:card :title])]
                (cond-> {:qty (:qty card)
                         :card (get-in card [:card :title])}
                  (contains? card :id) (assoc :id (:id card))
                  (contains? card :art) (assoc :art (:art card))))]
    (-> deck
        (dissoc :stats :new :parsed?)
        (assoc :cards cards :identity (select-keys (:identity deck) [:title :side :code])))))

(def all-sides-filter "Any Side")
(def all-factions-filter "Any Faction")
(def all-formats-filter "Any Format")
(def default-sort-order "date-newest")

(def all-sort-orders
  [default-sort-order "date-oldest" "name-az" "name-za"
   "win-rate" "games-played"])

(def default-filters
  {:side-filter all-sides-filter
   :faction-filter all-factions-filter
   :format-filter all-formats-filter
   :sort-order default-sort-order})

(defn sort-decks [sort-order decks]
  (case sort-order
    "date-newest"  (sort-by (juxt :date :_id) #(compare %2 %1) decks)
    "date-oldest"  (sort-by (juxt :date :_id) compare decks)
    "name-az"      (sort-by #(str/lower-case (or (:name %) "")) decks)
    "name-za"      (sort-by #(str/lower-case (or (:name %) "")) #(compare %2 %1) decks)
    "win-rate"     (sort-by #(let [s (:stats %)
                                   w (or (:wins s) 0)
                                   l (or (:loses s) 0)]
                               (safe-divide w (+ w l))) > decks)
    "games-played" (sort-by #(let [s (:stats %)]
                               (or (:games-started s) -1)) > decks)
    (sort-by (juxt :date :_id) #(compare %2 %1) decks)))

(defn filtered?
  [{:keys [side-filter faction-filter format-filter]}]
  (not (and (= all-sides-filter side-filter)
            (= all-factions-filter faction-filter)
            (= all-formats-filter format-filter))))

(defn filter-decks
  "The decks in the side, faction and format filters."
  [{:keys [side-filter faction-filter format-filter]} decks]
  (cond->> decks
    (not= all-sides-filter side-filter) (filter #(= (get-in % [:identity :side]) side-filter))
    (not= all-factions-filter faction-filter) (filter #(= (get-in % [:identity :faction]) faction-filter))
    (not= all-formats-filter format-filter) (filter #(= (:format %) (buildable-format->slug format-filter)))))
