(ns jinteki.decklist-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [game.test-framework]
   [jinteki.decklist :as decklist]))

(deftest deck-string->list
  (is (= {:cards [{:qty 3 :card "Hedge Fund"}
                  {:qty 2 :card "Ice Wall"}]
          :meta {:title "My deck" :identity "Custom Biotics"}}
         (decklist/deck-string->list
           (str ";; title: My deck\n"
                ";; identity: Custom Biotics\n"
                "3 Hedge Fund\n"
                "2x Ice Wall\n"
                "1 Enigma [id: 01111]\n"
                "not a line\n"
                "99999999999999999999 Too Many\n")))
      "lines without a quantity, with one that doesn't fit, or with [params] are skipped"))

(deftest lookup-deck
  (let [cards (decklist/lookup-deck "Corp" [{:qty 2 :card "Hedge Fund"}
                                           {:qty 1 :card "hedge fund"}
                                           {:qty 1 :card "Hedge"}])]
    (is (= [["Hedge Fund" 2] ["Hedge Fund" 1] ["Hedge Fund" 1]]
           (map (juxt #(get-in % [:card :title]) :qty) cards))
        "a title matches without case, or by the start of one")))

(deftest edit-cards
  (let [identity (decklist/lookup "Corp" {:title "Custom Biotics: Engineered for Success"})
        deck {:identity identity :format "standard" :cards []}
        deck (decklist/add-cards deck "Hedge Fund" "5")]
    (is (= [3] (map :qty (:cards deck))) "up to the card's limit")
    (is (= [2] (map :qty (:cards (update deck :cards decklist/update-decklist-cards identity
                                         {:qty -1 :card (get-in deck [:cards 0 :card])})))))
    (is (empty? (decklist/update-decklist-cards [] identity {:qty -1 :card (get-in deck [:cards 0 :card])}))
        "one less of a card that is gone, after a second quick click")
    (is (nil? (decklist/add-cards deck "Hedge Fund" "x")))
    (is (= [2] (map :qty (:cards (decklist/add-cards deck "Hedge Fund" "-1")))))
    (is (= "3 Hedge Fund" (decklist/deck->str (:cards deck))))
    (testing "text"
      (let [deck (decklist/apply-deck-string deck ";; title: Renamed\n1 Ice Wall")]
        (is (= "Renamed" (:name deck)))
        (is (= [["Ice Wall" 1]] (map (juxt (comp :title :card) :qty) (:cards deck))))))))

(deftest starter-identities
  (doseq [[side title] {"Corp" "The Syndicate: Profit over Principle" "Runner" "The Catalyst: Convention Breaker"}
          :let [offered? (fn [format] (some #{title} (map :title (decklist/side-identities side format))))
                card (decklist/lookup side {:title title})]]
    (is (offered? "system-gateway"))
    (is (not (offered? "standard")))
    (is (= {:banned true} (decklist/format-status "standard" card)))
    (is (not= title (get-in (decklist/change-format {:identity card} "standard") [:identity :title])))))

(deftest the-chosen-match
  (let [matches [{:title "Ice Wall"} {:title "Ice Carver"} {:title "Icebreaker"}]
        chosen #(:title (decklist/chosen-match matches %1 %2))]
    (is (= "Ice Carver" (chosen "ice" 1)) "the highlighted one")
    (is (= "Icebreaker" (chosen "Icebreaker" 0)) "a whole title, wherever it is")
    (is (nil? (chosen "ice" 9)))))

(deftest sort-and-filter
  (let [decks [{:_id "a" :name "b" :date "2026-01-01T00:00:00Z" :identity {:side "Corp"} :format "standard"}
               {:_id "b" :name "A" :date "2026-02-01T00:00:00Z" :identity {:side "Runner"} :format "startup"}]]
    (is (= ["b" "a"] (map :_id (decklist/sort-decks "date-newest" decks))))
    (is (= ["a" "b"] (map :_id (decklist/sort-decks "date-oldest" decks))))
    (is (= ["b" "a"] (map :_id (decklist/sort-decks "name-az" decks))))
    (is (= ["a" "b"] (map :_id (decklist/sort-decks "name-za" decks))))
    (is (= ["b"] (map :_id (decklist/filter-decks (assoc decklist/default-filters :side-filter "Runner") decks))))
    (is (= ["b"] (map :_id (decklist/filter-decks (assoc decklist/default-filters :format-filter "Startup") decks))))))
