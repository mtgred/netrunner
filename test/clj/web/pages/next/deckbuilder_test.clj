(ns web.pages.next.deckbuilder-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [jinteki.decklist :as decklist]
   [jinteki.settings :as settings]
   [web.decks :as decks]
   [web.pages.next.deckbuilder :as deckbuilder]
   [web.pages.next.html :as html]
   [web.pages.next.test-helpers :refer [answer on-page one-at-a-time unhandled-throws]]))

(use-fixtures :each one-at-a-time unhandled-throws)

(def ^:private corp-deck
  (decklist/process-cards-in-deck
    {:_id "corp" :name "Weyland Rush" :format "standard" :date "2026-01-02T00:00:00Z"
     :identity (decklist/parse-identity {:side "Corp" :title "Custom Biotics: Engineered for Success"})
     :cards [{:qty 3 :card "Hedge Fund"} {:qty 2 :card "Ice Wall"} {:qty 1 :card "No Such Card"}]
     :notes "some notes"
     :stats {:games-started 3 :games-completed 2 :wins 1 :loses 1}
     :status {:standard {:legal true}}}))

(def ^:private runner-deck
  (decklist/process-cards-in-deck
    {:_id "runner" :name "Runner deck" :format "startup" :date "2026-02-02T00:00:00Z"
     :identity (decklist/parse-identity {:side "Runner" :title "The Professor: Keeper of Knowledge"})
     :cards [{:qty 1 :card "Corroder"}]}))

(defn- app [page]
  (merge @#'deckbuilder/initial-state
         {:user {:username "builder" :options {}}
          :options (assoc-in (settings/defaults) [:default-decks :Corp :standard] "corp")
          :decks [corp-deck runner-deck]
          :decks-loaded true}
         page))

(def ^:private states
  {:list {}
   :logged-out {:user nil}
   :selected {:deck corp-deck :show-credit-cost true :show-mu-cost true}
   :runner {:deck runner-deck}
   :filtered {:side-filter "Runner" :sort-order "name-az"}
   :edit {:deck corp-deck :edit true :deck-edit "3 Hedge Fund" :lookup {:query "Ice" :selected 1}}
   :delete {:deck corp-deck :delete true}
   :cleanup {:cleanup-mode true :selected-decks #{"corp"}}
   :cleanup-modal {:cleanup-mode true :selected-decks #{"corp"} :modal {:kind :cleanup-delete :n 1}}
   :import {:modal {:kind :import}}})

(defn- render [page]
  (html/html (#'deckbuilder/deck-builder (app page))))

(deftest every-state-renders
  (doseq [[k page] states]
    (testing (name k)
      (is (string? (render page))))))

(deftest what-the-user-sees
  (let [html (into {} (for [[k page] states] [k (render page)]))]
    (is (re-find #"Weyland Rush" (:list html)))
    (is (re-find #"deck-default-star" (:list html)) "the default deck is starred")
    (is (re-find #"Unset Default" (:selected html)))
    (is (re-find #"Hedge Fund" (:selected html)))
    (is (re-find #"some notes" (:selected html)))
    (is (re-find #"Show Memory Cost" (:runner html)))
    (is (not (re-find #"Weyland Rush" (:filtered html))))
    (is (re-find #"typeahead" (:edit html)) "the card search shows matches")
    (is (re-find #"<textarea[^>]*>3 Hedge Fund</textarea>" (:edit html)) "the decklist is in the text area")
    (is (re-find #"Confirm Delete" (:delete html)))
    (is (re-find #"Delete Selected \(1\)" (:cleanup html)))
    (is (re-find #"Delete 1 selected" (:cleanup-modal html)))
    (is (re-find #"nrdb-input" (:import html)))))

(defn- editor
  "A fn that does an action on a page which edits deck, and gives the effects of its answer."
  [deck]
  (let [request (on-page {:user {:username "builder" :options {}}} :deckbuilder
                         (#'deckbuilder/edit @#'deckbuilder/initial-state deck deck))]
    (fn [action]
      (with-redefs [decks/user-decks (constantly [corp-deck runner-deck])]
        (answer deckbuilder/act-handler request action)))))

(defn- saved-by
  "The deck that f saves."
  [f]
  (let [saved (atom nil)]
    (with-redefs [decks/decks-save-handler (fn [{deck :body}] (reset! saved deck) {:status 200})]
      (f)
      @saved)))

(deftest save-has-the-text-as-the-browser-has-it
  (is (= ["New name" "new notes" [{:qty 2 :card "Hedge Fund"}]]
         ((juxt :name :notes :cards)
          (saved-by #((editor corp-deck) {:action :save :name "New name" :notes "new notes" :text "2 Hedge Fund"}))))))

(deftest a-line-gets-more-in-the-text-as-the-browser-has-it
  (is (= #{"2 Hedge Fund" "2 Enigma"}
         (-> ((editor corp-deck) {:action :line-qty :text "2 Hedge Fund\n1 Enigma" :title "Enigma" :delta 1})
             second :signals :_deckEdit str/split-lines set))))

(deftest quick-clicks-all-count
  (let [old-text "3 Hedge Fund\n2 Ice Wall\n1 Hegde Fund"
        deck (decklist/apply-deck-string corp-deck old-text)
        lines (fn [& actions]
                (let [act! (editor deck)]
                  (into {} (map (juxt :card :qty))
                        (:cards (saved-by #(doseq [action (conj (vec actions) {:action :save})]
                                             (act! (merge {:text old-text} action))))))))
        minus {:action :line-qty :title "Hedge Fund" :delta -1}]
    (is (= {"Hedge Fund" 1 "Ice Wall" 2 "Hegde Fund" 1} (lines minus minus)))
    (is (= {"Hedge Fund" 3 "Ice Wall" 2 "Hegde Fund" 1} (lines minus {:action :deck-edit :value old-text}))
        "the old text typed again")
    (is (= {"Hedge Fund" 3 "Ice Wall" 2 "Hegde Fund" 1 "Enigma" 1} (lines {:action :lookup-add :query "Enigma" :qty "1"})))
    (is (= {"Hedge Fund" 3 "Ice Wall" 2} (lines (assoc minus :title "Hegde Fund"))) "a line without a card")))

(deftest nothing-changes-after-cancel
  (let [act! (editor corp-deck)
        shown #(html/html (:page (first (act! %))))
        cancelled (shown {:action :cancel-edit})]
    (is (re-find #"some notes" cancelled))
    (is (= cancelled (shown {:action :notes :value "typed right before"})))
    (is (= cancelled (shown {:action :cancel-edit})) "a second click doesn't open another deck")
    (is (nil? (saved-by #(act! {:action :save :name "" :notes "" :text ""}))))))

(deftest a-visitor-sees-the-examples
  (let [request (on-page {})]
    (with-redefs [decks/user-decks (fn [_ username] (when (= "__demo__" username) [corp-deck runner-deck]))]
      (is (re-find #"Weyland Rush" (html/html (deckbuilder/page request))))
      (is (re-find #"some notes" (html/html (:page (first (answer deckbuilder/act-handler request {:action :deck-select :id "corp"})))))))))

(deftest every-completion-can-be-added
  (let [act! (editor corp-deck)
        titles (map :title (decklist/match (:identity corp-deck) "ice"))]
    (is (< 2 (count titles)))
    (doseq [[i title] (map-indexed vector titles)]
      (act! {:action :lookup-query :query "ice"})
      (act! {:action :lookup-pick :i i :title title})
      (let [[_ {:keys [signals]}] (act! {:action :lookup-add :query title :qty "1"})]
        (is (str/includes? (:_deckEdit signals) title))))))

(deftest the-lookup-works-with-the-text-as-the-browser-has-it
  (let [act! (editor corp-deck)
        signals #(:signals (second (act! %)))
        [_ second-ice] (map :title (decklist/match (:identity corp-deck) "ice"))]
    (act! {:action :lookup-query :query "hedge"})
    (act! {:action :lookup-move :query "ice" :delta 1})
    (act! {:action :lookup-query :query "ice"})
    (is (= {:_lookupQuery second-ice} (signals {:action :lookup-complete :query "ice"})) "an arrow right after the text")
    (is (= {:_lookupQuery "Hedge Fund"} (signals {:action :lookup-enter :query "hedge f"})))
    (is (= {:_lookupQuery "Enigma"} (signals {:action :lookup-complete :query "Enigma"})) "Tab adds nothing")
    (is (= #{"2 Hedge Fund" "3 Enigma"}
           (-> (signals {:action :lookup-enter :text "2 Hedge Fund" :query "Enigma" :qty "3"})
               :_deckEdit str/split-lines set))
        "Enter adds a whole title, and a line typed right before stays")))
