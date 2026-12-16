(ns ^:eftest/synchronized web.pages.next.deckbuilder-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [game.test-framework]
   [hiccup2.core :as h]
   [jinteki.decklist :as decklist]
   [jinteki.settings :as settings]
   [web.pages.next.deckbuilder :as deckbuilder]
   [web.pages.next.layout :as layout]))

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
  (merge @#'deckbuilder/initial-page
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
   :edit {:deck corp-deck :edit true :deck-edit "3 Hedge Fund" :lookup {:query "Ice" :quantity 3 :selected 1}}
   :delete {:deck corp-deck :delete true}
   :cleanup {:cleanup-mode true :selected-decks #{"corp"}}
   :cleanup-modal {:cleanup-mode true :selected-decks #{"corp"} :modal {:kind :cleanup-delete :n 1}}
   :import {:modal {:kind :import}}})

(defn- render [page]
  (with-bindings {#'deckbuilder/*missing* #(throw (ex-info "No MPA handler for deck builder element" {:element %}))}
    (str (h/html (layout/expand (#'deckbuilder/deck-builder (app page)))))))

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
    (is (re-find #"Confirm Delete" (:delete html)))
    (is (re-find #"Delete Selected \(1\)" (:cleanup html)))
    (is (re-find #"Delete 1 selected" (:cleanup-modal html)))
    (is (re-find #"nrdb-input" (:import html)))))
