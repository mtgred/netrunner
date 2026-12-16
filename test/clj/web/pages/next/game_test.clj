(ns web.pages.next.game-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [game.core :as core]
   [game.core.diffs :as diffs]
   [game.core.prompts :as prompts]
   [game.test-framework :as tf]
   [hiccup2.core :as h]
   [views.gameboard.card-menus :as card-menus]
   [web.pages.next.game :as game]
   [web.pages.next.layout :as layout]
   [web.pages.next.replay :as replay]
   [web.stats :as stats]))

(def ^:private players
  {:corp {:hand ["Ice Wall" "Enigma" "PAD Campaign" "Hostile Takeover"] :deck [(tf/qty "Hedge Fund" 5)] :credits 20}
   :runner {:hand ["Corroder" "Daily Casts" "Sure Gamble"] :deck [(tf/qty "Sure Gamble" 5)] :credits 20}})

(defn- new-game
  "A tf game whose players have the :_id the board finds the viewer's side by."
  [options]
  (doto (tf/new-game (assoc players :options options))
    (swap! #(-> % (assoc-in [:corp :user :_id] "corp") (assoc-in [:runner :user :_id] "runner")))))

(defn- board-game
  "A game on the runner's turn, with ice, an asset and a program installed."
  []
  (let [state (new-game nil)]
    (tf/play-from-hand state :corp "Ice Wall" "HQ")
    (tf/rez state :corp (tf/get-ice state :hq 0))
    (tf/play-from-hand state :corp "PAD Campaign" "New remote")
    (tf/take-credits state :corp)
    (tf/play-from-hand state :runner "Corroder")
    state))

(defn- prompt! [state side message choices & [args]]
  (prompts/show-prompt state side nil message choices (fn [& _]) args))

(defn- scenes
  "The games to render, by name: their :state, and the :page state the viewers have, if any."
  []
  {:mulligan {:state (new-game {:dont-start-game true})}
   :start {:state (new-game nil)}
   :card-menu (let [state (board-game)]
                {:state state
                 :page {:start-shown true
                        :tab :settings
                        :menu (card-menus/open-menu {} (:cid (tf/get-program state 0)) nil)}})
   :encounter {:state (doto (board-game)
                        (tf/run-on :hq)
                        (tf/run-continue :encounter-ice))
               :page {:start-shown true}}
   :number-and-title {:state (doto (board-game)
                               (prompt! :corp "How many?" {:number 5 :default 3})
                               (prompt! :runner "Name a card" {:card-title (fn [& _] true) :autocomplete ["Corroder" "Mimic"]}))
                      :page {:start-shown true}}
   :select-and-choices {:state (let [state (board-game)]
                                 (prompt! state :corp "Select a card" ["Done"] {:prompt-type :select})
                                 (prompt! state :runner "Choose one" [(tf/get-program state 0) "Sure Gamble" "Done"])
                                 state)
                        :page {:start-shown true}}
   :win {:state (doto (board-game) (core/win :corp "Flatline"))
         :page {:start-shown true}}})

(def ^:private seats
  "Each seat's state key, viewer and side."
  [[:corp-state {:_id "corp" :username "Test Corp"} :corp]
   [:runner-state {:_id "runner" :username "Test Runner"} :runner]
   [:spect-state {:_id "spect" :username "Test Spectator"} :spectator]
   [:corp-spect-state {:_id "corp-spect" :username "Test Corp Spectator"} :spectator]
   [:runner-spect-state {:_id "runner-spect" :username "Test Runner Spectator"} :spectator]])

(defn- board
  "The side the viewer got in the scene, and their board's HTML."
  [scene {:keys [state page]} state-key {:keys [username] :as viewer}]
  (when page
    (#'game/update-page-state! username scene merge page))
  (let [view (#'game/game-view viewer {:lobby {:gameid scene} :state-key state-key} (diffs/public-states state))]
    {:side (get-in view [:gs :side])
     :html (str (h/html (layout/expand (#'game/render view (get-in view [:gs :log])))))}))

(deftest every-seat-renders
  (doseq [[scene game] (scenes)
          [state-key viewer side] seats]
    (testing (str scene " " state-key)
      (is (= side (with-bindings {#'game/*missing* #(throw (ex-info "No MPA handler for view element" {:element %}))}
                    (:side (board scene game state-key viewer))))))))

(defn- replay-record
  "A replay of a short game, as the database has it."
  []
  (let [state (board-game)]
    (tf/run-empty-server state :hq)
    (json/parse-string (stats/generate-replay state) true)))

(deftest every-replay-step-renders
  (let [viewer {:_id "replay" :username "Test Replay Viewer"}
        session (replay/start! nil viewer (replay-record) "local-replay" nil)
        act! #(replay/act! (:username viewer) session % (fn []))]
    (try
      (doseq [side [:spectator :corp :runner]]
        (act! {:action :side :side side})
        (act! {:action :jump :n 0})
        (loop [n 0]
          (testing (str side " step " n)
            (let [view (#'game/game-view viewer {:replay session} nil)
                  html (with-bindings {#'game/*missing* #(throw (ex-info "No MPA handler for view element" {:element %}))}
                         (str (h/html (layout/expand (#'game/render view (get-in view [:gs :log]))))))]
              (is (= side (get-in view [:gs :side])))
              (is (re-find #"id=\"timeline\"" html))))
          (act! {:action :step-forward})
          (let [n' (:n (:status (replay/view session)))]
            (when (not= n n') (recur n')))))
      (testing "notes are kept by step, and notes sent from another step are dropped"
        (act! {:action :jump :n 1})
        (let [at (:notes-at (replay/view session))]
          (act! {:action :notes :at at :field :click :text "a click"})
          (act! {:action :jump :n 2})
          (is (= "" (get-in (replay/view session) [:notes :click])))
          (act! {:action :notes :at at :field :click :text "late"})
          (act! {:action :jump :n 1})
          (is (= "a click" (get-in (replay/view session) [:notes :click])))))
      (finally (replay/end! (:username viewer))))))
