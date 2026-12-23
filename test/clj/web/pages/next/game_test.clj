(ns web.pages.next.game-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [game.core :as core]
   [game.core.diffs :as diffs]
   [game.core.prompts :as prompts]
   [game.core.say :refer [play-sfx]]
   [game.core.toasts :refer [ack-toast toast]]
   [game.test-framework :as tf]
   [views.gameboard.card-menus :as card-menus]
   [web.pages.next.game :as game]
   [web.pages.next.html :as html]
   [web.pages.next.replay :as replay]
   [web.pages.next.test-helpers :refer [one-at-a-time recording-sse unhandled-throws]]
   [web.game :refer [update-and-send-diffs!]]
   [web.stats :as stats]
   [web.ws :as ws]))

(use-fixtures :each one-at-a-time unhandled-throws)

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
     :html (html/html (#'game/render view))}))

(deftest every-seat-renders
  (doseq [[scene game] (scenes)
          [state-key viewer side] seats]
    (testing (str scene " " state-key)
      (is (= side (:side (board scene game state-key viewer)))))))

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
                  html (html/html (#'game/render view))]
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
      (testing "a step has the sounds queued since the step before"
        (act! {:action :jump :n 0})
        (let [sounds #(:sfx-new (:gs (replay/view session)))]
          (is (empty? (sounds)))
          (is (seq (loop [i 0]
                     (act! {:action :step-forward})
                     (or (seq (sounds)) (when (< i 20) (recur (inc i)))))))
          (act! {:action :step-backward})
          (is (empty? (sounds)))))
      (testing "each step has its own notes fields, with its notes in them"
        (let [html #(html/html (#'game/render (#'game/game-view viewer {:replay session} nil)))]
          (is (re-find #"<textarea[^>]*id=\"notes-click-1\"[^>]*>a click</textarea>" (html)))
          (is (re-find #"<textarea[^>]*data-ignore-morph[^>]*id=\"notes-turn-1\"|<textarea[^>]*id=\"notes-turn-1\"[^>]*data-ignore-morph" (html)))
          (act! {:action :jump :n 2})
          (is (re-find #"<textarea[^>]*id=\"notes-click-2\"[^>]*></textarea>" (html)))))
      (finally (replay/end! (:username viewer))))))

(def ^:private corp {:_id "corp" :username "Test Corp"})

(deftest the-board-has-the-viewers-toasts
  (let [state (doto (new-game nil) (toast :corp "Pause please" "info" {:time-out 5000 :close-button true}))
        id (get-in @state [:corp :toast 0 :id])
        html #(:html (board :toasts {:state state} %1 %2))]
    (is (re-find (re-pattern (str "<template[^>]*id=\"game-toast-" id "\".*data-time-out=\"5000\".*toast-close-button.*Pause please.*</template>"))
                 (html :corp-state corp)))
    (is (not (re-find #"game-toast-" (html :runner-state {:_id "runner" :username "Test Runner"}))))
    (ack-toast state :corp {:id id})
    (is (not (re-find #"game-toast-" (html :corp-state corp))) "none once the browser told the game that it showed")))

(deftest the-board-has-the-sounds-of-its-state
  (let [state (new-game nil)
        update! (fn [& sounds] (update-and-send-diffs! #(doseq [sound sounds] (play-sfx % nil sound)) {:state state}))
        html #(:html (board :sounds {:state state} :corp-state (assoc corp :options %)))
        options {:sounds true :sounds-volume 50}]
    (is (not (re-find #"id=\"sfx-" (html options))))
    (update! "click-card" "bling-8" "pulse")
    (is (re-find #"nr.sounds.play\(\[&quot;rez-ice&quot;\], 0.5\)\" id=\"sfx-3\"" (html options))
        "newest first, as the viewer's options have them, up to one they have no sound for")
    (is (re-find #"nr.sounds.play\(\[&quot;pulse&quot;\], 0.5\)" (html (assoc options :bespoke-sounds {:harmonics true}))))
    (is (not (re-find #"id=\"sfx-" (html (assoc options :sounds false)))))
    (update!)
    (is (not (re-find #"id=\"sfx-" (html options))) "none once the state changed without a sound")))

(deftest board-streams-leave-the-top-bar-to-the-status-stream
  (let [sent (atom [])]
    (#'game/send-board! (recording-sse sent) corp {:lobby {:gameid :top-bar} :state-key :corp-state}
                        (diffs/public-states (doto (new-game nil) (toast :corp "Pause please" "info"))))
    (is (= 1 (count @sent)) "the board alone, with its toasts and sounds in it")
    (is (re-find #"gameview" (first @sent)))
    (is (not-any? #(re-find #"id=\"status\"" %) @sent))))

(deftest heartbeats-keep-the-user-in-their-game
  (let [left (atom [])
        request {:user {:username "heartbeat-test"}}]
    (with-redefs-fn {#'game/leave-after-ms 300
                     #'ws/connected-uids (constantly nil)
                     #'ws/event-msg-handler (fn [{:keys [id uid]}] (swap! left conj [id uid]))}
      (fn []
        (is (not (game/present? "heartbeat-test")))
        (is (= {:status 204} (game/heartbeat-handler request)))
        (is (game/present? "heartbeat-test"))
        (Thread/sleep 200)
        (game/heartbeat-handler request)
        (Thread/sleep 200)
        (is (game/present? "heartbeat-test") "the first heartbeat is too old, the second is not")
        (is (empty? @left))
        (Thread/sleep 400)
        (is (not (game/present? "heartbeat-test")))
        (is (= [[:chsk/uidport-close "heartbeat-test"]] @left) "they leave once")))))

(deftest every-board-has-its-whole-log
  (let [state (new-game nil)
        sent (atom [])
        send! #(#'game/send-board! (recording-sse sent) corp {:lobby {:gameid :log} :state-key :corp-state}
                                   (diffs/public-states state))]
    (send!)
    (core/system-msg state :corp "says a new line")
    (send!)
    (is (= 2 (count (filter #(re-find #"gameview" %) @sent))))
    (is (re-find #"says a new line" (last (filter #(re-find #"gameview" %) @sent))))
    (is (not-any? #(re-find #"selector #log-messages" %) @sent) "no lines sent on their own")))
