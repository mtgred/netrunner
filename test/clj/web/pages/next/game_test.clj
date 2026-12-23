(ns web.pages.next.game-test
  (:require
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [are deftest is testing use-fixtures]]
   [game.core :as core]
   [game.core.diffs :as diffs]
   [game.core.prompts :as prompts]
   [game.core.say :refer [play-sfx]]
   [game.core.toasts :refer [ack-toast toast]]
   [game.test-framework :as tf]
   [jinteki.i18n :as i18n]
   [views.gameboard.card-menus :as card-menus]
   [web.app-state :as app-state]
   [web.pages.next.board :as board]
   [web.pages.next.ds :as ds]
   [web.pages.next.game :as game]
   [web.pages.next.html :as html]
   [web.pages.next.replay :as replay]
   [web.pages.next.test-helpers :refer [answer on-page one-at-a-time unhandled-throws with-lobbies with-sent]]
   [web.game :refer [update-and-send-diffs!]]
   [web.stats :as stats]
   [web.ws :as ws]))

(use-fixtures :each one-at-a-time unhandled-throws)

(def ^:private players
  {:corp {:hand ["Ice Wall" "Enigma" "PAD Campaign" "Hostile Takeover"] :deck [(tf/qty "Hedge Fund" 5)] :credits 20}
   :runner {:hand ["Corroder" "Daily Casts" "Sure Gamble"] :deck [(tf/qty "Sure Gamble" 5)] :credits 20}})

(defn- new-game [options]
  (tf/new-game (assoc players :options options)))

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

(def ^:private viewers
  "Each viewer's username, and side."
  {"Test Corp" :corp
   "Test Runner" :runner
   "Test Spectator" :spectator
   "Test Corp Spectator" :spectator
   "Test Runner Spectator" :spectator})

(defn- user-game
  "The game that username sees, as user-game gives it."
  [username gameid state]
  (let [lobby {:gameid gameid
               :state state
               :spectatorhands (get-in @state [:options :spectatorhands])
               :players [{:uid "Test Corp" :side "Corp"} {:uid "Test Runner" :side "Runner"}]
               :corp-spectators [{:uid "Test Corp Spectator"}]
               :runner-spectators [{:uid "Test Runner Spectator"}]}]
    (assoc (#'game/seat username lobby) :lobby lobby :gameid gameid)))

(defn- board
  "The side the viewer got in the scene, and their board's HTML."
  [scene {:keys [state page]} {:keys [username] :as viewer}]
  (let [request (on-page {:user viewer})
        game (user-game username scene state)
        _ (board/change-page! request game page)
        data (board/board-data request game)]
    {:side (get-in data [:gs :side])
     :html (html/html (board/render data))}))

(deftest every-seat-renders
  (doseq [[scene game] (scenes)
          [username side] viewers]
    (testing (str scene " " username)
      (is (= side (:side (board scene game {:username username})))))))

(deftest the-board-renders-in-every-language
  (i18n/load-dictionary! "public/i18n")
  (let [state (board-game)]
    (doseq [language (keys @i18n/fluent-dictionary)]
      (testing language
        (i18n/in-language {:options {:language language}}
          (is (re-find #"Corroder" (:html (board (str "in " language) {:state state} {:username "Test Runner"})))))))))

(deftest changes-to-the-page
  (let [page-after #'board/page-after]
    (are [page change after] (= after (select-keys (page-after page change) (keys after)))
      {:tab :log} {:tab :settings} {:tab :settings}
      {:menu {:source "cid"}} {:menu nil} {:menu nil}
      {:popups {[:hand :corp] true}} {:popups {[:deck :corp] true}} {:popups {[:hand :corp] true [:deck :corp] true}}
      {:popups {[:hand :corp] true}} {:popups {[:hand :corp] false}} {:popups {[:hand :corp] false}}
      {:options {:zoom 1.15}} {:options {:sounds false :pin-zoom "not a boolean"}} {:options {:zoom 1.15 :sounds false}})
    (is (= #{:popups :hand-ordering :options} (set (keys (page-after {} {:command "run" :gameid 1})))) "only page state")))

(deftest the-start-box-shows-before-the-first-turn
  (let [state (atom {:turn 0})
        request (on-page {:user {:username "Test Corp"}})
        shown? #(not (:start-shown @(board/page-state % {:gameid "start" :lobby {:state state}})))]
    (is (shown? request))
    (swap! state assoc :turn 1)
    (is (shown? request) "until the player closes it")
    (is (not (shown? (on-page request))) "but not when the page loads again")
    (is (:start-shown @(board/page-state request {:gameid "replay" :replay {}})) "nor in a replay")))

(deftest a-button-has-an-id-by-its-text
  (let [state (new-game nil)
        id-of (fn [text]
                (last (re-find (re-pattern (str "<button[^>]*id=\"([^\"]*)\"[^>]*><span[^>]*>" text))
                               (:html (board :ids {:state state} {:username "Test Corp"})))))
        run! #(swap! state assoc :run (merge {:server [:hq] :position 0 :phase :movement} %))]
    (is (some? (id-of "Draw")))
    (is (not= (id-of "Draw") (id-of "Gain Credit")))
    (run! {})
    (let [auto-pass (id-of "Auto-pass priority")]
      (run! {:corp-auto-no-action true})
      (is (some? auto-pass))
      (is (not= auto-pass (id-of "Stop auto-passing priority")) "Space after a click on one doesn't press the other"))))

(deftest the-panes-size-is-the-devices-at-once
  (with-lobbies {"pane" {:gameid "pane" :started true :state (new-game nil) :players [{:uid "pane-test" :side "Corp"}]}}
    (fn []
      (let [change #(game/page-handler (on-page {:user {:username "pane-test" :options {}} :body {:data (ds/edn {:options %})}}))]
        (is (re-find #"333" (str (:cookies (change {:log-width 333 :log-top 222})))))
        (is (nil? (:cookies (change {:sounds false}))) "another option is saved with the button")))))

(deftest the-board-sends-one-command-at-a-time
  (let [state (board-game)
        credits #(get-in @state [:runner :credit])
        before (credits)]
    (with-lobbies {"one" {:gameid "one" :started true :state state :players [{:uid "one-test" :side "Runner"}]}}
      (fn []
        (game/page-handler {:user {:username "one-test"} :body {:data (ds/edn {:command "credit"})}})
        (is (= (inc before) (credits)) "the answer, which the next command waits for, comes when this one is done"))))
  (let [[_ toast] (first (#'board/game-toasts {:side :corp :corp {:toast [{:id 1 :msg "hi" :type "info"}]}}))]
    (is (not (str/includes? (:data-init toast) "@command")) "a toast is told while the command that made it runs")))

(deftest the-chat-menus-open-and-close
  (are [completing element sent] (re-find sent (:data-on:click ((#'board/on-fn {:side :corp} :corp {:completing completing} false) element)))
    nil :command-menu #":completing :commands"
    :commands :command-menu #":completing nil"
    "/dr" :command-menu #":completing nil"
    "/summon Hed" :command-menu #":completing :commands"
    "hello" :command-menu #":completing :commands"
    "/dr" :message-menu #":completing :chat-messages"
    :chat-messages :message-menu #":completing nil"))

(defn- replay-record
  "A replay of a short game, as the database has it."
  []
  (let [state (board-game)]
    (tf/run-empty-server state :hq)
    (json/parse-string (stats/generate-replay state) true)))

(deftest every-replay-step-renders
  (let [viewer {:_id "replay" :username "Test Replay Viewer"}
        session (replay/start! nil viewer (replay-record) "local-replay" nil)
        act! #(replay/act! session %)
        data #(board/board-data (on-page {:user viewer}) {:replay session :gameid "local-replay"})]
    (doseq [side [:spectator :corp :runner]]
      (act! {:action :side :side side})
      (act! {:action :jump :n 0})
      (loop [n 0]
        (testing (str side " step " n)
          (let [data (data)
                html (html/html (board/render data))]
            (is (= side (get-in data [:gs :side])))
            (is (re-find #"id=\"timeline\"" html))))
        (act! {:action :step-forward})
        (let [n' (:n (:status (replay/view session)))]
          (when (not= n n') (recur n')))))
    (testing "notes are kept by step, also those that come after the next step"
      (act! {:action :jump :n 1})
      (let [at (:notes-at (replay/view session))
            click-note #((juxt :click :type) (:notes (replay/view session)))]
        (act! {:action :notes :at at :type :good})
        (act! {:action :jump :n 2})
        (is (= ["" :none] (click-note)))
        (act! {:action :notes :at at :field :click :text "a click"})
        (is (= ["" :none] (click-note)))
        (act! {:action :jump :n 1})
        (is (= ["a click" :good] (click-note)))))
    (testing "a step has the sounds queued since the step before"
      (act! {:action :jump :n 0})
      (let [sounds #(:sfx-new (:gs (replay/view session)))]
        (is (empty? (sounds)))
        (is (seq (loop [i 0]
                   (act! {:action :step-forward})
                   (or (seq (sounds)) (when (< i 20) (recur (inc i)))))))
        (act! {:action :step-backward})
        (is (empty? (sounds)))))
    (testing "each step has its own notes field, with its notes in it, and each turn has one"
      (let [html #(html/html (board/render (data)))
            turn-field #(re-find #"id=\"notes-turn-[^\"]+" (html))]
        (is (re-find #"<textarea[^>]*id=\"notes-click-1-0\"[^>]*>a click</textarea>" (html)))
        (is (= 2 (count (re-seq #"<textarea[^>]*data-ignore-morph" (html)))))
        (is (= 2 (count (distinct (for [n [1 2 3 0]] (do (act! {:action :jump :n n}) (turn-field)))))))
        (act! {:action :jump :n 2})
        (is (re-find #"<textarea[^>]*id=\"notes-click-2-0\"[^>]*></textarea>" (html)))
        (act! {:action :jump :n 1})
        (act! {:action :clear-annotations})
        (is (re-find #"<textarea[^>]*id=\"notes-click-1-1\"[^>]*></textarea>" (html)) "also when others are loaded, or none")))))

(deftest a-replay-starts-where-its-link-says
  (let [n-at (fn [jump-to]
               (:n (:status (replay/view (replay/start! nil {:username "link-test"} (replay-record) "local-replay" {:jump-to jump-to})))))]
    (is (= 0 (n-at nil)))
    (is (= 2 (n-at {:n 2 :d 0})))
    (is (= 0 (n-at {:n 9999 :d 0})) "past the end")))

(def ^:private corp {:username "Test Corp"})

(deftest the-board-has-the-viewers-toasts
  (let [state (doto (new-game nil) (toast :corp "Pause please" "info" {:time-out 5000 :close-button true}))
        id (get-in @state [:corp :toast 0 :id])
        html #(:html (board :toasts {:state state} {:username %}))]
    (is (re-find (re-pattern (str "<template[^>]*id=\"game-toast-" id "\".*data-time-out=\"5000\".*toast-close-button.*Pause please.*</template>"))
                 (html "Test Corp")))
    (is (not (re-find #"game-toast-" (html "Test Runner"))))
    (ack-toast state :corp {:id id})
    (is (not (re-find #"game-toast-" (html "Test Corp"))) "none once the browser told the game that it showed")))

(deftest the-board-has-the-sounds-of-its-state
  (let [state (new-game nil)
        update! (fn [& sounds] (update-and-send-diffs! #(doseq [sound sounds] (play-sfx % nil sound)) {:state state}))
        html #(:html (board :sounds {:state state} (assoc corp :options %)))
        options {:sounds true :sounds-volume 50}]
    (is (not (re-find #"id=\"sfx-" (html options))))
    (update! "click-card" "bling-8" "pulse")
    (is (re-find #"nr.playSounds\(\[&quot;rez-ice&quot;\], 0.5\)\" id=\"sfx-3\"" (html options))
        "newest first, as the viewer's options have them, up to one they have no sound for")
    (is (re-find #"nr.playSounds\(\[&quot;pulse&quot;\], 0.5\)" (html (assoc options :bespoke-sounds {:harmonics true}))))
    (is (not (re-find #"id=\"sfx-" (html (assoc options :sounds false)))))
    (update!)
    (is (not (re-find #"id=\"sfx-" (html options))) "none once the state changed without a sound")))

(deftest board-streams-send-the-whole-board
  (let [state (doto (new-game nil) (toast :corp "Pause please" "info"))]
    (with-lobbies {"pushed" {:gameid "pushed" :started true :state state
                             :players [{:uid (:username corp) :side "Corp"}]}}
      (fn []
        (with-sent game/stream-handler {:user corp}
          (fn [sent]
            (core/system-msg state :corp "says a new line")
            (ds/push! :game [(:username corp)])
            (is (= 2 (count @sent)) "the board alone, with its toasts and sounds in it")
            (is (every? #(re-find #"gameview" %) @sent))
            (is (re-find #"says a new line" (peek @sent)))
            (is (not-any? #(re-find #"id=\"status\"" %) @sent) "the top bar is the status stream's")))))))

(deftest a-board-goes-to-the-lobby-when-its-game-is-gone
  (let [lobbies {"gone" {:gameid "gone" :started true :state (new-game nil) :players [{:uid "gone-test" :side "Corp"}]}}
        request (on-page {:user {:username "gone-test"}})
        remove-game! (fn [& _] (swap! app-state/app-state update :lobbies dissoc "gone") nil)
        ends {"closed" #(do (remove-game!) (ws/chsk-send! "gone-test" [:lobby/state]))
              "left" #(with-redefs [ws/event-msg-handler remove-game!]
                        (game/status-handler (assoc-in request [:body :data] (ds/edn {:event :leave-game}))))}]
    (doseq [[how end!] ends]
      (testing how
        (with-lobbies lobbies
          (fn []
            (with-sent game/stream-handler request
              (fn [sent]
                (is (re-find #"gameview" (peek @sent)))
                (end!)
                (is (re-find #"/next/play" (peek @sent)))))))))))

(deftest a-prompt-for-a-card-in-a-discard-pile-opens-it
  (let [state (board-game)
        gs #(assoc (get (diffs/public-states state) :corp-state) :side :corp)
        popup (fn [page side] ((#'board/on-fn (gs) :corp page false) :popup [:discard side]))
        close (fn [page side]
                (#'board/page-after page (edn/read-string (str/replace (second (re-find #"`(.*)`" (:data-on:click__stop ((#'board/on-fn (gs) :corp page false) :popup-close [:discard side]))))
                                                                       "'" "\""))))]
    (is (nil? (popup {} :corp)))
    (is (some? (popup {:popups {[:discard :corp] true}} :corp)) "opened by a click")
    (prompt! state :corp "Choose a card in Archives" ["Done"] {:prompt-type :select :show-discard true})
    (is (some? (popup {} :corp)))
    (is (nil? (popup {} :runner)))
    (let [closed (close {} :corp)]
      (is (nil? (popup closed :corp)) "closed while the prompt still asks")
      (swap! state assoc-in [:corp :prompt-state :eid :eid] 9999)
      (is (some? (popup closed :corp)) "the next prompt opens it again"))
    (swap! state update-in [:corp :prompt-state] #(-> % (dissoc :show-discard) (assoc :show-opponent-discard true)))
    (is (= [false true] (map (comp some? (partial popup {})) [:corp :runner])) "one for a card in the opponent's")))

(deftest a-spectator-gets-the-prompts-of-a-side-whose-hand-they-see
  (let [state (doto (new-game nil)
                (prompt! :corp "Choose a card in Archives" ["Done"] {:prompt-type :select}))
        who-sees (fn [re]
                   (filter #(re-find re (:html (board :pane {:state state} {:username %}))) (keys viewers)))
        panes #(map (comp set who-sees) [#"class=\"button-pane" #"crosshair"])]
    (is (= [#{"Test Corp" "Test Runner"} #{"Test Corp"}] (panes)))
    (swap! state assoc-in [:options :spectatorhands] true)
    (is (= [#{"Test Corp" "Test Runner" "Test Corp Spectator" "Test Runner Spectator"}
            #{"Test Corp" "Test Corp Spectator"}]
           (panes)))))

(deftest the-board-zooms-the-last-played-card
  (let [zoomed (fn [state options]
                 (second (re-find #"@zoom\(`\{:title &apos;([^&]*)&apos;\}`\)\" id=\"last-played-"
                                  (:html (board :last-played {:state state} (assoc corp :options options))))))]
    (is (nil? (zoomed (new-game nil) {})))
    (is (= "Corroder" (zoomed (board-game) {})))
    (is (nil? (zoomed (board-game) {:zoom-last-played-or-rezzed false})))))

(deftest only-players-complete-card-titles
  (let [completions #(map :completion-text (#'board/chat-completions % "/summon Hedge F"))]
    (is (= ["/summon Hedge Fund"] (completions {:side :corp :not-spectator? true})))
    (is (empty? (completions {:side :spectator})))))

(defn- replay-page
  "A request from the page of the replay with id."
  [user id]
  (assoc-in (on-page {:user user}) [:body :replay] id))

(deftest a-shared-replay-needs-a-login
  (let [open (fn [user] (game/open-replay-handler (on-page {:path-params {:gameid "shared"} :headers {"host" "localhost"} :user user})))]
    (with-redefs [stats/replay-for (fn [& _] (replay-record))
                  stats/annotations-for (fn [& _] nil)]
      (let [url (get-in (open {:username "sharee"}) [:headers "Location"])
            [_ id] (re-find #"^/next/play[?]replay=(.+)$" url)]
        (is (= "shared" (:gameid (replay/session {:user {:username "sharee"} :params {:replay id}}))) "the page of its URL has it")
        (is (= "shared" (:gameid (replay/session (replay-page {:username "sharee"} id)))) "and the requests of that page")
        (is (nil? (replay/session (on-page {:user {:username "sharee"}}))) "other pages don't")
        (is (nil? (replay/session (replay-page {:username "another"} id))) "nor do other users"))
      (is (re-find #"@login\(\)" (:body (open nil))) "signed out"))))

(deftest a-replay-leaves-the-game-of-its-user-alone
  (with-lobbies {"live" {:gameid "live" :started true :state (new-game nil)
                         :players [{:uid "replay-watcher" :side "Corp" :user {:username "replay-watcher"}}]}}
    (fn []
      (let [user {:username "replay-watcher" :options {}}
            {:keys [id]} (replay/start! nil user (replay-record) "local-replay" nil)
            replay-page (replay-page user id)
            events (atom [])]
        (is (= "live" (:gameid (#'game/live-game (on-page {:user user})))) "their other pages have the game")
        (with-redefs [ws/run-event! (fn [_ id _] (swap! events conj id) (delay nil))]
          (testing "what is done on the replay's page isn't done in the game"
            (doseq [[handler data] {game/say-handler {:msg "hi"}
                                    game/page-handler {:command "credit"}
                                    game/card-handler {:card {:cid "1"}}
                                    game/status-handler {:event :concede}}]
              (answer handler replay-page data)))
          (is (= [{:redirect "/next/play"}] (answer game/status-handler replay-page {:event :leave-game}))))
        (is (= [] @events))
        (testing "autoplay asks for the next step while it's on"
          (let [html #(html/html (board/render (board/board-data replay-page (#'game/user-game replay-page))))
                ;; The ms it waits, and what it sends then
                timer #(when-let [[_ ms data] (re-find #"data-on-interval__duration.(\d+)ms=\"[^`]*`([^`]+)`" (html))]
                         [ms (edn/read-string data)])
                at #(select-keys (:status (replay/view (replay/session replay-page))) [:n :diffs])
                moves? (fn [data]
                         (let [before (at)]
                           (answer game/replay-act-handler replay-page data)
                           (not= before (at))))]
            (is (nil? (timer)))
            (is (moves? {:action :play-pause}) "it starts at once")
            (let [[ms step] (timer)]
              (is (= "1600" ms))
              (is (moves? step))
              (is (not (moves? step)) "another window with the replay asks for the same one"))
            (is (= #{"1600" "3200"} (loop [seen #{}]
                                      (let [[ms step] (timer)]
                                        (if (and step (moves? step)) (recur (conj seen ms)) seen))))
                "twice as long when a turn ended")
            (is (nil? (timer)) "none at the end")
            (is (moves? {:action :step-backward}))
            (let [[_ step] (timer)]
              (is (some? step) "it goes on after a step back")
              (is (not (moves? {:action :play-pause})))
              (is (nil? (timer)))
              (is (not (moves? step)) "one that comes after a pause does nothing"))))))))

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
