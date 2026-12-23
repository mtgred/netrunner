(ns web.pages.next.lobby-test
  (:require
   [cljc.java-time.instant :as inst]
   [game.utils :refer [server-card]]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [web.pages.next.html :as html]
   [views.new-game]
   [web.auth :as auth]
   [web.pages.next.lobby :as lobby]
   [web.pages.next.test-helpers :refer [answer on-page one-at-a-time unhandled-throws with-lobbies]]
   [web.ws :as ws]))

(use-fixtures :each one-at-a-time unhandled-throws)

(defn- user [username & {:as more}]
  (merge {:_id username :username username :options {}} more))

(defn- player [username side]
  {:user (user username) :uid username :side side})

(defn- game [gameid players & {:as options}]
  (merge {:gameid gameid :date (inst/now) :title (str gameid " title") :format "standard" :room "casual"
          :players players :original-players players
          :spectators [] :corp-spectators [] :runner-spectators [] :messages []
          :allow-spectator true}
         options))

(def ^:private lobbies
  (let [pending (game "pending" [(player "creator" "Corp")]
                      :messages [{:user "__system__" :text "creator has created the game." :timestamp 1}
                                 {:user (user "creator") :text "hello" :timestamp 2}])
        full (game "full" [(player "first" "Corp") (player "second" "Runner")])
        started (game "started" [(player "corp" "Corp") (player "runner" "Runner")]
                      :started true :spectatorhands true :spectators [(player "spectator" nil)])
        locked (game "locked" [(player "locker" "Corp")] :password "hash" :save-replay true :format "system-gateway"
                     :precon :beginner :description "new-game_new-player")
        tournament (game "tournament" [(player "first-t" "Corp")] :room "competitive")]
    (into {} (for [g [pending full started locked tournament]] [(:gameid g) g]))))

(def ^:private viewers
  "Each viewer, and their page state."
  {:logged-out [nil nil]
   :outsider [(user "outsider") nil]
   :creator [(user "creator") nil]
   :deck-modal [(user "creator") {:deck-modal true
                                  :decks [{:_id "deck" :name "My deck" :format "standard" :date "2026-01-02T00:00:00Z"
                                           :identity (server-card "Custom Biotics: Engineered for Success" false)
                                           :status {:standard {:legal true}}}]}]
   :second [(user "second") nil]
   :spectator [(user "spectator") nil]
   :filtered [(user "filtered" :options {:visible-formats ["casual"]}) nil]
   :tournament-room [(user "first-t") {:room "competitive"}]
   :password [(user "outsider") {:password-game {:gameid "locked" :how :join
                                                 :error [:lobby_invalid-password "Invalid password"]}}]
   :new-game [(user "outsider") {:form (assoc (views.new-game/new-game-defaults (user "outsider") "competitive")
                                              :protected true :timed true :timer 35 :format "preconstructed"
                                              :flash-message "Please fill a game title.")}]
   :replay [(user "outsider") {:replay {:invalid? true}}]
   :mod [(user "mod" :isadmin true) {:mod-menus #{"pending" "started"}}]
   :to [(user "to" :tournament-organizer true) {:mod-menus #{"tournament"} :room "competitive"}]})

(defn- render [viewer {:keys [decks] :as page}]
  (with-lobbies lobbies
    (fn []
      (html/html (#'lobby/render (on-page {:user viewer :decks decks} :lobby (merge {:room "casual"} page)))))))

(deftest every-viewer-renders
  (doseq [[k [viewer page]] viewers]
    (testing (name k)
      (is (string? (render viewer page))))))

(deftest what-viewers-see
  (let [html (into {} (for [[k [viewer page]] viewers] [k (render viewer page)]))]
    (is (re-find #"gameline active" (:creator html)) "the viewer's game is marked")
    (is (re-find #"Select Deck" (:creator html)) "a player in a pending game picks a deck")
    (is (re-find #"hello" (:creator html)) "with the lobby chat")
    (is (re-find #"My deck" (:deck-modal html)))
    (is (re-find #"Jan 2 2026" (:deck-modal html)))
    (is (re-find #":action :join" (:outsider html)) "an outsider can join")
    (is (re-find #"Password for locked title" (:password html)))
    (is (re-find #"Invalid password" (:password html)))
    (is (re-find #":action :create, :title \$\{@edn\(\$_formTitle\)\}" (:new-game html)) "Create sends what is typed")
    (is (re-find #"Please fill a game title" (:new-game html)))
    (is (re-find #"Timer length" (:new-game html)) "the timer shows outside the casual room")
    (is (re-find #"startReplay" (:replay html)) "a replay file starts a replay")
    (is (re-find #"Select a valid replay file" (:replay html)))
    (is (re-find #"Reset Game Name" (:mod html)))
    (is (not (re-find #"Reset Game Name" (:to html))) "only a superuser resets names")
    (is (re-find #"(?i)shift game to" (:to html)))
    (is (re-find #"filtered" (:filtered html)))
    (is (re-find #"first-t" (:tournament-room html)))
    (is (not (re-find #"lobby/stream" (:logged-out html))) "no stream without a user")
    (is (re-find #"@login\(\)" (:logged-out html)) "asks to log in, as the SPA does")))

(deftest saved-choices-show-in-the-new-game-form
  (let [html (render (user "chooser") {:form (views.new-game/new-game-defaults
                                              (user "chooser" :options {:default-game-description "new-game_casual"}) "casual")})]
    (is (re-find #"selected=\"selected\"[^>]*value=\"new-game_casual\"|value=\"new-game_casual\"[^>]*selected=\"selected\"" html))))

(defn- after
  "The page state of a viewer with page after they do action, and the data of the game event that it
  runs, if any. The event does nothing."
  [page action]
  (let [sent (atom nil)
        request (on-page {:user (user "actor")} :lobby page)]
    (with-redefs [ws/run-event! (fn [_ _ data] (reset! sent data) (delay nil))]
      (with-lobbies lobbies #(answer lobby/act-handler request action)))
    [@(#'lobby/page-state request) @sent]))

(deftest a-new-game-takes-what-is-typed
  (let [timer (fn [timed typed]
                (:timer (second (after {:form {:timed timed :timer (when timed 35)}} {:action :create :title "Mine" :timer typed}))))]
    (is (= [40 35 nil] [(timer true "40") (timer true "") (timer false "")]))))

(deftest a-format-is-shown-as-its-box-says
  (let [shown (atom #{"standard" "startup"})
        tick! (fn [fmt shown?]
                (with-redefs [auth/save-options! (fn [_ _ options] (reset! shown (set (:visible-formats options))))]
                  (answer lobby/act-handler {:user (user "actor" :options {:visible-formats @shown})}
                          {:action :format :format fmt :shown? shown?}))
                @shown)]
    (is (= #{"standard"} (tick! "startup" false)))
    (is (= #{"standard"} (tick! "startup" false)) "from another tab, which still shows it ticked")
    (is (= #{"standard" "eternal"} (tick! "eternal" true)))))

(deftest what-is-open-closes-with-its-game
  (is (= {} (first (after {:form {} :deck-modal true} {:action :join :gameid "pending" :how :join}))))
  (is (= [:lobby_invalid-password "Invalid password"]
         (get-in (after {:password-game {:gameid "locked" :how :rejoin}} {:action :password :password "wrong"})
                 [0 :password-game :error]))
      "a rejoin that didn't work has no reply"))

(deftest a-visitor-can-look-at-the-rooms
  (let [request (on-page {})
        lobby #(with-lobbies lobbies (fn [] (answer lobby/act-handler request %)))
        html (fn [[{:keys [page]}]] (html/html page))]
    (is (re-find #"first-t" (html (lobby {:action :room :room "competitive"}))) "the answer has the lobby, since they have no stream")
    (is (not (re-find #"first-t" (html (lobby {:action :room :room "casual"})))))))

(defn- gzipped [^String text]
  (let [out (java.io.ByteArrayOutputStream.)]
    (with-open [gz (java.util.zip.GZIPOutputStream. out)] (.write gz (.getBytes text "UTF-8")))
    (java.io.ByteArrayInputStream. (.toByteArray out))))

(deftest replay-files-come-gzipped
  (let [read-replay #'lobby/read-replay]
    (is (= [{:n 1}] (:history (read-replay (gzipped "{\"history\": [{\"n\": 1}]}")))))
    (is (nil? (read-replay (gzipped "{\"history\": []}"))) "a replay needs a history")
    (is (nil? (read-replay (gzipped "not json"))))
    (is (nil? (read-replay (java.io.ByteArrayInputStream. (byte-array 0)))) "no file")
    (is (nil? (read-replay (gzipped (str "{\"history\": [1], \"pad\": \"" (apply str (repeat (* 65 1024 1024) \x)) "\"}"))))
        "too big once unzipped")))
