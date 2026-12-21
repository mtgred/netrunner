(ns web.pages.next.replay
  "Replays on /next, run on the server. A user watches at most one replay. Their session holds
  game.replay's atoms, as the SPA's replay keeps them: the timeline, the replay-status with the
  position, autoplay and annotations, and the state shown."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [game.replay :as replay]
   [jinteki.sounds :refer [new-sounds]]
   [taoensso.timbre :as timbre]
   [web.stats :as stats]))

(defonce ^:private sessions (atom {}))

(defn session
  "The user's replay session, if they watch one."
  [username]
  (get @sessions username))

(defn end!
  "Ends the user's replay session, or only session s when given."
  ([username] (swap! sessions dissoc username))
  ([username s] (swap! sessions #(cond-> % (identical? s (get % username)) (dissoc username)))))

(def ^:private no-annotations {:turns {:corp {} :runner {}} :clicks {}})

(defn- deletable
  "The SPA's get-remote-annotations: annotations the viewer wrote, or all of them for a player."
  [annotations username gs]
  (for [anno annotations]
    (assoc anno :deletable (or (= username (:username anno))
                               (= username (get-in gs [:corp :user :username]))
                               (= username (get-in gs [:runner :user :username]))))))

(defn- fetch-remote!
  [{:keys [deps db user gameid]}]
  (let [{:keys [replay-status game-state]} deps]
    (when-let [annotations (stats/annotations-for db user gameid)]
      (swap! replay-status assoc :remote-annotations (vec (deletable annotations (:username user) @game-state))))))

(defn- new-deps []
  (let [game-state (atom nil)
        replay-status (atom {:autoplay false :speed 1600})]
    {:app-state (atom {})
     :game-state game-state
     :last-state (atom nil)
     :replay-status replay-status
     :replay-timeline (atom [])
     :replay-side (atom :spectator)
     ;; the SPA's load-notes also fills the textareas, which views render from the annotations
     :load-notes #(swap! replay-status assoc :selected-note-type
                         (get-in @replay-status [:annotations :clicks (keyword (str (:n @replay-status))) :type] :none))
     :get-remote-annotations (fn [_] nil)}))

(defn start!
  "Starts the user's replay session on record, a replay's :history and :replay-shared, as gameid,
  \"local-replay\" for a file. It jumps to jump-to, the SPA's {:n :d} or {:bug}, else the start.
  origin is the site's, for the links. Returns the session."
  [db user record gameid {:keys [jump-to origin]}]
  (let [deps (new-deps)
        init (replay/replay-init-state-from-history record gameid)
        s {:deps deps :db db :user user :gameid gameid :origin origin}]
    (reset! (:game-state deps) (dissoc init :replay-diffs :replay-jump-to))
    (reset! (:last-state deps) @(:game-state deps))
    (replay/populate-replay-timeline! deps init)
    (when (not= "local-replay" gameid)
      (fetch-remote! s))
    (if jump-to
      (replay/replay-jump-to! deps jump-to)
      (replay/replay-jump! deps 0))
    (swap! sessions assoc (:username user) s)
    s))

(defn- notes-at
  "Where the notes shown now are kept: the active side's turn, and the step."
  [gs {:keys [n]}]
  [(keyword (:active-player gs)) (keyword (str (:turn gs))) (keyword (str n))])

(defn- set-notes
  "The SPA's update-notes, with the :turn or :click notes, or the :type, that changed."
  [status gs {:keys [turn click type]}]
  (let [[side t c] (notes-at gs status)
        annotations (:annotations status)
        type (or type (:selected-note-type status))
        click (if (some? click) click (get-in annotations [:clicks c :notes] ""))
        annotations (cond
                      (nil? turn) annotations
                      (str/blank? turn) (update-in annotations [:turns side] dissoc t)
                      :else (assoc-in annotations [:turns side t] {:notes turn}))
        annotations (if (and (str/blank? click) (= :none type))
                      (update annotations :clicks dissoc c)
                      (assoc-in annotations [:clicks c] {:notes click :type type}))]
    (assoc status :annotations annotations :selected-note-type type)))

(defn- set-sfx-new!
  "Keeps the sounds queued since the state before, for the view, as web.game does for a game:
  the state shown has the sounds of the change that made it."
  [{:keys [replay-status game-state]} before]
  (swap! replay-status assoc :sfx-new (vec (new-sounds (:sfx-current-id before) (:sfx @game-state)))))

(defn- autoplay-step!
  "The SPA's autoplay step. Returns the ms to wait before the next one."
  [{:keys [replay-status replay-timeline game-state] :as deps}]
  (let [before @game-state
        turn-ended? (:end-turn before)]
    (while (and (replay/ignore-diff? @game-state)
                (not (replay/replay-reached-end? @replay-status @replay-timeline)))
      (replay/replay-forward! deps))
    (replay/replay-forward! deps)
    (set-sfx-new! deps before)
    (cond-> (:speed @replay-status)
      (and (not turn-ended?) (:end-turn @game-state)) (* 2))))

(defn- autoplay!
  "Steps the replay while autoplay is token, and calls changed! after each step that changed it."
  [username {:keys [deps] :as s} token changed!]
  (future
    (try
      (loop []
        (when (and (identical? s (session username))
                   (identical? token (:autoplay @(:replay-status deps))))
          (let [before @(:game-state deps)
                wait (locking deps (autoplay-step! deps))]
            (when-not (identical? before @(:game-state deps))
              (changed!))
            (Thread/sleep (long wait))
            (recur))))
      (catch Exception e
        (timbre/error e "replay autoplay failed")))))

(defn act!
  "Runs the user's replay :action with its args, as the SPA's replay panel, status bar and notes
  do. :text is the notes of the :field, or an annotations file. Notes typed :at another step than
  the one shown are dropped. changed! sends the user the
  replay again, for autoplay."
  [username {:keys [deps] :as s} {:keys [action n delta side field at i text] :as args} changed!]
  (let [{:keys [replay-status game-state replay-side last-state]} deps]
    (locking deps
      (let [before @game-state]
        (case action
          :jump (replay/replay-jump! deps n)
          :step-backward (replay/replay-step-backward! deps)
          :log-backward (replay/replay-log-backward! deps)
          :log-forward (replay/replay-log-forward! deps)
          :step-forward (replay/replay-step-forward! deps)
          :backward (replay/replay-backward! deps)
          :forward (replay/replay-forward! deps)
          :speed (swap! replay-status update :speed #(min 10000 (max 100 (- % delta))))
          :play-pause (let [token (when-not (:autoplay @replay-status) (Object.))]
                        (swap! replay-status assoc :autoplay (or token false))
                        (when token (autoplay! username s token changed!)))
          :side (when (#{:corp :runner :spectator} side)
                  (reset! replay-side side)
                  (swap! game-state assoc :side side)
                  (reset! last-state @game-state))
          :share-timestamp (swap! replay-status update :show-link? not)
          :notes (when (or (not at) (= at (notes-at @game-state @replay-status)))
                   (swap! replay-status set-notes @game-state (if (#{:turn :click} field)
                                                                {field (str text)}
                                                                (select-keys args [:type]))))
          :refresh-annotations (fetch-remote! s)
          :load-annotations (when-let [anno (get (:remote-annotations @replay-status) i)]
                              (swap! replay-status assoc :annotations anno))
          :delete-annotations (when-let [anno (get (:remote-annotations @replay-status) i)]
                                (when (= 200 (:status (stats/delete-annotations
                                                        {:system/db (:db s) :user (:user s)
                                                         :path-params {:gameid (:gameid s) :date (str (:date anno))}})))
                                  (fetch-remote! s)))
          :publish-annotations (when (= 200 (:status (stats/publish-annotations
                                                       {:system/db (:db s) :user (:user s)
                                                        :path-params {:gameid (:gameid s)}
                                                        :body (assoc (:annotations @replay-status) :date (System/currentTimeMillis))})))
                                 (fetch-remote! s))
          :load-annotations-file (when-let [annotations (try (json/parse-string text true) (catch Exception _ nil))]
                                   (swap! replay-status assoc :annotations
                                          (merge no-annotations (select-keys annotations [:turns :clicks]))))
          :clear-annotations (swap! replay-status assoc :annotations no-annotations)
          nil)
        (set-sfx-new! deps before)))))

(defn view
  "What the user's board and replay panel are drawn from: the state :gs, from the :side, the
  :timeline, the :status, the :link to share, the :notes shown now, and where they're kept."
  [{:keys [deps gameid origin]}]
  (let [{:keys [replay-status replay-timeline game-state replay-side]} deps
        gs @game-state
        status @replay-status
        timeline @replay-timeline
        [side t c :as at] (notes-at gs status)]
    {:gs (assoc gs :sfx-new (:sfx-new status))
     :side @replay-side
     :timeline timeline
     :status status
     :link (when (and (not= "local-replay" gameid) (:replay-shared gs))
             (str origin "/next/replay/" gameid "?n=" (:n status) "&d=" (replay/step-diffs status timeline)))
     :notes {:turn (get-in status [:annotations :turns side t :notes] "")
             :click (get-in status [:annotations :clicks c :notes] "")}
     :notes-at at}))

(defn annotations-json
  "The annotations, as the SPA's Save downloads them."
  [{:keys [deps]}]
  (json/generate-string (:annotations @(:replay-status deps))))

(defn timestamp
  "Where the replay is, for a game started from it."
  [{:keys [deps]}]
  (let [status @(:replay-status deps)]
    {:n (:n status) :d (replay/step-diffs status @(:replay-timeline deps))}))
