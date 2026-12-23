(ns web.pages.next.replay
  "Replays on /next, run on the server: their state, what their elements do, and their requests. The
  board of /next/play?replay=<id> shows the one with that id in place of the user's game.
  Its session holds game.replay's atoms: the timeline, the replay-status with the position, autoplay
  and annotations, and the state shown."
  (:require
   [cheshire.core :as json]
   [clojure.core.cache.wrapped :as cache]
   [clojure.string :as str]
   [game.replay :as replay]
   [jinteki.i18n :refer [tr-span]]
   [jinteki.sounds :refer [sounds-since]]
   [web.pages.next.ds :as ds]
   [web.stats :as stats]
   [web.ws :as ws]))

;;; The session

(defonce ^{:private true :doc "By id, the 50 used last. A long one takes some MB."}
  sessions (cache/lru-cache-factory {} :threshold 50))

(defn session
  "The session of the replay that the request's page shows, if any. Its id is in the page's URL, and
  its requests have it in the signal $replay. Only the user who opened it has it."
  [{:keys [user params] :as request}]
  (when-let [id (or (:replay params) (:replay (ds/signals request)))]
    (let [s (get (cache/hit sessions id) id)]
      (when (= (:username user) (get-in s [:user :username])) s))))

(def ^:private no-annotations {:turns {:corp {} :runner {}} :clicks {}})

(defn- deletable
  "annotations, each with :deletable: whether username wrote it, or played in the game."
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

(defn- new-deps
  "What game.replay's fns work on."
  []
  {:app-state (atom {})
   :game-state (atom nil)
   :last-state (atom nil)
   :replay-status (atom {:autoplay false :speed 1600 :loads 0})
   :replay-timeline (atom [])
   :replay-side (atom :spectator)
   :load-notes (fn [] nil)})

(defn start!
  "Starts a replay session for user on record, a replay's :history and :replay-shared, as gameid,
  \"local-replay\" for a file. It jumps to jump-to, {:n step :d diffs} or {:bug n}, else the start.
  origin is the site's, for the links. Returns the session."
  [db user record gameid {:keys [jump-to origin]}]
  (let [deps (new-deps)
        init (replay/replay-init-state-from-history record gameid)
        s {:id (str (random-uuid)) :deps deps :db db :user user :gameid gameid :origin origin}]
    (reset! (:game-state deps) (dissoc init :replay-diffs))
    (replay/populate-replay-timeline! (assoc deps :get-remote-annotations (fn [_] (fetch-remote! s))) init)
    ;; Where it stays when jump-to is past the end.
    (replay/replay-jump! deps 0)
    (when jump-to
      (replay/replay-jump-to! deps jump-to))
    (cache/miss sessions (:id s) s)
    s))

(defn- notes-at
  "Where the notes shown now are kept: the active side's turn, and the step."
  [gs {:keys [n]}]
  [(keyword (:active-player gs)) (keyword (str (:turn gs))) (keyword (str n))])

(defn- set-notes
  "annotations with the :turn notes, the click's :notes or their :type set, at a place from notes-at."
  [annotations [side t c] {:keys [turn] :as change}]
  (cond
    (nil? turn) (let [{:keys [notes type] :as note} (merge {:notes "" :type :none} (get-in annotations [:clicks c]) change)]
                  (if (and (str/blank? notes) (= :none type))
                    (update annotations :clicks dissoc c)
                    (assoc-in annotations [:clicks c] note)))
    (str/blank? turn) (update-in annotations [:turns side] dissoc t)
    :else (assoc-in annotations [:turns side t] {:notes turn})))

(defn- replace-annotations
  "status with other annotations. The notes fields are new ones for each of the :loads, see on-fn."
  [status annotations]
  (-> status (assoc :annotations annotations) (update :loads inc)))

(defn- position
  "Where the replay is, as replay-jump-to! takes it: the step :n, and how many of its diffs are done."
  [status timeline]
  {:n (:n status) :d (replay/step-diffs status timeline)})

(defn- autoplay-step!
  "Steps past the states with nothing to show, then once more. The next step comes after :speed ms,
  double when the turn :ended."
  [{:keys [replay-status replay-timeline game-state] :as deps}]
  (let [turn-ended? (:end-turn @game-state)]
    (while (and (replay/ignore-diff? @game-state)
                (not (replay/replay-reached-end? @replay-status @replay-timeline)))
      (replay/replay-forward! deps))
    (replay/replay-forward! deps)
    (swap! replay-status assoc :ended (and (not turn-ended?) (:end-turn @game-state)))))

(defn act!
  "Runs the replay's :action with its args. :text is the notes of the :field, or an annotations file.
  :at is where the page was: notes go to that step, and autoplay goes on only from there, or it would
  be twice as fast with the replay in two windows."
  [{:keys [deps] :as s} {:keys [action n delta side field at i text] :as args}]
  (let [{:keys [replay-status replay-timeline game-state replay-side last-state]} deps]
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
          :play-pause (when (:autoplay (swap! replay-status update :autoplay not))
                        (autoplay-step! deps))
          :autoplay-step (when (and (:autoplay @replay-status) (= at (position @replay-status @replay-timeline)))
                           (autoplay-step! deps))
          :side (when (#{:corp :runner :spectator} side)
                  (reset! replay-side side)
                  (swap! game-state assoc :side side)
                  (reset! last-state @game-state))
          :share-timestamp (swap! replay-status update :show-link? not)
          :notes (swap! replay-status update :annotations set-notes at
                        (case field
                          :turn {:turn (str text)}
                          :click {:notes (str text)}
                          (select-keys args [:type])))
          :refresh-annotations (fetch-remote! s)
          :load-annotations (when-let [anno (get (:remote-annotations @replay-status) i)]
                              (swap! replay-status replace-annotations anno))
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
                                   (swap! replay-status replace-annotations
                                          (merge no-annotations (select-keys annotations [:turns :clicks]))))
          :clear-annotations (swap! replay-status replace-annotations no-annotations)
          nil)
        (swap! replay-status assoc :sfx-new (sounds-since before @game-state))))))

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
             :click (get-in status [:annotations :clicks c :notes] "")
             :type (get-in status [:annotations :clicks c :type] :none)}
     :notes-at at}))

;;; What the elements do

(defn- post-act
  "JS that runs replay action k, with data, see act!."
  ([k] (post-act k nil))
  ([k data] (ds/post "/next/game/replay/act" (merge {:action k} data))))

(defn on-fn
  "Handler attrs for the replay's elements, else on's, the board's."
  [on {:keys [notes-at] {:keys [n loads]} :status}]
  (fn [element & [arg :as args]]
    (let [[side turn click] (map #(some-> % name) notes-at)
          ;; A notes field is the browser's while its turn or step shows: the next one has its own.
          ;; On change too, which comes before the click on another step.
          notes-field (fn [field place]
                        (let [post-notes (post-act :notes {:at notes-at :field field :text (ds/js "el.value")})]
                          {:id (str "notes-" (name field) "-" place "-" loads)
                           :data-ignore-morph ""
                           :data-on:input__debounce.300ms post-notes
                           :data-on:change post-notes}))]
      (case element
        ;; Its init runs again when n changes, so the step shown stays in view.
        :timeline {:data-init (str "@timeline(" n ")")}
        :jump {:data-on:click (post-act :jump {:n arg})}
        :speed {:data-on:click (post-act :speed {:delta arg})}
        (:step-backward :log-backward :play-pause :log-forward :step-forward :share-timestamp
         :refresh-annotations :publish-annotations :clear-annotations)
        {:data-on:click (post-act element)}
        :start-new-game {:data-on:click (ds/post "/next/game/replay/new-game")}
        :notes-turn (notes-field :turn (str side turn))
        :notes-click (notes-field :click click)
        :note-type {:data-on:click (post-act :notes {:at notes-at :type arg})}
        (:load-annotations :delete-annotations) {:data-on:click (post-act element {:i arg})}
        :annotations-file {:data-on:change "el.files[0]?.text().then(text => $_annotationsFile = text)"}
        :load-annotations-file {:data-on:click (post-act :load-annotations-file {:text (ds/js "$_annotationsFile")})}
        :save-annotations-file {:data-on:click "location.href = '/next/game/replay/annotations' + location.search"}
        (apply on element args)))))

(defn autoplay-timer
  "While autoplay is on, asks for the next step, until the end. The browser has the timer, so it stops
  with the page, and waits while the tab is hidden: that one gets no pages, see ds/connect."
  [{:keys [timeline] {:keys [autoplay speed ended] :as status} :status}]
  (when (and autoplay (not (replay/replay-reached-end? status timeline)))
    [:div {(str "data-on-interval__duration." (cond-> speed ended (* 2)) "ms")
           (str "document.hidden || " (post-act :autoplay-step {:at (position status timeline)}))}]))

(def key-handlers
  "What the keys do in a replay, see ds/by-key."
  {" " (post-act :play-pause)
   "+" (post-act :speed {:delta 200})
   "-" (post-act :speed {:delta -200})
   "ArrowLeft" (post-act :log-backward)
   "ArrowRight" (post-act :log-forward)
   "Ctrl+ArrowLeft" (post-act :step-backward)
   "Ctrl+ArrowRight" (post-act :step-forward)
   "Shift+ArrowLeft" (post-act :backward)
   "Shift+ArrowRight" (post-act :forward)})

;;; Requests

(defn origin
  "The site's origin, as the browser has it, for the links to replays."
  [{:keys [scheme headers]}]
  (str (get headers "x-forwarded-proto" (name (or scheme :http))) "://" (get headers "host")))

(defn open!
  "Starts the user's replay of :gameid, at the shared position :n and :d, or of the bug report
  :bugid, at its bug :b. Returns the session, or the :toast that says why not, as the args of ds/toast."
  [{db :system/db user :user {:keys [gameid bugid]} :path-params {:strs [n d b]} :query-params :as request}]
  (let [id (or gameid bugid)
        record (stats/replay-for db (:username user) id)
        [n d b] (map #(some-> % parse-long) [n d b])]
    (if (:error record)
      {:toast ["error" [tr-span [:lobby_replay-link-error "Replay link invalid."]] {:time-out 0 :close-button true}]}
      (start! db user record id {:jump-to (cond bugid {:bug (or b 0)}
                                                (and n d) {:n n :d d})
                                 :origin (origin request)}))))

(defn annotations-handler
  "The replay's annotations, as a file to save."
  [request]
  (if-let [{:keys [deps]} (session request)]
    {:status 200
     :headers {"Content-Type" "application/json"
               "Content-Disposition" "attachment; filename=\"Annotations.json\""}
     :body (json/generate-string (:annotations @(:replay-status deps)))}
    {:status 404}))

(defn new-game-handler
  "Leaves the replay for a new game that starts where it is."
  [request]
  (when-let [{:keys [gameid deps]} (session request)]
    (let [status @(:replay-status deps)]
      @(ws/run-event! request :lobby/create
                      {:allow-spectator true
                       :api-access false
                       :format "casual"
                       :gateway-type "Beginner"
                       :open-decklists false
                       :password ""
                       :precon "worlds-2012-a"
                       :replay-id gameid
                       :replay-timestamp (position status @(:replay-timeline deps))
                       :room "casual"
                       :save-replay false
                       :side "Any Side"
                       :singleton false
                       :spectatorhands false
                       :timer nil
                       :title "Replay game"})))
  (ds/respond request {:redirect "/next/play"}))
