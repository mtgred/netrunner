(ns web.pages.next.lobby
  "The lobby, at /play when the user has no started game. After a change to the lobby list or to
  their lobby, its stream sends the viewer the whole lobby again, or moves them to the board when
  their game started. A visitor has no stream: the lobby is the answer to what they do."
  (:require
   [cheshire.core :as json]
   [jinteki.settings :as settings]
   [jinteki.utils :refer [slug->format superuser? to?]]
   [views.lobby :refer [button-bar game-list password-prompt start-replay]]
   [views.new-game :refer [form-error new-game-defaults new-game-form new-game-keys]]
   [views.pending-game :refer [pending-game select-deck-modal]]
   [web.app-state :as app-state]
   [web.auth :as auth]
   [web.decks :as decks]
   [web.lobby :as lobby]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.pages.next.replay :as replay]
   [web.pages.next.status :refer [visible-formats]]
   [web.ws :as ws]))

(defn- page-state [request]
  (ds/page-state request :lobby {:room "casual"}))

(defn- act
  "JS that POSTs action k, with data, to act-handler. It has its own path, since the lobby also shows
  at the URL of a replay that can't be opened."
  ([k] (act k nil))
  ([k data] (ds/post "/next/lobby/act" (merge {:action k} data))))

(def ^:private submit-password
  (act :password {:password (ds/js "$_password")}))

(defn- on-field
  "Handlers of the new game form's field k, which send its value as the browser has it. What is typed
  is in signals until the form is sent."
  [form k kind]
  (case kind
    (:text :number) (let [signal (ds/signal :form k)]
                      {:data-bind signal :data-signals {signal (str (k form))}})
    :checkbox {:data-on:change (act :field {:k k :value (ds/js "el.checked")})}
    (:select :radio) {:data-on:change (act :field {:k k :value (ds/js "el.value")})}))

(defn- on-fn
  "What the elements of views.lobby do. arg is mostly the element's game, and form the new game's."
  [user form]
  (fn [element & [arg & args]]
    (case element
      ;; An open one stays open: Bootstrap opens it with a class. The menu is a span, since a morph can
      ;; make a div out of another one of the row, with that one's class.
      (:filter :menu) {:data-preserve-attr "class"}
      :game-row {:id (str "game-" (:gameid arg))}
      ;; Clicks in the dropdown stop at it, or Bootstrap closes it.
      :format-toggle {:data-on:change (act :format {:format arg :shown? (ds/js "el.checked")})
                      :data-on:click "evt.stopPropagation()"}
      :format-label {:data-on:click "evt.stopPropagation()"}
      :create {:data-on:click (act :create {:title (ds/js "$_formTitle")
                                            :password (ds/js "$_formPassword")
                                            :timer (ds/js "$_formTimer")})}
      (:reload :new-game :cancel :load-replay :cancel-replay :password-cancel
       :start :leave :swap :select-deck-open)
      {:data-on:click (act element)}
      :room {:data-on:click (act :room {:room arg})}
      :start-replay {:data-on:click "@startReplay()"}
      :replay-file nil
      :field (let [[kind] args]
               (cond-> (on-field form arg kind)
                 (= :password arg) (assoc :data-init "el.focus()")))
      (:join :watch :rejoin) (let [[side] args]
                               {:data-on:click (act :join {:gameid (:gameid arg) :how element :request-side side})})
      :password-input {:data-bind "_password"
                       :data-signals {"_password" ""}
                       :data-init "el.focus()"
                       :data-on:keydown (ds/by-key {"Enter" submit-password})}
      :password-submit {:data-on:click submit-password}
      :game-title (when (or (superuser? user) (to? user))
                    {:data-on:click (act :mod-menu {:gameid (:gameid arg)})})
      :mod-action (let [[event] args]
                    {:data-on:click (act :mod {:gameid (:gameid arg) :event event})})
      :swap-side {:data-on:click (act :swap {:side arg})}
      :select-deck {:data-on:click (act :select-deck {:deck-id (:_id arg)})}
      :chat-list (ds/follow "_chatPinned")
      :chat-input {:data-bind "_lobbyChat" :data-signals {"_lobbyChat" ""}}
      :chat-send {:data-on:submit__prevent (str "$_chatPinned = true; "
                                                (act :say {:text (ds/js "$_lobbyChat")})
                                                "; $_lobbyChat = ''")}
      (ds/unhandled :lobby element))))

(defn- render
  "The lobby as the viewer sees it. decks are the ones they can pick for a game."
  [{{:keys [username] :as viewer} :user :keys [decks] :as request}]
  (let [{:keys [room mod-menus password-game form deck-modal replay]} @(page-state request)
        ctx {:on (on-fn viewer form)}
        lobby {:user viewer
               :options (settings/with-defaults (:options viewer))
               :games (vec (lobby/visible-lobbies viewer))
               :room room
               :visible-formats (visible-formats viewer)
               :current-game (some-> (app-state/uid->lobby username) (lobby/lobby-summary true))
               :decks decks
               :editing (some? form)
               :mod-menus (set mod-menus)}]
    [:div.container
     [:div.lobby-bg]
     [:div.lobby.panel.blue-shade
      [:div.games
       [button-bar ctx lobby]
       [game-list ctx lobby]]
      [:div.game-panel
       (let [prompt-game (some #(when (= (:gameid password-game) (:gameid %)) %) (:games lobby))
             current-game (:current-game lobby)]
         (cond
           replay
           (start-replay ctx (:invalid? replay))
           form
           (new-game-form ctx form (:block-game-creation @app-state/app-state) (:has-api-keys viewer))
           prompt-game
           (password-prompt ctx prompt-game (name (:how password-game)) (:error password-game))
           (and current-game (not (:started current-game)))
           (pending-game ctx lobby)))]]
     ;; Outside the panel, whose backdrop filter would hold the fixed modal inside it.
     (when (and deck-modal (:current-game lobby))
       (layout/modal (act :select-deck-close) (select-deck-modal ctx lobby)))
     (if viewer
       (ds/connect "/next/lobby/stream")
       [:div {:data-init "@login()"}])]))

(defn- with-decks
  "The request with the user's decks, which a stream keeps: a push doesn't read them again."
  [{{:keys [username]} :user db :system/db :as request}]
  (cond-> request username (assoc :decks (decks/user-decks db username))))

(defn page
  "The /play page when the user has no started game."
  [request]
  (render (with-decks request)))

(defn stream-handler
  "Sends the lobby, or the way to the board once the user's game has started."
  [request]
  (ds/stream (with-decks request) :lobby
             (fn [{{:keys [username]} :user :as request}]
               (if (:started (app-state/uid->lobby username))
                 {:redirect "/next/play"}
                 {:page (render request)}))))

(defn- set-field
  "The form with field k set to v, and what goes with it."
  [form k v options]
  (case k
    :protected (assoc form :protected v :password (if v (:default-password options "") ""))
    :timed (assoc form :timed v :timer (when v 35))
    (:side :format :singleton :gateway-type :precon :description :allow-spectator :spectatorhands
     :open-decklists :save-replay :api-access) (assoc form k v)
    form))

(defn- toggle [ids id]
  (if (contains? ids id) (disj ids id) (conj (set ids) id)))

(defn- show-format!
  "Shows or hides the games of format fmt in the user's lobby, and saves that on their account."
  [db {:keys [username] :as user} fmt shown?]
  (when (contains? slug->format fmt)
    (let [shown (vec (sort ((if shown? conj disj) (visible-formats user) fmt)))]
      (auth/save-options! db username {:visible-formats shown})
      (ds/set-option! username :visible-formats shown)
      (ds/push! :status [username]))))

(defn- join!
  "Joins the game as :how says, :join, :watch or :rejoin, on :request-side. Returns the message that
  says why not, if any, an i18n key and its fallback."
  [request {:keys [gameid how request-side password]}]
  (when-let [game (app-state/get-lobby gameid)]
    (case @(ws/run-event! request
                          (case how
                            :join :lobby/join
                            :watch (if (:started game) :game/watch :lobby/watch)
                            :rejoin :game/rejoin)
                          (cond-> {:gameid gameid}
                            request-side (assoc :request-side request-side)
                            password (assoc :password password)))
      403 [:lobby_invalid-password "Invalid password"]
      404 [:lobby_not-allowed "Not allowed"]
      ;; A rejoin has no reply.
      (when (and password (not= gameid (:gameid (app-state/uid->lobby (get-in request [:user :username])))))
        [:lobby_invalid-password "Invalid password"]))))

(def ^:private mod-events
  {:reset :lobby/rename-game
   :delete :lobby/delete-game
   :shift :lobby/shift-game})

(defn act-handler
  "Runs the :action of an element, see on-fn, then sends the user the lobby. What changes a game goes
  through the websocket's handlers, which check that the user can do it."
  [{{:keys [username options] :as user} :user db :system/db :as request}]
  (let [{:keys [action gameid] :as data} (ds/data request)
        {:keys [form password-game room]} @(page-state request)
        page! (partial swap! (page-state request))
        close-forms! #(page! dissoc :form :password-game :deck-modal)
        my-game! (fn [id data]
                   (when-let [{:keys [gameid]} (app-state/uid->lobby username)]
                     @(ws/run-event! request id (assoc data :gameid gameid))))]
    (case action
      :reload nil
      :format (show-format! db user (:format data) (:shown? data))
      :room (when (#{"casual" "competitive"} (:room data))
              (page! #(-> % (assoc :room (:room data)) (dissoc :form :mod-menus))))
      :new-game (page! assoc :form (new-game-defaults user room))
      :field (page! #(cond-> % (:form %) (update :form set-field (:k data) (:value data) options)))
      :create (when form
                (let [form (cond-> (assoc form :title (str (:title data)))
                             (:protected form) (assoc :password (str (:password data)))
                             (:timed form) (update :timer #(or (parse-long (str (:timer data))) %)))]
                  (if-let [message (form-error form)]
                    (page! assoc :form (assoc form :flash-message message))
                    (do (close-forms!)
                        @(ws/run-event! request :lobby/create (select-keys form new-game-keys))))))
      :cancel (page! dissoc :form)
      :load-replay (page! assoc :replay {})
      :cancel-replay (page! dissoc :replay)
      :invalid-replay (page! assoc :replay {:invalid? true})
      :join (if (:password (app-state/get-lobby gameid))
              (page! assoc :password-game (select-keys data [:gameid :how :request-side]))
              (do (close-forms!)
                  (join! request data)))
      :password (if-let [message (join! request (assoc password-game :password (:password data)))]
                  (page! assoc-in [:password-game :error] message)
                  (close-forms!))
      :password-cancel (page! dissoc :password-game)
      :mod-menu (page! update :mod-menus toggle gameid)
      :mod (let [event (mod-events (:event data))
                 game (app-state/get-lobby gameid)]
             (when (and event game)
               @(ws/run-event! request event {:gameid gameid
                                              :room (if (= "competitive" (:room game)) "casual" "competitive")}))
             (page! update :mod-menus disj gameid))
      :start (my-game! :game/start nil)
      :leave (my-game! :lobby/leave nil)
      :swap (my-game! :lobby/swap (select-keys data [:side]))
      :select-deck-open (page! assoc :deck-modal true)
      :select-deck-close (page! dissoc :deck-modal)
      :select-deck (do (page! dissoc :deck-modal)
                       (my-game! :lobby/deck (select-keys data [:deck-id])))
      :say (when (seq (:text data))
             (my-game! :lobby/say (select-keys data [:text])))
      nil)
    (if user
      (do (ds/push! :lobby [username])
          {:status 204})
      (ds/respond request {:page (page request)}))))

(def ^:private max-replay-size
  "The most bytes of replay a file may unzip to."
  (* 64 1024 1024))

(defn- read-replay
  "The replay record in body, a gzipped replay file, if it holds one with a history."
  [body]
  (try (let [bytes (with-open [in (java.util.zip.GZIPInputStream. body)] (.readNBytes in (inc max-replay-size)))
             record (when (<= (count bytes) max-replay-size)
                      (json/parse-string (String. ^bytes bytes "UTF-8") true))]
         (when (seq (:history record)) record))
       (catch Exception _ nil)))

(defn replay-handler
  "Opens the replay in the body, a replay file gzipped by mpa.js's startReplay. Answers with its id,
  see replay/session. Gzipped, a big file fits in the server's limit for a request."
  [{:keys [user body] db :system/db}]
  (if-let [record (some-> body read-replay)]
    {:status 200 :body (:id (replay/start! db user record "local-replay" nil))}
    {:status 400}))
