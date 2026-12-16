(ns web.pages.next.lobby
  "The lobby, at /play when the user has no started game. An SSE stream sends the viewer the whole
  lobby again after every change to the lobby list or to their lobby, and moves them to the board
  when their game starts. Commands go to the websocket's handlers through POSTs. Each viewer's page
  state, like their room tab, is kept here."
  (:require
   [jinteki.utils :refer [slug->format superuser? to?]]
   [monger.collection :as mc]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.lobby :refer [button-bar game-list password-prompt]]
   [views.new-game :refer [form-error new-game-defaults new-game-form new-game-keys]]
   [web.app-state :as app-state]
   [web.lobby :as lobby]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.pages.next.status :refer [status-bar visible-formats]]
   [web.ws :as ws]))

(defonce ^:private pages (atom {}))

(defonce ^:private streams (atom {}))

(defn- post-page
  "JS that changes the viewer's page state, see page-handler."
  [change]
  (ds/post "/next/lobby/page" change))

(defn- join
  "JS that joins game as action, with the password typed in the prompt when password? is true."
  [{:keys [gameid]} action request-side password?]
  (ds/post "/next/lobby/join" (cond-> {:gameid gameid :action action :request-side request-side}
                                password? (assoc :password (ds/js "$_password")))))

(defn- join-or-ask-password
  "JS that joins game as action, or asks for the password first."
  [{:keys [gameid password] :as game} action request-side]
  (if password
    (post-page {:password-game {:gameid gameid :action action :request-side request-side}})
    (join game action request-side false)))

(defn- on-field
  "Handlers of the new game form's field k, which send its value as the browser has it."
  [k kind]
  (let [send #(post-page {:field [k (%1 %2)]})]
    (case kind
      :text {:data-on:input__debounce.300ms (send ds/js "el.value")}
      :number {:data-on:change (send ds/js "el.value")}
      :checkbox {:data-on:change (send ds/js-edn "el.checked")}
      (:select :radio) {:data-on:change (send ds/js "el.value")})))

(def ^:private ^:dynamic *missing*
  "Called with a view element that has no handler here, and so renders without one. Logs it, once.
  Tests bind it to throw."
  (memoize (fn [element] (timbre/warn "No MPA handler for lobby element" element))))

(defn- on-fn
  "Handlers for views.lobby's elements. nil for the ones not done yet, which show disabled."
  [user]
  (fn [element & [game & args]]
    (case element
      ;; Morphs would close the open dropdown. The browser already shows the toggles it sent.
      :filter {:data-ignore-morph ""}
      ;; Clicks in the dropdown stop at it, or Bootstrap closes it, as the SPA's handlers do.
      :format-toggle {:data-on:change (ds/post "/next/lobby/formats" {:format game})
                      :data-on:click "evt.stopPropagation()"}
      :format-label {:data-on:click "evt.stopPropagation()"}
      :room {:data-on:click (post-page {:room game})}
      :reload {:data-on:click (post-page {})}
      :new-game {:data-on:click (post-page {:editing true})}
      :load-replay nil
      :create {:data-on:click (ds/post "/next/lobby/create")}
      :cancel {:data-on:click (post-page {:editing false})}
      :field (let [[kind] args]
               (cond-> (on-field game kind)
                 (= :password game) (assoc :data-init "el.focus()")))
      :watch {:data-on:click (join-or-ask-password game "watch" (first args))}
      :join {:data-on:click (join-or-ask-password game "join" (first args))}
      :rejoin {:data-on:click (join-or-ask-password game "rejoin" nil)}
      :password-input (let [[action request-side] args
                            submit (join game action request-side true)]
                        {:data-bind:_password ""
                         :data-init "el.focus()"
                         :data-on:keydown (str "evt.key === 'Enter' && " submit)})
      :password-submit (let [[action request-side] args]
                         {:data-on:click (join game action request-side true)})
      :password-cancel {:data-on:click (post-page {:password-game nil})}
      :game-title (when (or (superuser? user) (to? user))
                    {:data-on:click (post-page {:toggle-mod-menu (:gameid game)})})
      :mod-action {:data-on:click (ds/post "/next/lobby/mod" {:gameid (:gameid game) :action (first args)})}
      (*missing* element))))

(defn- lobby-view
  "The lobby as viewer sees it, with their page state."
  [{:keys [username] :as viewer}]
  (let [{:keys [room mod-menus password-game password-error editing form]} (get @pages username)
        ctx {:on (on-fn viewer)}
        lobby {:user viewer
               :games (vec (lobby/filter-lobby-list (lobby/sorted-lobbies (app-state/get-lobbies)) viewer))
               :room (or room "casual")
               :visible-formats (visible-formats viewer)
               :current-game (some-> (app-state/uid->lobby username) (lobby/lobby-summary true))
               :editing editing
               :mod-menus (set mod-menus)}]
    [:div#lobby-view {:style {:display "contents"}}
     [:div.lobby.panel.blue-shade
     [:div.games
      [button-bar ctx lobby]
      [game-list ctx lobby]]
     [:div.game-panel
      (let [prompt-game (some #(when (= (:gameid password-game) (:gameid %)) %) (:games lobby))]
        (cond
          editing
          (new-game-form ctx form (:block-game-creation @app-state/app-state) (:has-api-keys viewer))
          prompt-game
          (let [{:keys [action request-side]} password-game
                on (:on ctx)]
            (password-prompt (assoc ctx :on #(apply on %1 prompt-game action request-side %&))
                             prompt-game action password-error))))]]]))

(defn- page
  "The lobby page. The stream stays open in a hidden tab, so the user hears who joins and moves to
  the board when the game starts."
  [viewer]
  [:div.container
   [:div.lobby-bg]
   (lobby-view viewer)
   (when viewer
     [:div {:data-init "@get('/next/lobby/stream', {retry: 'always', retryMaxCount: Infinity, openWhenHidden: true})"}])])

(defn content
  "The /play page when the user has no started game."
  [{viewer :user}]
  (page viewer))

(defn- started?
  [username]
  (:started (app-state/uid->lobby username)))

(defn- send-lobby!
  "Sends the stream its lobby, or moves it to the board once the viewer's game has started."
  [sse {:keys [viewer]}]
  (locking sse
    (if (started? (:username viewer))
      (d*/redirect! sse "/next/play")
      (do (d*/patch-elements! sse (layout/html (lobby-view viewer)))
          (d*/patch-elements! sse (layout/html (status-bar viewer (app-state/uid->lobby (:username viewer)))))))))

(defn- push-to!
  "Sends the lobby to the streams of usernames."
  [usernames]
  (doseq [[_ sses] (select-keys @streams usernames)
          [sse stream] sses]
    (try
      (send-lobby! sse stream)
      (catch Exception e
        (timbre/error e "next lobby push failed")))))

(defn push!
  "Sends every lobby page the lobby again."
  []
  (push-to! (keys @streams)))

(reset! lobby/on-broadcast push!)

(defn stream-handler
  "A long-lived SSE stream of the user's lobby."
  [{viewer :user :as request}]
  (layout/sse-response
    request
    {hk-gen/on-open (fn [sse]
                      (let [stream {:viewer viewer}]
                        (swap! streams assoc-in [(:username viewer) sse] stream)
                        (send-lobby! sse stream)))
     hk-gen/on-close (fn [sse _]
                       (let [username (:username viewer)]
                         (swap! streams (fn [s]
                                          (let [s (update s username dissoc sse)]
                                            (cond-> s (empty? (get s username)) (dissoc username)))))))}))

(def ^:private form-fields
  #{:title :side :format :singleton :gateway-type :precon :description :allow-spectator :spectatorhands
    :open-decklists :protected :password :timed :timer :save-replay :api-access})

(defn- set-field
  "The form with field k set to v, as the SPA's form sets it."
  [form k v options]
  (case k
    :protected (assoc form :protected v :password (if v (:default-password options "") ""))
    :timed (assoc form :timed v :timer (when v 35))
    :timer (if-let [n (parse-long (str v))] (assoc form :timer n) form)
    (assoc form k v)))

(defn page-handler
  "A change to the user's page state: :room, :toggle-mod-menu, :password-game, :editing, and a new
  game form's :field, as [k v]."
  [{{:keys [username options] :as user} :user :as request}]
  (let [{:keys [room toggle-mod-menu editing field] :as change} (ds/data request)
        [k v] field]
    (swap! pages update username
           (fn [page]
             (cond-> (or page {})
               room (dissoc :editing :form)
               (true? editing) (assoc :editing true :form (new-game-defaults user (or room (:room page) "casual")))
               (false? editing) (dissoc :editing :form)
               (and (:form page) (contains? form-fields k)) (update :form set-field k v options)
               (contains? change :password-game) (-> (assoc :password-game (:password-game change))
                                                     (dissoc :password-error))
               (#{"casual" "competitive"} room) (assoc :room room)
               toggle-mod-menu (update :mod-menus #(let [ids (set %)]
                                                     (if (contains? ids toggle-mod-menu)
                                                       (disj ids toggle-mod-menu)
                                                       (conj ids toggle-mod-menu)))))))
    (push-to! [username]))
  {:status 204})

(defn formats-handler
  "Shows or hides a :format in the user's lobby, and saves it on their account."
  [{{:keys [username] :as user} :user db :system/db :as request}]
  (let [fmt (:format (ds/data request))]
    (when (contains? slug->format fmt)
      (let [shown (visible-formats user)
            shown (vec (sort (if (contains? shown fmt) (disj shown fmt) (conj shown fmt))))]
        (mc/update db "users" {:username username} {"$set" {"options.visible-formats" shown}})
        (swap! streams update username update-vals #(assoc-in % [:viewer :options :visible-formats] shown))
        (push-to! [username]))))
  {:status 204})

(defn- send!
  "Runs the websocket's handler of event id as the user, and returns its reply, if any."
  [{{:keys [username]} :user :as request} id data]
  (let [reply (promise)
        ret (ws/event-msg-handler {:id id :uid username :ring-req (select-keys request [:user :system/db])
                                   :?data data :?reply-fn #(deliver reply %)})]
    (when (future? ret) @ret)
    (deref reply 0 nil)))

(defn join-handler
  "Joins :gameid as :action, \"join\", \"watch\" or \"rejoin\", with :request-side and :password,
  through the websocket's handler. A wrong password shows in the prompt."
  [{{:keys [username]} :user :as request}]
  (let [{:keys [gameid action request-side password]} (ds/data request)
        game (app-state/get-lobby gameid)
        id (case action
             "join" :lobby/join
             "watch" (if (:started game) :game/watch :lobby/watch)
             "rejoin" :game/rejoin
             nil)
        reply (when (and game id)
                (send! request id (cond-> {:gameid gameid}
                                    request-side (assoc :request-side request-side)
                                    password (assoc :password password))))]
    (swap! pages update username
           #(case reply
              403 (assoc % :password-error [:lobby_invalid-password "Invalid password"])
              404 (assoc % :password-error [:lobby_not-allowed "Not allowed"])
              (dissoc % :password-game :password-error)))
    (push-to! [username]))
  {:status 204})

(defn create-handler
  "Creates the game in the user's new game form, through the websocket's handler, or says why not."
  [{{:keys [username]} :user :as request}]
  (when-let [form (get-in @pages [username :form])]
    (if-let [message (form-error form)]
      (swap! pages assoc-in [username :form :flash-message] message)
      (do (swap! pages update username dissoc :editing :form)
          (send! request :lobby/create (select-keys form new-game-keys)))))
  (push-to! [username])
  {:status 204})

(def ^:private mod-events
  {:reset :lobby/rename-game
   :delete :lobby/delete-game
   :shift :lobby/shift-game})

(defn mod-handler
  "A mod menu :action on :gameid, through the websocket's handler, which checks the user's rights."
  [{{:keys [username]} :user :as request}]
  (let [{:keys [gameid action]} (ds/data request)
        game (app-state/get-lobby gameid)]
    (when-let [id (and game (mod-events action))]
      (send! request id {:gameid gameid
                         :room (if (= "competitive" (:room game)) "casual" "competitive")}))
    (swap! pages update-in [username :mod-menus] #(disj (set %) gameid))
    (push-to! [username]))
  {:status 204})
