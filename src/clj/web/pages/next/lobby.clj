(ns web.pages.next.lobby
  "The lobby, at /play when the user has no started game. An SSE stream sends the viewer the whole
  lobby again after every change to the lobby list or to their lobby, and moves them to the board
  when their game starts. Commands go to the websocket's handlers through POSTs. Each viewer's page
  state, like their room tab, is kept here."
  (:require
   [jinteki.utils :refer [slug->format]]
   [monger.collection :as mc]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.lobby :refer [button-bar game-list]]
   [web.app-state :as app-state]
   [web.lobby :as lobby]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.pages.next.status :refer [status-bar visible-formats]]))

(defonce ^:private pages (atom {}))

(defonce ^:private streams (atom {}))

(defn- post-page
  "JS that changes the viewer's page state, see page-handler."
  [change]
  (ds/post "/next/lobby/page" change))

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
      :new-game nil
      :load-replay nil
      :watch nil
      :join nil
      :rejoin nil
      :game-title nil
      :mod-action nil
      (*missing* element))))

(defn- lobby-view
  "The lobby as viewer sees it, with their page state."
  [{:keys [username] :as viewer}]
  (let [{:keys [room]} (get @pages username)
        ctx {:on (on-fn viewer)}
        lobby {:user viewer
               :games (vec (lobby/filter-lobby-list (lobby/sorted-lobbies (app-state/get-lobbies)) viewer))
               :room (or room "casual")
               :visible-formats (visible-formats viewer)
               :current-game (some-> (app-state/uid->lobby username) (lobby/lobby-summary true))}]
    [:div#lobby-view {:style {:display "contents"}}
     [:div.lobby.panel.blue-shade
     [:div.games
      [button-bar ctx lobby]
      [game-list ctx lobby]]
     [:div.game-panel]]]))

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

(defn page-handler
  "A change to the user's page state: the :room tab."
  [{{:keys [username]} :user :as request}]
  (let [{:keys [room]} (ds/data request)]
    (swap! pages update username
           (fn [page]
             (cond-> (or page {})
               (#{"casual" "competitive"} room) (assoc :room room))))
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
