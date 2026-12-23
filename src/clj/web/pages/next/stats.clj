(ns web.pages.next.stats
  "The user's stats and game history. The game whose log shows is page state."
  (:require
   [jinteki.cards :as cards]
   [jinteki.settings :as settings]
   [views.stats :as view]
   [web.data :as data]
   [web.pages.next.ds :as ds :refer [act]]
   [web.pages.next.replay :as replay]
   [web.stats :as stats]))

(defn- page-state [request]
  (ds/page-state request :stats {}))

(def ^:private ctx
  {:on (fn [element & [arg]]
         (case element
           :return {:data-on:click (act :return)}
           :share {:data-on:click (act :share {:gameid arg})}
           :unshare {:data-on:click (act :unshare {:gameid arg})}
           :launch {:data-on:click (str "window.location = '/next/replay/" (:gameid arg) "'")}
           :clear-stats {:data-on:click (act :clear-stats)}
           :view-log {:data-on:click (act :view-log {:gameid (:gameid arg)})}
           :filter-replays {:data-on:click (act :filter-replays)}
           ;; The morph keeps the element of the last log, and its scroll.
           :game-log {:data-init "el.scrollTop = 0"}
           ;; The list isn't on the page while a log is. Then it's back where it was.
           :history {:data-init "el.scrollTop = $_listTop"
                     :data-on:scroll "$_listTop = el.scrollTop"}
           (ds/unhandled :stats element)))})

(defn- games [request]
  (let [{:keys [status body]} (stats/history (assoc request :params {}))]
    (if (= 200 status) body [])))

(defn page [{user :user :as request}]
  (let [{:keys [view-game filter-replays]} @(page-state request)
        games (games request)]
    (view/stats-page ctx {:user user
                          :options (settings/with-defaults (:options user))
                          :stats (:stats user)
                          :games games
                          :filter-replays filter-replays
                          :view-game (when view-game
                                       (merge (some #(when (= (:gameid view-game) (:gameid %)) %) games) view-game))
                          :card-patterns (data/card-patterns)
                          :all-cards @cards/all-cards
                          :origin (str (replay/origin request) "/next")})))

(defn act-handler [request]
  (let [{:keys [action gameid]} (ds/data request)
        with-id (assoc request :path-params {:gameid gameid})
        page! #(do (apply swap! (page-state request) %&) nil)
        effect (case action
                 :return (page! dissoc :view-game)
                 :filter-replays (page! update :filter-replays not)
                 :view-log (let [{:keys [status body]} (stats/fetch-log with-id)]
                             (when (= 200 status)
                               (page! assoc :view-game {:gameid gameid :log body})))
                 :share (do (stats/share-replay with-id) nil)
                 :unshare (do (stats/unshare-replay with-id) nil)
                 :clear-stats (do (stats/clear-userstats-handler request) nil)
                 nil)
        request (cond-> request (= :clear-stats action) (update :user dissoc :stats))]
    (ds/respond request {:page (page request)} effect)))
