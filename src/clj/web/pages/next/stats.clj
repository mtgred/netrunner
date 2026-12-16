(ns web.pages.next.stats
  "The user's stats and game history. The game whose log shows is page state, kept here. The list
  and the log keep their scroll in the browser."
  (:require
   [jinteki.cards :as cards]
   [jinteki.i18n :as i18n]
   [jinteki.settings :as settings]
   [monger.collection :as mc]
   [views.stats :as view]
   [views.utils :as utils]
   [web.pages.next.ds :as ds]
   [web.stats :as stats]))

(defonce ^:private pages (atom {}))

(def ^:private card-patterns
  (memoize (fn [all-cards _card-language] (utils/card-patterns (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn- act
  "JS that POSTs action k, with data, to act-handler."
  ([k] (act k nil))
  ([k data] (ds/post "/next/stats/act" (merge {:action k} data))))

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
           (:game-log :history) nil
           (ds/unhandled :stats element)))})

(defn- origin
  "Where replay links go: the /next pages of the site."
  [{:keys [scheme headers]}]
  (str (name (or scheme :http)) "://" (get headers "host") "/next"))

(defn- games [request]
  (let [{:keys [status body]} (stats/history (assoc request :params {}))]
    (if (= 200 status) body [])))

(defn- page [{{:keys [username] :as user} :user :as request}]
  (let [{:keys [view-game filter-replays]} (get @pages username)
        games (games request)]
    [:div#stats-page {:style {:display "contents"}}
     (view/stats-page ctx {:user user
                           :options (merge (settings/defaults) (:options user))
                           :stats (:stats user)
                           :games games
                           :filter-replays filter-replays
                           :view-game (when view-game
                                        (merge (some #(when (= (:gameid view-game) (:gameid %)) %) games) view-game))
                           :card-patterns (card-patterns @cards/all-cards i18n/*card-language*)
                           :all-cards @cards/all-cards
                           :origin (origin request)})]))

(defn content [request]
  (page request))

(defn act-handler
  [{db :system/db {:keys [username]} :user :as request}]
  (let [{:keys [action gameid]} (ds/data request)
        with-id (assoc request :path-params {:gameid gameid})]
    (case action
      :return (swap! pages update username dissoc :view-game)
      :filter-replays (swap! pages update-in [username :filter-replays] not)
      :view-log (let [{:keys [status body]} (stats/fetch-log with-id)]
                  (when (= 200 status)
                    (swap! pages assoc-in [username :view-game] {:gameid gameid :log body})))
      :share (stats/share-replay with-id)
      :unshare (stats/unshare-replay with-id)
      :clear-stats (stats/clear-userstats-handler request)
      nil)
    (ds/respond request {:patch (page (assoc request :user (mc/find-one-as-map db "users" {:username username})))})))
