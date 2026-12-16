(ns nr.stats
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljs.core.async :refer [<!] :as async]
   [jinteki.cards :refer [all-cards]]
   [nr.ajax :refer [DELETE GET]]
   [nr.appstate :refer [app-state]]
   [nr.auth :refer [authenticated] :as auth]
   [nr.utils :refer [card-patterns set-scroll-top]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [views.stats :as view]
   [views.utils :refer [faction-icon]]))

(def state (r/atom {:games nil}))

(defn- fetch-game-history []
  (go (let [{:keys [status json]} (<! (GET "/profile/history"))]
        (when (= 200 status) (swap! state assoc :games json)))))

(defn update-deck-stats
  "Update the local app-state with a new version of deck stats"
  [deck-id stats]
  (let [deck (first (filter #(= (:_id %) deck-id) (:decks @app-state)))
        deck (assoc deck :stats stats)
        others (remove #(= (:_id %) deck-id) (:decks @app-state))]
    (swap! app-state assoc :decks (conj others deck))))

(defmethod ws/event-msg-handler :stats/update [{{:keys [userstats deck-id deckstats]} :?data}]
  (swap! app-state assoc :stats userstats)
  (update-deck-stats deck-id deckstats))

(defn- set-replay-shared [state gameid shared?]
  (swap! state (fn [s]
                 (-> s
                     (assoc :view-game (assoc (:view-game s) :replay-shared shared?))
                     (update :games (fn [games]
                                      (mapv #(if (= (:gameid %) gameid)
                                               (assoc % :replay-shared shared?)
                                               %)
                                            games)))))))

(defn share-replay [state gameid]
  (go (let [{:keys [status]} (<! (GET (str "/profile/history/share/" gameid)))]
        (when (= 200 status)
          (set-replay-shared state gameid true)))))

(defn unshare-replay [state gameid]
  (go (let [{:keys [status]} (<! (GET (str "/profile/history/unshare/" gameid)))]
        (when (= 200 status)
          (set-replay-shared state gameid false)))))

(defn launch-replay [game]
  (set! (.-location js/window) (view/replay-link (.-origin (.-location js/window)) game)))

(defn clear-user-stats []
  (authenticated
    (fn [_]
      (go (let [result (<! (DELETE "/profile/stats/user"))]
            (swap! app-state assoc :stats result))))))

(def faction-icon-memo (memoize faction-icon))

(defn fetch-log [state game]
  (go (let [{:keys [status json]} (<! (GET (str "/profile/history/" (:gameid game))))]
        (when (= 200 status)
          (swap! state assoc :view-game (assoc game :log json))))))

(defn- scroll-attrs
  "Keeps the element's scroll in scroll-top, and puts it back when it shows again."
  [scroll-top]
  {:ref #(when % (set-scroll-top % @scroll-top))
   :on-scroll #(reset! scroll-top (.. % -target -scrollTop))})

(defn stats []
  (r/with-let [list-scroll-top (atom 0)
               log-scroll-top (atom 0)
               ctx {:on (let [game-log (scroll-attrs log-scroll-top)
                              history (scroll-attrs list-scroll-top)]
                          (fn [element & [arg]]
                            (case element
                              :return {:on-click #(swap! state dissoc :view-game)}
                              :share {:on-click #(share-replay state arg)}
                              :unshare {:on-click #(unshare-replay state arg)}
                              :launch {:on-click #(launch-replay arg)}
                              :clear-stats {:on-click #(clear-user-stats)}
                              :view-log {:on-click #(do (fetch-log state arg)
                                                        (reset! log-scroll-top 0))}
                              :filter-replays {:on-click #(swap! state update :filter-replays not)}
                              :game-log game-log
                              :history history)))}
               _ (fetch-game-history)]
    [view/stats-page ctx (merge @state
                                {:user (:user @app-state)
                                 :options (:options @app-state)
                                 :stats (:stats @app-state)
                                 :card-patterns (card-patterns)
                                 :all-cards @all-cards
                                 :origin (.-origin (.-location js/window))})]))
