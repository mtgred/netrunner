(ns web.pages.next.status
  "The top bar of every /next page, as the SPA's: zoom, the lobby's game count, and the buttons of
  the user's started game or replay."
  (:require
   [jinteki.settings :as settings]
   [taoensso.timbre :as timbre]
   [views.lobby :refer [filter-games]]
   [views.status-bar :refer [game-count in-game-buttons replay-buttons spectator-list zoom-controls]]
   [web.app-state :as app-state]
   [web.lobby :as lobby]
   [web.pages.next.ds :as ds]
   [web.pages.next.replay :as replay]))

(defn visible-formats
  "The formats the user shows in the lobby, from their account."
  [user]
  (set (or (get-in user [:options :visible-formats]) settings/default-visible-formats)))

(def ^:private ^:dynamic *missing*
  "Called with a view element that has no handler here, and so renders without one. Logs it, once."
  (memoize (fn [element] (timbre/warn "No MPA handler for status bar element" element))))

(def ^:private ctx
  {:on (fn [element & [side]]
         (when-let [js (case element
                         :zoom-out "@pageZoomOut()"
                         :zoom-reset "@pageZoomReset()"
                         :zoom-in "@pageZoomIn()"
                         (:concede :leave-game :mute-spectators) (ds/post "/next/game/status" {:event element})
                         :replay-side (ds/post "/next/game/replay/act" {:action :side :side side})
                         (*missing* element))]
           {:data-on:click js}))})

(defn- game-count-of
  "The lobby games the top bar counts for user, in the formats they show."
  [user]
  (count (filter-games user
                       (lobby/filter-lobby-list (lobby/sorted-lobbies (app-state/get-lobbies)) user)
                       (visible-formats user))))

(defn status-bar
  "The SPA's top bar, in the user's game, lobby, if any, or replay. The zoom is the device's, so the
  browser shows it and morphs skip it."
  ([viewer lobby] (status-bar viewer lobby (some? (replay/session (:username viewer)))))
  ([viewer lobby replay?]
   [:div#status
    [:div
     (let [[tag & children] (zoom-controls ctx settings/zoom-default)]
       (into [tag {:data-ignore-morph "" :data-init "@pageZoomControls()"}] children))
     (game-count ctx (game-count-of viewer) true)
     (in-game-buttons ctx viewer lobby nil)
     (when replay?
       (replay-buttons ctx "local-replay"))
     (when lobby
       (spectator-list (lobby/lobby-summary lobby true)))]]))
