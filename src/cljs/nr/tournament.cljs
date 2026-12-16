(ns nr.tournament
  (:require
   [clojure.string :as str]
   [nr.appstate :refer [app-state]]
   [nr.utils :refer [non-game-toast]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [views.tournament :as view]))

(defonce active-round
  ^{:doc "State of any active tournament timer from the appstate (remote)"}
  (r/atom nil))

(defonce stored-tables
  ^{:doc "State of all competitive lobbies (editable)"}
  (r/atom []))

(defonce invariable-tables
  ^{:doc "Stored tables, but doesn't change as you edit things"}
  (r/atom []))

(defonce tournament-state
  ^{:doc "State of the timer to be created"}
  (r/atom view/default-settings))

(defn countdown [target-time]
  (let [remaining (r/atom nil)
        interval (r/atom nil)]
    (r/create-class
      {:component-did-mount
       (fn []
         (reset! remaining (view/time-until target-time))
         (reset! interval
                 (js/setInterval #(reset! remaining (view/time-until target-time)) 1000)))
       :component-will-unmount
       (fn []
         (js/clearInterval @interval)
         (reset! interval nil))
       :reagent-render
       (fn []
         [:span {:style (when (<= (first @remaining) 0) {:color "red"})}
          (view/countdown-text @remaining)])})))

(defn- refresh! []
  (ws/ws-send! [:tournament/view-tables {}])
  (non-game-toast "refreshing tables..." "info" nil))

(defn tournament []
  (r/with-let [user (r/cursor app-state [:user])
               announce-text (r/atom "")
               ctx {:countdown (fn [round-end] [countdown round-end])
                    :on (fn [element & [arg]]
                          (case element
                            :setting {:on-change #(let [t (.-target %)
                                                        v (case (.-type t)
                                                            "checkbox" (.-checked t)
                                                            "number" (.-valueAsNumber t)
                                                            (.-value t))]
                                                    (swap! tournament-state assoc-in arg v))}
                            :declare (when-not @active-round
                                       {:on-click (fn []
                                                    (non-game-toast "locking in a round structure..." "info" nil)
                                                    (ws/ws-send! [:tournament/declare-round {:tournament-settings @tournament-state}]))})
                            :conclude (when @active-round
                                        {:on-click (fn []
                                                     (when (js/confirm "Are you sure you want to conclude the round? This CANNOT be undone")
                                                       (non-game-toast "attempting to conclude round..." "info" nil)
                                                       (ws/ws-send! [:tournament/conclude-round {}])))})
                            :refresh {:on-click refresh!}
                            :commit {:on-click (fn []
                                                 (ws/ws-send! [:tournament/update-tables {:competitive-lobbies @stored-tables}])
                                                 (non-game-toast "locking in changes..." "info" nil))}
                            :excluded {:on-change #(swap! stored-tables update-in [arg :excluded?] not)}
                            :time-extension {:on-change #(swap! stored-tables assoc-in [arg :time-extension] (.. % -target -valueAsNumber))}
                            :announce-input {:on-change #(reset! announce-text (.. % -target -value))}
                            :announce (when-not (str/blank? @announce-text)
                                        {:on-click (fn []
                                                     (non-game-toast "announcing..." "info" nil)
                                                     (ws/ws-send! [:tournament/announce {:msg @announce-text}])
                                                     (reset! announce-text ""))})))}]
    [view/tournament-page ctx {:user @user
                               :active-round @active-round
                               :tables @stored-tables
                               :committed @invariable-tables
                               :settings @tournament-state
                               :announce @announce-text}]))

;; ws handlers

(defmethod ws/event-msg-handler :tournament/view-tables [{{:keys [competitive-lobbies tournament-state] :as d} :?data}]
  (let [player-split (view/split-players competitive-lobbies)]
    (reset! stored-tables player-split)
    (reset! invariable-tables player-split))
  (js/console.log (str "Data: " d))
  (reset! active-round tournament-state)
  (non-game-toast "tables refreshed!" "info" nil))

(defmethod ws/event-msg-handler :tournament/declare-round [{{:keys [error]} :?data}]
  (non-game-toast error "error" nil))
