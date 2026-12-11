(ns nr.gameboard.settings
  (:require
   [nr.account :refer [post-options]]
   [nr.appstate :refer [app-state]]
   [nr.gameboard.pane-size :refer [reset-pane-size!]]
   [views.gameboard.settings :as settings-view]))

(defn settings-pane []
  (fn []
    [settings-view/settings-pane
     {:options (:options @app-state)
      :on (fn [element & args]
            (case element
              :save-options {:on-click #(post-options (constantly nil))}
              :reset-pane-size {:on-click #(reset-pane-size!)}
              :set-option (let [[k from] args]
                            {:on-change #(swap! app-state assoc-in [:options k]
                                                (let [target (.-target %)]
                                                  (case from
                                                    :checked (.-checked target)
                                                    :value (.-value target)
                                                    :high-res (if (.-checked target) "high" "default"))))})))}]))
