(ns nr.new-game
  (:require
    [nr.appstate :refer [app-state]]
    [nr.auth :refer [authenticated] :as auth]
    [jinteki.utils :refer [str->int]]
    [nr.utils :refer [focus-on-mount]]
    [nr.ws :as ws]
    [reagent.core :as r]
    [views.new-game :refer [form-error new-game-defaults new-game-form new-game-keys]]))

(defn create-game [form lobby-state]
  (authenticated
    (fn [_]
      (if-let [message (form-error @form)]
        (swap! form assoc :flash-message message)
        (do (swap! lobby-state assoc :editing false)
            (ws/ws-send! [:lobby/create (select-keys @form new-game-keys)]))))))

(defn- on-field
  "The handlers of the form's field k."
  [form k kind]
  (case kind
    :checkbox {:on-change #(let [checked (.. % -target -checked)]
                             (swap! form assoc k checked)
                             (case k
                               :protected (swap! form assoc :password
                                                 (if checked
                                                   (get-in @app-state [:options :default-password] "")
                                                   ""))
                               :timed (swap! form assoc :timer (if checked 35 nil))
                               nil))}
    :number {:on-change #(let [value (str->int (.. % -target -value))]
                           (when-not (js/isNaN value)
                             (swap! form assoc k value)))}
    (cond-> {:on-change #(swap! form assoc k (.. % -target -value))}
      (= :password k) (assoc :ref focus-on-mount))))

(defn create-new-game [lobby-state user]
  (r/with-let [form (r/atom (new-game-defaults (assoc @user :options (:options @app-state)) (:room @lobby-state)))
               ctx {:on (fn [element & [k kind]]
                          (case element
                            :create {:on-click #(create-game form lobby-state)}
                            :cancel {:on-click #(do (.preventDefault %)
                                                    (swap! lobby-state assoc :editing false))}
                            :field (on-field form k kind)))}]
    (fn [_lobby-state user]
      [new-game-form ctx @form (:block-game-creation @app-state) (:has-api-keys @user false)])))
