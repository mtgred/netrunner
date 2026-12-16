(ns nr.account
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljs.core.async :refer [<!] :as async]
   [clojure.string :as s]
   [jinteki.cards :refer [all-cards]]
   [jinteki.settings :as settings]
   [nr.ajax :refer [DELETE GET POST PUT]]
   [nr.appstate :refer [app-state]]
   [nr.local-storage :as ls]
   [nr.sounds :refer [play-sfx random-sound select-random-from-grouping]]
   [jinteki.i18n :as i18n :refer [tr]]
   [nr.utils :refer [set-scroll-top tr-non-game-toast]]
   [reagent-modals.modals :as reagent-modals]
   [reagent.core :as r]
   [views.account :as view]
   [views.utils :refer [valid-email?]]))

(defn post-response [s response]
  (case (:status response)
    401 (tr-non-game-toast [:settings_invalid-password "Invalid login or password"] "error" nil)
    404 (tr-non-game-toast [:settings_invalid-email "No account with that email address exists"] "error" nil)
    ;; else
    (do (when-let [json (:json response)]
          (when (and (:lang json) (:content json))
            (i18n/insert-lang! (:lang json) (:content json))))
        (tr-non-game-toast [:settings_updated "Profile updated - Please refresh your browser"] "success" nil)))
  (swap! s assoc :flash-message ""))

(defn post-options [callback]
  (let [params (:options @app-state)
        params (if (i18n/get-bundle (:language params))
                 params
                 (assoc params :lang (:language params)))]
    (go (let [response (<! (PUT "/profile" params :json))]
          (callback response)))))

(defn handle-post
  "Handles form submission for user settings.

   IMPORTANT: This function intentionally updates app-state immediately (before the
   server request) to provide instant UI feedback. Settings take effect immediately
   in the application without waiting for server confirmation. This is a deliberate
   design choice to improve user experience - the UI reflects changes instantly
   while the server update happens asynchronously in the background."
  [event s]
  (.preventDefault event)
  (swap! s assoc :flash-message (tr [:settings_updating "Updating profile..."]))
  (let [state-map @s
        ;; Extract all settings from state using the centralized definition
        settings-map (reduce (fn [m {:keys [key]}]
                               (let [value (get state-map key)]
                                 (if (some? value)
                                   (assoc m key value)
                                   m)))
                             {}
                             settings/all-settings)]
    ;; Update app-state with all settings (instant UI update)
    (swap! app-state update :options
           (fn [options]
             (merge options settings-map)))
    ;; Update localStorage: remove sync settings, save local-only settings
    (ls/update-local-storage-settings! settings-map)
    ;; Note: visible-formats is handled separately
    ;; Note: prizes is handled as part of user data, not a setting)
  (post-options #(post-response s %))))

(defn add-user-to-block-list
  [user s]
  (let [blocked-user (:block-user-input @s)
        my-user-name (:username user)
        current-blocked-list (:blocked-users @s)]
    (swap! s assoc :block-user-input "")
    (when (and (not (s/blank? blocked-user))
               (not= my-user-name blocked-user)
               (= -1 (.indexOf current-blocked-list blocked-user)))
      (swap! s assoc :blocked-users (conj current-blocked-list blocked-user)))))

(defn remove-user-from-block-list
  [user-name s]
  (swap! s update :blocked-users #(vec (remove #{user-name} %))))

(defn- clear-card-art [s]
  (swap! s assoc :alt-arts {}))

(defn- reset-card-art [s]
  (let [lang (keyword (get-in @app-state [:options :card-language] "en"))
        res (keyword (get-in @app-state [:options :card-resolution] "default"))]
    (swap! s update :alt-arts view/set-all-art (vals @all-cards) (:all-art-select @s) lang res)))

(defn change-email [_]
  (let [email-state (r/atom {:flash-message ""
                             :email ""})
        ctx {:on (fn [element]
                   (case element
                     :email-form {:on-submit (fn [event]
                                               (.preventDefault event)
                                               (let [email (:email @email-state)]
                                                 (when (valid-email? email)
                                                   (go (let [{status             :status
                                                              {message :message} :json} (<! (PUT "/profile/email" {:email email} :json))]
                                                         (if (= 200 status)
                                                           (-> js/document .-location (.reload true))
                                                           (swap! email-state assoc :flash-message message)))))))}
                     :email-input {:on-change #(swap! email-state assoc :email (-> % .-target .-value))
                                   :on-blur #(if (valid-email? (-> % .-target .-value))
                                               (swap! email-state assoc :flash-message "")
                                               (swap! email-state assoc
                                                      :flash-message (tr [:settings_enter-valid "Please enter a valid email address"])))}
                     :email-update nil
                     :email-cancel {:on-click #(do (.preventDefault %)
                                                   (reagent-modals/close-modal!))}))}]
    (fn [s]
      [view/change-email ctx (:email @s) @email-state])))

(defn- update-api-keys-response [response s]
  (let [status (:status response)]
    (if (or (= 200 status)
            (= 201 status))
      (do
        (go (swap! s assoc :api-keys (:json (<! (GET "/data/api-keys")))))
        (tr-non-game-toast [:settings_api-keys-updated "Updated API keys"] "success" nil))
      (tr-non-game-toast [:settings_api-keys-not-updated "Failed to update API keys"] "error" nil))))

(defn- delete-api-key [id s]
  (go (let [response (<! (DELETE (str "/data/api-keys/" id)))]
        (update-api-keys-response response s))))

(defn- create-api-key [s]
  (go (let [response (<! (POST "/data/api-keys" {} :json))]
        (update-api-keys-response response s))))

(defn- from-event [from e]
  (let [t (.-target e)]
    (case from
      :checked (.-checked t)
      :value (.-value t)
      :high-res (if (.-checked t) "high" "default"))))

(defn- account-ctx [user s scroll-top]
  {:on (fn [element & [arg from]]
         (case element
           :content {:ref #(when % (set-scroll-top % @scroll-top))
                     :on-scroll #(reset! scroll-top (.. % -target -scrollTop))}
           :set {:on-change #(swap! s assoc-in arg (from-event from %))}
           :type {:on-change #(swap! s assoc-in arg (.. % -target -value))}
           :bespoke {:on-change #(let [checked (.. % -target -checked)]
                                   (when checked
                                     (play-sfx [(select-random-from-grouping arg)]
                                               {:volume (:sounds-volume @s)
                                                :force true}))
                                   (swap! s assoc-in [:bespoke-sounds arg] checked))}
           :volume {:on-mouse-up #(play-sfx [(random-sound)] {:volume (int (.. % -target -value))})
                    :on-change #(swap! s assoc :sounds-volume (.. % -target -value))}
           :update-profile {:on-submit #(handle-post % s)}
           :change-email {:on-click #(do (.preventDefault %)
                                         (reagent-modals/modal! [change-email s]))}
           :block-input {:on-change #(swap! s assoc :block-user-input (-> % .-target .-value))
                         :on-key-down (fn [e]
                                        (when (= e.keyCode 13)
                                          (.preventDefault e)
                                          (add-user-to-block-list @user s)))}
           :block-add {:on-click #(add-user-to-block-list @user s)}
           :unblock {:on-click #(remove-user-from-block-list arg s)}
           :set-all-art {:on-click #(reset-card-art s)}
           :reset-art {:on-click #(clear-card-art s)}
           :delete-api-key {:on-click #(do (.preventDefault %)
                                           (delete-api-key arg s))}
           :create-api-key {:on-click #(do (.preventDefault %)
                                           (create-api-key s))}))})

(defn account []
  (let [user (r/cursor app-state [:user])
        scroll-top (atom 0)
        state (r/atom
               (-> (:options @app-state)
                   (select-keys [:pronouns :bespoke-sounds :language :card-language :sounds :default-format
                                 :card-unplayable-fade-out :card-hover-movement
                                 :lobby-sounds :sounds-volume :background :custom-bg-url :card-zoom
                                 :pin-zoom :show-alt-art :card-resolution :pass-on-rez
                                 :auto-select-default-deck-casual :auto-select-default-deck-tournament
                                 :default-game-description :default-save-replay
                                 :default-password :default-password-protect-casual
                                 :player-stats-icons :stacked-cards :ghost-trojans
                                 :corp-card-sleeve :runner-card-sleeve :prizes
                                 :display-encounter-info :sides-overlap :log-timestamps
                                 :runner-board-order :log-width :log-top :log-player-highlight
                                 :blocked-users :alt-arts :gamestats :deckstats :disable-websockets
                                 :archives-sorted :heap-sorted :card-back-display
                                 :card-colors :card-custom-colors :labeled-cards :labeled-unrezzed-cards
                                 :chat-messages :zoom-last-played-or-rezzed])
                   (assoc :flash-message ""
                          :all-art-select "wc2015")))]

    (go (let [response (<! (GET "/profile/email"))]
          (when (= 200 (:status response))
            (swap! state assoc :email (:email (:json response))))))

    (go (swap! state assoc :api-keys (:json (<! (GET "/data/api-keys")))))

    (let [ctx (account-ctx user state scroll-top)]
      (fn []
        [view/account-page ctx {:user @user
                                :s @state
                                :alt-info (:alt-info @app-state)
                                :all-cards @all-cards}]))))
