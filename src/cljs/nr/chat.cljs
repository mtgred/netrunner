(ns nr.chat
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljs.core.async :refer [<! chan put!] :as async]
   [clojure.string :as s]
   [jinteki.i18n :refer [tr]]
   [jinteki.utils :refer [superuser?]]
   [nr.account :as account]
   [nr.ajax :refer [GET]]
   [nr.appstate :refer [app-state]]
   [nr.auth :refer [authenticated] :as auth]
   [nr.cardbrowser :refer [image-url]]
   [nr.gameboard.card-preview :refer [card-preview-mouse-out
                                      card-preview-mouse-over]]
   [nr.news :refer [news-state]]
   [nr.utils :refer [card-patterns non-game-toast tr-non-game-toast scroll-to-bottom!]]
   [nr.ws :as ws]
   [reagent.core :as r]
   [views.chat :as view]))

(defonce chat-state (atom {}))
(defonce saved-scroll-positions (atom {}))
(defonce saved-channel (atom :general))

(def chat-channel (chan))
(def delete-msg-channel (chan))
(def delete-all-channel (chan))

(go (swap! chat-state assoc :config (:json (<! (GET "/chat/config")))))

(defmethod ws/event-msg-handler :chat/message [{data :?data}] (put! chat-channel data))
(defmethod ws/event-msg-handler :chat/delete-msg [{data :?data}] (put! delete-msg-channel data))
(defmethod ws/event-msg-handler :chat/delete-all [{data :?data}] (put! delete-all-channel data))

(defmethod ws/event-msg-handler :chat/blocked
  [{{:keys [reason]} :?data}]
  (let [reason-str (case reason
                     :rate-exceeded (tr [:chat_rate-exceeded "Rate exceeded"])
                     :length-exceeded (tr [:chat_length-exceeded "Length exceeded"]))]
    (tr-non-game-toast [:chat_message-blocked] {:reason-str reason-str} "warning" nil)))

(defn current-block-list []
  (get-in @app-state [:options :blocked-users] []))

(defn filter-blocked-messages
  [messages]
  (let [user (:user @app-state)]
    (filter #(or (superuser? user)
                 (= -1 (.indexOf (current-block-list) (:username %))))
            messages)))

(defn update-message-channel
  [channel messages]
  (swap! app-state assoc-in [:channels channel] (filter-blocked-messages messages)))

(defn filter-message-channel
  [channel k v]
  (let [messages (get-in @app-state [:channels channel])
        filtered (remove #(= v (k %)) messages)]
    (update-message-channel channel filtered)))

(go (while true
      (let [msg (<! chat-channel)
            ch (keyword (:channel msg))
            messages (get-in @app-state [:channels ch])]
        (update-message-channel ch (reverse (conj (reverse messages) msg))))))

(go (while true
      (let [msg (<! delete-msg-channel)
            ch (keyword (:channel msg))
            id (:_id msg)]
        (filter-message-channel ch :_id id))))

(go (while true
      (let [msg (<! delete-all-channel)
            username (:username msg)
            channels (keys (:channels @app-state))]
        (doseq [ch channels]
          (filter-message-channel ch :username username)))))

(defn- post-response [blocked-user response]
  (if (= 200 (:status response))
    (non-game-toast (str "Blocked user " blocked-user ". Refresh browser to update.") "success" nil)
    (non-game-toast "Failed to block user" "error" nil)))

(defn- delete-message
  [message]
  (authenticated
    (fn [_]
      (ws/ws-send! [:chat/delete-msg {:msg message}]))))

(defn- delete-all-messages
  [username]
  (authenticated
    (fn [_]
      (ws/ws-send! [:chat/delete-all {:sender username}]))))

(defn block-user
  [blocked-user]
  (authenticated
    (fn [user]
      (let [my-user-name (:username user)
            current-blocked-list (current-block-list)]
        (when (and (not (s/blank? blocked-user))
                   (not= my-user-name blocked-user)
                   (= -1 (.indexOf current-blocked-list blocked-user)))
          (let [new-block-list (conj current-blocked-list blocked-user)]
            (swap! app-state assoc-in [:options :blocked-users] new-block-list)
            (account/post-options (partial post-response blocked-user))))))))

(defn send-msg [s channel]
  (authenticated
    (fn [user]
      (let [input (:msg-input @chat-state)
            text (:msg @s)]
        (when-not (empty? text)
          (ws/ws-send! [:chat/say {:channel   (name channel)
                                   :msg       text
                                   :username  (:username user)
                                   :emailhash (:emailhash user)}])
          (scroll-to-bottom! (:message-list @chat-state))
          (swap! s assoc :msg "")
          (.focus input))))))

(defn- illegal-message
  [s]
  (let [msg (:msg @s "")
        msg-len (.-length msg)
        max-len (get-in @chat-state [:config :max-length])]
   (or (s/blank? msg)
       (and max-len
            (>= msg-len max-len)))))

(defn- toggle-block-menu [e]
  (some-> e .-currentTarget .-parentElement (.querySelector ".block-menu") js/$ .toggle))

(defn- hide-block-menu [e]
  (some-> e .-currentTarget (.closest ".block-menu") js/$ .hide))

(defn- chat-ctx [s curr-msg message-list-attrs]
  {:on (fn [element & [arg]]
         (case element
           :channel {:on-click #(swap! s assoc :scrolling false :new-msg-count 0 :channel arg)}
           :message-list message-list-attrs
           :message-body {:on-mouse-over #(card-preview-mouse-over % (:zoom-ch @s))
                          :on-mouse-out  #(card-preview-mouse-out % (:zoom-ch @s))}
           :username {:on-click toggle-block-menu}
           :block-menu nil
           :delete-msg {:on-click #(do (delete-message arg) (hide-block-menu %))}
           :delete-all {:on-click #(do (delete-all-messages arg) (hide-block-menu %))}
           :block {:on-click #(do (block-user arg) (hide-block-menu %))}
           :menu-cancel {:on-click hide-block-menu}
           :new-messages (when (pos? (:new-msg-count @s))
                           {:on-click #(do (scroll-to-bottom! (:message-list @chat-state))
                                           (swap! s assoc :new-msg-count 0))})
           :msg-form {:on-submit #(do (.preventDefault %)
                                      (when-not (illegal-message curr-msg)
                                        (send-msg curr-msg (:channel @s))))}
           :msg-input {:ref #(swap! chat-state assoc :msg-input %)
                       :value (:msg @curr-msg)
                       :on-change #(swap! curr-msg assoc :msg (-> % .-target .-value))}
           :msg-send nil))})

(defn- chat-state-of [s]
  {:user (:user @app-state)
   :channel (:channel @s)
   :messages (get-in @app-state [:channels (:channel @s)])
   :card-patterns (when (:cards-loaded @app-state) (card-patterns))
   :new-msg-count (:new-msg-count @s)
   :app-version (:app-version @app-state)})

(defn card-zoom-image
  [card]
  [:div.card-preview.blue-shade
   (when-let [url (image-url card)]
     [:img {:src url :alt (:title card) :onLoad #(-> % .-target js/$ .show)}])])

(defn card-zoom [zoom-card]
  (if-let [card @zoom-card]
    (do (-> ".card-zoom" js/$ (.addClass "fade"))
        [card-zoom-image card])
    (do (-> ".card-zoom" js/$ (.removeClass "fade")) nil)))

(defn fetch-all-messages []
  (doseq [channel (keys (:channels @app-state))]
    (go (let [x (<! (GET (str "/messages/" (name channel))))
              data (:json x)]
          (update-message-channel channel data)))))

(fetch-all-messages)

(defn chat [s curr-msg old]
  (r/with-let [!node-ref (r/atom nil)
               ctx (chat-ctx s curr-msg
                             {:ref #(do (reset! !node-ref %)
                                        (swap! chat-state assoc :message-list %))
                              :on-scroll #(let [currElt (.-currentTarget %)
                                                scroll-top (.-scrollTop currElt)
                                                scroll-height (.-scrollHeight currElt)
                                                client-height (.-clientHeight currElt)
                                                scrolling (< (+ scroll-top client-height) scroll-height)]
                                            (when (not scrolling)
                                              (swap! s assoc :new-msg-count 0))
                                            (swap! s assoc :scrolling scrolling))})]
    (r/create-class
      {:display-name "chat"
       :component-did-mount
       (fn [_]
         (let [channel (:channel @s)
               saved (get @saved-scroll-positions channel)
               saved-pos (:pos saved)
               curr-count (count (get-in @app-state [:channels channel]))]
           (if saved-pos
             (do (when-let [node @!node-ref]
                   (set! (.-scrollTop node) saved-pos))
                 ;; mark as scrolled so new messages don't yank to bottom
                 (swap! s assoc :scrolling true)
                 ;; restore new-message count: unread when leaving + any that arrived while away
                 (let [new-since-left (max 0 (- curr-count (:msg-count saved 0)))
                       total-new (+ (:new-msg-count saved 0) new-since-left)]
                   (when (pos? total-new)
                     (swap! s assoc :new-msg-count total-new)))
                 ;; sync old so component-did-update doesn't override the restored position
                 (swap! old assoc
                        :prev-page (:active-page @app-state)
                        :prev-channel channel
                        :prev-msg-count curr-count))
             (scroll-to-bottom! (:message-list @chat-state)))))
       :component-will-unmount
       (fn [_]
         (let [channel (:channel @s)]
           (when-let [node @!node-ref]
             (if (:scrolling @s)
               ;; scrolled up — save position, unread count, and total count for restore on return
               (swap! saved-scroll-positions assoc channel
                      {:pos (.-scrollTop node)
                       :new-msg-count (:new-msg-count @s 0)
                       :msg-count (count (get-in @app-state [:channels channel]))})
               ;; at the bottom — clear any saved position so we scroll to bottom on return
               (swap! saved-scroll-positions dissoc channel)))
           (reset! saved-channel channel)))
       :component-did-update
       (fn []
         (when-let [msg-list (:message-list @chat-state)]
           (let [curr-channel (:channel @s)
                 prev-channel (:prev-channel @old)
                 curr-msg-count (count (get-in @app-state [:channels curr-channel]))
                 prev-msg-count (:prev-msg-count @old)
                 curr-page (:active-page @app-state)
                 prev-page (:prev-page @old)
                 is-scrolled (:scrolling @s)]
             (when (and (not= curr-msg-count prev-msg-count)
                        is-scrolled
                        (> curr-msg-count prev-msg-count))
               (swap! s update :new-msg-count + (- curr-msg-count prev-msg-count))
               (swap! old assoc :prev-msg-count curr-msg-count))
             (when (not= curr-channel prev-channel)
               (swap! s assoc :new-msg-count 0))
             (when (or (and (zero? (.-scrollTop msg-list))
                            (not is-scrolled))
                       (not= curr-page prev-page)
                       (not= curr-channel prev-channel)
                       (and (not= curr-msg-count prev-msg-count)
                            (not is-scrolled)))
               (scroll-to-bottom! msg-list)
               ; use an atom instead of prev-props as r/current-component is only valid in component functions
               (swap! old assoc :prev-page curr-page)
               (swap! old assoc :prev-channel curr-channel)
               (swap! old assoc :prev-msg-count curr-msg-count)))))

       :reagent-render
       (fn [s curr-msg _old]
         [view/chat-page ctx
          (assoc (chat-state-of s)
                 :news (:news @news-state)
                 :card-zoom (when-let [card (:zoom @s)]
                              [card-zoom (r/atom card)]))
          (illegal-message curr-msg)])})))

(defn chat-page []
  (r/with-let [s (r/atom {:channel @saved-channel
                          :zoom false
                          :zoom-ch (chan)
                          :scrolling false
                          :new-msg-count 0})
               curr-msg (r/atom {})
               old (atom {:prev-msg-count 0})] ; old is not a r/atom so we don't render when this is updated

    (go (while true
          (let [card (<! (:zoom-ch @s))]
            (swap! s assoc :zoom card))))

    (fn []
      [:div.container
       [:div.home-bg]
       [chat s curr-msg old]])))
