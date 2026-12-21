(ns web.pages.next.chat
  "The chat. Its handlers answer 204, and the viewer's stream sends the page again after what they
  change, and after every new or deleted message of the viewer's channel. Only the card zoom comes
  as an answer. Whether the list follows new messages, and how many came while it didn't, is up to
  the browser. Each viewer's channel is kept here."
  (:require
   [cheshire.core :as json]
   [jinteki.cards :as cards]
   [jinteki.i18n :as i18n :refer [in-language tr]]
   [monger.collection :as mc]
   [taoensso.timbre :as timbre]
   [views.cardbrowser :refer [image-url]]
   [views.chat :as view]
   [views.utils :as utils]
   [web.chat :as chat]
   [web.data :as data]
   [web.mongodb :refer [->object-id]]
   [web.pages.next.ds :as ds]
   [web.versions :refer [frontend-version]]))

(defonce ^:private pages (atom {}))

(defonce ^:private streams (atom {}))

(def ^:private card-patterns
  (memoize (fn [all-cards _card-language] (utils/card-patterns (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn- channel-of [username]
  (get-in @pages [username :channel] :general))

(defn- act
  "JS that POSTs action k, with data, to act-handler."
  ([k] (act k nil))
  ([k data] (ds/post "/next/chat/act" (merge {:action k} data))))

(defn- ctx [max-length]
  {:on (fn [element & [arg]]
         (case element
           :channel {:data-on:click (str "$_chatPinned = true, $_newMsgs = 0, " (act :channel {:channel arg}))}
           :message-list (ds/follow "_chatPinned" "_newMsgs")
           :message-body {:data-on:mouseover (str "evt.target.dataset.cardTitle && ($_chatZoom = evt.target.dataset.cardTitle, "
                                                  (ds/post "/next/chat/zoom" {:title (ds/js "evt.target.dataset.cardTitle")}) ")")
                          :data-on:mouseout "evt.target.dataset.cardTitle && ($_chatZoom = '')"}
           :username {:data-on:click "@blockMenuToggle()"}
           ;; an open menu stays open when the page comes again
           :block-menu {:data-preserve-attr "style"}
           :menu-cancel {:data-on:click "@blockMenuClose()"}
           :delete-msg {:data-on:click (str "@blockMenuClose(), " (act :delete-msg {:id (str (:_id arg))}))}
           :delete-all {:data-on:click (str "@blockMenuClose(), " (act :delete-all {:sender arg}))}
           :block {:data-on:click (str "@blockMenuClose(), " (act :block {:username arg}))}
           :new-messages {:style {:display "none"}
                          :data-show "$_newMsgs > 0"
                          :data-text "'↓ ' + $_newMsgs + ' new message' + ($_newMsgs > 1 ? 's' : '')"
                          :data-on:click "@toEnd('.message-list')"}
           :msg-form {:data-on:submit__prevent (str "$_chatPinned = true, "
                                                    (ds/post "/next/chat/say" {:msg (ds/js "$_chatMsg")})
                                                    ", $_chatMsg = ''")}
           :msg-input {:data-bind "_chatMsg"}
           :msg-send (let [illegal (str "(!$_chatMsg.trim() || $_chatMsg.length >= " max-length ")")]
                       {:data-attr:disabled illegal
                        :data-class:disabled illegal})
           (ds/unhandled :chat element)))})

(defn- state
  [db {:keys [username] :as user}]
  {:user user
   :channel (channel-of username)
   :messages (when user (map #(update % :_id str) (chat/messages db user (name (channel-of username)))))
   :card-patterns (card-patterns @cards/all-cards i18n/*card-language*)
   :new-msg-count 0
   :news (data/news db)
   :app-version @frontend-version
   :card-zoom [:div#chat-zoom]})

(defn- max-length [request]
  (:max-length (:body (chat/config-handler request))))

(defn- page [request]
  (let [{db :system/db user :user} request]
    [:div#chat-page {:style {:display "contents"}
                     :data-signals:_chat-zoom "''"}
     (view/chat-page (ctx (max-length request)) (state db user) true)
     (when user
       (ds/connect "/next/chat/stream"))]))

(defn content [request]
  (page request))

(defn- send!
  "Sends the stream what (effect request) gives."
  [sse request effect]
  (locking sse
    (in-language (:user request)
      (ds/send! sse (effect request)))))

(defn- page-effect [request]
  {:patch (page request)})

(defn- push!
  "Sends what (effect request) gives to each chat stream of the user called username."
  [username effect]
  (doseq [[sse {:keys [request]}] (get @streams username)]
    (send! sse request effect)))

(defn- on-event!
  "Sends the page to the streams that a new or deleted message concerns: those of its :channel, or
  all of them when it has none."
  [[_ {:keys [channel]}] _sender]
  (try
    (doseq [username (keys @streams)
            :when (or (nil? channel) (= (keyword channel) (channel-of username)))]
      (push! username page-effect))
    (catch Exception e
      (timbre/error e "next chat event failed"))))

(reset! chat/on-event on-event!)

(defn stream-handler
  [request]
  (ds/stream request streams {:request (select-keys request [:user :system/db :system/chat])}
             {:on-open (fn [sse] (send! sse request page-effect))}))

(defn say-handler
  "Says :msg in the viewer's channel. A message that is blocked gives a toast."
  [{db :system/db chat-settings :system/chat {:keys [username] :as user} :user :as request}]
  (when-let [{:keys [reason]} (chat/say! db chat-settings user (name (channel-of username)) (str (:msg (ds/data request))))]
    (push! username (fn [_]
                      {:toast ["warning" (tr [:chat_message-blocked] {:reason-str (case reason
                                                                                    :rate-exceeded (tr [:chat_rate-exceeded "Rate exceeded"])
                                                                                    :length-exceeded (tr [:chat_length-exceeded "Length exceeded"]))})]})))
  {:status 204})

(defn- block!
  "Adds username to user's blocked users. Returns the toast to show."
  [db {my-name :username :as user} username]
  (let [blocked (set (get-in user [:options :blocked-users]))]
    (if (and (seq username) (not= my-name username) (not (blocked username))
             (mc/update db "users" {:username my-name} {"$addToSet" {"options.blocked-users" username}}))
      ["success" (str "Blocked user " username ". Refresh browser to update.")]
      ["error" "Failed to block user"])))

(defn act-handler
  "Changes channel, or acts on a message's sender: :delete-msg, :delete-all, :block."
  [{db :system/db {my-name :username :as user} :user :as request}]
  (let [{:keys [action channel id sender username]} (ds/data request)]
    (case action
      :channel (when (some #{channel} view/channels)
                 (swap! pages assoc-in [my-name :channel] channel)
                 (push! my-name page-effect))
      :delete-msg (when-let [msg (some-> (mc/find-map-by-id db chat/msg-collection (->object-id id))
                                         (select-keys [:_id :username :channel :msg])
                                         (update :_id str))]
                    (chat/delete-msg! db user msg))
      :delete-all (chat/delete-all! db user sender)
      :block (let [toast (block! db user username)]
               (push! my-name (constantly {:toast toast})))
      nil)
    {:status 204}))

(defn zoom-handler
  "The card titled :title, shown while the mouse is on it."
  [{user :user :as request}]
  (let [title (:title (ds/data request))
        card (get @cards/all-cards title)
        url (when card (image-url {:user user :options (:options user)} card))]
    (ds/respond request {:patch [:div#chat-zoom {:data-show (str "$_chatZoom === " (json/generate-string title))}
                                 (when url
                                   [:div.card-preview.blue-shade
                                    [:img {:src url :alt title}]])]})))
