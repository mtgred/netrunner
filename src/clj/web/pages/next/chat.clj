(ns web.pages.next.chat
  "The chat. An SSE stream appends the new messages of the viewer's channel, and removes deleted
  ones. Whether the list follows new messages, and how many came while it didn't, is up to the
  browser. Each viewer's channel is kept here."
  (:require
   [cheshire.core :as json]
   [jinteki.cards :as cards]
   [jinteki.i18n :as i18n :refer [in-language tr]]
   [monger.collection :as mc]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.cardbrowser :refer [image-url]]
   [views.chat :as view]
   [views.utils :as utils]
   [web.chat :as chat]
   [web.data :as data]
   [web.mongodb :refer [->object-id]]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.user :refer [visible-to-user]]
   [web.versions :refer [frontend-version]]))

(defonce ^:private pages (atom {}))

(defonce ^:private streams (atom {}))

(def ^:private card-patterns
  (memoize (fn [all-cards _card-language] (utils/card-patterns (merge all-cards (cards/generate-flip-cards (vals all-cards)))))))

(defn- channel-of [username]
  (get-in @pages [username :channel] :general))

(defn- act [data] (ds/post "/next/chat/act" data))

(def ^:private scroll-to-end
  "$_chatPinned = true, $_newMsgs = 0, (l => l.scrollTop = l.scrollHeight)(document.querySelector('.message-list'))")

(def ^:private message-list
  "The list follows new messages while the user is at its end, and counts them when not."
  {:data-signals:_chat-pinned "true"
   :data-signals:_new-msgs "0"
   :data-on:scroll "$_chatPinned = el.scrollHeight - el.scrollTop - el.clientHeight < 15, $_chatPinned && ($_newMsgs = 0)"
   :data-init (str "el.scrollTop = el.scrollHeight;"
                   " new MutationObserver(ms => $_chatPinned ? (el.scrollTop = el.scrollHeight)"
                   " : ($_newMsgs += ms.reduce((n, m) => n + m.addedNodes.length, 0)))"
                   ".observe(el, {childList: true})")})

(def ^:private ^:dynamic *missing*
  (memoize (fn [element] (timbre/warn "No MPA handler for chat element" element))))

(defn- ctx [max-length]
  {:on (fn [element & [arg]]
         (case element
           :channel {:data-on:click (str "$_chatPinned = true, $_newMsgs = 0, " (act {:action :channel :channel arg}))}
           :message-list message-list
           :message-body {:data-on:mouseover (str "evt.target.dataset.cardTitle && ($_chatZoom = evt.target.dataset.cardTitle, "
                                                  (ds/post "/next/chat/zoom" {:title (ds/js "evt.target.dataset.cardTitle")}) ")")
                          :data-on:mouseout "evt.target.dataset.cardTitle && ($_chatZoom = '')"}
           :username {:data-on:click "(m => m && (m.style.display = m.style.display === 'block' ? 'none' : 'block'))(el.parentElement.querySelector('.block-menu'))"}
           :menu-cancel {:data-on:click "el.closest('.block-menu').style.display = 'none'"}
           :delete-msg {:data-on:click (str "el.closest('.block-menu').style.display = 'none', "
                                            (act {:action :delete-msg :id (str (:_id arg))}))}
           :delete-all {:data-on:click (str "el.closest('.block-menu').style.display = 'none', "
                                            (act {:action :delete-all :sender arg}))}
           :block {:data-on:click (str "el.closest('.block-menu').style.display = 'none', "
                                       (act {:action :block :username arg}))}
           :new-messages {:style {:display "none"}
                          :data-show "$_newMsgs > 0"
                          :data-text "'↓ ' + $_newMsgs + ' new message' + ($_newMsgs > 1 ? 's' : '')"
                          :data-on:click scroll-to-end}
           :msg-form {:data-on:submit__prevent (str "$_chatPinned = true, "
                                                    (ds/post "/next/chat/say" {:msg (ds/js "$_chatMsg")})
                                                    ", $_chatMsg = ''")}
           :msg-input {:data-bind "_chatMsg"}
           :msg-send (let [illegal (str "(!$_chatMsg.trim() || $_chatMsg.length >= " max-length ")")]
                       {:data-attr:disabled illegal
                        :data-class:disabled illegal})
           (*missing* element)))})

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
       [:div {:data-init "@get('/next/chat/stream', {retry: 'always', retryMaxCount: Infinity})"}])]))

(defn content [request]
  (page request))

(defn- send-page! [sse request]
  (locking sse
    (in-language (:user request)
      (d*/patch-elements! sse (layout/html (page request))))))

(defn- on-event!
  "Sends a chat event to the streams it concerns."
  [[id data] sender]
  (try
    (doseq [[username sses] @streams
            [sse {:keys [request]}] sses
            :let [viewer (:user request)]]
      (in-language viewer
       (case id
        :chat/message (when (and (= (keyword (:channel data)) (channel-of username))
                                 (or (= username (:username sender))
                                     (visible-to-user sender viewer {username viewer})))
                        (locking sse
                          (d*/patch-elements! sse (layout/html [:div (view/message-view (ctx (max-length request))
                                                                                         {:user viewer :card-patterns (card-patterns @cards/all-cards i18n/*card-language*)}
                                                                                         data)])
                                              {d*/selector ".message-list" d*/patch-mode d*/pm-append})))
        :chat/delete-msg (locking sse (d*/remove-element! sse (str "#msg-" (:_id data))))
        :chat/delete-all (send-page! sse request)
        nil)))
    (catch Exception e
      (timbre/error e "next chat event failed"))))

(reset! chat/on-event on-event!)

(defn stream-handler
  [{{:keys [username]} :user :as request}]
  (layout/sse-response
    request
    {hk-gen/on-open (fn [sse]
                      (swap! streams assoc-in [username sse] {:request (select-keys request [:user :system/db :system/chat])})
                      (send-page! sse request))
     hk-gen/on-close (fn [sse _]
                       (swap! streams (fn [s]
                                        (let [s (update s username dissoc sse)]
                                          (cond-> s (empty? (get s username)) (dissoc username))))))}))

(defn- respond
  "Morphs the page, with a toast when given as [type text]."
  [request toast]
  (layout/sse-once
    request
    (fn [sse]
      (d*/patch-elements! sse (layout/html (page request)))
      (when toast
        (d*/patch-elements! sse (layout/html (apply layout/toast toast))
                            {d*/selector "#toast-container" d*/patch-mode d*/pm-append})))))

(defn say-handler
  [{db :system/db chat-settings :system/chat user :user :as request}]
  (if-let [{:keys [reason]} (chat/say! db chat-settings user (name (channel-of (:username user))) (str (:msg (ds/data request))))]
    (respond request ["warning" (tr [:chat_message-blocked] {:reason-str (case reason
                                                                           :rate-exceeded (tr [:chat_rate-exceeded "Rate exceeded"])
                                                                           :length-exceeded (tr [:chat_length-exceeded "Length exceeded"]))})])
    {:status 204}))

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
  [{db :system/db user :user :as request}]
  (let [{:keys [action channel id sender username]} (ds/data request)]
    (case action
      :channel (do (when (some #{channel} view/channels)
                     (swap! pages assoc-in [(:username user) :channel] channel))
                   (respond request nil))
      :delete-msg (do (when-let [msg (some-> (mc/find-map-by-id db chat/msg-collection (->object-id id))
                                             (select-keys [:_id :username :channel :msg])
                                             (update :_id str))]
                        (chat/delete-msg! db user msg))
                      {:status 204})
      :delete-all (do (chat/delete-all! db user sender) {:status 204})
      :block (respond request (block! db user username))
      {:status 204})))

(defn zoom-handler
  "The card titled :title, shown while the mouse is on it."
  [{user :user :as request}]
  (let [title (:title (ds/data request))
        card (get @cards/all-cards title)
        url (when card (image-url {:user user :options (:options user)} card))]
    (layout/sse-once
      request
      (fn [sse]
        (d*/patch-elements! sse (layout/html [:div#chat-zoom {:data-show (str "$_chatZoom === " (json/generate-string title))}
                                              (when url
                                                [:div.card-preview.blue-shade
                                                 [:img {:src url :alt title}]])]))))))
