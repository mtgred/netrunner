(ns web.pages.next.chat
  "The chat. Its handlers answer 204, and the viewer's stream sends the page again after what they
  change, and after every new or deleted message, which web.chat pushes. Only the card zoom comes as
  an answer. Whether the list follows new messages, and how many came while it didn't, is up to the
  browser."
  (:require
   [cheshire.core :as json]
   [jinteki.i18n :refer [tr]]
   [monger.collection :as mc]
   [views.cardbrowser :refer [image-url]]
   [views.chat :as view]
   [web.auth :as auth]
   [web.chat :as chat]
   [web.data :as data]
   [web.mongodb :refer [->object-id]]
   [web.pages.next.ds :as ds :refer [act]]
   [web.versions :refer [frontend-version]]
   [web.ws :as ws]))

(defn- page-state
  "The page's :channel. It starts as the one picked last, from a cookie: the SPA keeps that one too
  while the user is on other pages."
  [{:keys [cookies] :as request}]
  (let [picked (get-in cookies ["chat-channel" :value])]
    (ds/page-state request :chat {:channel (or (some #(when (= picked (name %)) %) view/channels) :general)})))

(defn- ctx [max-length]
  {:on (fn [element & [arg]]
         (case element
           :channel {:data-on:click (str "$_chatPinned = true; " (act :channel {:channel arg}))}
           :message-list (update (ds/follow "_chatPinned" "_newMsgs") :data-init str "; @chatPlace()")
           :message-body {:data-on:mouseover (str "if (evt.target.dataset.cardTitle) { $_chatZoom = evt.target.dataset.cardTitle; "
                                                  (ds/post "/next/chat/zoom" {:title (ds/js "$_chatZoom")}) " }")
                          :data-on:mouseout "$_chatZoom = ''"}
           ;; $_menu is the id of the message whose menu is open.
           :username {:data-on:click (str "$_menu = $_menu === '" (:_id arg) "' ? '' : '" (:_id arg) "'")}
           :block-menu {:data-style:display (str "$_menu === '" (:_id arg) "' ? 'block' : 'none'")}
           :menu-cancel {:data-on:click "$_menu = ''"}
           :delete-msg {:data-on:click (str "$_menu = ''; " (act :delete-msg {:id (:_id arg)}))}
           :delete-all {:data-on:click (str "$_menu = ''; " (act :delete-all {:sender arg}))}
           :block {:data-on:click (str "$_menu = ''; " (act :block {:username arg}))}
           :new-messages {:style {:display "none"}
                          :data-show "$_newMsgs > 0"
                          :data-text "'↓ ' + $_newMsgs + ' new message' + ($_newMsgs > 1 ? 's' : '')"
                          :data-on:click "$_chatPinned = true"}
           :msg-form {:data-on:submit__prevent (str "$_chatPinned = true; "
                                                    (act :say {:msg (ds/js "$_chatMsg")})
                                                    "; $_chatMsg = ''; el.querySelector('input').focus()")}
           :msg-input {:data-bind "_chatMsg"}
           :msg-send (let [illegal (str "(!$_chatMsg.trim() || $_chatMsg.length >= " max-length ")")]
                       {:data-attr:disabled illegal
                        :data-class:disabled illegal})
           (ds/unhandled :chat element)))})

(defn page [{db :system/db chat-settings :system/chat user :user :as request}]
  (let [{:keys [channel]} @(page-state request)]
    [:<>
     (view/chat-page (ctx (chat/max-length chat-settings))
                     {:user user
                      :channel channel
                      :messages (when user (map #(update % :_id str) (chat/messages db user (name channel))))
                      :card-patterns (data/card-patterns)
                      :new-msg-count 0
                      :news (data/news db)
                      :app-version @frontend-version
                      :card-zoom [:div#chat-zoom {:data-ignore-morph ""}]}
                     true)
     (when user
       (ds/connect "/next/chat/stream"))]))

(defn stream-handler [request]
  (ds/stream request :chat (fn [request] {:page (page request)})))

(defn- say!
  "Says msg in the page's channel. Returns the toast to show when it's blocked."
  [{db :system/db chat-settings :system/chat user :user :as request} msg]
  (when-let [{:keys [reason]} (chat/say! db chat-settings user (name (:channel @(page-state request))) (str msg))]
    ["warning" (tr [:chat_message-blocked]
                   {:reason-str (case reason
                                  :rate-exceeded (tr [:chat_rate-exceeded "Rate exceeded"])
                                  :length-exceeded (tr [:chat_length-exceeded "Length exceeded"]))})]))

(defn- block!
  "Adds username to user's blocked users. Returns the toast to show, if that's a change."
  [db {my-name :username :as user} username]
  (let [blocked (vec (get-in user [:options :blocked-users]))
        blocked' (conj blocked username)]
    (when (and (seq username) (not= my-name username) (not-any? #{username} blocked))
      (if (auth/save-options! db my-name {:blocked-users blocked'})
        (do (ds/set-option! my-name :blocked-users blocked')
            ["success" (str "Blocked user " username ". Refresh browser to update.")])
        ["error" "Failed to block user"]))))

(defn act-handler
  "Says :msg, changes :channel, or acts on a message or its sender: :delete-msg, :delete-all, :block."
  [{db :system/db {my-name :username :as user} :user :as request}]
  (let [{:keys [action msg id sender username] :as data} (ds/data request)
        channel (some #{(:channel data)} view/channels)
        toast! #(ds/push! :chat [my-name] (constantly {:toast %}))]
    (case action
      :say (some-> (say! request msg) toast!)
      :channel (when channel
                 (swap! (page-state request) assoc :channel channel)
                 (ds/push! :chat [my-name]))
      :delete-msg (when-let [msg (some-> (mc/find-map-by-id db chat/msg-collection (->object-id id))
                                         (select-keys [:_id :username :channel :msg])
                                         (update :_id str))]
                    (ws/run-event! request :chat/delete-msg {:msg msg}))
      :delete-all (ws/run-event! request :chat/delete-all {:sender sender})
      :block (some-> (block! db user username) toast!)
      nil)
    (cond-> {:status 204}
      channel (assoc :cookies {"chat-channel" {:value (name channel) :path "/next/chat"}}))))

(defn zoom-handler
  "The card titled :title, shown while the mouse is on it."
  [{user :user :as request}]
  (let [title (:title (ds/data request))
        card (get (data/cards-and-flips) title)
        url (when card (image-url {:user user :options (:options user)} card))]
    (ds/respond request {:patch (when url
                                  [:div.card-preview.blue-shade {:data-show (str "$_chatZoom === " (json/generate-string title))}
                                   [:img {:src url :alt title}]])
                         :selector "#chat-zoom"
                         :mode :inner})))
