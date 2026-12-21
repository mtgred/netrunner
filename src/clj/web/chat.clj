(ns web.chat
  (:require
   [cljc.java-time.instant :as inst]
   [clojure.string :as s]
   [jinteki.utils :refer [superuser?]]
   [monger.collection :as mc]
   [monger.query :as q]
   [taoensso.timbre :as timbre]
   [web.app-state :as app-state]
   [web.lobby :as lobby]
   [web.mongodb :refer [->object-id]]
   [web.user :refer [active-user? visible-to-user]]
   [web.utils :refer [mongo-time-to-utc-string response]]
   [web.ws :as ws]))

(def msg-collection "messages")
(def log-collection "moderator_actions")

(defn- chat-max-length [chat-settings] (:max-length chat-settings 144))

(defn config-handler
  [{chat-settings :system/chat}]
  (response 200 {:max-length (chat-max-length chat-settings)}))

(defonce ^{:doc "Called with each chat event, [:chat/message msg], [:chat/delete-msg msg] or
  [:chat/delete-all {:username sender}], and the user who caused it. The /next chat sets it."}
  on-event (atom (fn [_event _user])))

(def ^:private recent-ttl-ms
  "How long the messages of a channel are served from memory. Another server on the same database
  doesn't say what it wrote, so its messages show after this at most."
  60000)

(defonce ^{:private true
           :doc "By channel, its last messages as load-recent gives them. A write to a channel
  forgets them."}
  recent (atom {}))

(defn- load-recent
  "The last 100 messages of channel in :messages, and the users who sent them, with their blocked
  users, by username in :senders."
  [db channel]
  (let [messages (->> (q/with-collection
                        db msg-collection
                        (q/find {:channel channel})
                        (q/sort (array-map :date -1))
                        (q/limit 100))
                      reverse
                      (mapv #(update % :date mongo-time-to-utc-string)))
        senders (mc/find-maps db :users
                              {:username {"$in" (distinct (map :username messages))}}
                              ["username" "options.blocked-users"])]
    {:messages messages
     :senders (into {} (map (juxt :username identity)) senders)
     :at (System/currentTimeMillis)}))

(defn- recent-messages
  "load-recent of channel, from memory when it's there. Locked, so that a load that started before
  a write doesn't replace what the write forgot."
  [db channel]
  (locking recent
    (let [{:keys [at] :as cached} (get @recent channel)]
      (if (and cached (< (- (System/currentTimeMillis) at) recent-ttl-ms))
        cached
        (let [loaded (load-recent db channel)]
          (swap! recent assoc channel loaded)
          loaded)))))

(defn- forget-recent!
  "After a write: the messages of channel, or of every channel, are read again."
  ([] (locking recent (reset! recent {})))
  ([channel] (locking recent (swap! recent dissoc channel))))

(defn- visible-messages
  "The messages of recent, see load-recent, whose senders user may see."
  [{:keys [messages senders]} user]
  (let [visible? (memoize (fn [username]
                            (or (= (:username user) username)
                                (visible-to-user user {:username username} senders))))]
    (filter #(visible? (:username %)) messages)))

(defn messages
  "The last 100 messages of channel, of the senders user may see."
  [db user channel]
  (visible-messages (recent-messages db channel) user))

(defn messages-handler
  [{db :system/db
    user :user
    {:keys [channel]} :path-params}]
  (if user
    (response 200 (messages db user channel))
    (response 200 [])))

(defn- within-rate-limit
  [db chat-settings username]
  (let [window (:rate-window chat-settings 60)
        start-date (inst/plus-seconds (inst/now) (- window))
        max-cnt (:rate-cnt chat-settings 10)
        msg-cnt (mc/count db msg-collection {:username username
                                             :date {"$gt" start-date}})]
    (< msg-cnt max-cnt)))

(defn say!
  "Sends msg to channel as user. Returns {:reason :rate-exceeded} or {:reason :length-exceeded} when
  the message is blocked."
  [db chat-settings user channel msg]
  (when (and (active-user? user)
             (not (s/blank? msg)))
    (let [len-valid (<= (count msg) (chat-max-length chat-settings))
          rate-valid (within-rate-limit db chat-settings (:username user))]
      (if (and len-valid rate-valid)
        (let [message {:emailhash (:emailhash user)
                       :username  (:username user)
                       :pronouns  (-> user :options :pronouns)
                       :msg       msg
                       :channel   channel
                       :date      (inst/now)}
              inserted (mc/insert-and-return db msg-collection message)
              inserted (update inserted :_id str)
              inserted (update inserted :date #(.toString %))
              connected-users (app-state/get-users)]
          (forget-recent! channel)
          (doseq [uid (ws/connected-uids)
                  :when (or (= (:username user) uid)
                            (visible-to-user user {:username uid} connected-users))]
            (ws/broadcast-to! [uid] :chat/message inserted))
          (@on-event [:chat/message inserted] user)
          nil)
        {:reason (if len-valid :rate-exceeded :length-exceeded)}))))

(defmethod ws/-msg-handler :chat/say
  chat--say
  [{{db :system/db
     chat-settings :system/chat
     user :user} :ring-req
    uid :uid
    {:keys [channel msg]} :?data
    id :id
    timestamp :timestamp}]
  (when-let [blocked (say! db chat-settings user channel msg)]
    (when uid
      (ws/broadcast-to! [uid] :chat/blocked blocked)))
  (lobby/log-delay! timestamp id))

(defn delete-msg!
  "Deletes msg, when user is a moderator."
  [db {:keys [username] :as user} msg]
  (when-let [id (:_id msg)]
    (when (superuser? user)
      (timbre/info {:type :mod-action} (str username "deleted message" msg "\n"))
      (mc/remove-by-id db msg-collection (->object-id id))
      (forget-recent!)
      (mc/insert db log-collection
                 {:moderator username
                  :action :delete-message
                  :date (inst/now)
                  :msg msg})
      (doseq [uid (ws/connected-uids)]
        (ws/broadcast-to! [uid] :chat/delete-msg msg))
      (@on-event [:chat/delete-msg msg] user))))

(defmethod ws/-msg-handler :chat/delete-msg
  chat--delete-msg
  [{{db :system/db user :user} :ring-req
    {:keys [msg]} :?data
    id :id
    timestamp :timestamp}]
  (delete-msg! db user msg)
  (lobby/log-delay! timestamp id))

(defn delete-all!
  "Deletes all the messages of sender, when user is a moderator."
  [db {:keys [username] :as user} sender]
  (when (and sender (superuser? user))
    (timbre/info {:type :mod-action} (str username "deleted all messages from user" sender "\n"))
    (mc/remove db msg-collection {:username sender})
    (forget-recent!)
    (mc/insert db log-collection
               {:moderator username
                :action :delete-all-messages
                :date (inst/now)
                :sender sender})
    (doseq [uid (ws/connected-uids)]
      (ws/broadcast-to! [uid] :chat/delete-all {:username sender}))
    (@on-event [:chat/delete-all {:username sender}] user)))

(defmethod ws/-msg-handler :chat/delete-all
  chat--delete-all
  [{{db :system/db user :user} :ring-req
    {:keys [sender]} :?data
    id :id
    timestamp :timestamp}]
  (delete-all! db user sender)
  (lobby/log-delay! timestamp id))
