(ns views.chat
  "The chat page. state has :user, :channel, :messages of the channel, :card-patterns for their
  card names, :new-msg-count, :news and :app-version. ctx's :on handles (:channel ch),
  :message-list, :message-body, (:username message), (:block-menu message), (:delete-msg message),
  (:delete-all username), (:block username), :menu-cancel, :new-messages, :msg-form, :msg-input and
  (:msg-send disabled?)."
  (:require
   [clojure.string :as str]
   [jinteki.i18n :refer [tr tr-element tr-pronouns tr-span]]
   [views.avatar :refer [avatar]]
   [views.news :refer [news-box]]
   [views.utils :refer [day-word-date on render-message]]))

(def channels
  [:general :america :europe :asia-pacific :united-kingdom :français :español :italia :polska
   :português :sverige :русский])

(defn- channel-view [ctx channel active-channel]
  [:div.block-link (merge {:class (if (= active-channel channel) "active" "")}
                          (on ctx :channel channel))
   (str "#" (name channel))])

(defn message-view [ctx {:keys [user card-patterns]} message]
  (let [my-msg (= (:username message) (:username user))]
    [:div.message (when-let [id (:_id message)] {:id (str "msg-" id)})
     [avatar message {:opts {:size 38}}]
     [:div.content
      [:div.name-menu
       [:span.username (merge {:class (if my-msg "" "clickable")}
                              (on ctx :username message))
        (:username message)]
       (when-let [pronouns (:pronouns message)]
         (let [pro-str (if (= "blank" pronouns) "" (str "(" (tr-pronouns pronouns) ")"))]
           [:span.pronouns (str/lower-case pro-str)]))
       (when (and user (not my-msg))
         [:div.panel.blue-shade.block-menu (on ctx :block-menu message)
          (when (or (:isadmin user) (:ismoderator user))
            [:div (on ctx :delete-msg message)
             [tr-span [:chat_delete "Delete Message"]]])
          (when (or (:isadmin user) (:ismoderator user))
            [:div (on ctx :delete-all (:username message))
             [tr-span [:chat_delete-all "Delete All Messages From User"]]])
          [:div (on ctx :block (:username message))
           [tr-span [:chat_block "Block User"]]]
          [:div (on ctx :menu-cancel)
           [tr-span [:chat_cancel "Cancel"]]]])
       [:span.date (day-word-date (:date message))]]
      [:div (on ctx :message-body)
       (render-message card-patterns (:msg message))]]]))

(defn message-list [ctx {:keys [messages card-patterns] :as state}]
  [:div.blue-shade.panel.message-list (on ctx :message-list)
   (if (not card-patterns)
     [:h4 "Loading cards..."]
     (doall (map-indexed
              (fn [i message]
                [:div {:key i}
                 [message-view ctx state message]])
              messages)))])

(defn- msg-input-view [ctx disabled]
  [:form.msg-box (on ctx :msg-form)
   [:input (merge {:type "text"
                   :placeholder (tr [:chat_placeholder "Say something..."])
                   :data-i18n-key :chat_placeholder
                   :accessKey "l"}
                  (on ctx :msg-input))]
   [:button (merge {:disabled disabled
                    :class (if disabled "disabled" "")}
                   (on ctx :msg-send disabled))
    [tr-span [:chat_send "Send"]]]])

(defn chat-page
  "disabled is whether the send button starts disabled."
  [ctx {:keys [user channel new-msg-count news app-version] :as state} disabled]
  [:div.container
   [:div.home-bg]
   [tr-element :h1 [:chat_title "Play Netrunner in your browser"]]
   [news-box news]
   [:div#chat.chat-app
    [:div.blue-shade.panel.channel-list
     [tr-element :h4 [:chat_channels "Channels"]]
     (doall
       (for [ch channels]
         ^{:key ch}
         [channel-view ctx ch channel]))]
    [:div.chat-container
     [:div.chat-card-zoom (:card-zoom state)]
     [:div.chat-box
      [message-list ctx state]
      (when-let [attrs (on ctx :new-messages)]
        [:button.new-messages-indicator attrs
         (str "↓ " new-msg-count " new message" (when (> new-msg-count 1) "s"))])
      (when user
        [:div
         [msg-input-view ctx disabled]])]]]
   [:div#version [:span (str "Version " (or app-version "Unknown"))]]])
