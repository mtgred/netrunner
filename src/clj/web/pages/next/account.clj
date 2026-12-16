(ns web.pages.next.account
  "The account settings. The options as edited are page state, kept here until Update Profile saves
  them. Typed text is also in browser signals, sent as it changes."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :as settings]
   [jinteki.sounds :refer [bespoke-sounds]]
   [monger.collection :as mc]
   [ring.middleware.cookies :as cookies]
   [starfederation.datastar.clojure.api :as d*]
   [views.account :as view]
   [views.utils :as utils]
   [web.api-keys :as api-keys]
   [web.auth :as auth]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]))

(defonce ^:private pages (atom {}))

(def ^:private option-keys
  [:pronouns :bespoke-sounds :language :card-language :sounds :default-format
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

(def ^:private device-keys
  "The settings the SPA keeps on the device, which the /next pages keep in a cookie. Not :zoom,
  which mpa.js keeps on the device, or :visible-formats, which the lobby saves."
  (remove #{:zoom :visible-formats} (settings/local-only-keys)))

(defn- valid-device-options [options]
  (settings/filter-valid-settings (select-keys options device-keys)))

(defn device-options
  "The device settings kept in request's cookie, if any. The SPA keeps its own in localStorage."
  [request]
  (try (some-> (get-in request [:cookies "device-options" :value]) (json/parse-string true) valid-device-options not-empty)
       (catch Exception _ nil)))

(defn device-cookie
  "The cookies that keep the device settings in options on this device, over request's."
  [request options]
  {"device-options" {:value (json/generate-string (merge (device-options request) (valid-device-options options)))
                     :path "/" :max-age (* 400 24 60 60) :same-site :lax :http-only true}})

(defn- initial-page [user]
  {:s (-> (merge (settings/defaults) (:options user))
          (select-keys option-keys)
          (assoc :flash-message "" :all-art-select "wc2015"))})

(defn- act [data] (ds/post "/next/account/act" data))

(defn- signal [keyseq]
  (str "_acct" (str/join (map #(if (keyword? %) (str/join (map str/capitalize (str/split (name %) #"-"))) (str %)) keyseq))))

(defn- typed
  "Handlers of an input whose text is in a signal, sent as it's typed."
  [keyseq]
  (let [signal (signal keyseq)]
    {:data-bind signal
     :data-on:input__debounce.300ms (act {:action :set :k keyseq :value (ds/js (str "$" signal))})}))

(def ^:private ctx
  {:on (fn [element & [arg from]]
         (case element
           :content nil
           :set {:data-on:change (act {:action :set :k arg
                                       :value (case from
                                                :checked (ds/js-edn "el.checked")
                                                :value (ds/js "el.value")
                                                :high-res (ds/js "el.checked ? 'high' : 'default'"))})}
           :type (typed arg)
           :bespoke {:data-on:change (act {:action :bespoke :grouping arg :value (ds/js-edn "el.checked")})}
           :volume {:data-on:change (act {:action :set :k [:sounds-volume] :value (ds/js-edn "el.value")})
                    :data-on:mouseup (act {:action :preview-volume :value (ds/js "el.value")})}
           :update-profile {:data-on:submit__prevent (act {:action :update-profile})}
           :change-email {:data-on:click__prevent (act {:action :change-email})}
           :email-form {:data-on:submit__prevent (act {:action :email-submit})}
           :email-input (assoc (typed [:email-input])
                               :data-on:blur (act {:action :email-blur}))
           :email-update nil
           :email-cancel {:data-on:click__prevent (act {:action :email-cancel})}
           :block-input (assoc (typed [:block-user-input])
                               :data-on:keydown (str "evt.key === 'Enter' && (evt.preventDefault(), "
                                                     (act {:action :block :username (ds/js "$_acctBlockUserInput")}) ")"))
           :block-add {:data-on:click (act {:action :block :username (ds/js "$_acctBlockUserInput")})}
           :unblock {:data-on:click (act {:action :unblock :username arg})}
           :set-all-art {:data-on:click (act {:action :set-all-art})}
           :reset-art {:data-on:click (act {:action :reset-art})}
           :delete-api-key {:data-on:click__prevent (act {:action :delete-api-key :id arg})}
           :create-api-key {:data-on:click__prevent (act {:action :create-api-key})}))})

(defn- alt-info [db]
  (mc/find-maps db "altarts" {} {:_id 0}))

(defn- render [{db :system/db user :user :as request}]
  (let [{:keys [s email-modal]} (get @pages (:username user))
        email (get-in (auth/email-handler request) [:body :email])]
    [:div#account-page {:style {:display "contents"}}
     (view/account-page ctx {:user user
                             :s (assoc s
                                       :email email
                                       :api-keys (map #(update % :_id str) (:body (api-keys/api-keys-handler request))))
                             :alt-info (alt-info db)
                             :all-cards @cards/all-cards})
     (when email-modal
       (layout/modal (act {:action :email-cancel})
                     (view/change-email ctx email (assoc email-modal :email (:email-input s)))))]))

(defn content [{user :user :as request}]
  (swap! pages assoc (:username user) (initial-page user))
  (render request))

(defn- options-to-save
  "The settings in s, as the SPA's handle-post sends them."
  [s]
  (let [options (reduce (fn [m {:keys [key]}]
                          (let [value (get s key)]
                            (if (some? value) (assoc m key value) m)))
                        {}
                        settings/all-settings)]
    (assoc options :lang (:language s))))

(defn- run-action
  "The page after action, and what to send the browser: [page {:toast :script :signals :cookies}]."
  [{user :user :as request} page {:keys [action k value grouping id] blocked-name :username}]
  (let [username (:username user)
        s (:s page)]
    (case action
      :set [(assoc-in page (into [:s] k) value) nil]
      :bespoke [(assoc-in page [:s :bespoke-sounds grouping] value)
                (when value
                  {:script (str "nr.sounds.play(" (json/generate-string [(rand-nth (vec (for [[sound {g :grouping}] bespoke-sounds
                                                                                         :when (= (name g) (name grouping))]
                                                                                     (name sound))))])
                                ", " (/ (double (or (parse-long (str (:sounds-volume s))) 50)) 100) ")")})]
      :preview-volume [page {:script (str "nr.sounds.play(['" (rand-nth ["click-card" "click-credit" "install-runner" "rez-ice" "agenda-score" "play-instant"])
                                          "'], " (/ (double (or (parse-long (str value)) 50)) 100) ")")}]
      :update-profile (let [{:keys [status]} (auth/update-profile-handler (assoc request :body (options-to-save s)))]
                        [page (assoc (case status
                                       401 {:toast ["error" (tr [:settings_invalid-password "Invalid login or password"])]}
                                       404 {:toast ["error" (tr [:settings_invalid-email "No account with that email address exists"])]}
                                       (if (not= (:language s) (get-in user [:options :language] "en"))
                                         {:script "location.reload()"}
                                         {:toast ["success" (tr [:settings_updated "Profile updated - Please refresh your browser"])]}))
                                     :cookies (device-cookie request s))])
      :change-email [(assoc page :email-modal {:flash-message ""}) {:signals {:_acctEmailInput ""}}]
      :email-cancel [(dissoc page :email-modal) nil]
      :email-blur [(assoc-in page [:email-modal :flash-message]
                             (if (utils/valid-email? (:email-input s)) "" (tr [:settings_enter-valid "Please enter a valid email address"])))
                   nil]
      :email-submit (let [email (:email-input s)]
                      (if (utils/valid-email? email)
                        (let [{:keys [status body]} (auth/change-email-handler (assoc request :body {:email email}))]
                          (if (= 200 status)
                            [page {:script "location.reload()"}]
                            [(assoc-in page [:email-modal :flash-message] (:message body)) nil]))
                        [page nil]))
      :block [(let [blocked (vec (:blocked-users s))]
                (cond-> (assoc-in page [:s :block-user-input] "")
                  (and (not (str/blank? blocked-name))
                       (not= username blocked-name)
                       (not-any? #{blocked-name} blocked))
                  (assoc-in [:s :blocked-users] (conj blocked blocked-name))))
              {:signals {:_acctBlockUserInput ""}}]
      :unblock [(update-in page [:s :blocked-users] #(vec (remove #{blocked-name} %))) nil]
      :set-all-art [(update-in page [:s :alt-arts] view/set-all-art (vals @cards/all-cards) (:all-art-select s)
                               (keyword (get-in user [:options :card-language] "en"))
                               (keyword (get-in user [:options :card-resolution] "default")))
                    nil]
      :reset-art [(assoc-in page [:s :alt-arts] {}) nil]
      :create-api-key [page {:toast (if (#{200 201} (:status (api-keys/api-keys-create-handler request)))
                                      ["success" (tr [:settings_api-keys-updated "Updated API keys"])]
                                      ["error" (tr [:settings_api-keys-not-updated "Failed to update API keys"])])}]
      :delete-api-key [page {:toast (if (#{200 201} (:status (api-keys/api-keys-delete-handler (assoc request :path-params {:id id}))))
                                      ["success" (tr [:settings_api-keys-updated "Updated API keys"])]
                                      ["error" (tr [:settings_api-keys-not-updated "Failed to update API keys"])])}]
      [page nil])))

(defn act-handler
  [{{:keys [username] :as user} :user :as request}]
  (let [data (ds/data request)
        page (or (get @pages username) (initial-page user))
        [page {:keys [toast script signals cookies]}] (run-action request page data)]
    (swap! pages assoc username page)
    (layout/sse-once
      request
      (some->> cookies (hash-map :cookies) cookies/cookies-response)
      (fn [sse]
        (d*/patch-elements! sse (layout/html (render request)))
        (when signals
          (d*/patch-signals! sse (json/generate-string signals)))
        (when toast
          (d*/patch-elements! sse (layout/html (apply layout/toast toast))
                              {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))
        (when script
          (d*/execute-script! sse script))))))
