(ns web.pages.next.account
  "The account settings. The options as edited are page state until Update Profile saves them. The
  typed ones stay in the browser until then."
  (:require
   [cheshire.core :as json]
   [jinteki.cards :as cards]
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :as settings]
   [jinteki.sounds :refer [bespoke-sounds]]
   [views.account :as view]
   [views.utils :as utils]
   [web.api-keys :as api-keys]
   [web.auth :as auth]
   [web.data :as data]
   [web.pages.next.ds :as ds :refer [act]]
   [web.pages.next.layout :as layout]))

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

(defn wrap-device-options
  "Adds to the user's options the settings the SPA keeps on the device, which /next keeps in a
  cookie."
  [handler]
  (fn [{:keys [user] :as request}]
    (let [device (when user (device-options request))]
      (handler (cond-> request device (update-in [:user :options] merge device))))))

(defn device-cookie
  "The cookies that keep the device settings in options on this device, over request's."
  [request options]
  {"device-options" {:value (json/generate-string (merge (device-options request) (valid-device-options options)))
                     :path "/" :max-age (* 400 24 60 60) :same-site :lax :http-only true}})

(defn- page-state [{user :user :as request}]
  (ds/page-state request :account {:s (assoc (settings/with-defaults (:options user)) :all-art-select "wc2015")}))

(defn- typed-text [& keyseq]
  (ds/js (str "$" (apply ds/signal :acct keyseq))))

(def ^:private typed-settings
  "The settings that are typed, which Update Profile sends."
  {:default-password (typed-text :default-password)
   :custom-bg-url (typed-text :custom-bg-url)
   :chat-messages (mapv #(typed-text :chat-messages %) (range (count settings/default-chat-messages)))})

(def ^:private block-typed
  (ds/submit-text "_acctBlock" (fn [text] (act :block {:username text}))))

(def ^:private ctx
  {:on (fn [element & [arg from]]
         (case element
           :content nil
           :set (let [[k color] arg]
                  (cond-> {:data-on:change (act :set {:k arg
                                                      :value (case from
                                                               :checked (ds/js "el.checked")
                                                               :value (ds/js "el.value")
                                                               :high-res (ds/js "el.checked ? 'high' : 'default'"))})}
                    ;; The preview follows the color picker while it's open.
                    (= :card-custom-colors k)
                    (assoc :data-on:input (str "el.closest('.gameboard').style.setProperty('--card-" (name color) "', el.value)"))))
           :type {:data-bind (apply ds/signal :acct arg)}
           :bespoke {:data-on:change (act :bespoke {:grouping arg :value (ds/js "el.checked")})}
           :volume {:data-on:change__debounce.300ms (act :set {:k [:sounds-volume] :value (ds/js "el.valueAsNumber")})
                    :data-on:mouseup (act :preview-volume {:value (ds/js "el.valueAsNumber")})}
           ;; Or the browser puts back what was typed, when it loads the page again for its Back button.
           :update-profile {:autocomplete "off"
                            :data-on:submit__prevent (act :update-profile {:typed typed-settings})}
           :change-email {:data-on:click__prevent (act :change-email)}
           :email-form {:data-on:submit__prevent (act :email-submit {:email (ds/js "$_acctEmail")})}
           :email-input {:data-bind "_acctEmail"
                         :data-on:blur (act :email-blur {:email (ds/js "$_acctEmail")})}
           ;; Roughly utils/valid-email?, which the server checks.
           :email-update (let [invalid "!/^[^@ ]+@[^@ ]+[.][^@ ]+$/.test($_acctEmail)"]
                           {:data-attr:disabled invalid :data-class:disabled invalid})
           :email-cancel {:data-on:click__prevent (act :email-cancel)}
           :block-input {:data-bind "_acctBlock"
                         :data-on:keydown (ds/by-key {"Enter" (str "evt.preventDefault(); " block-typed)})}
           :block-add {:data-on:click block-typed}
           :unblock {:data-on:click (act :unblock {:username arg})}
           :set-all-art {:data-on:click (act :set-all-art)}
           :reset-art {:data-on:click (act :reset-art)}
           :delete-api-key {:data-on:click__prevent (act :delete-api-key {:id arg})}
           :create-api-key {:data-on:click__prevent (act :create-api-key)}
           (ds/unhandled :account element)))})

(defn- settings-page [{db :system/db user :user :as request}]
  (let [{:keys [s email-modal]} @(page-state request)
        email (get-in (auth/email-handler request) [:body :email])]
    [:<>
     (view/account-page ctx {:user user
                             :s (assoc s
                                       :email email
                                       :api-keys (map #(update % :_id str) (:body (api-keys/api-keys-handler request))))
                             :alt-info (data/alt-info db)
                             :all-cards @cards/all-cards})
     (when email-modal
       (layout/modal (act :email-cancel)
                     (view/change-email ctx email email-modal)))]))

(defn page [request]
  (if (:user request)
    (settings-page request)
    [:div {:data-init "@login()"}]))

(defn- sample-sound
  "The effect that plays one of sounds."
  [sounds volume]
  {:script (ds/play-sounds [(rand-nth sounds)] volume)})

(defn- api-keys-toast [{:keys [status]}]
  {:toast (if (#{200 201} status)
            ["success" (tr [:settings_api-keys-updated "Updated API keys"])]
            ["error" (tr [:settings_api-keys-not-updated "Failed to update API keys"])])})

(defn act-handler
  [{{:keys [username options] :as user} :user :as request}]
  (let [{:keys [action k value grouping id typed email] blocked-name :username} (ds/data request)
        page-state (page-state request)
        {:keys [s]} @page-state
        page! #(do (apply swap! page-state %&) nil)
        ;; Not after Cancel: a click on it also sends the input's blur, which may come later.
        email-modal! (fn [changes] (page! #(cond-> % (:email-modal %) (update :email-modal merge changes))))
        effect (case action
                 :set (page! assoc-in (into [:s] k) value)
                 :bespoke (do (page! assoc-in [:s :bespoke-sounds grouping] value)
                              (when value
                                (sample-sound (for [[sound {g :grouping}] bespoke-sounds
                                                    :when (= (name g) (name grouping))]
                                                (name sound))
                                              (:sounds-volume s))))
                 :preview-volume (sample-sound ["click-card" "click-credit" "install-runner" "rez-ice" "agenda-score" "play-instant"]
                                               value)
                 :update-profile (let [;; Other pages change the default decks and the prizes.
                                       s (merge s (select-keys typed (keys typed-settings)) (select-keys options [:default-decks :prizes]))
                                       {:keys [status]} (auth/update-profile-handler (assoc request :body s))]
                                   (page! assoc :s s)
                                   (assoc (case status
                                            401 {:toast ["error" (tr [:settings_invalid-password "Invalid login or password"])]}
                                            404 {:toast ["error" (tr [:settings_invalid-email "No account with that email address exists"])]}
                                            (if (not= (:language s) (:language options "en"))
                                              {:script "location.reload()"}
                                              {:toast ["success" (tr [:settings_updated "Profile updated - Please refresh your browser"])]}))
                                          :cookies (device-cookie request s)))
                 :change-email (do (page! assoc :email-modal {})
                                   {:signals {:_acctEmail ""}})
                 :email-cancel (page! dissoc :email-modal)
                 :email-blur (email-modal! {:email email
                                            :flash-message (when-not (utils/valid-email? email)
                                                             (tr [:settings_enter-valid "Please enter a valid email address"]))})
                 :email-submit (when (utils/valid-email? email)
                                 (let [{:keys [status body]} (auth/change-email-handler (assoc request :body {:email email}))]
                                   (if (= 200 status)
                                     {:script "location.reload()"}
                                     (email-modal! {:email email :flash-message (:message body)}))))
                 :block (when-not (= username blocked-name)
                          (page! update-in [:s :blocked-users] #(vec (distinct (conj (vec %) blocked-name)))))
                 :unblock (page! update-in [:s :blocked-users] #(vec (remove #{blocked-name} %)))
                 :set-all-art (page! update-in [:s :alt-arts] view/set-all-art (vals @cards/all-cards) (:all-art-select s)
                                     (keyword (:card-language options "en"))
                                     (keyword (:card-resolution options "default")))
                 :reset-art (page! assoc-in [:s :alt-arts] {})
                 :create-api-key (api-keys-toast (api-keys/api-keys-create-handler request))
                 :delete-api-key (api-keys-toast (api-keys/api-keys-delete-handler (assoc request :path-params {:id id})))
                 nil)]
    (ds/respond request {:page (page request)} effect)))
