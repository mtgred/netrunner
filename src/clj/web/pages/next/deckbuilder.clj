(ns web.pages.next.deckbuilder
  "The deck builder. Each POST runs an action on the user's page state, kept here, and its answer
  morphs the page. The text the user types stays in the browser's signals: an action that
  changes that text itself sends the new text as signals."
  (:require
   [cheshire.core :as json]
   [jinteki.cards :refer [all-cards]]
   [jinteki.decklist :as decklist]
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :as settings]
   [monger.collection :as mc]
   [starfederation.datastar.clojure.api :as d*]
   [taoensso.timbre :as timbre]
   [views.cardbrowser :refer [image-url]]
   [views.deckbuilder :as view]
   [views.utils :refer [default-deck?]]
   [web.app-state :as app-state]
   [web.decks :as decks]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.stats :as stats]))

(defonce ^:private pages (atom {}))

(def ^:private initial-page
  (merge decklist/default-filters
         {:selected-decks #{}
          :lookup {:query "" :quantity 3 :selected 0}}))

(defn- act
  "JS that runs action k with data, see actions."
  ([k] (act k nil))
  ([k data] (ds/post "/next/deckbuilder/act" (assoc data :action k))))

(def ^:private ^:dynamic *missing*
  "Called with a view element that has no handler here. Logs it, once. Tests bind it to throw."
  (memoize (fn [element] (timbre/warn "No MPA handler for deck builder element" element))))

(defn- typed
  "Handlers of an input whose text is in signal, sent as :value of action k as the user types."
  [signal k]
  {:data-bind signal
   :data-on:input__debounce.300ms (act k {:value (ds/js (str "$" signal))})})

(defn- on-fn [db]
  (fn [element & [arg arg2]]
    (case element
      :new-deck {:data-on:click (act :new-deck {:side arg})}
      :import-open {:data-on:click (act :import-open)}
      :filter {:data-on:change (act :filter {:key arg :value (ds/js "el.value")})}
      :reset-filters {:data-on:click (act :reset-filters)}
      :cleanup-start {:data-on:click (act :cleanup-start)}
      :deck-collection nil
      :deck-select {:data-on:click (act :deck-select {:id (:_id arg)})}
      :cleanup-toggle {:data-on:click (act :cleanup-toggle {:id (:_id arg)})}
      :cleanup-select-all {:data-on:click (act :cleanup-select-all {:ids (mapv :_id arg)})}
      :cleanup-unselect-all {:data-on:click (act :cleanup-unselect-all)}
      :cleanup-delete-open {:data-on:click (act :cleanup-delete-open {:n arg})}
      :cleanup-cancel {:data-on:click (act :cleanup-cancel)}
      :cleanup-confirm {:data-on:click (act :cleanup-confirm)}
      :zoom {:data-on:mouseenter (str "$_zoom = '" (image-url db (decklist/add-params-to-card (:card arg) (:id arg) (:art arg))) "'")
             :data-on:mouseleave "$_zoom = ''"}
      :edit {:data-on:click (act :edit)}
      :delete {:data-on:click (act :delete)}
      :copy {:data-on:click (act :copy)}
      :clear-stats {:data-on:click (act :clear-stats)}
      :toggle-default {:data-on:click (act :toggle-default)}
      :save {:data-on:click (act :save)}
      :cancel-edit {:data-on:click (act :cancel-edit)}
      :confirm-delete {:data-on:click (act :confirm-delete)}
      :cancel-delete {:data-on:click (act :cancel-delete)}
      (:show-mu-cost :show-credit-cost) {:data-on:change (act element {:value (ds/js-edn "el.checked")})}
      :line-qty {:data-on:click (act :line-qty {:title (:title arg) :delta arg2})}
      :deck-name (typed "_deckName" :deck-name)
      :notes (typed "_deckNotes" :notes)
      :deck-edit (typed "_deckEdit" :deck-edit)
      :format {:data-on:change (act :format {:value (ds/js "el.value")})}
      :identity {:data-on:change (act :identity {:value (ds/js "el.value")})}
      :lookup-form {:data-on:submit__prevent (act :lookup-add {:query (ds/js "$_lookupQuery") :qty (ds/js "$_lookupQty")})}
      ;; With matches shown, Enter and Tab take the highlighted one, as in the SPA.
      :lookup-query (let [complete (act :lookup-complete)]
                      (assoc (typed "_lookupQuery" :lookup-query)
                             :data-on:keydown
                             (str "evt.key === 'ArrowUp' ? " (act :lookup-move {:delta -1})
                                  " : evt.key === 'ArrowDown' ? " (act :lookup-move {:delta 1})
                                  " : ['Enter', 'Tab'].includes(evt.key) && el.form.querySelector('.typeahead')"
                                  " && (evt.preventDefault(), " complete ")")))
      :lookup-qty {:data-bind "_lookupQty"}
      :lookup-pick {:data-on:click (act :lookup-pick {:i arg :title arg2})}
      :import-input {:data-bind "_importInput"
                     :data-init "el.focus()"
                     :data-on:keydown (str "evt.key === 'Enter' && " (act :import-submit {:input (ds/js "$_importInput")}))}
      :import-submit {:data-on:click (act :import-submit {:input (ds/js "$_importInput")})}
      :modal-cancel {:data-on:click (act :modal-cancel)}
      :viewport nil
      (*missing* element))))

(defn- app-db
  "The view's db for the user: their page state, account and decks."
  [db {:keys [username options] :as user}]
  (merge initial-page
         (get @pages username)
         {:user user
          :options (merge (settings/defaults) (settings/filter-valid-settings options))
          :decks (decks/user-decks db (or username "__demo__"))
          :decks-loaded true}))

(defn- deck-builder
  [{:keys [modal] :as app}]
  (let [ctx {:on (on-fn app)
             :zoom-preview [:div.card-preview.blue-shade {:data-show "$_zoom"}
                            [:img {:data-attr:src "$_zoom"}]]}]
    [:div#deck-builder {:style {:display "contents"}
                        :data-signals:_zoom "''"}
     (view/deck-builder ctx app)
     (case (:kind modal)
       :import (layout/modal (act :modal-cancel) (view/import-deck-modal ctx))
       :cleanup-delete (layout/modal (act :modal-cancel) (view/delete-confirm-modal ctx (:n modal)))
       nil)]))

(defn content
  [{db :system/db user :user}]
  (deck-builder (app-db db user)))

(defn- find-deck
  "The user's deck with id, with its cards."
  [db username id]
  (some->> (decks/user-decks db username)
           (some #(when (= id (:_id %)) %))
           decklist/process-cards-in-deck))

(defn- edit-signals
  "The text of the deck being edited, for the inputs."
  [{:keys [deck deck-edit]}]
  {:_deckName (:name deck "")
   :_deckNotes (:notes deck "")
   :_deckEdit (or deck-edit "")
   :_lookupQuery ""
   :_lookupQty "3"})

(defn- start-edit
  "page editing deck, which was selected after old-deck."
  [page deck old-deck]
  (assoc page
         :deck deck
         :old-deck old-deck
         :edit true
         :delete false
         :deck-edit (decklist/deck->str (:cards deck))
         :lookup (:lookup initial-page)))

(defn- edit-new
  [page deck]
  (-> page
      (merge decklist/default-filters)
      (start-edit (assoc deck :_id (str "new-" (System/currentTimeMillis))) (:deck page))))

(defn- lookup-matches [page]
  (let [query (get-in page [:lookup :query])]
    (when (seq query) (decklist/match (get-in page [:deck :identity]) query))))

(defn- save!
  "Saves the deck being edited. Returns the saved deck's id, or nil."
  [db user {:keys [deck]}]
  (let [new? (:new deck)
        data (cond-> (assoc (decklist/deck-for-db deck) :date (str (java.time.Instant/now)))
               new? (dissoc :_id))
        request {:system/db db :user user :body data}
        {:keys [status body]} (if new?
                                (decks/decks-create-handler request)
                                (decks/decks-save-handler request))]
    (when (= 200 status)
      (if new? (str (:_id body)) (:_id deck)))))

(defn- toggle-default!
  "Sets or unsets the deck as the user's default for its side and format, on their account."
  [db {:keys [username options]} deck]
  (let [k (str "options.default-decks." (get-in deck [:identity :side]) "." (:format deck))
        default? (default-deck? options deck)]
    (mc/update db "users" {:username username}
               (if default? {"$unset" {k ""}} {"$set" {k (:_id deck)}}))
    (when (get-in @app-state/app-state [:users username])
      (swap! app-state/app-state update-in [:users username :options :default-decks (keyword (get-in deck [:identity :side]))]
             #(if default? (dissoc % (keyword (:format deck))) (assoc % (keyword (:format deck)) (:_id deck)))))))

(defn- deletion-toast [results]
  (let [ok (count (filter #(= "deleted" (:status %)) results))
        failed (- (count results) ok)]
    (cond
      (zero? failed) ["success" (tr [:deck-builder_deleted-decks-success] {:cnt ok})]
      (zero? ok) ["error" (tr [:deck-builder_deletion-success-and-or-failure] {:success ok :failed failed})]
      :else ["warning" (tr [:deck-builder_deletion-success-and-or-failure] {:success ok :failed failed})])))

(def ^:private filter-keys #{:side-filter :faction-filter :format-filter :sort-order})

(defn- run-action
  "Runs action on page, the user's page state. Returns [page effects], effects being the
  :signals to send, a :toast as [type text], and a :script to run."
  [db {:keys [username] :as user} page {:keys [action] :as data}]
  (let [focus-qty "document.querySelector('.deckedit .qty').select()"]
    (case action
      :new-deck (let [page (edit-new page (decklist/new-deck (:side data)))]
                  [page {:signals (edit-signals page) :script "document.querySelector('.deckname').select()"}])
      :copy (let [page (edit-new page (decklist/copy-deck (:deck page)))]
              [page {:signals (edit-signals page)}])
      :edit (let [page (start-edit page (:deck page) (:deck page))]
              [page {:signals (edit-signals page) :script "document.querySelector('.deckname').select()"}])
      :import-open [(assoc page :modal {:kind :import}) {:signals {:_importInput ""}}]
      :import-submit (let [[event message] (decks/import-deck! db username (:input data))]
                       [(dissoc page :modal) {:toast [(if (= :decks/import-success event) "success" "error") message]}])
      :modal-cancel [(dissoc page :modal)]
      :filter [(if (filter-keys (:key data))
                 (cond-> (assoc page (:key data) (:value data))
                   (= :side-filter (:key data)) (assoc :faction-filter decklist/all-factions-filter))
                 page)]
      :reset-filters [(merge page decklist/default-filters)]
      :deck-select [(assoc page :delete false :deck (find-deck db username (:id data)))]
      :cleanup-start [(assoc page :cleanup-mode true :selected-decks #{} :deck nil)]
      :cleanup-toggle [(update page :selected-decks #(let [ids (set %)]
                                                       (if (ids (:id data)) (disj ids (:id data)) (conj ids (:id data)))))]
      :cleanup-select-all [(assoc page :selected-decks (set (:ids data)))]
      :cleanup-unselect-all [(assoc page :selected-decks #{})]
      :cleanup-delete-open [(assoc page :modal {:kind :cleanup-delete :n (:n data)})]
      :cleanup-cancel [(assoc page :cleanup-mode false :selected-decks #{})]
      :cleanup-confirm (let [{:keys [status body]} (decks/decks-bulk-delete-handler
                                                     {:system/db db :user user :body {:deck-ids (vec (:selected-decks page))}})]
                         [(-> page (dissoc :modal :deck) (assoc :cleanup-mode false :selected-decks #{}))
                          {:toast (if (= 200 status) (deletion-toast body) ["error" (tr [:deck-builder_deletion-success-and-or-failure] {:success 0 :failed (count (:selected-decks page))})])}])
      :delete [(assoc page :delete true)]
      :cancel-delete [(assoc page :delete false)]
      :confirm-delete (do (decks/decks-delete-handler {:system/db db :user user :path-params {:id (get-in page [:deck :_id])}})
                          [(assoc page :deck nil :delete false)])
      :clear-stats (do (stats/clear-deckstats-handler {:system/db db :user user :path-params {:id (get-in page [:deck :_id])}})
                       [(update page :deck dissoc :stats)])
      :toggle-default (do (toggle-default! db user (:deck page))
                          [page])
      :save (if-let [id (save! db user page)]
              [(-> page (assoc :edit false :deck (find-deck db username id)) (dissoc :old-deck))]
              [page {:toast ["error" "Failed to save deck."]}])
      :cancel-edit [(-> page
                        (assoc :edit false :deck (or (some->> (get-in page [:old-deck :_id]) (find-deck db username))
                                                     (some->> (decks/user-decks db username) first :_id (find-deck db username))))
                        (dissoc :old-deck))]
      (:show-mu-cost :show-credit-cost) [(assoc page action (true? (:value data)))]
      :line-qty (let [page (update page :deck
                                   (fn [deck]
                                     (update deck :cards decklist/update-decklist-cards (:identity deck)
                                             {:qty (if (= -1 (:delta data)) -1 1) :card (@all-cards (:title data))})))
                      page (assoc page :deck-edit (decklist/deck->str (get-in page [:deck :cards])))]
                  [page {:signals {:_deckEdit (:deck-edit page)}}])
      :deck-name [(assoc-in page [:deck :name] (str (:value data)))]
      :notes [(assoc-in page [:deck :notes] (str (:value data)))]
      :deck-edit (let [text (str (:value data))
                       page (-> page (assoc :deck-edit text) (update :deck decklist/apply-deck-string text))]
                   [page {:signals {:_deckName (get-in page [:deck :name] "") :_deckNotes (get-in page [:deck :notes] "")}}])
      :format [(update page :deck decklist/change-format (:value data))]
      :identity [(assoc-in page [:deck :identity]
                           (decklist/lookup (get-in page [:deck :identity :side]) {:id (:value data)}))]
      :lookup-query [(update page :lookup assoc :query (str (:value data)) :selected 0)]
      :lookup-move [(update-in page [:lookup :selected]
                               #(max 0 (min (dec (count (lookup-matches page))) (+ (or % 0) (:delta data 0)))))]
      :lookup-complete (if-let [m (nth (lookup-matches page) (get-in page [:lookup :selected] 0) nil)]
                         [(assoc-in page [:lookup :query] (:title m)) {:signals {:_lookupQuery (:title m)} :script focus-qty}]
                         [page])
      :lookup-pick [(update page :lookup assoc :query (str (:title data)) :selected (:i data))
                    {:signals {:_lookupQuery (str (:title data))} :script focus-qty}]
      :lookup-add (let [query (str (:query data))
                        page (assoc-in page [:lookup :query] query)
                        card (nth (lookup-matches page) (get-in page [:lookup :selected] 0) nil)]
                    (if-let [deck (when card (decklist/add-cards (:deck page) (:title card) (str (:qty data))))]
                      (let [page (assoc page :deck deck :lookup (:lookup initial-page) :deck-edit (decklist/deck->str (:cards deck)))]
                        [page {:signals {:_lookupQuery "" :_lookupQty "3" :_deckEdit (:deck-edit page)}
                               :script "document.querySelector('.deckedit .lookup').select()"}])
                      [page (when card {:signals {:_lookupQty "3"}})]))
      [page])))

(defn act-handler
  "Runs the :action a POST sent, and morphs the page."
  [{db :system/db {:keys [username]} :user :as request}]
  (let [data (ds/data request)
        page (merge initial-page (get @pages username))
        [page {:keys [signals toast script]}] (run-action db (:user request) page data)
        _ (swap! pages assoc username page)
        ;; The account changed when the default deck did: read it again.
        user (if (= :toggle-default (:action data))
               (mc/find-one-as-map db "users" {:username username})
               (:user request))]
    (layout/sse-once
      request
      (fn [sse]
        (d*/patch-elements! sse (layout/html (deck-builder (app-db db user))))
        (when signals
          (d*/patch-signals! sse (json/generate-string signals)))
        (when toast
          (d*/patch-elements! sse (layout/html (apply layout/toast toast))
                              {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))
        (when script
          (d*/execute-script! sse script))))))
