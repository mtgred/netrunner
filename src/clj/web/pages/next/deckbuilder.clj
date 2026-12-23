(ns web.pages.next.deckbuilder
  "The deck builder. Each POST runs an action on the page state, and its answer is the page again.
  That leaves the text in an input as it is, see ds/typed: an action that changes that text itself
  sends the new text as signals."
  (:require
   [jinteki.cards :refer [all-cards]]
   [jinteki.decklist :as decklist]
   [jinteki.i18n :refer [tr]]
   [jinteki.settings :as settings]
   [medley.core :refer [dissoc-in]]
   [views.cardbrowser :refer [image-url]]
   [views.deckbuilder :as view]
   [views.utils :refer [default-deck?]]
   [web.auth :as auth]
   [web.decks :as decks]
   [web.pages.next.ds :as ds :refer [act]]
   [web.pages.next.layout :as layout]
   [web.stats :as stats]))

(def ^:private initial-state
  (merge decklist/default-filters
         {:selected-decks #{}
          :lookup {:query "" :selected 0}}))

(defn- page-state [request]
  (ds/page-state request :deckbuilder initial-state))

(def ^:private select-name "document.querySelector('.deckname').select()")
(def ^:private select-qty "document.querySelector('.deckedit .qty').select()")
(def ^:private select-lookup "document.querySelector('.deckedit .lookup').select()")

(def ^:private lookup-text {:query (ds/js "$_lookupQuery")})

(def ^:private texts
  "What the inputs have, which can be newer than the page state."
  (merge lookup-text
         {:name (ds/js "$_deckName") :notes (ds/js "$_deckNotes") :text (ds/js "$_deckEdit") :qty (ds/js "$_lookupQty")}))

(def ^:private import-deck
  "JS that closes the modal at once and imports, which can take a while."
  (str (act :modal-cancel) "; " (act :import-submit {:input (ds/js "$_importInput")})))

(defn- on-fn [{{deck-id :_id} :deck :as app}]
  (fn [element & [arg arg2]]
    (case element
      :new-deck {:data-on:click (act :new-deck {:side arg})}
      :import-open {:data-on:click (act :import-open)}
      :filter {:data-on:change (act :filter {:k arg :value (ds/js "el.value")})}
      :reset-filters {:data-on:click (act :reset-filters)}
      :cleanup-start {:data-on:click (act :cleanup-start)}
      ;; The list isn't on the page while a deck is edited. Then it's back where it was.
      :deck-collection {:data-init "el.scrollTop = $_listTop"
                        :data-on:scroll "$_listTop = el.scrollTop"}
      :deck-select {:data-on:click (act :deck-select {:id (:_id arg)})}
      :cleanup-toggle {:data-on:click (act :cleanup-toggle {:id (:_id arg)})}
      :cleanup-select-all {:data-on:click (act :cleanup-select-all {:ids (mapv :_id arg)})}
      :cleanup-unselect-all {:data-on:click (act :cleanup-unselect-all)}
      :cleanup-delete-open {:data-on:click (act :cleanup-delete-open {:n arg})}
      :cleanup-cancel {:data-on:click (act :cleanup-cancel)}
      :cleanup-confirm {:data-on:click__throttle.1s (act :cleanup-confirm)}
      :zoom {:data-on:mouseenter (str "$_zoom = '" (image-url app (decklist/add-params-to-card (:card arg) (:id arg) (:art arg))) "'")
             :data-on:mouseleave "$_zoom = ''"}
      (:edit :delete :copy :toggle-default :cancel-edit :cancel-delete) {:data-on:click (act element)}
      :clear-stats {:data-on:click (act :clear-stats {:id deck-id})}
      ;; Throttled, or a double click saves a new deck twice. The saved deck is at the top of the list.
      :save {:data-on:click__throttle.1s (str "$_listTop = 0; " (act :save texts))}
      :confirm-delete {:data-on:click (act :confirm-delete {:id deck-id})}
      (:show-mu-cost :show-credit-cost) {:data-on:change (act element {:value (ds/js "el.checked")})}
      :line-qty {:data-on:click (act :line-qty (assoc texts :title (:title arg) :delta arg2))}
      :deck-name (ds/typed "_deckName" (fn [text] (act :deck-name {:value text})))
      :notes (ds/typed "_deckNotes" (fn [text] (act :notes {:value text})))
      :deck-edit (ds/typed "_deckEdit" (fn [text] (act :deck-edit {:value text})))
      :format {:data-on:change (act :format {:value (ds/js "el.value")})}
      :identity {:data-on:change (act :identity {:value (ds/js "el.value")})}
      :lookup-form {:data-on:submit__prevent (act :lookup-add texts)}
      ;; Unless the title is complete, Enter and Tab take the highlighted match, as in the SPA. The
      ;; button is disabled while the server has no match, which can be because it's still to come.
      :lookup-query (let [complete (fn [js] (str "if (el.form.querySelector('.typeahead, button:disabled')) { evt.preventDefault(); "
                                                 select-qty "; " js " }"))
                          move (fn [delta] (act :lookup-move (assoc lookup-text :delta delta)))]
                      (assoc (ds/typed "_lookupQuery" (fn [text] (act :lookup-query {:query text})))
                             :data-on:keydown (ds/by-key {"ArrowUp" (move -1)
                                                          "ArrowDown" (move 1)
                                                          "Enter" (complete (act :lookup-enter texts))
                                                          "Tab" (complete (act :lookup-complete lookup-text))})))
      :lookup-qty {:data-bind "_lookupQty"}
      :lookup-pick {:data-on:click (act :lookup-pick {:i arg :title arg2})}
      :import-input {:data-bind "_importInput"
                     :data-init "el.focus()"
                     :data-on:keydown (ds/by-key {"Enter" import-deck})}
      :import-submit (merge (ds/disabled-while-blank "_importInput") {:data-on:click import-deck})
      :modal-cancel {:data-on:click (act :modal-cancel)}
      :viewport nil
      (ds/unhandled :deckbuilder element))))

(defn- user-decks
  "The user's decks. A visitor gets the examples."
  [db {:keys [username]}]
  (decks/user-decks db (or username "__demo__")))

(defn- deck-builder
  [{:keys [modal] :as app}]
  (let [ctx {:on (on-fn app)
             :zoom-preview [:div.card-preview.blue-shade {:style {:display "none"} :data-show "$_zoom"}
                            [:img {:data-attr:src "$_zoom"}]]}]
    [:<>
     (view/deck-builder ctx app)
     (case (:kind modal)
       :import (layout/modal (act :modal-cancel) (view/import-deck-modal ctx))
       :cleanup-delete (layout/modal (act :modal-cancel) (view/delete-confirm-modal ctx (:n modal)))
       nil)]))

(defn page [{db :system/db user :user :as request}]
  (deck-builder (assoc @(page-state request)
                       :user user
                       :options (settings/with-defaults (:options user))
                       :decks (user-decks db user)
                       :decks-loaded true)))

(defn- find-deck
  "The user's deck with id, with its cards."
  [db user id]
  (some->> (user-decks db user)
           (some #(when (= id (:_id %)) %))
           decklist/process-cards-in-deck))

(defn- edit
  "state editing deck, which was selected after old-deck."
  [state deck old-deck]
  (assoc state
         :deck deck
         :old-deck old-deck
         :edit true
         :delete false
         :deck-edit (decklist/deck->str (:cards deck))
         :old-texts #{}
         :lookup (:lookup initial-state)))

(defn- with-new-id
  "deck, which isn't saved yet, with an id until it is."
  [deck]
  (assoc deck :_id (str "new-" (System/currentTimeMillis))))

(defn- edit-new
  "state editing deck, which isn't saved yet."
  [state deck]
  (-> state
      (merge decklist/default-filters)
      (edit deck (:deck state))))

(defn- edit-signals
  "The text of deck, for the inputs that edit it."
  [deck]
  {:_deckName (:name deck "")
   :_deckNotes (:notes deck "")
   :_deckEdit (decklist/deck->str (:cards deck))
   :_lookupQuery ""
   :_lookupQty "3"})

(defn- with-cards
  "state with deck, which a button gave other cards. The next click can come from a page that still
  has the old text."
  [state deck]
  (-> state
      (assoc :deck deck :deck-edit (decklist/deck->str (:cards deck)))
      (update :old-texts conj (:deck-edit state))))

(defn- set-decklist
  "state with the deck that the text of its decklist gives, if the user changed it."
  [{:keys [deck-edit old-texts] :as state} text]
  (if (or (= text deck-edit) (contains? old-texts text))
    state
    (-> state (assoc :deck-edit text) (update :deck decklist/apply-deck-string text))))

(defn- set-lookup
  "state with the text of the card lookup. When it's another one, its first match is highlighted."
  [state query]
  (cond-> state (not= query (get-in state [:lookup :query])) (assoc :lookup {:query query :selected 0})))

(defn- as-typed
  "state as the inputs have it, for the texts that an action came with, see texts."
  [state {:keys [name notes text query]}]
  (cond-> state
    text (-> (update :deck assoc :name (str name) :notes (str notes))
             (set-decklist (str text)))
    query (set-lookup (str query))))

(defn- lookup-matches [{:keys [deck] {:keys [query]} :lookup}]
  (when (seq query) (decklist/match (:identity deck) query)))

(defn- highlighted
  "The title of the match that the lookup's text is the title of, else of the highlighted one."
  [{{:keys [query selected]} :lookup :as state}]
  (:title (decklist/chosen-match (lookup-matches state) query selected)))

(defn- save!
  "Saves deck, as edited. Returns its id, or nil."
  [db user deck]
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
  "Sets or unsets deck as the user's default for its side and format, on their account. Returns the
  user with the change."
  [db {:keys [username options] :as user} deck]
  (let [k [(keyword (get-in deck [:identity :side])) (keyword (:format deck))]
        default-decks (if (default-deck? options deck)
                        (dissoc-in (:default-decks options) k)
                        (assoc-in (:default-decks options) k (:_id deck)))]
    (auth/save-options! db username {:default-decks default-decks})
    (assoc-in user [:options :default-decks] default-decks)))

(defn- deletion-toast
  "The toast for n decks to delete, of which results has what became of each."
  [results n]
  (let [ok (count (filter #(= "deleted" (:status %)) results))
        failed (- n ok)]
    {:toast (cond
              (zero? failed) ["success" (tr [:deck-builder_deleted-decks-success] {:cnt ok})]
              (zero? ok) ["error" (tr [:deck-builder_deletion-success-and-or-failure] {:success ok :failed failed})]
              :else ["warning" (tr [:deck-builder_deletion-success-and-or-failure] {:success ok :failed failed})])}))

(def ^:private filter-keys #{:side-filter :faction-filter :format-filter :sort-order})

(def ^:private edit-actions
  "The actions of the page that edits a deck."
  #{:save :cancel-edit :line-qty :deck-name :notes :deck-edit :format :identity
    :lookup-query :lookup-move :lookup-enter :lookup-complete :lookup-pick :lookup-add})

(def visitor-actions
  "The actions that a visitor can do too: they change only the page."
  (into (disj edit-actions :save)
        [:filter :reset-filters :show-mu-cost :show-credit-cost
         :deck-select :edit :copy :delete :cancel-delete]))

(defn act-handler
  [{db :system/db {:keys [username] :as user} :user :as request}]
  (let [{:keys [action id k value title] :as data} (ds/data request)
        page-state (page-state request)
        {:keys [deck old-deck selected-decks] :as state} (as-typed @page-state data)
        ;; One that comes after Save or Cancel is late, like the text typed right before.
        action (when (or (:edit state) (not (edit-actions action))) action)
        ;; Enter on a whole title adds it, also before the page has its match.
        action (cond
                 (not= :lookup-enter action) action
                 (= (:query data) (highlighted state)) :lookup-add
                 :else :lookup-complete)
        page! #(do (apply swap! page-state %&) nil)
        ;; All that :toggle-default does: the default decks are on the account, not in the page state.
        request (cond-> request (= :toggle-default action) (assoc :user (toggle-default! db user deck)))
        effect (case action
                 :new-deck (let [deck (with-new-id (decklist/new-deck (:side data)))]
                             (page! edit-new deck)
                             {:signals (edit-signals deck) :script select-name})
                 :copy (let [deck (with-new-id (decklist/copy-deck deck))]
                         (page! edit-new deck)
                         {:signals (edit-signals deck) :script select-name})
                 :edit (do (page! edit deck deck)
                           {:signals (edit-signals deck) :script select-name})
                 :import-open (do (page! assoc :modal {:kind :import})
                                  {:signals {:_importInput ""}})
                 :import-submit (let [{:keys [success error]} (decks/import-deck! db username (:input data))]
                                  {:toast (if error ["error" error] ["success" success])})
                 :modal-cancel (page! dissoc :modal)
                 :filter (when (filter-keys k)
                           (page! merge {k value} (when (= :side-filter k) {:faction-filter decklist/all-factions-filter})))
                 :reset-filters (page! merge decklist/default-filters)
                 :deck-select (page! assoc :edit false :delete false :deck (find-deck db user id))
                 :cleanup-start (page! assoc :cleanup-mode true :selected-decks #{} :deck nil)
                 :cleanup-toggle (page! update :selected-decks #(if (% id) (disj % id) (conj % id)))
                 :cleanup-select-all (page! assoc :selected-decks (set (:ids data)))
                 :cleanup-unselect-all (page! assoc :selected-decks #{})
                 :cleanup-delete-open (page! assoc :modal {:kind :cleanup-delete :n (:n data)})
                 :cleanup-cancel (page! assoc :cleanup-mode false :selected-decks #{})
                 :cleanup-confirm (let [{:keys [status body]} (decks/decks-bulk-delete-handler
                                                                (assoc request :body {:deck-ids (vec selected-decks)}))]
                                    (page! assoc :modal nil :deck nil :cleanup-mode false :selected-decks #{})
                                    (deletion-toast (when (= 200 status) body) (count selected-decks)))
                 :delete (page! assoc :delete true)
                 :cancel-delete (page! assoc :delete false)
                 :confirm-delete (do (decks/decks-delete-handler (assoc request :path-params {:id id}))
                                     (page! assoc :deck nil :delete false))
                 :clear-stats (do (stats/clear-deckstats-handler (assoc request :path-params {:id id}))
                                  (page! assoc :deck (find-deck db user id)))
                 :save (if-let [id (save! db user deck)]
                         (page! assoc :edit false :deck (find-deck db user id) :old-deck nil)
                         {:toast ["error" "Failed to save deck."]})
                 :cancel-edit (page! assoc :edit false :old-deck nil
                                     :deck (or (some->> (:_id old-deck) (find-deck db user))
                                               (some->> (user-decks db user) first :_id (find-deck db user))))
                 (:show-mu-cost :show-credit-cost) (page! assoc action (true? value))
                 :line-qty (let [;; A line can have a title that no card has.
                                 deck (update deck :cards decklist/update-decklist-cards (:identity deck)
                                              {:qty (if (= -1 (:delta data)) -1 1) :card (@all-cards title {:title title})})
                                 state (with-cards state deck)]
                             (page! (constantly state))
                             {:signals {:_deckEdit (:deck-edit state)}})
                 :deck-name (page! assoc-in [:deck :name] (str value))
                 :notes (page! assoc-in [:deck :notes] (str value))
                 :deck-edit (let [edited (:deck (set-decklist (assoc state :old-texts #{}) (str value)))]
                              (page! assoc :deck edited :deck-edit (str value) :old-texts #{})
                              ;; A pasted decklist may have the deck's name and notes.
                              {:signals (cond-> {}
                                          (not= (:name edited) (:name deck)) (assoc :_deckName (:name edited))
                                          (not= (:notes edited) (:notes deck)) (assoc :_deckNotes (:notes edited)))})
                 :format (page! update :deck decklist/change-format value)
                 :identity (page! assoc-in [:deck :identity] (decklist/lookup (get-in deck [:identity :side]) {:id value}))
                 :lookup-query (page! as-typed data)
                 :lookup-move (page! (fn [state]
                                       (let [state (as-typed state data)
                                             last-match (dec (count (lookup-matches state)))]
                                         (update-in state [:lookup :selected] #(max 0 (min last-match (+ % (:delta data 0))))))))
                 :lookup-complete (when-let [title (highlighted state)]
                                    (page! assoc-in [:lookup :query] title)
                                    {:signals {:_lookupQuery title}})
                 :lookup-pick (do (page! update :lookup assoc :query (str title) :selected (:i data))
                                  {:signals {:_lookupQuery (str title)} :script select-qty})
                 :lookup-add (when-let [title (highlighted state)]
                               (if-let [deck (decklist/add-cards deck title (str (:qty data)))]
                                 (let [state (with-cards state deck)]
                                   (page! (constantly (assoc state :lookup (:lookup initial-state))))
                                   {:signals {:_lookupQuery "" :_lookupQty "3" :_deckEdit (:deck-edit state)} :script select-lookup})
                                 {:signals {:_lookupQty "3"}}))
                 nil)]
    (ds/respond request {:page (page request)} effect)))
