(ns nr.deckbuilder
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
    [cljs.core.async :refer [<! >! timeout]]
    [jinteki.decklist :as decklist]
    [jinteki.i18n :refer [tr]]
    [nr.ajax :refer [DELETE GET POST PUT]]
    [nr.appstate :refer [app-state]]
    [nr.auth :refer [authenticated]]
    [nr.cardbrowser :refer [cards-channel]]
    [nr.utils :refer [non-game-toast set-scroll-top]]
    [nr.ws :as ws]
    [reagent-modals.modals :as reagent-modals]
    [reagent.core :as r]
    [views.deckbuilder :as view]
    [views.utils :as views-utils]))

(defonce db-dom (atom {}))

(defn load-decks [decks]
  (swap! app-state assoc :decks decks)
  (swap! app-state assoc :decks-loaded true))

(defn set-deck-on-state
  [s deck]
  (let [deck (decklist/process-cards-in-deck deck)
        decks (remove #(= (:_id deck) (:_id %)) (:decks @app-state))]
    (load-decks (conj decks deck))
    (swap! s assoc :deck deck)))

(defn- deck->str [s]
  (swap! s assoc :deck-edit (decklist/deck->str (get-in @s [:deck :cards]))))

(defn edit-deck [s]
  (swap! s assoc :old-deck (:deck @s) :edit true)
  (deck->str s)
  (go (<! (timeout 500))
      (some-> (:deckname @db-dom) .select)))

(defn end-edit [s]
  (swap! s assoc :edit false :lookup {:query "" :quantity 3 :selected 0}))

(defn cancel-edit [s]
  (let [deck (:deck @s)
        decks (remove #(= (:_id deck) (:_id %)) (:decks @app-state))
        selected (or (:old-deck @s) (first decks))]
    (end-edit s)
    (swap! s assoc :delete false)
    (load-decks decks)
    (if selected
      (set-deck-on-state s selected)
      (swap! s assoc :deck nil))))

(defn delete-deck [s]
  (swap! s assoc :delete true)
  (deck->str s))

(defn end-delete [s]
  (swap! s assoc :delete false))

(defn handle-delete [s]
  (authenticated
    (fn [_]
      (let [deck (:deck @s)]
        (go (let [response (<! (DELETE (str "/data/decks/" (:_id deck))))]
              (when (= 200 (:status response))
                (load-decks (remove #(= (:_id deck) (:_id %)) (:decks @app-state)))
                (swap! s assoc :deck nil)
                (end-delete s))))))))

(defn- execute-bulk-deck-deletion
  "Asynchronously deletes multiple decks in a single request and returns a channel for results.
   Returns: {:successful [id1 id2 ...]
             :failed [{:id ... :reason keyword :message string} ...]}"
  [deck-ids]
  (go
    (try
      (let [response (<! (POST "/data/decks-bulk-delete" {:deck-ids (vec deck-ids)} :json))]
        (cond
          (= 200 (:status response))
          (let [results (:json response)
                successful (filter #(= "deleted" (:status %)) results)
                failed (filter #(not= "deleted" (:status %)) results)]
            {:successful (map :id successful)
             :failed (map (fn [{:keys [id status error]}]
                            {:id id
                             :reason (case status
                                       "unauthorized" :unauthorized
                                       :unknown)
                             :message error})
                          failed)})

          (nil? response)
          {:successful []
           :failed (map (fn [id]
                          {:id id
                           :reason :network-timeout
                           :message "Network timeout"})
                        deck-ids)}

          :else
          {:successful []
           :failed (map (fn [id]
                          {:id id
                           :reason :http-error
                           :message (str "HTTP " (:status response))})
                        deck-ids)}))
      (catch js/Error e
        {:successful []
         :failed (map (fn [id]
                        {:id id
                         :reason :client-error
                         :message (str "Error: " (.-message e))})
                      deck-ids)}))))

(defn- format-deletion-feedback
  "Formats deletion results into user feedback messages.
   success-count: Number of successfully deleted decks
   failed-count: Number of failed deletion attempts"
  [success-count failed-count]
  (cond
    (zero? failed-count)
    {:message (tr [:deck-builder_deleted-decks-success] {:cnt success-count})
     :type "success"}

    (zero? success-count)
    {:message (tr [:deck-builder_deletion-success-and-or-failure]
                  {:success success-count :failed failed-count})
     :type "error"}

    :else
    {:message (tr [:deck-builder_deletion-success-and-or-failure]
                  {:success success-count :failed failed-count})
     :type "warning"}))

(defn- update-ui-after-deletion
  "Updates UI state after deletion completion.
   successful-ids: Set of successfully deleted deck IDs"
  [s successful-ids]
  ;; Remove successfully deleted decks from app state
  ;; Convert IDs to strings for consistent comparison (handles ObjectId vs string differences)
  (when (seq successful-ids)
    (let [success-id-strings (set (map str successful-ids))]
      (load-decks (remove #(contains? success-id-strings (str (:_id %))) (:decks @app-state)))))

  ;; Clear beforeunload handler and update component state
  (set! (.-onbeforeunload js/window) nil)
  (swap! s assoc
         :deleting false
         :cleanup-mode false
         :selected-decks #{}
         :deletion-ids #{}
         :deck nil))

(defn delete-selected-decks!
  "Deletes all selected decks with error handling and user feedback.
   Updates component state and shows appropriate toast messages."
  [s]
  (authenticated
   (fn [_]
      ;; Atomically set deletion state and capture selected deck IDs
     (let [deletion-state (swap! s (fn [current-state]
                                     (let [selected-deck-ids (get current-state :selected-decks #{})]
                                       (if (pos? (count selected-deck-ids))
                                         (assoc current-state
                                                :deleting true
                                                :deletion-ids selected-deck-ids)
                                         current-state))))
           selected-deck-ids (get deletion-state :deletion-ids #{})]
       (when (seq selected-deck-ids)
          ;; Set beforeunload handler to prevent navigation during deletion
         (set! (.-onbeforeunload js/window)
               #(clj->js (tr [:deck-builder_deletion-in-progress "Deck deletion in progress. Leaving this page may cause issues."])))
         (go
            ;; Delete all decks in a single bulk request
           (let [bulk-result (<! (execute-bulk-deck-deletion selected-deck-ids))
                 successful-ids (:successful bulk-result)
                 failed-items (:failed bulk-result)
                 feedback (format-deletion-feedback (count successful-ids) (count failed-items))]
              ;; Process final results
             (update-ui-after-deletion s (set successful-ids))
             (non-game-toast (:message feedback) (:type feedback) nil))))))))

(defn- edit-new-deck [s deck]
  (let [old-deck (:deck @s)]
    (set-deck-on-state s (assoc deck :_id (.getTime (js/Date.))))
    (edit-deck s)
    (swap! s assoc :old-deck old-deck)))

(defn load-decks-from-json
  [json]
  (when-not (= {:message "Not authorized"} json)
    (for [deck json]
      (assoc deck
             :identity (decklist/parse-identity (:identity deck))
             :cards (:cards deck)
             :parsed? false))))

(defn save-deck [s]
  (authenticated
    (fn [_]
      (end-edit s)
      (let [deck (assoc (:deck @s) :date (.toJSON (js/Date.)))
            new? (:new deck)
            deck (dissoc deck :stats :new)
            data (cond-> (decklist/deck-for-db deck) new? (dissoc :_id))]
        (go (let [response (<! (if new?
                                 (POST "/data/decks" data :json)
                                 (PUT "/data/decks" data :json)))
                  new-id (get-in response [:json :_id])
                  new-deck (if new? (assoc deck :_id new-id) deck)
                  json (:json (<! (GET "/data/decks")))
                  all-decks (load-decks-from-json json)]
              (when (= 200 (:status response))
                (set-deck-on-state s new-deck)
                (load-decks all-decks))))))))

(defn clear-deck-stats [s]
  (authenticated
    (fn [_]
      (let [deck (dissoc (:deck @s) :stats)
            decks (remove #(= (:_id deck) (:_id %)) (:decks @app-state))]
        (go (<! (DELETE (str "/profile/stats/deck/" (:_id deck))))
            (swap! app-state assoc :decks (conj decks deck))
            (set-deck-on-state s deck))))))

(defn toggle-default-deck
  [deck]
  (authenticated
    (fn [_]
      (let [side (keyword (get-in deck [:identity :side]))
            fmt (keyword (:format deck))]
        (if (views-utils/default-deck? (:options @app-state) deck)
          (swap! app-state update-in [:options :default-decks side] dissoc fmt)
          (swap! app-state assoc-in [:options :default-decks side fmt] (:_id deck)))
        (go (<! (PUT "/profile" (:options @app-state) :json)))))))

(defn- update-decklist-cards [s edit]
  (swap! s update-in [:deck :cards] decklist/update-decklist-cards (get-in @s [:deck :identity]) edit)
  (deck->str s))

(defn- lookup-matches [s]
  (let [query (get-in @s [:lookup :query])]
    (when (seq query) (decklist/match (get-in @s [:deck :identity]) query))))

(defn- handle-add [s event]
  (.preventDefault event)
  (let [{:keys [query quantity selected]} (:lookup @s)
        card (decklist/chosen-match (lookup-matches s) query selected)]
    (when card
      (if-let [deck (decklist/add-cards (:deck @s) (:title card) (str quantity))]
        (do (swap! s assoc :deck deck :lookup {:query "" :quantity 3 :selected 0})
            (deck->str s)
            (some-> (.querySelector js/document ".deckedit .lookup") .select))
        (swap! s assoc-in [:lookup :quantity] 3)))))

(defn- handle-keydown [s event]
  (let [selected (get-in @s [:lookup :selected])
        matches (lookup-matches s)]
    (case (.-keyCode event)
      38 (when (pos? selected)
           (swap! s update-in [:lookup :selected] dec))
      40 (when (< selected (dec (count matches)))
           (swap! s update-in [:lookup :selected] inc))
      (9 13) (when-not (= (get-in @s [:lookup :query]) (:title (first matches)))
               (.preventDefault event)
               (some-> (.querySelector js/document ".deckedit .qty") .select)
               (when-let [m (nth matches selected nil)]
                 (swap! s assoc-in [:lookup :query] (:title m))))
      (swap! s assoc-in [:lookup :selected] 0))))

(defn- handle-edit [s text]
  (swap! s assoc :deck-edit text)
  (swap! s update :deck decklist/apply-deck-string text))

(defn- send-import [msg]
  (ws/ws-send! [:decks/import {:input msg}])
  (reagent-modals/close-modal!))

(defn import-deck-modal []
  (r/with-let [s (r/atom "")]
    [view/import-deck-modal
     {:on (fn [element]
            (case element
              :import-input {:value @s
                             :on-key-press #(when (= 13 (.. % -charCode))
                                              (send-import @s))
                             :on-change #(reset! s (-> % .-target .-value))}
              :import-submit (if (seq @s) {:on-click #(send-import @s)} {:disabled true :class "disabled"})
              :modal-cancel {:on-click #(reagent-modals/close-modal!)}))}]))

(defn- reset-deck-filters [s]
  (swap! s merge decklist/default-filters))

(defn- deck-builder-ctx
  [s scroll-top]
  (let [deckname-ref #(swap! db-dom assoc :deckname %)
        collection-ref #(when % (set-scroll-top % @scroll-top))
        close-modal {:on-click #(reagent-modals/close-modal!)}]
    {:on
     (fn [element & [arg arg2]]
       (case element
         :new-deck {:on-click #(do (reset-deck-filters s)
                                   (edit-new-deck s (decklist/new-deck arg)))}
         :import-open {:on-click #(reagent-modals/modal! [import-deck-modal]
                                                         {:shown (fn [] (.focus (.getElementById js/document "nrdb-input")))})}
         :filter {:on-change #(do (swap! s assoc arg (.. % -target -value))
                                  (reset! scroll-top 0)
                                  (when (= :side-filter arg)
                                    (swap! s assoc :faction-filter decklist/all-factions-filter)))}
         :reset-filters {:on-click #(reset-deck-filters s)}
         :cleanup-start {:on-click #(swap! s assoc :cleanup-mode true :selected-decks #{} :deck nil)}
         :deck-collection {:ref collection-ref
                           :on-scroll #(reset! scroll-top (.. % -target -scrollTop))}
         :deck-select {:on-click #(do (end-delete s) (set-deck-on-state s arg))}
         :cleanup-toggle {:on-click #(swap! s update :selected-decks
                                            (if (contains? (:selected-decks @s) (:_id arg)) disj conj)
                                            (:_id arg))}
         :cleanup-select-all {:on-click #(swap! s assoc :selected-decks (into #{} (map :_id arg)))}
         :cleanup-unselect-all {:on-click #(swap! s assoc :selected-decks #{})}
         :cleanup-delete-open {:on-click #(reagent-modals/modal!
                                            [view/delete-confirm-modal
                                             {:on (fn [element]
                                                    (case element
                                                      :cleanup-confirm {:on-click (fn []
                                                                                    (delete-selected-decks! s)
                                                                                    (reagent-modals/close-modal!))}
                                                      :modal-cancel close-modal))}
                                             arg])}
         :cleanup-cancel {:on-click #(do (set! (.-onbeforeunload js/window) nil)
                                         (swap! s assoc :cleanup-mode false :selected-decks #{}))}
         :zoom {:on-mouse-enter #(swap! s assoc :zoom arg)
                :on-mouse-leave #(swap! s assoc :zoom false)}
         :edit {:on-click #(edit-deck s)}
         :delete {:on-click #(delete-deck s)}
         :copy {:on-click #(do (reset-deck-filters s)
                               (edit-new-deck s (decklist/copy-deck (:deck @s))))}
         :clear-stats {:on-click #(clear-deck-stats s)}
         :toggle-default {:on-click #(toggle-default-deck arg)}
         :save {:on-click #(save-deck s)}
         :cancel-edit {:on-click #(cancel-edit s)}
         :confirm-delete {:on-click #(handle-delete s)}
         :cancel-delete {:on-click #(end-delete s)}
         :show-mu-cost {:on-change #(swap! s assoc :show-mu-cost (.. % -target -checked))}
         :show-credit-cost {:on-change #(swap! s assoc :show-credit-cost (.. % -target -checked))}
         :line-qty {:on-click #(update-decklist-cards s {:qty arg2 :card arg})}
         :deck-name {:ref deckname-ref
                     :on-change #(swap! s assoc-in [:deck :name] (.. % -target -value))}
         :format {:on-change #(swap! s update :deck decklist/change-format (.. % -target -value))}
         :identity {:on-change #(let [side (get-in @s [:deck :identity :side])]
                                  (swap! s assoc-in [:deck :identity]
                                         (decklist/lookup side {:id (.. % -target -value)})))}
         :deck-edit {:on-change #(handle-edit s (.. % -target -value))}
         :notes {:on-change #(swap! s assoc-in [:deck :notes] (.. % -target -value))}
         :lookup-form {:on-submit #(handle-add s %)}
         :lookup-query {:on-change #(swap! s assoc-in [:lookup :query] (.. % -target -value))
                        :on-key-down #(handle-keydown s %)}
         :lookup-qty {:on-change #(swap! s assoc-in [:lookup :quantity] (.. % -target -value))}
         :lookup-pick {:on-click (fn [_]
                                   (some-> (.querySelector js/document ".deckedit .qty") .select)
                                   (swap! s update :lookup assoc :query arg2 :selected arg)
                                   nil)}
         :viewport nil))}))

(defn deck-builder
  "Make the deckbuilder view"
  []
  (r/with-let [s (r/atom (merge decklist/default-filters
                                {:edit false
                                 :old-deck nil
                                 :deck nil
                                 :show-credit-cost false
                                 :show-mu-cost false
                                 :cleanup-mode false
                                 :selected-decks #{}
                                 :deleting false
                                 :lookup {:query "" :quantity 3 :selected 0}}))
               scroll-top (atom 0)
               ctx (deck-builder-ctx s scroll-top)]
    [view/deck-builder ctx (merge @s (select-keys @app-state [:user :decks :decks-loaded :options]))]))

(go (let [cards (<! cards-channel)
          json (:json (<! (GET "/data/decks")))
          decks (load-decks-from-json json)]
      (load-decks decks)
      (>! cards-channel cards)))

(defmethod ws/event-msg-handler :decks/import-failure [{data :?data}]
  (non-game-toast data "error" nil))

(defmethod ws/event-msg-handler :decks/import-success [{data :?data}]
  (non-game-toast data "success" nil)
  (go (let [json (:json (<! (GET "/data/decks")))
            decks (load-decks-from-json json)]
        (load-decks decks))))
