(ns web.pages.next.tournament
  "The tournament manager, for tournament organizers. The round settings and the table edits are
  browser signals until declared or committed; the round and the tables are the server's."
  (:require
   [cljc.java-time.instant :as inst]
   [views.tournament :as view]
   [web.pages.next.ds :as ds :refer [act]]
   [web.tournament :as tournament]))

(def ^:private setting-keyseqs
  (for [[group settings] view/default-settings
        k (keys settings)]
    [group k]))

(defn- table-signal
  "The signal with the edited k, :excluded? or :time-extension, of a table."
  [k {:keys [gameid]}]
  (str (case k :excluded? "_tExcluded" :time-extension "_tExt") gameid))

(defn- table-signals
  "What can be edited of tables, as the server has it."
  [tables]
  (into {} (mapcat (fn [{:keys [excluded? time-extension] :as table}]
                     {(table-signal :excluded? table) (boolean excluded?)
                      (table-signal :time-extension table) (or time-extension 0)}))
        tables))

(defn- countdown
  "The time left until round-end, counting down in the browser."
  [round-end]
  (let [[minutes :as remaining] (view/time-until round-end)]
    [:span {:style (when (<= minutes 0) {:color "red"})
            :data-on-interval (str "@countdown(" (inst/to-epoch-milli round-end) ")")}
     (view/countdown-text remaining)]))

(defn- ctx [{:keys [active-round tables]}]
  {:countdown countdown
   :on (fn [element & [arg]]
         (case element
           :setting {:data-bind (apply ds/signal :t arg)}
           :declare (when-not active-round
                      {:data-on:click (act :declare
                                           {:settings (reduce (fn [m keyseq] (assoc-in m keyseq (ds/js (str "$" (apply ds/signal :t keyseq)))))
                                                              {} setting-keyseqs)})})
           :conclude (when active-round
                       {:data-on:click (str "confirm('Are you sure you want to conclude the round? This CANNOT be undone') && "
                                            (act :conclude))})
           :refresh {:data-on:click (act :refresh)}
           :commit {:data-on:click (act :commit
                                        {:tables (vec (for [table tables]
                                                        (into (select-keys table [:gameid])
                                                              (for [k [:excluded? :time-extension]]
                                                                [k (ds/js (str "$" (table-signal k table)))]))))})}
           :excluded {:data-bind (table-signal :excluded? (nth tables arg))}
           :time-extension {:data-bind (table-signal :time-extension (nth tables arg))}
           :announce-input {:data-bind "_tAnnounce"}
           :announce {:data-class:disabled "!$_tAnnounce.trim()"
                      :data-on:click (ds/submit-text "_tAnnounce" (fn [text] (act :announce {:msg text})))}
           (ds/unhandled :tournament element)))})

(defonce ^{:private true
           :doc "By username, the settings of the last round that they declared."}
  last-settings (atom {}))

(defn page [{user :user}]
  (let [{:keys [competitive-lobbies tournament-state]} (tournament/tables)
        tables (view/split-players competitive-lobbies)
        settings (get @last-settings (:username user) view/default-settings)
        state {:user user
               :active-round tournament-state
               :tables tables
               :committed tables
               :settings settings}]
    [:<>
     [:div {:data-signals (into {} (for [keyseq setting-keyseqs]
                                     [(apply ds/signal :t keyseq) (get-in settings keyseq)]))}]
     ;; A table that comes later gets its own. The edits of the others stay.
     [:div {:data-signals__ifmissing (table-signals tables)}]
     (view/tournament-page (ctx state) state)]))

(defn act-handler
  [{{:keys [username] :as user} :user :as request}]
  (let [{:keys [action settings tables msg]} (ds/data request)
        as-saved (fn [text]
                   {:signals (table-signals (:competitive-lobbies (tournament/tables)))
                    :toast ["info" text]})
        effect (when (:tournament-organizer user)
                 (case action
                   :declare (do (swap! last-settings assoc username settings)
                                (if-let [{:keys [error]} (tournament/declare-round! username settings)]
                                  {:toast ["error" error]}
                                  {:toast ["info" "Round declared"]}))
                   :conclude (do (tournament/conclude-round!)
                                 {:toast ["info" "Round concluded"]})
                   :commit (do (tournament/update-tables! tables)
                               (as-saved "Changes locked in"))
                   :announce (do (tournament/announce! msg)
                                 {:toast ["info" "Announced"]})
                   :refresh (as-saved "tables refreshed!")
                   nil))]
    (ds/respond request {:page (page request)} effect)))
