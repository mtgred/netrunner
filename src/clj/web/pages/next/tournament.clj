(ns web.pages.next.tournament
  "The tournament manager, for tournament organizers. The round settings and the table edits are
  browser signals until declared or committed; the round and the tables are the server's."
  (:require
   [cheshire.core :as json]
   [cljc.java-time.instant :as inst]
   [clojure.string :as str]
   [starfederation.datastar.clojure.api :as d*]
   [views.tournament :as view]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]
   [web.tournament :as tournament]))

(defn- camel [k] (str/join (map str/capitalize (str/split (name k) #"-"))))

(defn- setting-signal [keyseq] (str "_t" (str/join (map camel keyseq))))

(def ^:private setting-keyseqs
  (for [[group settings] view/default-settings
        k (keys settings)]
    [group k]))

(defn- act [data] (ds/post "/next/tournament/act" data))

(defn- countdown
  "Counts down in the browser, like the SPA's countdown."
  [round-end]
  (let [[minutes :as remaining] (view/time-until round-end)]
    [:span {:style (when (<= minutes 0) {:color "red"})
            :data-init (str "(end => { const id = setInterval(() => { if (!el.isConnected) return clearInterval(id);"
                            " const s = Math.trunc((end - Date.now()) / 1000), m = Math.trunc(s / 60);"
                            " el.textContent = m + ' minutes and ' + Math.abs(s % 60) + ' seconds remaining until the round ends';"
                            " el.style.color = m <= 0 ? 'red' : '' }, 1000) })(" (inst/to-epoch-milli round-end) ")")}
     (view/countdown-text remaining)]))

(defn- ctx [{:keys [active-round tables]}]
  {:countdown countdown
   :on (fn [element & [arg]]
         (case element
           :setting {:data-bind (setting-signal arg)}
           :declare (when-not active-round
                      {:data-on:click (act {:action :declare
                                            :settings (reduce (fn [m keyseq] (assoc-in m keyseq (ds/js (str "$" (setting-signal keyseq)))))
                                                              {} setting-keyseqs)})})
           :conclude (when active-round
                       {:data-on:click (str "confirm('Are you sure you want to conclude the round? This CANNOT be undone') && "
                                            (act {:action :conclude}))})
           :refresh {:data-on:click (act {:action :refresh})}
           :commit {:data-on:click (act {:action :commit
                                         :tables (vec (map-indexed (fn [i {:keys [gameid]}]
                                                                     {:gameid gameid
                                                                      :excluded? (ds/js (str "$_tExcluded" i))
                                                                      :time-extension (ds/js (str "$_tExt" i))})
                                                                   tables))})}
           :excluded {:data-bind (str "_tExcluded" arg)}
           :time-extension {:data-bind (str "_tExt" arg)}
           :announce-input {:data-bind "_tAnnounce"}
           :announce {:data-class:disabled "!$_tAnnounce.trim()"
                      :data-on:click (str "$_tAnnounce.trim() && (" (act {:action :announce :msg (ds/js "$_tAnnounce")}) ", $_tAnnounce = '')")}))})

(defn- page [user]
  (let [{:keys [competitive-lobbies tournament-state]} (tournament/tables)
        tables (view/split-players competitive-lobbies)
        state {:user user
               :active-round tournament-state
               :tables tables
               :committed tables
               :settings view/default-settings}]
    [:div#tournament-page {:style {:display "contents"}
                           :data-signals (json/generate-string
                                           (assoc (into {} (for [keyseq setting-keyseqs]
                                                             [(setting-signal keyseq) (get-in view/default-settings keyseq)]))
                                                  "_tAnnounce" ""))}
     [:div {:data-signals (json/generate-string
                            (into {} (mapcat (fn [i {:keys [excluded? time-extension]}]
                                               [[(str "_tExcluded" i) (boolean excluded?)]
                                                [(str "_tExt" i) (or time-extension 0)]])
                                             (range) tables)))}]
     (view/tournament-page (ctx state) state)]))

(defn content [{user :user}]
  (page user))

(defn act-handler
  [{{:keys [username] :as user} :user :as request}]
  (let [{:keys [action settings tables msg]} (ds/data request)
        toast (when (:tournament-organizer user)
                (case action
                  :declare (if-let [{:keys [error]} (tournament/declare-round! username settings)]
                             ["error" error]
                             ["info" "Round declared"])
                  :conclude (do (tournament/conclude-round!) ["info" "Round concluded"])
                  :commit (do (tournament/update-tables! tables) ["info" "Changes locked in"])
                  :announce (do (tournament/announce! msg) ["info" "Announced"])
                  :refresh ["info" "tables refreshed!"]
                  nil))]
    (layout/sse-once
      request
      (fn [sse]
        (d*/patch-elements! sse (layout/html (page user)))
        (when toast
          (d*/patch-elements! sse (layout/html (apply layout/toast toast))
                              {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))))))
