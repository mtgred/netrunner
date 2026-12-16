(ns jinteki.i18n
  (:refer-clojure :exclude [format])
  (:require
   #?(:clj [clojure.java.io :as io])
   #?(:cljs [reagent.core :as r])
   #?(:cljs [nr.appstate :refer [app-state]])
   #?(:cljs [cljs.core.async :refer [take!] :refer-macros [go]])
   #?(:cljs [nr.ajax :refer [GET]])
   [clojure.string :as str]
   [clojure.walk :as walk]
   [game.core.card :refer [card? get-title]]
   [game.core.schemas :as schemas :refer [EffectMsg MsgMap Paid Payment]]
   [game.core.to-string :refer [card-str-edn]]
   [malli.core :as m]
   [noahtheduke.fluent :as fluent]))

#?(:clj (set! *warn-on-reflection* true))

#?(:clj
   (def ^:dynamic *language*
     "The language tr uses on the JVM. Bind it with in-language."
     "en"))

#?(:clj
   (def ^:dynamic *card-language*
     "The card language tr-data uses on the JVM. Bind it with in-language."
     "en"))

#?(:clj
   (defonce localized-cards
     ;; {lang {:version cards-version :cards {title localized-fields}}}, what the SPA merges into
     ;; each card's :localized
     (atom {})))

(def language-cursor
  #?(:clj (reify clojure.lang.IDeref (deref [_] *language*))
     :cljs (r/cursor app-state [:options :language])))

#?(:clj
   (defmacro in-language
     "Runs body with tr and tr-data in user's language and card language, from their account options."
     [user & body]
     `(let [options# (:options ~user)]
        (binding [*language* (get options# :language "en")
                  *card-language* (get options# :card-language "en")]
          ~@body))))

(defonce fluent-dictionary
  #?(:clj (atom nil)
     :cljs (r/atom {})))

(defn insert-lang! [lang content]
  (swap! fluent-dictionary assoc lang {#?@(:clj [:content content])
                                       :ftl (let [lang (if (= "la-pig" lang) "en" lang)]
                                              (fluent/build lang content))}))

#?(:clj
   (defn load-dictionary!
     [dir]
     ;; List of supported language files (based on what we support in the frontend)
     (let [langs (->> ["ca" "en" "es" "fr" "it" "ja" "ko" "la-pig" "pl" "pt" "ru" "zh-simp" "zh-trad"]
                      (keep (fn [lang]
                              ;; io/resource rather than fs/file so this works from the uberjar
                              (let [content (->> ["ui.ftl" "messages.ftl"]
                                                 (keep #(io/resource (str dir "/" lang "/" %)))
                                                 (map slurp)
                                                 (str/join "\n"))]
                                ;; Skip empty placeholder files
                                (when-not (str/blank? content)
                                  [lang content])))))
           errors (volatile! [])]
       (doseq [[lang content] langs]
         (try (insert-lang! lang content)
              (catch Throwable t
                (println "Error inserting i18n data for" lang)
                (println (ex-message t))
                (vswap! errors conj lang))))
       @errors)))

#?(:clj
   (comment
     (load-dictionary! "public/i18n")))

#?(:cljs
   (go (let [lang (get-in @app-state [:options :language] "en")]
         (take! (GET (str "/data/language/" lang))
                (fn [response]
                  (when (= 200 (:status response))
                    (insert-lang! lang (:json response)))))
         (when-not (= "en" lang)
           (take! (GET "/data/language/en")
                  (fn [response]
                    (when (= 200 (:status response))
                      (insert-lang! "en" (:json response)))))))))

(defn get-content
  [lang]
  (get-in @fluent-dictionary [lang :content]))

(defn get-bundle
  [lang]
  (get-in @fluent-dictionary [lang :ftl]))

(defn get-translation
  [bundle id params]
  (when bundle
    #?(:clj (fluent/format bundle id params)
       :cljs (try (fluent/format bundle id params)
                  (catch :default ex
                    (js/console.log "get-translation id: " id ", params: " params)
                    (js/console.log ex)
                    nil)))))

(defn format
  ([lang-cursor resource] (format lang-cursor resource nil))
  ([lang-cursor resource params]
   (let [lang (or @lang-cursor "en")
         resource (if (vector? resource) resource [resource])
         [raw-id fallback] resource
         id (name raw-id)
         bundle (get-bundle lang)
         ;; cljs's get-translation returns nil for a missing id, the JVM's throws: fall back as cljs does
         target-translation #?(:clj (if fallback
                                      (try (get-translation bundle id params) (catch Exception _ nil))
                                      (get-translation bundle id params))
                               :cljs (get-translation bundle id params))]
     (cond
       target-translation {:translation target-translation :target-language true}
       fallback {:translation fallback :target-language nil}
       :else {:translation (get-translation (get-bundle "en") id params) :target-language nil}))))

;; UI functions

(defn tr-with-info
  ([resource] (tr-with-info resource nil))
  ([resource params]
   (format language-cursor resource params)))

(defn tr
  ([resource] (tr resource nil))
  ([resource params]
   (:translation (tr-with-info resource params))))

(defn- i18n-keys
  "put params into tr-element as data if needed"
  [params]
  (into {} (map (fn [[k v]] [(keyword (str "data-i18n-param-" (name k))) (if (keyword? v) (name v) (str v))])) params))

(defn- embed-content
  [translation content]
  ;; note - it's very awkward to do translations where there is an embedded element on the inside
  ;; this will allow us to do that by passing in a content map, like:
  ;; {:link [:a {:href ....}]}
  (if (or (not content) (empty? content))
    translation
    (loop [elements [translation]
           [pattern & patterns] (keys content)]
      (let [insert (get content pattern)
            reg (re-pattern (str "\\[" (name pattern) "]"))
            new-elements (mapcat #(if-not (string? %)
                                    [%] (interpose insert (str/split % reg)))
                                 elements)]
        (if-not patterns
          (into [:span] new-elements)
          (recur new-elements patterns))))))

(defn tr-element-with-embedded-content
  ([element resource content] (tr-element-with-embedded-content element resource content nil))
  ([element resource content params]
   ;; note - sometimes a nil value will be passed into a tr, or the key is computed on the frontend
   ;; and the 'else' value is nil (ie no run phase), so we need to make sure there is no black
   ;; screen in a case like this.
   (if (seq resource)
     (let [{translation :translation
            success? :target-language} (tr-with-info resource params)]
       [element
        (merge {:data-i18n-key (first resource) :data-i18n-success success?} (i18n-keys params))
        (or (embed-content translation content) "-")])
     [element {:data-i18n-failure true} "[no resource]"])))

(defn tr-element
  ([element resource] (tr-element element resource nil))
  ([element resource params] (tr-element-with-embedded-content element resource nil params)))

(defn tr-span
  ([resource] (tr-element :span resource nil))
  ([resource params] (tr-element :span resource params)))

(defn clean-input
  [s]
  (assert (seq s) "Given empty string")
  (-> (or s "")
      (str/replace " " "-")
      (str/replace "&" "-")
      (str/replace "'" "-")
      (str/replace "." "")
      (str/lower-case)))

(defn tr-fix-server-name
  [s]
  (let [cleaned (clean-input s)]
    (if-let [[_ num] (re-matches #"server-(\d+)" cleaned)]
      {:msg "server-num" :num num}
      {:msg cleaned})))

(defn tr-type [s] (tr [:card-type_name s] {:type (clean-input s)}))
(defn tr-side [s] (tr [:side_name s] {:side (clean-input s)}))
(defn tr-faction [s] (tr [:faction_name s] {:faction (clean-input s)}))
(defn tr-format [s] (tr [:format_name s] {:format (clean-input s)}))
(defn tr-sort-order [s] (tr [:sort_order_name s] {:sort (clean-input s)}))
(defn tr-room-type [s] (tr [:lobby_type s] {:type (clean-input s)}))
(defn tr-pronouns [s] (tr [:pronouns s] {:pronoun (clean-input s)}))
(defn tr-set [s]
  (let [s (if (#{"0" "1" "2" "3" "4" "5" "6" "7" "8" "9"} (str (first s)))
            (str "a" s)
            s)]
    (tr [:set_name s] {:name (clean-input s)})))
(defn tr-game-prompt [s] (tr [:game_prompt s] (tr-fix-server-name s)))

(defn tr-data [k data]
  (or (get-in data [:localized k])
      #?(:clj (get-in @localized-cards [*card-language* :cards (:title data) k]))
      (k data)))

;; game log messages

(defn join-with-and
  [ms]
  (str/join (tr :join-with-and) ms))

(defn get-card-title
  [m]
  (if (:cid m) (get-title m) m))

(defn join-list
  [ms]
  (->> ms
       (mapv get-card-title)
       (str/join (tr :join-list))))

(defonce server-names (atom {}))
(reset! server-names {})

(defn format-server-name
  [server-name]
  (let [lang @language-cursor]
    (or (get-in @server-names [lang server-name])
        (let [s (name server-name)
              sn (case s
                   ("HQ" "hq") "hq"
                   ("R&D" "rd") "rd"
                   ("Archives" "archives") "archives"
                   #_:else
                   (cond
                     (str/starts-with? s "Server") (subs s 7)
                     (str/starts-with? s "remote") (str (parse-long (subs s 6)))))
              tr (tr :server-name {:server sn})]
          (-> (swap! server-names assoc-in [lang server-name] tr)
              (get-in [lang server-name]))))))

(defn format-card-str
  [card]
  (let [m (if (:card/str card) card (card-str-edn card))]
    (tr (:card/str m) m)))

(defonce damage-names (atom {}))
(reset! damage-names {})

(defn format-damage-name
  [damage]
  (let [lang @language-cursor]
    (or (get-in @damage-names [lang damage])
        (let [d (name damage)
              dn (case d
                   ("meat") "meat"
                   ("net") "net"
                   ("brain" "core") "core")
              tr (tr :damage-name {:damage dn})]
          (-> (swap! damage-names assoc-in [lang damage] tr)
              (get-in [lang damage]))))))

(declare format-msg-args)

(defn format-payment-msg
  [m]
  (tr (:payment/type m) (format-msg-args m)))

(defn build-pay-msg
  [ms]
  (when-let [ms (seq ms)]
    (->> ms
         (mapv format-payment-msg)
         (join-with-and))))

(defn format-msg-args
  [m]
  (let [new-m (reduce-kv
               (fn [m k v]
                 (assoc! m (name k)
                         (cond
                           (#{:msg/payments
                              :effect/card-str :effect/card-strs
                              :msg/card-str :msg/card-strs} k) nil
                           (#{:effect/server :msg/server} k) (format-server-name v)
                           (#{:effect/title :msg/title} k) (get-card-title v)
                           (#{:msg/damage :effect/damage} k) (format-damage-name v)
                           (sequential? v) (join-list v)
                           :else v)))
               (transient {}) m)
        card-str (or (:effect/card-str m)
                     (:msg/card-str m))
        card-str2 (or (:effect/card-str2 m)
                      (:msg/card-str2 m))
        card-strs (or (:effect/card-strs m)
                      (:msg/card-strs m))]
    (cond-> new-m
      (:msg/payments m) (assoc! "payment" (build-pay-msg (:msg/payments m)))
      card-str (assoc! "card-str" (format-card-str card-str))
      card-str2 (assoc! "card-str2" (format-card-str card-str2))
      card-strs (assoc! "card-strs" (->> card-strs
                                         (mapv format-card-str)
                                         (str/join (tr :join-list))))
      true (persistent!))))

(defn format-effect-msgs
  [{effect-type :effect/type :as m}]
  (tr effect-type (format-msg-args m)))

(defn build-ability-msg
  [ms]
  (when-let [ms (seq ms)]
    (->> ms
         (mapv format-effect-msgs)
         (join-with-and))))

(defn prep-build-msg
  "Exists to ease generative testing"
  [m]
  (let [m (if (:msg/effect-msgs m)
            (assoc m :do-ability (build-ability-msg (:msg/effect-msgs m)))
            m)]
    (format-msg-args m)))

(defn- select-pronoun
  "Selects an appropriate plurular pronoun
  'their' is neuter, so it's appropriate to everyone as a fallback"
  [user]
  (let [key (get-in user [:options :pronouns])]
    (case key
      "they" "their"
      "she" "her"
      "sheit" "its"
      "shethey" "their"
      "he" "his"
      "heit" "its"
      "hethey" "their"
      "heshe" "their"
      "heshe2" "her"
      "it" "its"
      "faefaer" "faer"
      "ne" "nir"
      "ve" "vis"
      "ey" "eir"
      "zehir" "hir"
      "zezir" "zir"
      "xe" "xyr"
      "xi" "xir"
      "their")))

(defn select-pronouns
  [state side]
  (let [corp-pronoun (select-pronoun (get-in @state [:corp :user]))
        runner-pronoun (select-pronoun (get-in @state [:runner :user]))]
    (into {}
          (remove #(= "their" (val %)))
          {:msg/their (cond
                        (= side :corp) corp-pronoun
                        (= side :runner) runner-pronoun
                        :else "their")
           :msg/corp-pronoun corp-pronoun
           :msg/runner-pronoun runner-pronoun})))

(defn insert-pronouns
  [text {:msg/keys [their corp-pronoun runner-pronoun]}]
  (when text
    (-> text
        (str/replace #"(\[pronoun\])|(\[their\])" (or their "their"))
        (str/replace #"\[corp-pronoun\]" (or corp-pronoun "their"))
        (str/replace #"\[runner-pronoun\]" (or runner-pronoun "their")))))

(defn build-msg
  [{msg-type :msg/type :as m}]
  (insert-pronouns (tr msg-type (prep-build-msg m)) m))

;; definitions

(defn process-effect-msgs
  [effect-msgs]
  (let [fs (cond (sequential? effect-msgs) (vec effect-msgs)
                 (map? effect-msgs) [effect-msgs])]
    (not-empty (mapv #(schemas/assert % EffectMsg) fs))))

(defn payment->msg
  [{:paid/keys [type value targets side] :as payment}]
  (schemas/assert payment Paid)
  (case type
    :credit
    (if-let [picks (seq (filter #(contains? % :pick-counters/type) targets))]
       (vec (for [pick picks]
              (case (:pick-counters/type pick)
                :card {:payment/type "payment-hosted-credit"
                       :payment/value (:value pick)
                       :payment/title (:title pick)}
                :bad-publicity {:payment/type "payment-bad-publicity"
                                :payment/value (:value pick)}
                :credit-pool {:payment/type "payment-credit-pool"
                              :payment/value (:value pick)})))
      [{:payment/type "payment-credit"
        :payment/value value}])
    :x-credits
    [{:payment/type "payment-x-credit"
      :payment/value (:paid/x-value payment)}]
    :trash-from-hand
    [{:payment/type (if (= :corp side)
                      "payment-trash-from-hq"
                      "payment-trash-from-grip")
      :payment/value (count targets)
      :payment/titles (when-let [t (not-empty targets)] (mapv get-title t))}]
    #_ :else
    [{:payment/type (str "payment-" (name type))
      :payment/value value
      :payment/count value
      :payment/title (get-title (first targets))
      :payment/titles (when-let [t (not-empty targets)] (mapv get-title t))}]))

(defn process-payments
  [payments]
  (when-let [ps (seq payments)]
    (into [] (mapcat payment->msg) ps)))

(defn ->effect-msg
  [{:msg/keys [effect-msgs payments] :as base-msg}]
  (let [effect-msgs (process-effect-msgs effect-msgs)
        payments (process-payments payments)
        args (dissoc base-msg :msg/effect-msgs :msg/payments)]
    (cond-> {:msg/effect-msgs effect-msgs}
      payments (assoc :msg/payments payments)
      (not-empty args) (merge args))))

(defn replace-cards
  [m]
  (let [card-str-k? #{:msg/card-str :msg/card-str2 :msg/card-strs
                      :effect/card-str :effect/card-str2 :effect/card-strs}
        card-map? #(and (map? %) (card? %))
        try-card-str-edn #(if (card-map? %) (card-str-edn %) %)]
    (walk/prewalk
     (fn [x]
       (cond
         (and (map-entry? x)
              (card-str-k? (key x)))
         (let [v (val x)]
           [(key x) (if (sequential? v)
                      (mapv try-card-str-edn v)
                      (try-card-str-edn v))])

         (card-map? x)
         (get-card-title x)

         :else
         x))
     m)))

(defn msg-map->effect-msg [m]
  (when m
    (if (keyword? m)
      {:effect/type m}
      (schemas/assert m EffectMsg))))

(def UseCard
  (m/schema
   [:multi {:dispatch :msg/type}
    [:msg_pay-use-card [:map
                        [:msg/type [:= :msg_pay-use-card]]
                        [:msg/effect-msgs [:sequential {:gen/min 1 :gen/max 5} EffectMsg]]
                        [:msg/payments [:sequential Payment]]
                        [:msg/title [:or schemas/title schemas/Card]]]]
    [:msg_use-card [:map
                    [:msg/type [:= :msg_use-card]]
                    [:msg/effect-msgs [:sequential {:gen/min 1 :gen/max 5} EffectMsg]]
                    [:msg/payments {:optional true} [:maybe [:sequential {:max 0} Payment]]]
                    [:msg/title [:or schemas/title schemas/Card]]]]]))

(defn ->use-card-msg
  ([card effect-msgs] (->use-card-msg card effect-msgs nil nil))
  ([card effect-msgs payments] (->use-card-msg card effect-msgs payments nil))
  ([card effect-msgs payments args]
   (let [effect-msgs (flatten effect-msgs)]
     (cond-> (->effect-msg {:msg/type (if (seq payments) :msg_pay-use-card :msg_use-card)
                            :msg/effect-msgs (vec (keep msg-map->effect-msg effect-msgs))
                            :msg/payments payments
                            :msg/title (get-title card)})
       (map? args) (merge args)
       true (schemas/assert UseCard)))))

#?(:clj
   (defmacro simple-msg
     "wraps `game.macros/effect`, calls `->use-card-msg` with each opts as effect-msg map.

     can also be given a keyword, which is wrapped as `{:effect/type opt}`."
     [opt & opts]
     `(game.macros/effect
       (->use-card-msg ~'card [~opt ~@opts]))))

#?(:clj
   (defmacro msg-with-cost
     "wraps `game.macros/effect`, calls `->use-card-msg` with each opts as effect-msg map.

     can also be given a keyword, which is wrapped as `{:effect/type opt}`."
     [opt & opts]
     `(game.macros/effect
       (->use-card-msg ~'card [~opt ~@opts] (vals (:cost-paid ~'eid))))))

(defn ->msg-map
  ([m] (->msg-map m nil))
  ([m args]
   (when m
     (-> (if (keyword? m)
           {:msg/type m}
           m)
         (merge args)
         (schemas/assert MsgMap)))))

(defn msg-type?
  [m msg-type]
  (and (map? m) (= msg-type (:msg/type m))))
