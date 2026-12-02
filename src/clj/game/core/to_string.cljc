(ns game.core.to-string
  (:require
   [clojure.string :as str]
   [game.core.card :refer [#?(:clj card-index)
                           #?(:clj get-card)
                           condition-counter? corp? get-title #?(:clj ice?) identity? in-current?
                           in-discard? in-hand? in-play-area? in-scored?
                           installed?
                           protecting-a-central?
                           protecting-a-remote?
                           rezzed?]]
   [game.core.servers :refer [#?(:clj auxiliary->name)
                              is-auxiliary? is-central-installed? zone->name]]))

#?(:clj (defn card-str
          "Gets a string description of an installed card, reflecting whether it is rezzed,
  in/protecting a server, facedown, or hosted."
          ([state card] (card-str state card nil))
          ([state {:keys [zone host facedown] :as card} {:keys [visible maybe-visible]}]
           (str (if (corp? card)
                  (let [installed-ice (and (ice? card) (installed? card))]
                    ;; Corp card messages
                    (str (cond
                           (or (rezzed? card) (:seen card) visible (identity? card)) (get-title card)
                           maybe-visible (str "facedown " (get-title card))
                           :else (if installed-ice "ice" "a card"))
                         ;; Hosted cards do not need "in server 1" messages, host has them
                         (when-not (or host (identity? card))
                           (str (cond
                                  installed-ice " protecting "
                                  (is-central-installed? zone) " in the root of "
                                  :else " in ")
                                (zone->name (or (second zone) zone)) ;; handles [:hand] as well as [:servers :hq]
                                (when installed-ice
                                  (str " at position " (card-index state card)))))))
                  ;; Runner card messages
                  (str (if (or facedown visible)
                         "a facedown card"
                         (get-title card))
                    (when (= :scored (first zone))
                      (str " the Runner's " (auxiliary->name zone)))))
                (when host (str " hosted on " (card-str state (get-card state host))))))))

(defn remote-num
  "Converts a remote zone to a string"
  [zone]
  (let [kw (if (keyword? zone) zone (last zone))
        s (str kw)]
    (when (str/starts-with? s ":remote")
      (subs s 7))))

(defn card-str-edn
  "Gets a string description of an installed card, reflecting whether it is rezzed,
  in/protecting a server, facedown, or hosted."
  [{:keys [zone facedown host visible maybe-visible] :as card}]
  (if (corp? card)
    ;; Corp card messages
    (let [location (cond
                     (identity? card) :identity
                     host :host
                     (or (protecting-a-central? card)
                       (protecting-a-remote? card)) :ice
                     (is-central-installed? zone) :central-installed
                     (is-auxiliary? zone) :auxiliary
                     (#{:hand :deck :discard} (first zone)) :central
                     (remote-num (or (second zone) zone)) :remote
                     :else :other)
          visibility (cond
                       (#{:auxiliary :identity} location) :known
                       (or (rezzed? card) (:seen card) visible) :seen
                       maybe-visible :known
                       :else :unknown)
          title (get-title card)
          zone' (if host
                  (let [h (first (remove #(= [:onhost] (or (second (:zone %)) (:zone %))) (iterate :host card)))]
                    (or (second (:zone h)) (:zone h)))
                  (or (second zone) zone))
          server-name (when-not (= :identity location)
                        (when-let [zone-str (zone->name zone')]
                          (str/lower-case zone-str)))
          server-name (if (= "r&d" server-name) "rd" server-name)
          server-n (remote-num zone')
          position (:index card)]
      (case #{location visibility}
        #{:identity :known} {:card/str :card-str-identity
                             :title title}
        #{:auxiliary :known}
        (case (first zone')
          :scored {:card/str :card-str-corp-scored
                   :title title}
          :rfg {:card/str :card-str-corp-rfg
                :title title}
          :play-area {:card/str :card-str-corp-play-area
                      :title title}
          :destroyed {:card/str :card-str-corp-destroyed
                      :title title})
        #{:host :seen} {:card/str :card-str-corp-hosted-seen
                        :title title
                        :server server-name
                        :server-n server-n}
        #{:host :known} {:card/str :card-str-corp-hosted-known
                         :title title
                         :server server-name
                         :server-n server-n}
        #{:host :unknown} (if (or server-n (#{"archives" "hq" "rd"} server-name))
                            {:card/str :card-str-corp-hosted-unknown
                             :server server-name
                             :server-n server-n}
                            {:card/str :card-str-corp-hosted-unknown-no-server})
        ;; "NGO Front in Server 5"
        #{:remote :seen} {:card/str :card-str-corp-installed-remote-seen
                          :title title
                          :server-n server-n}
        ;; "facedown Obokata Protocol in Server 2"
        #{:remote :known} {:card/str :card-str-corp-installed-remote-known
                           :title title
                           :server-n server-n}
        ;; "a card in Server 1"
        #{:remote :unknown} {:card/str :card-str-corp-installed-remote-unknown
                             :server-n server-n}
        ;; "Hedge Fund in HQ"
        #{:central :seen} {:card/str :card-str-corp-central-seen
                           :title title
                           :server server-name}
        ;; "facedown Hedge Fund in Archives"
        #{:central :known} {:card/str :card-str-corp-central-known
                            :title title
                            :server server-name}
        ;; "a card in Archives"
        #{:central :unknown} {:card/str :card-str-corp-central-unknown
                              :server server-name}
        ;; "Prisec in root of HQ"
        #{:central-installed :seen} {:card/str :card-str-corp-installed-central-seen
                                     :title title
                                     :server server-name}
        ;; "facedown Ryon Knight in root of R&D"
        #{:central-installed :known} {:card/str :card-str-corp-installed-central-known
                                      :title title
                                      :server server-name}
        ;; "a card in root of Archives"
        #{:central-installed :unknown} {:card/str :card-str-corp-installed-central-unknown
                                        :server server-name}
        ;; "Ice Wall protecting HQ at position 1"
        #{:ice :seen} {:card/str :card-str-corp-installed-ice-seen
                       :title title
                       :server server-name
                       :server-n server-n
                       :position position}
        #{:ice :known} {:card/str :card-str-corp-installed-ice-known
                        :title title
                        :server server-name
                        :server-n server-n
                        :position position}
        #{:ice :unknown} {:card/str :card-str-corp-installed-ice-unknown
                          :server server-name
                          :server-n server-n
                          :position position}
        (if (= :unknown visibility)
          {:card/str :card-str-corp-unknown}
          {:card/str :card-str-corp-seen
           :title title})))
    ;; Runner card messages
    (let [title (get-title card)
          installed?' (installed? card)
          discard?' (in-discard? card)
          visible (or (not facedown)
                      discard?'
                      (in-current? card)
                      (in-play-area? card)
                      (condition-counter? card))]
      (cond
        (in-scored? card) {:card/str :card-str-runner-scored
                           :title title}
        (in-hand? card) {:card/str :card-str-runner-grip}
        discard?' {:card/str :card-str-runner-discard
                   :title title}
        (and host visible) {:card/str :card-str-runner-hosted-seen
                            :title title}
        host {:card/str :card-str-runner-hosted-unknown}
        visible (if installed?'
                  {:card/str :card-str-runner-installed-seen
                   :title title}
                  {:card/str :card-str-runner-seen
                   :title title})
        :else {:card/str :card-str-runner-unknown}))))
