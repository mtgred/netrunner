(ns game.core.to-string-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [are deftest is testing]]
   [game.core.to-string :refer [card-str-edn]]
   [jinteki.i18n :as i18n]))

(defn- corp-card [zone & {:as extra}]
  (merge {:side "Corp" :type "Agenda" :title "Offworld Office" :zone zone :index 0} extra))

(defn- runner-card [zone & {:as extra}]
  (merge {:side "Runner" :type "Program" :title "Corroder" :zone zone} extra))

(defn- description
  [card]
  (let [m (card-str-edn card)]
    ;; the browser's fluent throws on a nil variable, as the jvm one does on a missing one
    (i18n/tr (:card/str m) (into {} (remove (comp nil? val)) m))))

(deftest card-str-edn-test
  (i18n/load-dictionary! "public/i18n")
  (testing "simple"
    (are [text card] (= text (description card))
      "a card in HQ"                         (corp-card [:hand])
      "a card in R&D"                        (corp-card [:deck])
      "facedown Offworld Office in Archives" (corp-card [:discard] :maybe-visible true)
      "Offworld Office in Archives"          (corp-card [:discard] :seen true)
      "a card"                               (corp-card [:set-aside])
      "Offworld Office"                      (corp-card [:set-aside] :seen true)
      "hosted card in Server 1"              (corp-card [:onhost] :host (corp-card [:servers :remote1 :content]))
      "hosted card"                          (corp-card [:onhost] :host (runner-card [:rig :resource]))
      "an installed Corroder"                (runner-card [:rig :program] :installed true)
      "a facedown card"                      (runner-card [:rig :facedown] :installed true :facedown true)
      "hosted facedown card"                 (runner-card [:onhost] :installed true :facedown true
                                                          :host (runner-card [:rig :program]))))
  (testing "every card has a description, and none is a key's default, \"unknown central (...)\""
    (let [zones [[:hand] [:deck] [:discard] [:set-aside] [:current] [:play-area] [:rfg] [:scored] [:destroyed] nil
                 [:servers :hq :content] [:servers :remote1 :content] [:servers :rd :ices]
                 [:rig :program] [:rig :facedown]]
          cards (for [f [corp-card runner-card], zone zones] (f zone))
          hosted (for [f [corp-card runner-card], host cards] (f [:onhost] :host host))]
      (doseq [base (concat cards hosted)
              flags [{} {:seen true} {:maybe-visible true} {:rezzed true} {:installed true}
                     {:installed true :facedown true}]
              :let [card (merge base flags)]]
        (is (not (str/includes? (description card) "unknown")) (pr-str card))
        (testing "and it holds the title only when its text shows it"
          (is (= (contains? (card-str-edn card) :title)
                 (str/includes? (description card) (:title card)))
              (pr-str card)))))))
