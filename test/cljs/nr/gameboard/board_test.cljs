(ns nr.gameboard.board-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [game.core.card :refer [get-agenda-points get-title]]
   [goog.object :as o]
   [jinteki.cards :refer [all-cards]]
   [jinteki.i18n :refer [load-dictionary!]]
   [jinteki.test-utils :refer [load-all-cards]]
   [nr.gameboard.board :as nr.board]
   [react-testing-library-cljs.reagent.render :as render]
   [react-testing-library-cljs.screen :as screen]
   [react-testing-library-cljs.within :as within]
   [reagent.core :as r]))

(use-fixtures :once
  (fn [f]
    (load-dictionary! "public/i18n")
    (load-all-cards)
    (f)))

(defn get-data-attrs [element k]
  (.-dataset (.querySelector element k)))

(deftest scored-view-test
  (let [merger (get @all-cards "Merger")
        gfi (get @all-cards "Global Food Initiative")
        scored (r/atom [])
        agenda-points (r/atom 0)
        agenda-point-req (r/atom 7)]
    (testing "1 agenda in my side"
      (swap! scored conj merger)
      (swap! agenda-points + (get-agenda-points merger))
      (render/render! [nr.board/scored-view scored agenda-points agenda-point-req true])
      (let [score-area (screen/get-by-test-id "score-area")
            score-label (first (.getElementsByClassName score-area "header darkbg"))
            stat-controls (first (.getElementsByClassName score-area "stat-controls"))]
        (is (= 1 (count (within/get-all-by-role score-area "img"
                          {:name (fn [c _e] (#{(get-title merger)} c))}))))
        (is (within/get-by-text score-label "Scored Area"))
        (is (within/get-by-text score-label "(1)"))
        (is (= "2" (o/get (get-data-attrs stat-controls "[data-i18n-key]") "i18nParamAgendaPoint")))))
    (testing "2 agendas in opponent's side"
      (swap! scored conj gfi)
      (swap! agenda-points + (get-agenda-points gfi))
      (swap! agenda-point-req dec)
      (render/render! [nr.board/scored-view scored agenda-points agenda-point-req false])
      (let [score-area (screen/get-by-test-id "score-area")
            score-label (first (.getElementsByClassName score-area "header darkbg"))
            stats-area (first (.getElementsByClassName score-area "stats-area"))
            stat-controls (first (.getElementsByClassName stats-area "stat-controls"))]
        (is (nil? stat-controls) "can't change opponent's stats")
        (is (= 2 (count (within/get-all-by-role score-area "img"
                          {:name (fn [c _e] (#{(get-title merger) (get-title gfi)} c))}))))
        (is (within/get-by-text score-label "Scored Area"))
        (is (within/get-by-text score-label "(2)"))
        (is (within/get-by-text stats-area "5 Agenda Points (6 required)"))
        (let [i18n-key (get-data-attrs stats-area "[data-i18n-key]")]
          (is (= "5" (o/get i18n-key "i18nParamAgendaPoint")))
          (is (= "6" (o/get i18n-key "i18nParamAgendaPointReq"))))))))

(deftest run-arrow-test
  (doseq [[phase klass] [[:movement "movement"]
                         [:approach-ice "approach"]
                         [:encounter-ice "encounter"]]]
    (render/render! [nr.board/run-arrow {:phase phase}])
    (is (some #(= klass %) (seq (.-classList (screen/get-by-test-id "run-arrow")))))))
