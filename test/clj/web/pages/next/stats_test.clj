(ns ^:eftest/synchronized web.pages.next.stats-test
  (:require
   [clojure.test :refer [deftest is]]
   [game.test-framework]
   [hiccup2.core :as h]
   [web.pages.next.layout :as layout]
   [web.pages.next.stats :as next-stats]
   [web.stats :as stats]))

(def ^:private game
  {:gameid "g1" :title "A game" :room "casual" :format "standard" :winner "corp" :reason "Agenda" :turn 5
   :start-date "2026-01-02T10:00:00Z" :end-date "2026-01-02T11:00:00Z" :has-replay true :replay-shared true
   :corp {:player {:username "viewer"} :identity "Custom Biotics: Engineered for Success" :deck-name "My corp"}
   :runner {:player {:username "other"} :identity "The Professor: Keeper of Knowledge"}})

(defn- render [page]
  (swap! @#'next-stats/pages assoc "viewer" page)
  (try
    (with-redefs [stats/history (fn [_] {:status 200 :body [game]})]
      (with-bindings {#'next-stats/*missing* #(throw (ex-info "No MPA handler for stats element" {:element %}))}
        (str (h/html (layout/expand (#'next-stats/page {:user {:username "viewer" :stats {:games-started 2 :wins 1 :loses 1}}
                                                       :scheme :https :headers {"host" "example.test"}}))))))
    (finally (swap! @#'next-stats/pages dissoc "viewer"))))

(deftest what-the-user-sees
  (let [list (render nil)
        details (render {:view-game {:gameid "g1" :log [{:user "__system__" :text "viewer plays Hedge Fund"}]}})]
    (is (re-find #"My corp" list) "the user's deck name")
    (is (re-find #"Winner: Corp \(You\)" list))
    (is (re-find #"Unshare replay" details))
    (is (re-find #"https://example.test/next/replay/g1" details) "the share link")
    (is (re-find #"data-card-title=\"Hedge Fund\"" details) "the log")))
