(ns game.core.installing-test
  (:require
   [clojure.test :refer :all]
   [game.core :as core]
   [game.core.card :refer :all]
   [game.test-framework :refer :all]))

(deftest trash-existing-programs-test
  (do-game
    (new-game {:corp {:hand ["Hedge Fund"]
                      :deck [(qty "Hedge Fund" 100)]}
               :runner {:hand ["Endless Hunger" "Corroder"]}})
    (take-credits state :corp)
    (play-from-hand state :runner "Endless Hunger")
    (play-from-hand state :runner "Corroder")
    (is (= "Insufficient MU to install Corroder. Trash installed programs?" (:msg (prompt-map :runner))))
    (click-card state :runner "Endless Hunger")
    (is (= "Corroder" (:title (get-program state 0))))
    (is (find-card "Endless Hunger" (:discard (get-runner))))))

(deftest corp-install-ice-on-host-from-server-menu
  (do-game
    (new-game {:corp {:hand ["Awakening Center" "Fairchild"]}})
    (play-from-hand state :corp "Awakening Center" "New remote")
    (let [ac (get-content state :remote1 0)]
      (rez state :corp ac)
      (is (changed? [(:credit (get-corp)) 0]
                    (do-action "play" state :corp {:card (find-card "Fairchild" (:hand (get-corp)))
                                                    :server (refresh ac)}))
          "Hosted ice has no install cost")
      (is (= "Fairchild" (:title (first (:hosted (refresh ac)))))))))

(deftest corp-install-ice-on-host-does-not-offer-to-trash
  (do-game
    (new-game {:corp {:hand ["Awakening Center" "Fairchild"]}})
    (play-from-hand state :corp "Awakening Center" "New remote")
    (let [ac (get-content state :remote1 0)]
      (rez state :corp ac)
      (swap! state assoc-in [:corp :properties :trash-like-cards] true)
      (do-action "play" state :corp {:card (find-card "Fairchild" (:hand (get-corp)))
                                     :server (refresh ac)})
      (is (no-prompt? state :corp) "No offer to trash the cards in the root of the server")
      (is (= "Fairchild" (:title (first (:hosted (refresh ac)))))))))
