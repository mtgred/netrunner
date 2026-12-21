(ns web.game-test
  (:require
   [clojure.test :refer [deftest is]]
   [game.core.diffs :as diffs]
   [game.core.say :refer [play-sfx]]
   [game.test-framework :as tf]
   [web.game :refer [handle-message-and-send-diffs! update-and-send-diffs!]]))

(deftest a-state-has-the-sounds-of-its-update
  (let [state (tf/new-game)
        update! (fn [& sounds] (update-and-send-diffs! #(doseq [sound sounds] (play-sfx % nil sound)) {:state state}))]
    (update! "click-credit" "rez-ice")
    (is (= ["rez-ice" "click-credit"] (:sfx-new @state)) "newest first, as :sfx")
    (is (= ["rez-ice" "click-credit"] (:sfx-new (:runner-state (diffs/public-states state)))) "viewers get them")
    (update! "click-card")
    (is (= ["click-card"] (:sfx-new @state)))
    (update!)
    (is (= [] (:sfx-new @state)) "none once an update had no sound")
    (update! "click-card")
    (handle-message-and-send-diffs! {:state state} :corp {:username "Corp"} "hello")
    (is (= [] (:sfx-new @state)) "a chat line is an update too")))
