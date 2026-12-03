(ns game.learn-to-play
  (:require
   [clojure.test :refer :all]
   [game.test-framework :refer :all]))

(def game-spec
  "The decks of the 2026 Learn to Play script: https://nullsignal.games/blog/new-learn-to-play-resources/.
  The cards in the corp deck after Urtica Cipher are there to be able to finish the game quickly."
  {:corp {:identity "Weyland Consortium: Built to Last"
          :hand ["Hedge Fund" "Greenmail" "Maskirovka" "Top-Down Solutions"
                 "Anthill Excavation Contract"]
          :deck ["Tithe" "Offworld Office" "Karunā" "Doomscroll" "Whitespace" "Brân 1.0"
                 "Anthill Excavation Contract" "Sprint" "Urtica Cipher" "Hedge Fund"
                 "Send a Message" "Offworld Office"]}
   :runner {:identity "Zahya Sadeghi: Versatile Smuggler"
            :hand ["Devadatta Drone" "Telework Contract" "Wildcat Strike" "Ritual" "Jailbreak"]
            :deck ["Creative Commission" "Rising Tide" "Verbal Plasticity"]}
   :options {:dont-start-turn true}})

(defn play
  [state]
  (do-game state
    (stack-deck state :corp (get-in game-spec [:corp :deck]))
    (stack-deck state :runner (get-in game-spec [:runner :deck]))

    ;; Corp turn 1
    (start-turn state :corp)
    ;; Click 1: Play Hedge Fund
    (play-from-hand state :corp "Hedge Fund")
    ;; Click 2: Install Greenmail
    (play-from-hand state :corp "Greenmail" "New remote")
    ;; Click 3: Install Maskirovka protecting Greenmail
    (play-from-hand state :corp "Maskirovka" "Server 1")
    (is (= [9 3] [(:credit (get-corp)) (count (:hand (get-corp)))]) "Corp turn 1")
    (end-turn state :corp)

    ;; Runner turn 1
    (start-turn state :runner)
    ;; Click 1: Run Remote Server
    (run-on state :remote1)
    ;; - Fire Maskirovka subroutines
    (rez state :corp (get-ice state :remote1 0))
    (run-continue state)
    (fire-subs state (get-ice state :remote1 0))
    ;; Click 2: Play Jailbreak on R&D
    (play-from-hand state :runner "Jailbreak")
    (click-prompt state :runner "R&D")
    (run-continue-until state :success)
    ;; - Steal Offworld Office
    (click-prompt state :runner "Steal")
    (click-prompt state :runner "No action")
    ;; - Trigger Zahya
    (click-prompt state :runner "Yes")
    ;; Click 3: Install Telework Contract
    (play-from-hand state :runner "Telework Contract")
    ;; Click 4: Click Telework Contract
    (card-ability state :runner (get-resource state 0) 0)
    (is (= [9 4 2] [(:credit (get-runner)) (count (:hand (get-runner))) (:agenda-point (get-runner))])
        "Runner turn 1")
    (end-turn state :runner)

    ;; Corp turn 2
    (start-turn state :corp)
    ;; Click 1: Advance Greenmail
    ;; - Trigger BtL
    (click-advance state :corp (get-content state :remote1 0))
    ;; Click 2: Advance Greenmail
    (click-advance state :corp (get-content state :remote1 0))
    ;; - Score Greenmail, Gain 2 credits
    (score state :corp (get-content state :remote1 0))
    ;; Click 3: Play Top-Down Solutions
    (play-from-hand state :corp "Top-Down Solutions")
    ;; - Install Anthill Excavation Contract in Remote Server
    (click-card state :corp (find-card "Anthill Excavation Contract" (:hand (get-corp))))
    (click-prompt state :corp "Server 1")
    ;; - Install Whitespace protecting R&D
    (click-card state :corp "Whitespace")
    (click-prompt state :corp "R&D")
    (is (= [8 3 1] [(:credit (get-corp)) (count (:hand (get-corp))) (:agenda-point (get-corp))])
        "Corp turn 2")
    (end-turn state :corp)

    ;; Runner turn 2
    (start-turn state :runner)
    ;; Click 1: Click Telework Contract
    (card-ability state :runner (get-resource state 0) 0)
    ;; Click 2: Install Devadatta Drone
    (play-from-hand state :runner "Devadatta Drone")
    ;; Click 3: Run R&D
    (run-on state :rd)
    ;; - Fire Whitespace subroutines
    (rez state :corp (get-ice state :rd 0))
    (run-continue state)
    (fire-subs state (get-ice state :rd 0))
    (run-continue-until state :success)
    ;; - Access 2 with Devadatta
    (click-prompt state :runner "Yes")
    (click-prompt state :runner "No action")
    ;; - Trash Anthill
    (click-prompt state :runner "Pay 1 [Credits] to trash")
    ;; - Trigger Zahya
    (click-prompt state :runner "Yes")
    ;; Click 4: Draw 1 card
    (click-draw state :runner)
    (is (= [9 4] [(:credit (get-runner)) (count (:hand (get-runner)))]) "Runner turn 2")
    (end-turn state :runner)

    ;; Corp turn 3
    ;; - Rez Anthill
    (rez state :corp (get-content state :remote1 0))
    (start-turn state :corp)
    ;; Click 1: Gain 1 credit
    (click-credit state :corp)
    ;; Click 2: Install Doomscroll protecting HQ
    (play-from-hand state :corp "Doomscroll" "HQ")
    ;; Click 3: Install Tithe protecting R&D
    (play-from-hand state :corp "Tithe" "R&D")
    (is (= [7 3] [(:credit (get-corp)) (count (:hand (get-corp)))]) "Corp turn 3")
    (end-turn state :corp)

    ;; Runner turn 3
    (start-turn state :runner)
    ;; Click 1: Install Rising Tide
    (play-from-hand state :runner "Rising Tide")
    ;; Click 2: Run Remote Server
    (run-on state :remote1)
    (run-continue state)
    ;; - Fully break Maskirovka
    (auto-pump-and-break state (get-program state 1))
    (run-continue-until state :success)
    ;; - Trash Anthill
    (click-prompt state :runner "Pay 1 [Credits] to trash")
    ;; Click 3: Run HQ
    (run-on state :hq)
    ;; - Fire Doomscroll subroutines
    (rez state :corp (get-ice state :hq 0))
    (run-continue state)
    (fire-subs state (get-ice state :hq 0))
    (run-continue-until state :success)
    (click-prompt state :runner "No action")
    ;; - Trigger Zahya
    (click-prompt state :runner "Yes")
    ;; Click 4: Remove 1 tag
    (remove-tag state :runner)
    (is (= [2 2] [(:credit (get-runner)) (count (:hand (get-runner)))]) "Runner turn 3")
    (end-turn state :runner)

    ;; The script ends here, but we continue to finish the game.

    ;; Corp turn 4
    (start-turn state :corp)
    ;; Clicks 1,2,3: Gain 1 credit
    (take-credits state :corp)

    ;; Runner turn 4
    ;; Click 1: Click Telework Contract
    (card-ability state :runner (get-resource state 0) 0)
    ;; Click 2,3,4: Gain 1 credit
    (take-credits state :runner)

    ;; Corp turn 5
    ;; Clicks 1,2,3: Gain 1 credit
    (take-credits state :corp)

    ;; Runner turn 5
    ;; Clicks 1,2: Gain 1 credit
    (click-credit state :runner)
    (click-credit state :runner)
    ;; Click 3: Run R&D
    (run-on state :rd)
    ;; - Fire Tithe subroutines
    (rez state :corp (get-ice state :rd 1))
    (run-continue state)
    (fire-subs state (get-ice state :rd 1))
    (run-continue-until state :encounter-ice)
    ;; - Fire Whitespace subroutines
    (fire-subs state (get-ice state :rd 0))
    (run-continue-until state :success)
    ;; - Access 2 with Devadatta
    (click-prompt state :runner "Yes")
    ;; - Steal Send a Message
    (click-prompt state :runner "Steal")
    (click-prompt state :corp "Done")
    ;; - Steal Offworld Office
    (click-prompt state :runner "Steal")
    (is (= :runner (:winner @state)) "Runner wins on 7 points")))
