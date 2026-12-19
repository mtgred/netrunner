(ns nr.sounds
  (:require
   ["howler" :as howler :refer [Howl]]
   [jinteki.sounds :refer [bespoke-sounds new-sounds pick-sound]]
   [jinteki.utils :refer [str->int]]
   [nr.appstate :refer [app-state]]))

(defn audio-sfx [sound]
  (let [args (clj->js {:src [(str "/sound/" sound ".ogg")
                             (str "/sound/" sound ".mp3")]})]
    [sound (new Howl args)]))

(defn select-random-from-grouping
  [key]
  (let [all-keys (vec (keys bespoke-sounds))
        key->group (map (fn [x] [x (get-in bespoke-sounds [x :grouping])]) all-keys)
        relevant (filter #(= (name (second %)) (name key)) key->group)
        just-sounds (vec (shuffle (map first relevant)))]
    (first just-sounds)))

(defonce sound-names
  ["agenda-score"
   "agenda-steal"
   "click-advance"
   "click-card"
   "click-card-2"
   "click-card-3"
   "click-credit"
   "click-credit-2"
   "click-credit-3"
   "click-run"
   "click-remove-tag"
   "game-end"
   "install-corp"
   "install-runner"
   "play-instant"
   "professional-contacts"
   "rez-ice"
   "rez-other"
   "redirect"
   "run-successful"
   "run-unsuccessful"
   "shuffle"
   "time-out"
   "vic"
   "virus-purge"])

(defn random-sound
  []
  (first (shuffle sound-names)))

(defonce soundbank
  (->> (concat sound-names (vec (keys bespoke-sounds)))
       (map audio-sfx)
       (into {})))

(defn play-sound
  [element-id]
  (when (get-in @app-state [:options :lobby-sounds])
    (when-let [element (.getElementById js/document element-id)]
      (.play element))))

(defn resume-sound
  "Chrome doesn't allow audio until audio context is resumed (or created) after a user interaction."
  []
  (when-let [audio-context (aget howler "ctx")]
    (.resume audio-context)))

(defn play-sfx
  "Plays a list of sounds one after another."
  ([sfx] (play-sfx sfx nil))
  ([sfx {:keys [volume force] :as args}]
   (when-let [sfx-key (pick-sound (:options @app-state) (first sfx) force)]
     (let [sound (get soundbank sfx-key)]
       (.volume sound (/ (or volume (str->int (get-in @app-state [:options :sounds-volume]))) 100))
       (.play sound))
     (play-sfx (rest sfx) args))))

(def sfx-last-played (atom nil))

(defn update-audio [{:keys [sfx sfx-current-id]}]
  ;; When it's the first game played with this state or when the sound history comes from different game,
  ;; we skip the cacophony
  (let [sfx-last-played @sfx-last-played]
    (when (and (get-in @app-state [:options :sounds])
               (some? sfx-last-played))
      ;; Skip the SFX from queue with id smaller than the one last played, queue the rest
      (play-sfx (new-sounds sfx-last-played sfx))))
  ;; Remember the most recent sfx id as last played so we don't repeat it later
  (when sfx-current-id
    (reset! sfx-last-played sfx-current-id)))

