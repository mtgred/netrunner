(ns jinteki.sounds
  "Which sounds a game's queued sound effects play."
  (:require
   [flatland.ordered.map :refer [ordered-map]]))

(def bespoke-sounds
  (ordered-map
   "archer" {:grouping :archer :default "rez-ice"}
   "bloop" {:grouping :harmonics :default "rez-ice"}
   "echo" {:grouping :harmonics :default "rez-ice"}
   "illumination" {:grouping :illumination :default "play-instant"}
   ;; admittedly, this looks silly, but it's actually really cool, trust me - nbk
   "bling-1" {:grouping :bling :default nil}
   "bling-2" {:grouping :bling :default nil}
   "bling-3" {:grouping :bling :default nil}
   "bling-4" {:grouping :bling :default nil}
   "bling-5" {:grouping :bling :default nil}
   "bling-6" {:grouping :bling :default nil}
   "bling-7" {:grouping :bling :default nil}
   "bling-8" {:grouping :bling :default nil}
   "bling-9" {:grouping :bling :default nil}
   "bling-10" {:grouping :bling :default nil}
   "end-of-the-line" {:grouping :end-of-the-line :default "play-instant"}
   "pulse" {:grouping :harmonics :default "rez-ice"}
   "wave" {:grouping :harmonics :default "rez-ice"}))

(defn pick-sound
  "The sound that plays for name: a bespoke sound only if options turn on its grouping, else its
  default, which may be nil."
  [options name force]
  (if force
    name
    (if-let [sound (get-in bespoke-sounds [name])]
      (if (get-in options [:bespoke-sounds (:grouping sound)])
        name
        (:default sound))
      name)))

(defn new-sounds
  "The names of the sfx queued after the id last-played. None when last-played is nil, so the
  sounds queued before a game is first shown don't play."
  [last-played sfx]
  (when (some? last-played)
    (reduce (fn [sfx-list {:keys [id name]}]
              (if (> id last-played)
                (conj sfx-list name)
                sfx-list))
            []
            sfx)))

(defn sounds-since
  "The names of the sfx queued in state since before, an earlier state."
  [before state]
  (vec (new-sounds (:sfx-current-id before) (:sfx state))))
