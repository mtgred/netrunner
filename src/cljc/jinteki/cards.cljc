(ns jinteki.cards
  (:require
   [jinteki.utils :refer [str->int]]
   [medley.core :refer [find-first]]
   #?(:cljs [reagent.core :as r])))


(defonce all-cards #?(:clj (atom {})
                      :cljs (r/atom {})))

(defonce mwl #?(:clj (atom {})
                :cljs (r/atom {})))

(defonce sets (atom []))

(defonce cycles (atom []))

(defn alt-info
  "The alt art fields the card browser uses."
  [altarts]
  (map #(select-keys % [:version :name :description :artist-blurb :artist-link :artist-about]) altarts))

(defn- insert-starter-info
  [card]
  (-> card
      (assoc :influencelimit "∞")
      (assoc-in [:format :standard] {:banned true})
      (assoc-in [:format :startup] {:banned true})
      (assoc-in [:format :throwback] {:banned true})
      (assoc-in [:format :core] {:banned true})
      (assoc-in [:format :eternal] {:banned true})))

(defn insert-starter-ids
  "Add special case info for the Starter Deck IDs"
  [cards]
  (->> cards
       (map #(if (= (:title %) "The Catalyst: Convention Breaker") (insert-starter-info %) %))
       (map #(if (= (:title %) "The Syndicate: Profit over Principle") (insert-starter-info %) %))))

(defn- keys-in [m]
  (if (map? m)
    (vec
      (mapcat (fn [[k v]]
                (let [sub (keys-in v)
                      nested (map #(into [k] %) (filter (comp not empty?) sub))]
                  (if (seq nested)
                    nested
                    [[k]])))
              m))
    []))

(defn- update-nested-images
  [code images acc nested-key]
  (if (= (keyword code) (last nested-key))
    (let [value (get-in images nested-key)
          new-key (conj (pop nested-key) :stock)]
      (assoc-in acc new-key value))
    acc))

(defn- update-previous-image-paths
  [prev]
  (let [code (:code prev)
        images (:images prev)
        nested-keys (keys-in images)]
    (reduce (partial update-nested-images code images) {} nested-keys)))

(defn- expand-one
  "Reducer function to create a previous card from a newer card definition."
  [acc {:keys [code set_code]} c]
  (let [number (str->int (subs code 2))
        prev-set (find-first #(= set_code (:code %)) @sets)
        prev (-> c
                 (assoc
                   :code code
                   :rotated true
                   :cycle_code (:cycle_code prev-set)
                   :setname (:name prev-set)
                   :set_code (:id prev-set)
                   :number number
                   :future-version (:code c))
                 (dissoc :previous-versions))
        prev (assoc prev :images (update-previous-image-paths prev))]
    (conj acc prev)))

(defn- expand-previous
  "Reducer function to expand a card with :previous-cards defined"
  [acc c]
  (reduce #(expand-one %1 %2 c) acc (:previous-versions c)))

(defn- expand-face [card names acc f]
  (let [flip (f (:faces card))
        updated (-> card
                    (assoc :title (:title flip)
                           :text (:text flip)
                           :title (get names f (:title flip))
                           :images (:images (f (:faces card))))
                    (dissoc :faces :flips :named-faces))]
    (conj acc updated)))

(defn- expand-one-flip [acc card]
  (let [faces (keys (:faces card))
        named-faces (:named-faces card {})]
    (reduce (partial expand-face card named-faces) acc faces)))

(defn generate-flip-cards
  "A card per face of each flip card, by title. :faces is a map by face once the card images are
  imported, and only those cards have faces to show."
  [cards]
  (let [flips (filter (comp map? :faces) cards)
        modified (reduce expand-one-flip [] flips)]
    (into {} (map (juxt :title identity) (sort-by :code modified)))))

(defn generate-previous-cards
  "The cards database only has the latest version of a card. Create stubs for previous versions of a card for display purposes."
  [cards]
  (let [c (filter :previous-versions cards)]
    (reduce expand-previous [] c)))
