(ns views.gameboard.zoom
  "The zoomed card in the right pane. ctx is the board's, see views.gameboard.card, plus
  :all-cards. :on also handles :zoom-img, :zoom-flip and :zoom-unpin."
  (:require
   [game.core.card :refer [get-title]]
   [jinteki.i18n :refer [tr-element]]
   [views.cardbrowser :refer [card-as-text]]
   [views.gameboard.card :refer [image-url]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn card-implementation [card log-width]
  (when card
    (let [implemented (:implementation card)]
      (case implemented
        (:full "full") nil
        [:div.panel.blue-shade.implementation {:style {:right log-width}}
         (if implemented
           [:span.impl-msg implemented]
           [tr-element :span.unimplemented [:game_unimplemented "Unimplemented"]])]))))

(defn card-zoom-display
  "zoom-type is the :card-zoom option, image or text, img-side? false once a click switched the
  card to the other one, and pin? the :pin-zoom option."
  [ctx card {:keys [img-side? zoom-type pin?]}]
  (when card
    [:<>
     [:div.card-preview.blue-shade (on ctx :zoom-flip)
      (let [url (image-url ctx card {:zoom? true})
            show-img (= "image" (or zoom-type "image"))]
        (if (and url (if show-img img-side? (not img-side?)))
          [:img (merge {:src url :alt (get-title card)} (on ctx :zoom-img))]
          [card-as-text {:all-cards (:all-cards ctx)} card false nil]))]
     (when (or pin? false)
       [:button.win-right (merge (on ctx :zoom-unpin) {:type "button"})
        "✘"])]))
