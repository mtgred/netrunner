(ns nr.utils
  (:require
   [cljc.java-time.format.date-time-formatter :as formatter]
   [cljc.java-time.zoned-date-time :as zdt]
   [clojure.string :refer [join]]
   [jinteki.i18n :refer [tr-data tr-span]]
   [nr.appstate :refer [app-state]]
   [reagent.dom.server :as rdom-server]
   [views.utils :as views :refer [regex-escape]]))

;; Shared function options
(defn toastr-options
  "Function that generates the correct toastr options for specified settings"
  [options]
  (js-obj "closeButton" (:close-button options false)
          "debug" false
          "newestOnTop" false
          "progressBar" false
          "positionClass" "toast-card"
          ;; preventDuplicates - identical toasts don't stack when the property is set to true.
          ;; Duplicates are matched to the previous toast based on their message content.
          "preventDuplicates" (:prevent-duplicates options true)
          "onclick" nil
          "showDuration" 300
          "hideDuration" 1000
          ;; timeOut - how long the toast will display without user interaction
          "timeOut" (:time-out options 3000)
          ;; extendedTimeOut - how long the toast will display after a user hovers over it
          "extendedTimeOut" (:time-out options 1000)
          "showEasing" "swing"
          "hideEasing" "linear"
          "showMethod" "fadeIn"
          "hideMethod" "fadeOut"
          "tapToDismiss" (:tap-to-dismiss options true)))

(defn non-game-toast
  "Display a toast warning with the specified message."
  ([msg toast-type] (non-game-toast msg toast-type nil))
  ([msg toast-type options]
   (set! (.-options js/toastr) (toastr-options options))
   (let [f (aget js/toastr toast-type)]
     (f msg))))

(defn tr-non-game-toast
  "Display a toast warning with the specified translation vector."
  ([tr-vec toast-type] (tr-non-game-toast tr-vec toast-type nil))
  ([tr-vec toast-type options] (tr-non-game-toast tr-vec nil toast-type options))
  ([tr-vec tr-params toast-type options]
   (set! (.-options js/toastr) (toastr-options options))
   (let [f (aget js/toastr toast-type)
         msg (rdom-server/render-to-string (tr-span tr-vec tr-params))]
     (f msg))))

(defn scroll-to-bottom!
  "Scrolls an element to the bottom of its content. Does nothing when el is nil."
  [el]
  (when el
    (set! (.-scrollTop el) (.-scrollHeight el))))

(defn card-patterns-impl []
  (views/card-patterns (:all-cards-and-flips @app-state)))

(def card-patterns-memo (memoize card-patterns-impl))
(defn card-patterns [] (card-patterns-memo (:cards-loaded @app-state)))

(defn contains-card-pattern-impl
  "A card pattern regex, used to match a card name in text to check if the rest
  of the text should be tested as one pass is far faster than 1500 passes"
  []
  (re-pattern
    (->> (:all-cards-and-flips @app-state)
         (vals)
         (filter #(not (:replaced_by %)))
         (map (fn [k] (join "|" (map regex-escape (distinct [(:title k) (tr-data :title k)])))))
         (join "|"))))

(def contains-card-pattern-memo (memoize contains-card-pattern-impl))
(defn contains-card-pattern [] (contains-card-pattern-memo (:cards-loaded @app-state)))

(defn focus-on-mount
  "Reagent :ref callback that focuses the element once it mounts. Pass it as a stable
   var, never as an inline fn, so React only invokes it once on mount instead of every render."
  [el]
  (when el (.focus el)))

(defn tristate-button [on-text off-text on-cond disable-cond f]
  (let [text (if on-cond on-text off-text)]
    (if disable-cond
      [:button.disabled {:key text} text]
      (if on-cond
        [:button.on {:on-click f :key text} text]
        [:button.off {:on-click f :key text} text]))))

(defn set-scroll-top
  "Set the scrollTop parameter of a DOM node"
  [node scroll-top]
  (when node
    (set! (.-scrollTop node) scroll-top)))

(defn store-scroll-top
  "Store the scrollTop parameter of a DOM node in an atom"
  [node scroll-top-atom]
  (when node
    (let [h (.-scrollTop node)]
      (reset! scroll-top-atom h))))

(defn time-span-string [delta]
  (let [days (Math/floor (/ delta (* 60 60 24)))
        delta (mod delta (* 60 60 24))
        hours (Math/floor (/ delta (* 60 60)))
        delta (mod delta (* 60 60))
        minutes (Math/floor (/ delta (* 60)))
        delta (mod delta 60)
        seconds (Math/floor delta)]
    (cond
      (pos? days) (str days " days, " hours " hours")
      (pos? hours) (str hours " hours, " minutes " minutes")
      (pos? minutes) (str minutes " minutes, " seconds " seconds")
      :else (str seconds " seconds"))))

(defn format-zoned-date-time
  "Formats a date string with trailing Z"
  [formatter date]
    (formatter/format formatter (zdt/parse date)))
