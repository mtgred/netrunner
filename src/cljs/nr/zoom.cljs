(ns nr.zoom
  (:require
   [jinteki.settings :refer [zoom-default zoom-step zoom-min zoom-max]]
   [jinteki.utils :refer [clamp]]
   [nr.appstate :refer [app-state]]
   [nr.local-storage :as ls]
   [reagent.core :as r]))

(def zoom-cursor (r/cursor app-state [:options :zoom]))

(defn- round2 [n] (/ (js/Math.round (* n 100)) 100))

(defn apply-zoom!
  "Emulate browser zoom by setting CSS `zoom` on <html>, plus an `--app-zoom` custom
   property and an `app-zoomed` class the stylesheets use to grow fixed `vh` heights
   by 1/zoom, since CSS `zoom` doesn't scale `vh` like native browser zoom does.
   At zoom-default all three are cleared so there's no trace left."
  [factor]
  (let [el (.-documentElement js/document)
        style (.-style el)
        classes (.-classList el)
        f (or factor zoom-default)]
    (if (== f zoom-default)
      (do
        (set! (.-zoom style) "")
        (.removeProperty style "--app-zoom")
        (.remove classes "app-zoomed"))
      (let [s (str f)]
        (set! (.-zoom style) s)
        (.setProperty style "--app-zoom" s)
        (.add classes "app-zoomed")))))

(defn set-zoom!
  [factor]
  (let [factor (-> factor round2 (clamp zoom-min zoom-max))]
    (swap! app-state assoc-in [:options :zoom] factor)
    (ls/save! "zoom" factor)
    (apply-zoom! factor)))

(defn current-zoom [] (or @zoom-cursor zoom-default))
(defn zoom-in!   [] (set-zoom! (+ (current-zoom) zoom-step)))
(defn zoom-out!  [] (set-zoom! (- (current-zoom) zoom-step)))
(defn reset-zoom! [] (set-zoom! zoom-default))
