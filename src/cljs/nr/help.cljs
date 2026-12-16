(ns nr.help
  (:require [reagent.core :as r]
            [clojure.string :as str]
            [views.help :refer [help-page]]))

(defn scroll-to-element [id]
  (when-let [element (.getElementById js/document (str/replace id #"^#" ""))]
    (.scrollIntoView element #js {"behavior" "smooth"})))

(defn handle-anchor-click [e]
  (when-let [anchor (-> e .-target .-href)]
    (when (str/includes? anchor "#")
      (.preventDefault e)
      (let [hash (last (str/split anchor #"#"))]
        (set! (.-hash js/window.location) hash)
        (scroll-to-element hash)))))

(defn help []
  (r/create-class
   {:component-did-mount
    (fn []
      (let [hash (.-hash js/window.location)]
        (when-not (str/blank? hash)
          (js/setTimeout #(scroll-to-element hash) 100)))
      (.addEventListener js/document "click"
        (fn [e]
          (when-let [target (.-target e)]
            (when (and (.-href target) (= (.-tagName target) "A"))
              (handle-anchor-click e))))))
    :component-will-unmount
    (fn []
      (.removeEventListener js/document "click" handle-anchor-click))
    :reagent-render
    (fn []
      [help-page])}))
