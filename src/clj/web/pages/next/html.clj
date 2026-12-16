(ns web.pages.next.html
  "Reagent hiccup, as the shared views write it, to HTML.
  TODO(spa removal): write the views as plain hiccup, and render them with hiccup alone."
  (:require
   [clojure.string :as str]
   [hiccup2.core :as h]))

(def ^:private unitless-css
  #{:animation-iteration-count :column-count :flex :flex-grow :flex-shrink :font-weight :line-height
    :opacity :order :orphans :widows :z-index :zoom})

(defn- css-value [k v]
  (if (number? v)
    (let [d (double v)
          n (if (== d (Math/rint d)) (str (long d)) (str d))]
      (if (or (zero? d) (unitless-css k) (str/starts-with? (name k) "--")) n (str n "px")))
    (name v)))

(defn- class-value [v]
  (cond
    (or (nil? v) (false? v)) nil
    (sequential? v) (not-empty (str/join " " (keep #(when % (name %)) v)))
    (keyword? v) (name v)
    :else (str v)))

(def ^:private attr-names
  "Attributes that React renders under another name."
  {:tab-index :tabindex :auto-complete :autocomplete :auto-focus :autofocus :read-only :readonly
   :max-length :maxlength :spell-check :spellcheck :html-for :for})

(defn- attr
  "The value React would render for the attribute, nil to drop it.
  TODO(spa removal): update existing attr values to plain hiccup and remove this."
  [k v]
  (cond
    (fn? v) nil
    (#{:key :ref} k) nil
    (= :class k) (class-value v)
    (and (= :style k) (map? v)) (not-empty (str/join " " (for [[sk sv] v :when (some? sv)]
                                                           (str (name sk) ": " (css-value sk sv) ";"))))
    (and (boolean? v) (or (#{:value :draggable} k) (re-find #"^(data|aria)-" (name k)))) (str v)
    :else v))

(defn- tag? [tag head]
  (and (keyword? head) (re-find (re-pattern (str "^" tag "(?:[#.]|$)")) (name head))))

(defn- select-option
  "Marks the option with value v as selected, as React does for a select's value."
  [v x]
  (cond
    (and (vector? x) (tag? "option" (first x)))
    (let [[head & args] x
          [attrs children] (if (map? (first args)) [(first args) (rest args)] [{} args])]
      (if (= (str v) (str (:value attrs)))
        (into [head (assoc attrs :selected "")] children)
        x))
    (seq? x) (map #(select-option v %) x)
    :else x))

(defn expand
  "Turns reagent hiccup into plain hiccup: calls fn components, splices :<> fragments, and renders
  attributes as React would.
  TODO(spa removal): either update views so we don't need this, or use a hiccup lib that doesn't need it."
  [x]
  (cond
    (vector? x)
    (let [[head & args] x]
      (cond
        (fn? head) (let [result (apply head args)]
                     (when (fn? result)
                       (throw (ex-info "Views must be form-1 components" {:component head})))
                     (expand result))
        (= :<> head) (map expand (cond-> args (map? (first args)) rest))
        (keyword? head) (let [[attrs children] (if (map? (first args))
                                                 [(first args) (rest args)]
                                                 [nil args])
                              value (when (tag? "select" head) (or (:value attrs) (:default-value attrs)))
                              attrs (cond-> attrs (tag? "select" head) (dissoc :value :default-value))]
                          (into (if attrs
                                  [head (into {} (keep (fn [[k v]] (some->> (attr k v) (vector (attr-names k k))))) attrs)]
                                  [head])
                                (cond->> (map expand children)
                                  (some? value) (map #(select-option value %)))))
        :else (mapv expand x)))
    (seq? x) (map expand x)
    :else x))

(defn html
  "Reagent hiccup as an HTML string."
  [x]
  (str (h/html (expand x))))
