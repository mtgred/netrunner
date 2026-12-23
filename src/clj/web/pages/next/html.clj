(ns web.pages.next.html
  "Reagent hiccup, as the shared views write it, to HTML.
  TODO(spa removal): write the views as plain hiccup, and render them with hiccup alone."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [hiccup.util :refer [as-str]]
   [hiccup2.core :as h]))

(def ^:private unitless-css
  #{"animation-iteration-count" "column-count" "flex" "flex-grow" "flex-shrink" "font-weight"
    "line-height" "opacity" "order" "orphans" "widows" "z-index" "zoom"})

(defn- css
  "A CSS declaration. React takes names like :marginTop too."
  [k v]
  (let [k (str/replace (name k) #"[A-Z]" #(str "-" (str/lower-case %)))]
    (str k ": "
         (if (number? v)
           (let [d (double v)
                 n (if (== d (Math/rint d)) (str (long d)) (str d))]
             (if (or (zero? d) (unitless-css k) (str/starts-with? k "--")) n (str n "px")))
           (name v))
         ";")))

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
  "The value React would render for the attribute, nil to drop it. A map of signals is JSON.
  TODO(spa removal): update existing attr values to plain hiccup and remove this."
  [k v]
  (cond
    (fn? v) nil
    (#{:key :ref} k) nil
    (= :class k) (class-value v)
    (and (= :style k) (map? v)) (not-empty (str/join " " (for [[sk sv] v :when (some? sv)] (css sk sv))))
    (and (map? v) (str/starts-with? (name k) "data-signals")) (json/generate-string v)
    (and (boolean? v) (or (#{:value :draggable} k) (re-find #"^(data|aria)-" (name k)))) (str v)
    :else v))

(defn- tag? [tag head]
  (and (keyword? head) (re-find (re-pattern (str "^" tag "(?:[#.]|$)")) (name head))))

(defn- select-option
  "Marks the option with value v as selected."
  [v x]
  (cond
    (and (vector? x) (tag? "option" (first x)))
    (let [[head & args] x
          [attrs children] (if (map? (first args)) [(first args) (rest args)] [{} args])]
      (if (= (as-str v) (as-str (:value attrs)))
        (into [head (assoc attrs :selected true)] children)
        x))
    (seq? x) (map #(select-option v %) x)
    :else x))

(defn- form-value
  "Puts the value of a select or a textarea where HTML has it: in the selected option, or in the
  text. What is picked or ticked gets autocomplete off, or the browser puts back what it was when its
  Back button loads the page again. Returns the attributes and children."
  [head attrs children]
  (let [value (or (:value attrs) (:default-value attrs))
        without-value (dissoc attrs :value :default-value)]
    (cond
      (contains? attrs :checked) [(assoc attrs :autocomplete "off") children]
      (nil? value) [attrs children]
      (tag? "select" head) [(assoc without-value :autocomplete "off") (map #(select-option value %) children)]
      (tag? "textarea" head) [without-value (cons value children)]
      :else [attrs children])))

(defn- expand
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
                              [attrs children] (form-value head attrs (map expand children))]
                          (into (if attrs
                                  [head (into {} (keep (fn [[k v]] (some->> (attr k v) (vector (attr-names k k))))) attrs)]
                                  [head])
                                children))
        :else (mapv expand x)))
    (seq? x) (map expand x)
    :else x))

(defn html
  "Reagent hiccup as an HTML string."
  [x]
  (str (h/html (expand x))))
