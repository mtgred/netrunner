(ns web.pages.next.ds
  "What a page has the browser send, and how a handler reads it.
  A request is Clojure data: (post path data) is the JS that sends it, for a Datastar expression,
  and (data request) is that data in the handler. A value that only the browser has is
  (js \"el.checked\"), a JS expression."
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [ring.util.codec :refer [url-encode]]))

(defn- browser-value
  "Prints as code between NUL characters. It's a symbol with a :type and not a deftype, whose
  instances in another namespace's defs stop matching when this file is loaded again."
  [code]
  (with-meta 'browser-value {:type ::browser-value :code code}))

(defmethod print-method ::browser-value [x ^java.io.Writer w]
  (.write w (str "\u0000" (:code (meta x)) "\u0000")))

(defn js
  "A value the browser fills in: what the JS expression gives, a string, number or boolean."
  [expr]
  (browser-value (str "encodeURIComponent(JSON.stringify(" expr "))")))

(defn js-edn
  "Like js, for an expression that gives EDN text."
  [expr]
  (browser-value (str "encodeURIComponent(" expr ")")))

(def ^:private csrf
  "{'X-CSRF-Token': document.getElementById('sente-csrf-token').dataset.csrfToken}")

(defn- encode
  "url-encode leaves +, which a query string reads as a space."
  [s]
  (str/replace (url-encode s) "+" "%2B"))

(defn post
  "JS that POSTs data to path, as EDN in the a param, with the CSRF header. opts are more options
  of Datastar's @post, by name, each a JS expression."
  ([path] (post path nil nil))
  ([path data] (post path data nil))
  ([path data opts]
   (let [parts (str/split (pr-str data) #"\u0000" -1)
         holes (count (filter #(= ::browser-value (type %)) (tree-seq coll? seq data)))]
     (when-not (= (count parts) (inc (* 2 holes)))
       (throw (ex-info "Post data can't hold the NUL character" {:path path})))
     (str "@post('" path
          (when (some? data)
            (str "?a=" (str/join (map-indexed (fn [i part] (if (even? i) (encode part) (str "' + " part " + '")))
                                              parts))))
          "', {headers: " csrf (str/join (for [[k v] opts] (str ", " (name k) ": " v))) "})"))))

(defn data
  "The data a post sent."
  [request]
  (some-> request :params :a edn/read-string))
