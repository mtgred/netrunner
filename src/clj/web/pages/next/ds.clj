(ns web.pages.next.ds
  "What a page has the browser send, and how a handler reads it.

  Data: (post path data) is the JS that sends Clojure data, for a Datastar expression, and
  (data request) is that data in the handler. A value that only the browser has is
  (js \"el.value\"), a JS expression. Data that an element's handlers share goes on the element
  once, as (edn data) in a data-* attribute, for (js-edn \"el.dataset.x\") or an mpa.js action to
  send.

  Signals: Datastar sends a page's signals with every request, and (signals request) reads them.
  Name a signal that only the browser uses with _, which Datastar doesn't send:
  :data-signals:_chat-hi is $_chatHi. In an expression write $x - 1 with the spaces: a - right
  after a signal's name is read as part of the name."
  (:require
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str]))

(defn- browser-value
  "Prints as code between NUL characters. It's a symbol with a :type and not a deftype, whose
  instances in another namespace's defs stop matching when this file is loaded again."
  [code]
  (with-meta 'browser-value {:type ::browser-value :code code}))

(defmethod print-method ::browser-value [x ^java.io.Writer w]
  (.write w (str "\u0000" (:code (meta x)) "\u0000")))

(defn js
  "A value the browser fills in: what the JS expression gives, a string, number or boolean. The
  expression can't hold { } or `, which would end its place in the request's template."
  [expr]
  (browser-value (str "JSON.stringify(" expr ")")))

(defn js-edn
  "Like js, for an expression that gives EDN text. A boolean or a number is that as it is."
  [expr]
  (browser-value expr))

(defn- requote
  "EDN text with the strings that are in from quotes in to quotes. Strings in skip quotes stay."
  [^String text from to skip]
  (let [n (count text)
        sb (StringBuilder.)]
    (loop [i 0
           in nil]
      (if (= i n)
        (str sb)
        (let [c (.charAt text i)]
          (cond
            (and in (= c \\) (< (inc i) n))
            (let [escaped (.charAt text (inc i))]
              (when-not (= in from escaped) (.append sb c))
              (.append sb escaped)
              (recur (+ i 2) in))

            (= c in)
            (do (.append sb (if (= in from) to c))
                (recur (inc i) nil))

            in
            (do (when (and (= in from) (= c to)) (.append sb \\))
                (.append sb c)
                (recur (inc i) in))

            (= c from)
            (do (.append sb to)
                (recur (inc i) c))

            :else
            (do (.append sb c)
                (recur (inc i) (when (= c skip) c)))))))))

(defn- single-quoted [text] (requote text \" \' nil))

(defn- double-quoted [text] (requote text \' \" \"))

(defn- page-text
  "EDN text as the page has it, see edn."
  [text]
  (let [quoted (single-quoted text)]
    (when-not (= text (double-quoted quoted))
      (throw (ex-info "Data with a ' outside its strings can't go to the page" {:data text})))
    quoted))

(defn edn
  "x as EDN text for the page, which data reads. Its strings are in single quotes, so that an HTML
  attribute shows them as they are and not as &quot;."
  [x]
  (page-text (pr-str x)))

(defn template
  "A JS template of data as EDN text, see edn, with the browser's values as its ${}. An mpa.js
  action sends it, and data reads it."
  [data]
  (let [parts (str/split (pr-str data) #"\u0000" -1)
        holes (filter #(= ::browser-value (type %)) (tree-seq coll? seq data))]
    (when-not (= (count parts) (inc (* 2 (count holes))))
      (throw (ex-info "Request data can't hold the NUL character" {:data data})))
    (when-let [code (some #(re-find #".*[{}`].*" (:code (meta %))) holes)]
      (throw (ex-info "A browser value can't hold { } or `" {:code code})))
    (str "`"
         (str/join (map-indexed (fn [i part]
                                  (if (even? i)
                                    (str/replace (page-text part) #"[\\`$]" #(str "\\" %))
                                    (str "${" part "}")))
                                parts))
         "`")))

(defn post
  "JS that POSTs data to path, see template, with the CSRF header, by mpa.js's @send. opts are more
  options of Datastar's @post, by name, each a JS expression."
  ([path] (post path nil nil))
  ([path data] (post path data nil))
  ([path data opts]
   (str "@send('" path "'"
        (cond (some? data) (str ", " (template data))
              opts ", null")
        (when opts (str ", {" (str/join ", " (for [[k v] opts] (str (name k) ": " v))) "}"))
        ")")))

(defn data
  "The data a request sent, see template."
  [request]
  (some-> request :params :a double-quoted edn/read-string))

(defn signals
  "The signals a request came with, by keyword."
  [{{:keys [datastar]} :params body :body}]
  (cond
    datastar (json/parse-string datastar true)
    (map? body) body))
