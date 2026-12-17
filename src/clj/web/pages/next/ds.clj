(ns web.pages.next.ds
  "Datastar for the /next pages: this is the only namespace that knows its attributes' JS, its SDK
  and its wire. Browser behaviour is in resources/public/lib/js/mpa.js.

  A page is hiccup. An element's data-* attributes say what the browser does, as JS that Datastar
  runs: (post path data) is the JS that sends Clojure data, and (data request) is that data in the
  handler. The handler answers with (respond request effects): hiccup that Datastar morphs into
  the page, signals, a toast. A page that changes by itself has a (connect path) element, which
  opens a (stream ...) that the server keeps and calls send! on.

  Data: a value that only the browser has is (js \"el.value\"), a JS expression. Data that an
  element's handlers share goes on the element once, as (edn data) in a data-* attribute, for an
  mpa.js action to send.

  Signals: state the browser keeps, as $name in an attribute's JS. Datastar sends a page's signals
  with every request, and (signals request) reads them. A signal that only the browser uses has a
  name that starts with _, which Datastar doesn't send: :data-signals:_chat-hi is $_chatHi. In JS
  write $x - 1 with the spaces: a - right after a signal's name is read as part of the name."
  (:require
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [ring.middleware.cookies :as cookies]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [starfederation.datastar.clojure.brotli :as brotli]
   [taoensso.timbre :as timbre]
   [web.pages.next.html :refer [html]]
   [web.utils :refer [html-response]]))

;;; What a page writes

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
  "x as EDN text for the page, which data reads. Its strings are in single quotes, which read as
  they are in the browser's inspector and in a Clojure string: a double quote there is &quot; and
  \\\"."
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
  "JS that POSTs data to path, see template, with the CSRF header, by mpa.js's @send."
  ([path] (post path nil))
  ([path data]
   (str "@send('" path "'" (when (some? data) (str ", " (template data))) ")")))

(defn post-form
  "JS that POSTs the fields of the element's form to path, with the CSRF header, by mpa.js's
  @sendForm. The handler reads them in :params."
  [path]
  (str "@sendForm('" path "')"))

(defn callbacks
  "A JS object of functions, for an mpa.js action to call: m is name to JS, which is a request most
  of the time. Each function has one argument, x, for a value that the action has: (js \"x\") in a
  request's data. A name whose JS is nil is left out."
  [m]
  (str "{" (str/join ", " (for [[k code] m :when code] (str (name k) ": x => (" code ")"))) "}"))

(defn connect
  "The element that opens the stream at path when the page shows, and again whenever it drops. A
  stream closes while its tab is hidden, unless :when-hidden."
  ([path] (connect path nil))
  ([path {:keys [when-hidden]}]
   [:div {:data-init (str "@get('" path "', {retry: 'always', retryMaxCount: Infinity"
                          (when when-hidden ", openWhenHidden: true") "})")}]))

(defn signal
  "The name of a signal that only the browser uses, from keys: (signal :admin :news-msg) is
  \"_adminNewsMsg\"."
  [k & ks]
  (str "_" (name k)
       (str/join (for [k ks]
                   (if (keyword? k)
                     (str/join (map str/capitalize (str/split (name k) #"-")))
                     (str k))))))

(defn typed
  "Attrs of an input whose text is in signal, sent after the user stops typing for 300 ms.
  (request text) is the JS that sends it."
  [signal request]
  {:data-bind signal
   :data-on:input__debounce.300ms (request (js (str "$" signal)))})

(defn submit-text
  "JS that sends the text in signal, unless it's blank, then clears it. (request text) is the JS
  that sends it."
  [signal request]
  (str "$" signal ".trim() && (" (request (js (str "$" signal))) ", $" signal " = '')"))

(defn disabled-while-blank
  "Attrs of a button that is disabled while the text in signal is blank."
  [signal]
  (let [blank (str "!$" signal ".trim()")]
    {:data-attr:disabled blank :data-class:disabled blank}))

(defn follow
  "Attrs of a list that stays at its end while content is added, unless the user scrolled up, by
  mpa.js's @follow. pinned names the signal that says whether it's at its end. unseen, if given,
  names the one that counts the items added while it's not. @toEnd('selector') puts the list at
  its end."
  ([pinned] (follow pinned nil))
  ([pinned unseen]
   {:data-signals (str "{" pinned ": true" (when unseen (str ", " unseen ": 0")) "}")
    :data-init (str "@follow('" pinned "'" (when unseen (str ", '" unseen "'")) ")")}))

(defn play-sounds
  "JS that plays the sounds named, at volume, 0 to 1, by mpa.js's nr.sounds.play."
  [names volume]
  (str "nr.sounds.play(" (json/generate-string names) ", " volume ")"))

(def ^:dynamic *unhandled*
  "Called with a page and the element of its views that it has no handlers for. Logs it, once. Tests
  bind it to throw."
  (memoize (fn [page element] (timbre/warn "No /next handlers for" page "element" element))))

(defn unhandled
  "The default of a page's on: the element has no handlers, and renders without any."
  [page element]
  (*unhandled* page element)
  nil)

;;; What a handler reads

(defn data
  "The data a request sent, see template. mpa.js sends it as a: in the JSON body of a POST, next to
  the signals, and in the URL of a GET."
  [{:keys [body params]}]
  (some-> (or (when (map? body) (:a body)) (:a params)) double-quoted edn/read-string))

(defn signals
  "The signals a request came with, by keyword."
  [{{:keys [datastar]} :params body :body}]
  (cond
    datastar (json/parse-string datastar true)
    (map? body) (dissoc body :a)))

;;; What a handler answers

(defn toast
  "The hiccup of a toast, like the SPA's toastr ones. type is success, info, warning or error. It
  goes after :time-out ms, 3000 by default, 0 to stay, and with :close-button has a close button.
  The browser drops one that says the same as the last one, while any toast still shows."
  ([type content] (toast type content nil))
  ([type content {:keys [time-out close-button]}]
   [:div {:class (str "toast toast-" type)
          :aria-live (if (#{"success" "info"} type) "polite" "assertive")
          :data-time-out time-out
          :data-init "@toastShow()"
          :data-on:click "@toastHide()"}
    (when close-button
      [:button.toast-close-button {:type "button" :role "button"} "×"])
    [:div.toast-message content]]))

(defn send!
  "Sends effects to the browser of sse, a stream. An effect is a map. What it has is done in this
  order:

  :patch     hiccup. Datastar morphs each of its top elements into the page's element of the same
             id. With :selector, the hiccup goes to the element found by it instead, as :mode says:
             :inner, :append, :replace, :after and so on.
  :remove    a selector. Its elements leave the page.
  :signals   a map of signals to set, by name.
  :toast     a toast to show, as the args of toast: [type content].
  :script    JS to run.
  :redirect  a path for the browser to go to."
  [sse & effects]
  (doseq [{:keys [patch selector mode remove signals script redirect] toast-args :toast} effects]
    (when patch
      (d*/patch-elements! sse (html patch) (cond-> {}
                                             selector (assoc d*/selector selector)
                                             mode (assoc d*/patch-mode (name mode)))))
    (when remove
      (d*/remove-element! sse remove))
    (when signals
      (d*/patch-signals! sse (json/generate-string signals)))
    (when toast-args
      (d*/patch-elements! sse (html (apply toast toast-args))
                          {d*/selector "#toast-container" d*/patch-mode d*/pm-append}))
    (when script
      (d*/execute-script! sse script))
    (when redirect
      (d*/redirect! sse redirect))))

(defn- sse-response
  "hk-gen/->sse-response, brotli compressed when the browser accepts it."
  [request opts]
  (hk-gen/->sse-response
    request
    (assoc opts hk-gen/write-profile (if (re-find #"\bbr\b" (get-in request [:headers "accept-encoding"] ""))
                                       (brotli/->brotli-profile)
                                       hk-gen/basic-profile))))

(defn respond
  "The answer to a request: sends effects, see send!, and closes. The :cookies of an effect are set
  too."
  [request & effects]
  (let [cookies (apply merge (keep :cookies effects))]
    (sse-response request (cond-> {hk-gen/on-open (fn [sse] (d*/with-open-sse sse (apply send! sse effects)))}
                            cookies (assoc :headers (:headers (cookies/cookies-response {:cookies cookies})))))))

(defn stream
  "A response that stays open, for the server to send! on, see connect. While it's open, streams,
  an atom, has info at [username sse], so that a push finds the streams of a user. on-open and
  on-close get the sse, after it's added and removed."
  [{{:keys [username]} :user :as request} streams info {:keys [on-open on-close]}]
  (sse-response
    request
    {hk-gen/on-open (fn [sse]
                      (swap! streams assoc-in [username sse] info)
                      (when on-open (on-open sse)))
     hk-gen/on-close (fn [sse _]
                       (swap! streams (fn [s]
                                        (let [s (update s username dissoc sse)]
                                          (cond-> s (empty? (get s username)) (dissoc username)))))
                       (when on-close (on-close sse)))}))

(defn fragment
  "An HTML answer of content alone, for Datastar to patch into the page: at selector, with mode,
  when given."
  ([content] (fragment content nil))
  ([content {:keys [selector mode]}]
   (cond-> (html-response 200 (html content))
     selector (assoc-in [:headers "datastar-selector"] selector)
     mode (assoc-in [:headers "datastar-mode"] (name mode)))))
