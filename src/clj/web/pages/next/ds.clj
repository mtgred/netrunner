(ns web.pages.next.ds
  "Datastar for the /next pages, in the order of a click: what a page writes, what its handler reads
  and answers, and what the server sends by itself. README.md shows them at work. What the browser
  does is in resources/public/lib/js/mpa.js."
  (:require
   [cheshire.core :as json]
   [clojure.core.cache.wrapped :as cache]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [ring.middleware.cookies :as cookies]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [starfederation.datastar.clojure.brotli :as brotli]
   [taoensso.timbre :as timbre]
   [web.pages.next.html :refer [html]]))

;;; What a page writes

(defn js
  "A value the browser fills in when it sends the data: what the JS expression gives, a string,
  number or boolean. In a request's data only, see post."
  [expr]
  (when (re-find #"[{}`]" expr)
    (throw (ex-info "A browser value can't hold { } or `, which would end its place in the data" {:js expr})))
  (tagged-literal 'js expr))

(defn edn
  "x as EDN text for a data-* attribute, which an mpa.js action sends in a request's data. Its
  strings are in single quotes, which read as they are in the browser's inspector: a double quote
  there is &quot;."
  [x]
  (str/replace (pr-str x) #"\\.|['\"]" #(case % "\"" "'" ("'" "\\'") "\\u0027" %)))

(defn template
  "data as EDN text, see edn, in a JS template that the browser fills in with the values of js."
  [data]
  (let [text #(if (tagged-literal? %)
                (str "${@edn(" (:form %) ")}")
                (str/replace (edn %) #"[\\`$]" (fn [c] (str "\\" c))))]
    ;; pr-str writes a symbol as it is.
    (str "`" (pr-str (walk/postwalk #(if (coll? %) % (symbol (text %))) data)) "`")))

(defn post
  "JS that POSTs data to path, see template, with the CSRF header, by mpa.js's @send."
  ([path] (post path nil))
  ([path data]
   (str "@send('" path "'" (when (some? data) (str ", " (template data))) ")")))

(defn act
  "JS that POSTs action k, with data, to the page's own URL, by mpa.js's @act. The page's
  act-handler reads it as {:action k ...}."
  ([k] (act k nil))
  ([k data] (str "@act(" (template (merge {:action k} data)) ")")))

(defn post-form
  "JS that POSTs the fields of the element's form to path, with the CSRF header, by mpa.js's
  @sendForm. The handler reads them in :params."
  [path]
  (str "@sendForm('" path "')"))

(defn by-key
  "JS for a key event: runs what keys has for the key, by mpa.js's @byKey. keys is a map of JS by the
  key's name: \"Enter\", \"+\", or \"Ctrl+ArrowLeft\" and \"Shift+ArrowLeft\" with one held. A key whose
  JS is nil does nothing."
  [keys]
  (str "@byKey({" (str/join ", " (for [[k js] keys :when js] (str "'" k "': () => { " js " }"))) "})"))

(defn connect
  "The element that opens the stream at path when the page shows, and again whenever it drops. A
  stream closes when its tab is hidden, and opens again when it shows: what a user can see is up to
  date. The id keeps the element, and so its stream, when the page is sent again."
  [path]
  [:div {:id path
         :data-init (str "const open = () => @get('" path "', {retry: 'always', retryMaxCount: Infinity}); "
                         "document.hidden ? document.addEventListener('visibilitychange', open, {once: true}) : open()")}])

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
  "Attrs of an input whose text is in signal, and changes the page as it's typed. (request text) is
  the JS that sends it, 300 ms after the last key. The user may click before that, so an action that
  needs the text sends it too. The answer leaves the input as it is, since the user may have typed
  more by then: change its text by the signal."
  [signal request]
  {:data-bind signal
   :data-ignore-morph ""
   :data-on:input__debounce.300ms (request (js (str "$" signal)))})

(defn submit-text
  "JS that sends the text in signal, unless it's blank, then clears it. (request text) is the JS
  that sends it."
  [signal request]
  (str "if ($" signal ".trim()) { " (request (js (str "$" signal))) "; $" signal " = '' }"))

(defn disabled-while-blank
  "Attrs of a button that is disabled while the text in signal is blank."
  [signal]
  (let [blank (str "!$" signal ".trim()")]
    {:data-attr:disabled blank :data-class:disabled blank}))

(defn follow
  "Attrs of a list that stays at its end while content is added, unless the user scrolled up, by
  mpa.js's @follow. pinned names the signal that says whether it's at its end: set it to true to go
  there. unseen, if given, names the one that counts the items added while it's not."
  ([pinned] (follow pinned nil))
  ([pinned unseen]
   {:data-init (str "@follow('" pinned "'" (when unseen (str ", '" unseen "'")) ")")
    :data-effect (str "if ($" pinned ") { el.scrollTop = el.scrollHeight" (when unseen (str "; $" unseen " = 0")) " }")}))

(defn play-sounds
  "JS that plays the sounds named, at volume, 0 to 100."
  [names volume]
  (str "nr.playSounds(" (json/generate-string names) ", " (/ volume 100.0) ")"))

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
  "The data that the request was sent with, see post."
  [{:keys [body]}]
  (some-> (when (map? body) (:data body)) (str/replace "'" "\"") edn/read-string))

(defn signals
  "The signals a request came with, by keyword."
  [{{:keys [datastar]} :params body :body}]
  (cond
    datastar (json/parse-string datastar true)
    (map? body) (dissoc body :data)))

;;; What the server knows of a page

(defonce ^{:private true :doc "The atoms of page-state: the 20000 used last, of 500 bytes when empty."}
  page-states (cache/lru-cache-factory {} :threshold 20000))

(defn page-state
  "The atom k of the request's page, which starts as init. It's for the page what an r/atom is for a
  component of the SPA: another tab has its own, and it's gone when the page loads again. The page's
  requests have its id, in the signal $pageId. The one that loads it has none, and gets a new atom."
  [{:keys [user] :as request} k init]
  (if-let [page-id (:pageId (signals request))]
    (cache/lookup-or-miss page-states [(:username user) page-id k] (fn [_] (atom init)))
    (atom init)))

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

(defn- events
  "The SDK's calls that send an effect, see respond, each as its fn and args. Renders the hiccup."
  [{:keys [page patch selector mode signals script redirect] toast-args :toast}]
  (cond-> []
    page (conj [d*/patch-elements! (html page) {d*/selector "#page" d*/patch-mode d*/pm-inner}])
    patch (conj [d*/patch-elements! (html patch) (cond-> {}
                                                   selector (assoc d*/selector selector)
                                                   mode (assoc d*/patch-mode (name mode)))])
    signals (conj [d*/patch-signals! (json/generate-string signals)])
    toast-args (conj [d*/patch-elements! (html (apply toast toast-args))
                      {d*/selector "#toast-container" d*/patch-mode d*/pm-append}])
    script (conj [d*/execute-script! script])
    redirect (conj [d*/redirect! redirect])))

(defn- send!
  "Sends events. Returns false when the browser is gone."
  [sse events]
  (reduce (fn [_ [f & args]] (apply f sse args)) true events))

(defn- sse-response
  "hk-gen/->sse-response, brotli compressed when the browser accepts it."
  [request opts]
  (hk-gen/->sse-response
    request
    (assoc opts hk-gen/write-profile (if (re-find #"\bbr\b" (get-in request [:headers "accept-encoding"] ""))
                                       ;; An open stream keeps its window, 1 MB. A page must fit
                                       ;; in it, for a push to be as small as what changed.
                                       (brotli/->brotli-profile :window-size 20)
                                       hk-gen/basic-profile))))

(defn respond
  "The answer to a request: what the browser does with effects, in order. An effect is a map, or nil
  for nothing. What it has is done in this order:

  :page      hiccup. The new page, morphed into the one shown.
  :patch     hiccup of a part of the page. Each of its top elements is morphed into the page's
             element of the same id. With :selector, it goes to the element found by it, as :mode
             says: :inner, :append, :replace, :after and so on.
  :signals   a map of signals to set, by name.
  :toast     a toast to show, as the args of toast: [type content].
  :script    JS to run.
  :redirect  a path for the browser to go to.
  :cookies   cookies to set, as ring's :cookies."
  [request & effects]
  (let [events (into [] (mapcat events) effects)
        cookies (apply merge (keep :cookies effects))]
    (sse-response request (cond-> {hk-gen/on-open (fn [sse] (d*/with-open-sse sse (send! sse events)))}
                            cookies (assoc :headers (:headers (cookies/cookies-response {:cookies cookies})))))))

;;; What the server sends by itself

(defonce ^{:private true
           :doc "The open streams: each sse with its :page, the :request that opened it, that
  request's thread :bindings, which have the language and the time zone, and its :effect, see stream."}
  streams (atom {}))

(defn- username-of [{:keys [request]}]
  (get-in request [:user :username]))

(defn- send-effect!
  "Sends sse, a stream, what (effect request) gives. Locked from the render on, so that an older page
  never comes after a newer one. The stream ends with a :redirect, which would start again, and when
  the browser is gone: one that left while the stream opened had its on-close before."
  [sse {:keys [request bindings]} effect]
  (try
    (locking sse
      (when (contains? @streams sse)
        (with-bindings bindings
          (let [{:keys [redirect] :as sent} (effect request)]
            (when (or (false? (send! sse (events sent))) redirect)
              (swap! streams dissoc sse))))))
    (catch Exception e
      (timbre/error e "next push failed"))))

(defn stream
  "The answer to connect: a response that stays open. When it opens, and at every push! of page, a
  key, it sends (effect request): an effect, see respond, or nil for nothing."
  [request page effect]
  (let [stream {:page page :request request :bindings (get-thread-bindings) :effect effect}]
    (sse-response
      request
      {hk-gen/on-open (fn [sse]
                        (swap! streams assoc sse stream)
                        (send-effect! sse stream effect))
       hk-gen/on-close (fn [sse _]
                         (swap! streams dissoc sse))})))

(defn viewers
  "The usernames of the users who have page open."
  [page]
  (set (keep #(when (= page (:page %)) (username-of %)) (vals @streams))))

(defn push!
  "Sends page, see stream, again to those of usernames who have it open, or to every signed-in user
  who does. With effect, sends what that gives instead."
  ([page] (push! page (viewers page)))
  ([page usernames] (push! page usernames nil))
  ([page usernames effect]
   (let [to? (set usernames)]
     (doseq [[sse stream] @streams
             :when (and (= page (:page stream)) (to? (username-of stream)))]
       (send-effect! sse stream (or effect (:effect stream)))))))

(defn set-option!
  "Sets option k of the user in their open streams: each has the user as of when it opened."
  [username k v]
  (swap! streams update-vals #(cond-> % (= username (username-of %)) (assoc-in [:request :user :options k] v))))
