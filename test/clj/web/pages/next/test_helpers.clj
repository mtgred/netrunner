(ns web.pages.next.test-helpers
  "What the tests of the /next pages share. Requiring game.test-framework loads the cards and the
  English texts, which the pages render."
  (:require
   [game.test-framework]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.protocols :as d*p]
   [web.app-state :as app-state]
   [web.data :as data]
   [web.pages.next.ds :as ds]))

(defn unhandled-throws
  "A fixture. A view element that the page has no handlers for fails the test."
  [f]
  (binding [ds/*unhandled* (fn [page element]
                             (throw (ex-info "No /next handlers for element" {:page page :element element})))]
    (f)))

(defn one-at-a-time
  "A fixture, for tests that replace a function: with-redefs does that for every thread, and test
  namespaces run in parallel."
  [f]
  (locking #'one-at-a-time
    (f)))

(defn with-news
  "Calls f with news as the site's news."
  [news f]
  (with-redefs [data/news (constantly news)]
    (f)))

(defn with-lobbies
  "Calls f with lobbies, by gameid, as the site's."
  [lobbies f]
  (with-redefs [app-state/app-state (atom {:lobbies lobbies})]
    (f)))

(defn on-page
  "request, from a page of its own. With k and state, the page's state k is that."
  ([request] (assoc-in request [:body :pageId] (str (random-uuid))))
  ([request k state] (doto (on-page request) (ds/page-state k state))))

(defn answer
  "The effects that handler answers request with, see ds/respond. data is the request's data, as
  ds/post sends it. The request's :body can have signals."
  ([handler request] (answer handler request nil))
  ([handler request data]
   (with-redefs [ds/respond (fn [_ & effects] (vec effects))]
     (handler (cond-> request (some? data) (assoc-in [:body :data] (ds/edn data)))))))

(defn- recording-sse
  "An open stream that keeps the data lines of each event sent to it in sent, an atom."
  [sent]
  (reify d*p/SSEGenerator
    (send-event! [_ _ data-lines _] (swap! sent conj (apply str data-lines)) true)
    (get-lock [_] (Object.))
    (close-sse! [_] true)
    (sse-gen? [_] true)))

(defn with-sent
  "Calls f with sent, an atom of the text of each event that handler's answer to request sends. A
  stream stays open while f runs."
  [handler request f]
  (let [sent (atom [])
        sse (recording-sse sent)
        {on-open hk-gen/on-open on-close hk-gen/on-close :or {on-close (constantly nil)}}
        (with-redefs [hk-gen/->sse-response (fn [_ opts] opts)]
          (handler request))]
    (on-open sse)
    (try
      (f sent)
      (finally (on-close sse nil)))))
