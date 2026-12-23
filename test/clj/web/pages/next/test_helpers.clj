(ns web.pages.next.test-helpers
  (:require
   [starfederation.datastar.clojure.protocols :as d*p]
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

(defn answer
  "The effects that handler answers request with, see ds/respond. data is the request's data, as
  ds/post sends it."
  ([handler request] (answer handler request nil))
  ([handler request data]
   (with-redefs [ds/respond (fn [_ & effects] (vec effects))]
     (handler (cond-> request (some? data) (assoc :body {:a (pr-str data)}))))))

(defn recording-sse
  "A stream for ds/send! that keeps the data lines of each event sent to it in sent, an atom."
  [sent]
  (reify d*p/SSEGenerator
    (send-event! [_ _ data-lines _] (swap! sent conj (apply str data-lines)) true)
    (get-lock [_] (Object.))
    (close-sse! [_] true)
    (sse-gen? [_] true)))
