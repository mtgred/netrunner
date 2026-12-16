(ns web.pages.next.test-helpers
  (:require
   [starfederation.datastar.clojure.protocols :as d*p]
   [web.pages.next.ds :as ds]))

(defn unhandled-throws
  "A fixture. A view element that the page has no handlers for fails the test."
  [f]
  (binding [ds/*unhandled* (fn [page element]
                             (throw (ex-info "No /next handlers for element" {:page page :element element})))]
    (f)))

(defn recording-sse
  "A stream for ds/send! that keeps the data lines of each event sent to it in sent, an atom."
  [sent]
  (reify d*p/SSEGenerator
    (send-event! [_ _ data-lines _] (swap! sent conj (apply str data-lines)) true)
    (get-lock [_] (Object.))
    (close-sse! [_] true)
    (sse-gen? [_] true)))
