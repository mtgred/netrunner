(ns web.pages.next.test-helpers
  (:require
   [web.pages.next.ds :as ds]))

(defn unhandled-throws
  "A fixture. A view element that the page has no handlers for fails the test."
  [f]
  (binding [ds/*unhandled* (fn [page element]
                             (throw (ex-info "No /next handlers for element" {:page page :element element})))]
    (f)))
