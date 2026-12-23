(ns nr.path)

(def ^:private base
  "Where the SPA is: /old, or the root when it was opened there."
  (if (re-find #"^/old(/|$)" (.-pathname js/location)) "/old" ""))

(defn path
  "The URL path of an SPA route."
  [route]
  (str base route))

(def origin
  "What the links to share start with."
  (str (.-origin js/location) base))
