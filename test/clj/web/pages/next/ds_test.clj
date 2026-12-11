(ns web.pages.next.ds-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [ring.util.codec :refer [form-decode-str]]
   [web.pages.next.ds :as ds]))

(def ^:private headers
  "{headers: {'X-CSRF-Token': document.getElementById('sente-csrf-token').dataset.csrfToken}}")

(defn- encode-uri-component [s]
  (str/replace (java.net.URLEncoder/encode ^String s "UTF-8") "+" "%20"))

(defn- sent
  "The data a handler reads from the post JS, once the browser put values in for the js expressions."
  [post-js values]
  (let [[_ query] (re-find #"^@post\('[^?']*\?a=(.*)', \{headers: " post-js)
        filled (reduce (fn [q [expr value]]
                         (str/replace q (str "' + encodeURIComponent(JSON.stringify(" expr ")) + '")
                                      (encode-uri-component (json/generate-string value))))
                       query values)]
    (ds/data {:params {:a (form-decode-str filled)}})))

(deftest post-test
  (testing "no data"
    (is (= (str "@post('/next/x', " headers ")") (ds/post "/next/x")))
    (is (nil? (ds/data {:params {}}))))
  (testing "data is read back as it was"
    (doseq [data [{:command "run" :args {:server "R&D"}}
                  {:card {:cid "a-1" :zone [:hand] :host {:cid "b"}} :n 1 :ok? true :none nil}
                  {:msg "50% + \"quotes\" 'single' \\ é 🙂"}
                  [:deck :corp]]]
      (is (= data (sent (ds/post "/next/x" data) nil)))))
  (testing "browser values"
    (doseq [value [true 3 -1.5 "plain" "a \"quoted\" 'one' \\ + & é 🙂\n"]]
      (is (= {:key :k :value value :after [1]}
             (sent (ds/post "/next/x" {:key :k :value (ds/js "el.value") :after [1]}) {"el.value" value}))))
    (is (= {:a 1 :b "two"}
           (sent (ds/post "/next/x" {:a (ds/js "x") :b (ds/js "y")}) {"x" 1 "y" "two"}))))
  (testing "EDN text from the browser goes in as it is"
    (is (str/includes? (ds/post "/next/x" {:card (ds/js-edn "evt.dataTransfer.getData('card')")})
                       "?a=%7B%3Acard%20' + encodeURIComponent(evt.dataTransfer.getData('card')) + '%7D'")))
  (testing "more options"
    (is (str/ends-with? (ds/post "/next/x" nil {:payload "{chat: $_chat}"})
                        "dataset.csrfToken}, payload: {chat: $_chat}})")))
  (testing "data can't hold the character that marks browser values"
    (is (thrown? clojure.lang.ExceptionInfo (ds/post "/next/x" {:msg "a\u0000b"})))))

(deftest signals-test
  (is (= {:page 2 :searchQuery "a"} (ds/signals {:params {:datastar "{\"page\":2,\"searchQuery\":\"a\"}"}})))
  (is (= {:page 2} (ds/signals {:params {} :body {:page 2}})))
  (is (nil? (ds/signals {:params {}}))))
