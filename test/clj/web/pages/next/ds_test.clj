(ns web.pages.next.ds-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [ring.util.codec :refer [form-decode-str]]
   [web.pages.next.ds :as ds]))

(defn- encode-uri-component [s]
  (str/replace (java.net.URLEncoder/encode ^String s "UTF-8") "+" "%20"))

(defn- sent
  "The data a handler reads from the post JS, once the browser filled the template's ${} from
  values, a map of JS expression to value, and @send encoded it."
  [post-js values]
  (let [[_ template] (re-find #"(?s)^@send\('/next/x', `(.*)`\)$" post-js)
        text (str/replace template #"(?s)\\(.)|\$\{([^{}]*)\}"
                          (fn [[_ escaped code]]
                            (or escaped
                                (if-let [[_ expr] (re-matches #"JSON\.stringify\((.*)\)" code)]
                                  (json/generate-string (get values expr))
                                  (get values code)))))]
    (ds/data {:params {:a (form-decode-str (encode-uri-component text))}})))

(deftest post-test
  (testing "no data"
    (is (= "@send('/next/x')" (ds/post "/next/x")))
    (is (nil? (ds/data {:params {}}))))
  (testing "the data shows as it is"
    (is (= "@send('/next/x', `{:command 'run', :args {:server 'HQ'}}`)"
           (ds/post "/next/x" {:command "run" :args {:server "HQ"}}))))
  (testing "data is read back as it was"
    (doseq [data [{:command "run" :args {:server "R&D"}}
                  {:card {:cid "a-1" :zone [:hand] :host {:cid "b"}} :n 1 :ok? true :none nil}
                  {:msg "50% + \"quotes\" 'single' \\ é 🙂"}
                  {:msg "a `tick` $signal ${x} @post('/y') \\$ \\` \n line"}
                  {:title "Aesop's Pawnshop" :say "\"it's\" \\' \\\\" :empty "" :at #inst "2026-01-01"}
                  [:deck :corp]]]
      (is (= data (sent (ds/post "/next/x" data) nil)))))
  (testing "browser values"
    (doseq [value [true 3 -1.5 "plain" "a \"quoted\" 'one' \\ + & ` $x ${y} é 🙂\n"]]
      (is (= {:key :k :value value :after [1]}
             (sent (ds/post "/next/x" {:key :k :value (ds/js "el.value") :after [1]}) {"el.value" value}))))
    (is (= {:a 1 :b "two"}
           (sent (ds/post "/next/x" {:a (ds/js "x") :b (ds/js "y")}) {"x" 1 "y" "two"}))))
  (testing "EDN text from the browser goes in as it is"
    (is (= "@send('/next/x', `{:card ${el.dataset.card}}`)"
           (ds/post "/next/x" {:card (ds/js-edn "el.dataset.card")})))
    (is (= {:card {:cid "a" :zone [:hand]}}
           (sent (ds/post "/next/x" {:card (ds/js-edn "el.dataset.card")})
                 {"el.dataset.card" (ds/edn {:cid "a" :zone [:hand]})}))))
  (testing "strings are in single quotes in the page, and in either quotes in a request"
    (is (= "{:title 'Aesop\\'s \"Pawnshop\"'}" (ds/edn {:title "Aesop's \"Pawnshop\""})))
    (is (= {:a "it's" :b "say \"hi\""} (ds/data {:params {:a "{:a \"it's\" :b 'say \"hi\"'}"}})))
    (is (thrown? clojure.lang.ExceptionInfo (ds/edn [(symbol "it's") (symbol "it's")])))
    (let [long-text (apply str (repeat 20000 "a'b\"c\\ "))]
      (is (= {:m long-text} (ds/data {:params {:a (ds/edn {:m long-text})}})))))
  (testing "more options"
    (is (= "@send('/next/x', null, {payload: {chat: $_chat}})"
           (ds/post "/next/x" nil {:payload "{chat: $_chat}"}))))
  (testing "data can't hold the character that marks browser values"
    (is (thrown? clojure.lang.ExceptionInfo (ds/post "/next/x" {:msg "a\u0000b"}))))
  (testing "a browser value can't hold what would end the template's ${}"
    (is (thrown? clojure.lang.ExceptionInfo (ds/post "/next/x" {:v (ds/js "{a: 1}.a")})))
    (is (thrown? clojure.lang.ExceptionInfo (ds/post "/next/x" {:v (ds/js "`a`")})))))

(deftest signals-test
  (is (= {:page 2 :searchQuery "a"} (ds/signals {:params {:datastar "{\"page\":2,\"searchQuery\":\"a\"}"}})))
  (is (= {:page 2} (ds/signals {:params {} :body {:page 2}})))
  (is (nil? (ds/signals {:params {}}))))
