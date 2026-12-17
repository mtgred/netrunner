(ns ^:eftest/synchronized web.pages.next.ds-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [web.pages.next.ds :as ds]
   [web.pages.next.test-helpers :refer [recording-sse]]))

(defn- sent
  "The data a handler reads from the post JS, once the browser filled the template's ${} from
  values, a map of JS expression to value, and @send put it in the request's body."
  [post-js values]
  (let [[_ template] (re-find #"(?s)^@send\('/next/x', `(.*)`\)$" post-js)
        text (str/replace template #"(?s)\\(.)|\$\{([^{}]*)\}"
                          (fn [[_ escaped code]]
                            (or escaped
                                (let [[_ expr] (re-matches #"JSON\.stringify\((.*)\)" code)]
                                  (json/generate-string (get values expr))))))]
    (ds/data {:body (json/parse-string (json/generate-string {:a text}) true)})))

(deftest post-test
  (testing "no data"
    (is (= "@send('/next/x')" (ds/post "/next/x")))
    (is (nil? (ds/data {:params {} :body {}})))
    (is (nil? (ds/data {:params {} :body (java.io.ByteArrayInputStream. (byte-array 0))}))))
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
  (testing "strings are in single quotes in the page, and in either quotes in a request"
    (is (= "{:title 'Aesop\\'s \"Pawnshop\"'}" (ds/edn {:title "Aesop's \"Pawnshop\""})))
    (is (= {:a "it's" :b "say \"hi\""} (ds/data {:body {:a "{:a \"it's\" :b 'say \"hi\"'}"}})))
    (is (thrown? clojure.lang.ExceptionInfo (ds/edn [(symbol "it's") (symbol "it's")])))
    (let [long-text (apply str (repeat 20000 "a'b\"c\\ "))]
      (is (= {:m long-text} (ds/data {:body {:a (ds/edn {:m long-text})}})))))
  (testing "a GET has its data in the URL"
    (is (= {:title "Hedge Fund"} (ds/data {:params {:a "{:title 'Hedge Fund'}"}}))))
  (testing "data can't hold the character that marks browser values"
    (is (thrown? clojure.lang.ExceptionInfo (ds/post "/next/x" {:msg "a\u0000b"}))))
  (testing "a browser value can't hold what would end the template's ${}"
    (is (thrown? clojure.lang.ExceptionInfo (ds/post "/next/x" {:v (ds/js "{a: 1}.a")})))
    (is (thrown? clojure.lang.ExceptionInfo (ds/post "/next/x" {:v (ds/js "`a`")})))))

(deftest signals-test
  (is (= {:page 2 :searchQuery "a"} (ds/signals {:params {:datastar "{\"page\":2,\"searchQuery\":\"a\"}"}})))
  (is (= {:page 2} (ds/signals {:params {} :body {:page 2 :a "{:action :save}"}})) "without the request's data")
  (is (nil? (ds/signals {:params {}}))))

(deftest attrs-test
  (is (= "_adminNewsMsg" (ds/signal :admin :news-msg)))
  (is (= "_acctChatMessages3" (ds/signal :acct :chat-messages 3)))
  (let [say #(ds/post "/next/x" {:text %})]
    (is (= {:data-bind "_msg"
            :data-on:input__debounce.300ms "@send('/next/x', `{:text ${JSON.stringify($_msg)}}`)"}
           (ds/typed "_msg" say)))
    (is (= "$_msg.trim() && (@send('/next/x', `{:text ${JSON.stringify($_msg)}}`), $_msg = '')"
           (ds/submit-text "_msg" say))))
  (is (= {:data-attr:disabled "!$_msg.trim()" :data-class:disabled "!$_msg.trim()"}
         (ds/disabled-while-blank "_msg")))
  (is (= {:data-signals "{_pinned: true, _unseen: 0}" :data-init "@follow('_pinned', '_unseen')"}
         (ds/follow "_pinned" "_unseen")))
  (is (= {:data-signals "{_pinned: true}" :data-init "@follow('_pinned')"} (ds/follow "_pinned")))
  (is (= "{close: x => (@send('/next/x')), say: x => (@send('/next/x', `{:msg ${JSON.stringify(x)}}`))}"
         (ds/callbacks {:close (ds/post "/next/x") :none nil :say (ds/post "/next/x" {:msg (ds/js "x")})})))
  (is (= [:div {:data-init "@get('/next/x/stream', {retry: 'always', retryMaxCount: Infinity, openWhenHidden: true})"}]
         (ds/connect "/next/x/stream" {:when-hidden true}))))

(deftest send-test
  (let [sent (atom [])]
    (ds/send! (recording-sse sent)
              {:redirect "/next/play" :script "x()" :toast ["info" "Hi"] :signals {:_n 1}
               :remove "#old" :patch [:div#a "A"]}
              {:patch [:li "B"] :selector "#list" :mode :append})
    (is (= 7 (count @sent)))
    (is (every? identity (map re-find
                              [#"^elements <div id=\"a\">A</div>$"
                               #"^selector #oldmode remove$"
                               #"^signals \{\"_n\":1\}$"
                               #"^selector #toast-containermode append.*toast-info.*Hi"
                               #"x\(\)"
                               #"/next/play"
                               #"^selector #listmode appendelements <li>B</li>$"]
                              @sent))
        "the parts of an effect go in a fixed order, and the effects in the order given")))

(deftest stream-test
  (let [streams (atom {})
        opts (atom nil)
        seen (atom [])]
    (with-redefs [hk-gen/->sse-response (fn [_ o] (reset! opts o))]
      (ds/stream {:user {:username "u"}} streams {:viewer 1}
                 {:on-open #(swap! seen conj [:open % @streams])
                  :on-close #(swap! seen conj [:close % @streams])}))
    ((get @opts hk-gen/on-open) :sse)
    (is (= {"u" {:sse {:viewer 1}}} @streams))
    ((get @opts hk-gen/on-close) :sse nil)
    (is (= {} @streams))
    (is (= [[:open :sse {"u" {:sse {:viewer 1}}}] [:close :sse {}]] @seen)
        "on-open runs after the stream is added, on-close after it's removed")))
