(ns web.pages.next.ds-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [jinteki.i18n :as i18n]
   [starfederation.datastar.clojure.api :as d*]
   [web.pages.next.ds :as ds]
   [web.pages.next.test-helpers :refer [one-at-a-time with-sent]]))

(use-fixtures :each one-at-a-time)

(defn- sent
  "The data a handler reads from the post JS, once the browser filled the template's ${} from
  values, a map of JS expression to value, as mpa.js's @edn does, and @send put it in the request's
  body."
  [post-js values]
  (let [[_ template] (re-find #"(?s)^@send\('/next/x', `(.*)`\)$" post-js)
        text (str/replace template #"(?s)\\(.)|\$\{@edn\(([^{}]*)\)\}"
                          (fn [[_ escaped expr]]
                            (or escaped
                                (str/replace (json/generate-string (get values expr)) "'" "\\u0027"))))]
    (ds/data {:body (json/parse-string (json/generate-string {:data text}) true)})))

(deftest post-test
  (testing "no data"
    (is (= "@send('/next/x')" (ds/post "/next/x")))
    (is (nil? (ds/data {:params {} :body {}})))
    (is (nil? (ds/data {:params {} :body (java.io.ByteArrayInputStream. (byte-array 0))}))))
  (testing "the data shows as it is"
    (is (= "@send('/next/x', `{:command 'run', :args {:server 'HQ'}}`)"
           (ds/post "/next/x" {:command "run" :args {:server "HQ"}})))
    (is (= "@act(`{:action :run, :server 'HQ'}`)" (ds/act :run {:server "HQ"})))
    (is (= "@act(`{:action :save}`)" (ds/act :save))))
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
  (testing "strings are in single quotes in the page"
    (is (= "{:title 'Aesop\\u0027s \\\"Pawnshop\\\"'}" (ds/edn {:title "Aesop's \"Pawnshop\""})))
    (let [long-text (apply str (repeat 20000 "a'b\"c\\ "))]
      (is (= {:m long-text} (ds/data {:body {:data (ds/edn {:m long-text})}})))))
  (testing "a browser value can't hold what would end the template's ${}"
    (is (thrown? clojure.lang.ExceptionInfo (ds/js "{a: 1}.a")))
    (is (thrown? clojure.lang.ExceptionInfo (ds/js "`a`"))))
  (testing "a request can't have the server write a browser value"
    (is (thrown? RuntimeException (ds/data {:body {:data "{:v #js 'alert(1)'}"}})))))

(deftest signals-test
  (is (= {:page 2 :searchQuery "a"} (ds/signals {:params {:datastar "{\"page\":2,\"searchQuery\":\"a\"}"}})))
  (is (= {:page 2} (ds/signals {:params {} :body {:page 2 :data "{:action :save}"}})) "without the request's data")
  (is (nil? (ds/signals {:params {}}))))

(deftest page-state-test
  (let [page {:user {:username "u"} :body {:pageId (str (random-uuid))}}
        stream {:user {:username "u"} :params {:datastar (json/generate-string (:body page))}}
        state #(ds/page-state % ::x {:n 0})]
    (swap! (state page) update :n inc)
    (is (= {:n 1} @(state page)) "the page's next request finds it")
    (is (= {:n 1} @(state stream)))
    (is (= {:n 0} @(state (assoc page :body {:pageId "another"}))) "another tab has its own")
    (is (= {:n 0} @(state (dissoc page :body))) "a page that loads starts anew")
    (is (= {:n 0} @(state (assoc page :user {:username "v"}))) "it's for its user only")
    (is (= :other @(ds/page-state page ::y :other)) "a page can have more than one")))

(deftest attrs-test
  (is (= "_adminNewsMsg" (ds/signal :admin :news-msg)))
  (is (= "_acctChatMessages3" (ds/signal :acct :chat-messages 3)))
  (let [say #(ds/post "/next/x" {:text %})]
    (is (= {:data-bind "_msg"
            :data-ignore-morph ""
            :data-on:input__debounce.300ms "@send('/next/x', `{:text ${@edn($_msg)}}`)"}
           (ds/typed "_msg" say)))
    (is (= "if ($_msg.trim()) { @send('/next/x', `{:text ${@edn($_msg)}}`); $_msg = '' }"
           (ds/submit-text "_msg" say))))
  (is (= {:data-attr:disabled "!$_msg.trim()" :data-class:disabled "!$_msg.trim()"}
         (ds/disabled-while-blank "_msg")))
  (is (= {:data-init "@follow('_pinned', '_unseen')"
          :data-effect "if ($_pinned) { el.scrollTop = el.scrollHeight; $_unseen = 0 }"}
         (ds/follow "_pinned" "_unseen")))
  (is (= {:data-init "@follow('_pinned')"
          :data-effect "if ($_pinned) { el.scrollTop = el.scrollHeight }"}
         (ds/follow "_pinned")))
  (is (= "@byKey({'c': () => { @send('/next/x') }, 'Ctrl+ArrowLeft': () => { $_n = 1; $_m = 2 }})"
         (ds/by-key {"c" (ds/post "/next/x") "d" nil "Ctrl+ArrowLeft" "$_n = 1; $_m = 2"})))
  (is (= [:div {:id "/next/x/stream"
                :data-init (str "const open = () => @get('/next/x/stream', {retry: 'always', retryMaxCount: Infinity}); "
                                "document.hidden ? document.addEventListener('visibilitychange', open, {once: true}) : open()")}]
         (ds/connect "/next/x/stream"))))

(deftest respond-test
  (with-sent
    #(ds/respond %
                 {:redirect "/next/play" :script "x()" :toast ["info" "Hi"] :signals {:_n 1}
                  :patch [:div#a "A"] :page [:p "Page"]}
                 nil
                 {:patch [:li "B"] :selector "#list" :mode :append})
    {}
    (fn [sent]
      (is (= 7 (count @sent)))
      (is (every? identity (map re-find
                                [#"^selector #pagemode innerelements <p>Page</p>$"
                                 #"^elements <div id=\"a\">A</div>$"
                                 #"^signals \{\"_n\":1\}$"
                                 #"^selector #toast-containermode append.*toast-info.*Hi"
                                 #"x\(\)"
                                 #"/next/play"
                                 #"^selector #listmode appendelements <li>B</li>$"]
                                @sent))
          "the parts of an effect go in a fixed order, and the effects in the order given")))
  (is (thrown? Exception (with-sent #(ds/respond % {:page [(fn [] (throw (ex-info "broken view" {})))]}) {} identity))
      "a page that can't render fails the request"))

(deftest stream-test
  (let [handler #(ds/stream % ::x (fn [{{:keys [username options]} :user}]
                                    {:page [:p username (:n options)]}))
        shown #(second (re-find #"<p>(.*)</p>" (peek @%)))
        check (fn [u v]
                (is (= ["u" "v"] (map shown [u v])) "the page, when it opens")
                (is (= #{"u" "v"} (ds/viewers ::x)))
                (testing "a push sends the page again"
                  (ds/push! ::x)
                  (ds/push! ::x ["u" "other"])
                  (ds/push! ::y)
                  (is (= [3 2] (map (comp count deref) [u v]))))
                (testing "or something else"
                  (ds/push! ::x ["u"] (constantly {:toast ["info" "Hi"]}))
                  (is (re-find #"toast-info" (peek @u)))
                  (ds/push! ::x ["u"] (constantly nil))
                  (is (= 4 (count @u))))
                (testing "a changed option"
                  (ds/set-option! "u" :n 9)
                  (ds/push! ::x)
                  (is (= ["u9" "v"] (map shown [u v]))))
                (testing "one that fails doesn't stop the others"
                  (ds/push! ::x ["u" "v"] (fn [{{:keys [username]} :user}]
                                            (if (= "u" username) (throw (ex-info "Broken" {})) {:page [:p "sent"]})))
                  (is (= ["u9" "sent"] (map shown [u v]))))
                (testing "a redirect is the last thing it sends"
                  (ds/push! ::x ["u"] (constantly {:redirect "/next/play"}))
                  (is (re-find #"/next/play" (peek @u)))
                  (ds/push! ::x)
                  (is (re-find #"/next/play" (peek @u)))
                  (is (= "v" (shown v))))
                (testing "a browser that is gone gets nothing more"
                  (with-redefs [d*/patch-elements! (constantly false)]
                    (ds/push! ::x))
                  (is (empty? (ds/viewers ::x)))))]
    (with-sent handler {:user {:username "u"}}
      (fn [u] (with-sent handler {:user {:username "v"}} (fn [v] (check u v)))))
    (is (= #{} (ds/viewers ::x)) "closed")))

(deftest a-stream-stays-in-its-language
  (let [handler #(ds/stream % ::x (fn [_] {:page [:p i18n/*language*]}))]
    (i18n/in-language {:options {:language "pt"}}
      (with-sent handler {:user {:username "u"}}
        (fn [sent]
          (i18n/in-language {:options {:language "fr"}} (ds/push! ::x))
          (is (every? #(re-find #"<p>pt</p>" %) @sent)))))))
