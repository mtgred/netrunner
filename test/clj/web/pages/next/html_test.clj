(ns web.pages.next.html-test
  (:require
   [clojure.test :refer [deftest is]]
   [web.pages.next.html :refer [html]]))

(deftest a-field-has-the-value-that-the-server-gives-it
  (is (= "<select autocomplete=\"off\"><option value=\"a\">A</option><option selected=\"selected\" value=\"b\">B</option></select>"
         (html [:select {:value "b"} [:option {:value "a"} "A"] [:option {:value "b"} "B"]])))
  (is (= "<input autocomplete=\"off\" checked=\"checked\" type=\"checkbox\" />" (html [:input {:type "checkbox" :checked true}])))
  (is (= "<input autocomplete=\"off\" type=\"checkbox\" />" (html [:input {:type "checkbox" :checked false}])))
  (is (= "<textarea>text</textarea>" (html [:textarea {:value "text"}]))))
