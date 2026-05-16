(ns trace-clj.parser-test
  (:require [clojure.test :refer [deftest is testing]]
            [trace-clj.parser :as parser]))

(deftest bit-to-tree-test
  (testing "single bits map to the expected tree booleans"
    (is (= 'n
           (parser/bit-to-tree 0)))
    (is (= '(n n)
           (parser/bit-to-tree 1)))))

(deftest binary-list-to-tree-test
  (testing "bit lists become nested tree lists"
    (is (= 'n
           (parser/binary-list-to-tree '())))
    (is (= '(n n (n (n n) n))
           (parser/binary-list-to-tree '(0 1))))
    (is (= '(n (n n) (n n (n (n n) n)))
           (parser/binary-list-to-tree '(1 0 1))))))

(deftest dec-to-tree-test
  (testing "natural numbers use least-significant-bit-first list encoding"
    (is (= 'n
           (parser/dec-to-tree 0)))
    (is (= '(n n (n (n n) (n n (n (n n) (n n (n (n n) n))))))
           (parser/dec-to-tree 42)))))

(deftest read-expr-int-test
  (testing "parser AST integers round-trip as decimal integers"
    (is (= 42
           (parser/read-expr [:int [\4 \2]])))))
