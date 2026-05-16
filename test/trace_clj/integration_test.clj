(ns trace-clj.integration-test
  (:require [clojure.test :refer [deftest is testing]]
            [trace-clj.native-parser :as native-parser]
            [trace-clj.parser :as parser]))

(defn nested-app [lhs rhs]
  [:app lhs rhs])

(defn nested-app? [term]
  (and (vector? term)
       (= :app (first term))))

(defn app-lhs [term]
  (second term))

(defn app-rhs [term]
  (nth term 2))

(defn surface->nested [term]
  (cond (= term 'n)
        'n
        (and (seq? term)
             (= 'n (first term)))
        (reduce nested-app
                'n
                (map surface->nested (rest term)))
        :else
        (throw (ex-info "Expected compiled tree term"
                        {:term term}))))

(defn leaf? [term]
  (= term 'n))

(defn value? [term]
  (or (leaf? term)
      (and (nested-app? term)
           (leaf? (app-lhs term))
           (value? (app-rhs term)))
      (and (nested-app? term)
           (nested-app? (app-lhs term))
           (leaf? (app-lhs (app-lhs term)))
           (value? (app-rhs (app-lhs term)))
           (value? (app-rhs term)))))

(defn stem? [term]
  (and (nested-app? term)
       (leaf? (app-lhs term))
       (value? (app-rhs term))))

(defn stem-child [term]
  (app-rhs term))

(defn fork? [term]
  (and (nested-app? term)
       (stem? (app-lhs term))
       (value? (app-rhs term))))

(defn fork-left [term]
  (stem-child (app-lhs term)))

(defn fork-right [term]
  (app-rhs term))

(defn root-reduce [term]
  (when (nested-app? term)
    (let [function (app-lhs term)
          argument (app-rhs term)]
      (when (fork? function)
        (let [left (fork-left function)
              right (fork-right function)]
          (cond (leaf? left)
                right
                (stem? left)
                (nested-app (nested-app (stem-child left) argument)
                            (nested-app right argument))
                (fork? left)
                (cond (leaf? argument)
                      (fork-left left)
                      (stem? argument)
                      (nested-app (fork-right left)
                                  (stem-child argument))
                      (fork? argument)
                      (nested-app (nested-app right (fork-left argument))
                                  (fork-right argument)))))))))

(defn step-reference [term]
  (or (root-reduce term)
      (when (nested-app? term)
        (if-let [lhs' (step-reference (app-lhs term))]
          (nested-app lhs' (app-rhs term))
          (when-let [rhs' (step-reference (app-rhs term))]
            (nested-app (app-lhs term) rhs'))))))

(defn normalize-reference [term]
  (loop [term term
         steps 0]
    (if-let [next-term (step-reference term)]
      (if (< steps 1000)
        (recur next-term (inc steps))
        (throw (ex-info "Reference normalization did not converge"
                        {:term term})))
      term)))

(defn nested->surface [term]
  (cond (leaf? term)
        'n
        (nested-app? term)
        (let [[head args] (loop [node term
                                 args '()]
                            (if (nested-app? node)
                              (recur (app-lhs node)
                                     (cons (app-rhs node) args))
                              [node args]))]
          (when-not (leaf? head)
            (throw (ex-info "Expected a left-associated tree term"
                            {:term term})))
          (apply list 'n (map nested->surface args)))
        :else
        (throw (ex-info "Unsupported nested term"
                        {:term term}))))

(def base-env
  (let [env-0 {'k      '(n n)
               'K      '(n n)
               'i      '(n (n (n n)) n)
               'I      '(n (n (n n)) n)
               'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
               'd      '(fn lf (fn sf (fn ff (n (n lf sf) ff))))}]
    (assoc env-0
           's (parser/convert-to-tree (native-parser/parse-with-odin "(fn x (fn y (fn z ((x z) (y z)))))") env-0)
           'S (parser/convert-to-tree (native-parser/parse-with-odin "(fn x (fn y (fn z ((x z) (y z)))))") env-0))))

(defn normalize-compiled [source]
  (-> source
      native-parser/parse-with-odin
      (parser/convert-to-tree base-env)
      surface->nested
      normalize-reference
      nested->surface))

(deftest bracket-abstraction-test
  (testing "fn compiles via bracket abstraction into closed tree terms"
    (is (= '(n (n (n n)) n)
           (parser/convert-to-tree (native-parser/parse-with-odin "(fn x x)") base-env)))
    (is (= 'n
           (normalize-compiled "((fn x x) n)")))
    (is (= '(n n)
           (normalize-compiled "((fn x (fn y x)) (n n) n)")))
    (is (= 'n
           (normalize-compiled "((fn x (fn y y)) (n n) n)")))))

(deftest primitive-combinator-test
  (testing "primitive combinators normalize with the expected semantics"
    (is (= '(n n)
           (parser/convert-to-tree (native-parser/parse-with-odin "k") base-env)))
    (is (= '(n (n (n n)) n)
           (parser/convert-to-tree (native-parser/parse-with-odin "i") base-env)))
    (is (= 'n
           (normalize-compiled "(s k k n)"))))
  (testing "d performs triage over leaf, stem and fork values"
    (is (= '(n n)
           (normalize-compiled "(d k i (fn a (fn b n)) n)")))
    (is (= 'n
           (normalize-compiled "(d k i (fn a (fn b n)) (n n))")))
    (is (= 'n
           (normalize-compiled "(d k i (fn a (fn b n)) (n n n))")))))

(deftest definition-and-tagging-test
  (testing "top-level defs expand into later compiled expressions"
    (is (= 'n
           (-> "(def id (fn x x)) (id n)"
               native-parser/parse-with-odin
               (parser/convert-to-tree base-env)
               surface->nested
               normalize-reference
               nested->surface))))
  (testing "tag and getTag are compiled as ordinary tree programs"
    (is (= 'n
           (normalize-compiled "(getTag n)")))
    (is (= 'n
           (normalize-compiled "(getTag (n n n))")))
    (is (= '(n n)
           (normalize-compiled "(getTag (tag (n n) n))")))
    (is (= (parser/dec-to-tree 5)
           (normalize-compiled "(getTag (tag 5 n))")))))
