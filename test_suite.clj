(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])
(require '[clojure.test :refer [is run-tests deftest testing]])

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

(def test-vm (vm/create-vm 10000000))

(defn normalize-compiled-vm [source]
  (let [ast (native-parser/parse-with-odin source)
        tree (parser/convert-to-tree ast base-env)
        root-ptr (vm/ingest-tree test-vm tree)
        nf-ptr (vm/reduce-normal test-vm root-ptr)]
    (vm/extract-tree test-vm nf-ptr)))

(deftest bracket-abstraction-test
  (testing "fn compiles via bracket abstraction into closed tree terms"
    (is (= '(n (n (n n)) n)
           (parser/convert-to-tree (native-parser/parse-with-odin "(fn x x)") base-env)))
    (is (= 'n
           (normalize-compiled-vm "((fn x x) n)")))
    (is (= '(n n)
           (normalize-compiled-vm "((fn x (fn y x)) (n n) n)")))
    (is (= 'n
           (normalize-compiled-vm "((fn x (fn y y)) (n n) n)")))))

(deftest primitive-combinator-test
  (testing "primitive combinators normalize with the expected semantics"
    (is (= 'n
           (normalize-compiled-vm "(s k k n)"))))
  (testing "d performs triage over leaf, stem and fork values"
    (is (= '(n n)
           (normalize-compiled-vm "(d k i (fn a (fn b n)) n)")))
    (is (= 'n
           (normalize-compiled-vm "(d k i (fn a (fn b n)) (n n))")))
    (is (= 'n
           (normalize-compiled-vm "(d k i (fn a (fn b n)) (n n n))")))))

(run-tests)
