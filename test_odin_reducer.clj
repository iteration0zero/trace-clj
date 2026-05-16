(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])
(require '[clojure.java.shell :as sh])

(defn tree->str [tree]
  (cond
    (= tree 'n) "n"
    (nil? tree) "n"
    (coll? tree) (str "(" (clojure.string/join " " (map tree->str tree)) ")")
    :else (str tree)))

(defn reduce-with-odin [tree-str]
  (let [result (sh/sh "resources/trace_reducer" :in tree-str)]
    (if (zero? (:exit result))
      (do
        (binding [*out* *err*] (print (:err result)))
        (clojure.string/trim (:out result)))
      (throw (Exception. (str "Reducer Error: " (:err result)))))))

(let [env {'test   'n
           'K      '(n n)
           'f      '(K I)
           't      'K
           'I      '(n (n (n n)) (n n))
           'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
           'd      '(fn m (fn x (fn y (x y (m y)))))
           'Y      '(fn f ((fn x (x x)) (fn x (f (x x)))))
           'and    '(d (K (K I)))
           'or     '((d (K K)) I)
           'if-bit '(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))
           'nnil   'n
           'cons   '(fn h (fn t (n h t)))
           'bit-0  '(n n)
           'bit-1  '(n (n n))
           'inc    '(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))
           'add    '(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))
           'mul    '(Y (fn f (fn a (fn b (triage nnil I (fn ha (fn ta (if-bit ha (cons bit-0 (f ta b)) (add b (cons bit-0 (f ta b)))))) a)))))}]

  ;; Test 1: inc nnil = 1
  (println "=== (inc nnil) ===")
  (let [ast (native-parser/parse-with-odin "(inc nnil)")
        tree (parser/convert-to-tree ast env)
        tree-str (tree->str tree)]
    (println "Tree size:" (count tree-str) "chars")
    (time (println "Result:" (reduce-with-odin tree-str))))

  ;; Test 2: add (inc nnil) (inc nnil) = 2
  (println "\n=== (add (inc nnil) (inc nnil)) ===")
  (let [ast (native-parser/parse-with-odin "(add (inc nnil) (inc nnil))")
        tree (parser/convert-to-tree ast env)
        tree-str (tree->str tree)]
    (println "Tree size:" (count tree-str) "chars")
    (time (println "Result:" (reduce-with-odin tree-str)))))
