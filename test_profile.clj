(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])

(let [env {'K '(n n) 'I '(n (n (n n)) (n n))
           'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
           'Y '(fn f ((fn x (x x)) (fn x (f (x x)))))
           'if-bit '(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))
           'nnil 'n  'cons '(fn h (fn t (n h t)))
           'bit-0 '(n n)  'bit-1 '(n (n n))
           'inc '(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))
           'add '(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))}
      ast (native-parser/parse-with-odin "(add (inc nnil) (inc nnil))")
      tree (parser/convert-to-tree ast env)]

  ;; Warm up subprocess
  (vm/reduce-tree (parser/convert-to-tree 'n env))

  ;; Profile serialization
  (print "Serialization: ") (time (vm/tree->dag-bytes tree))
  (let [bytes (vm/tree->dag-bytes tree)]
    (println "DAG bytes:" (alength bytes)))

  ;; Profile full round-trip
  (print "Full reduce-tree: ") (time (vm/reduce-tree tree))
  (print "Full reduce-tree (2nd): ") (time (vm/reduce-tree tree))

  (vm/shutdown-reducer!))
