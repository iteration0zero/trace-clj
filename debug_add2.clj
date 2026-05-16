(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])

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
  
  (println "--- Testing (add (inc nnil) (inc nnil)) ---")
  (let [my-vm (vm/create-vm 2000000)
        ast (native-parser/parse-with-odin "(add (inc nnil) (inc nnil))")
        tree (parser/convert-to-tree ast env)
        root (vm/ingest-tree my-vm tree)
        _ (println "Nodes after ingest:" (aget (.-ptr my-vm) 0))]
    (try
      (let [nf (vm/reduce-normal my-vm root)]
        (println "Nodes after reduce:" (aget (.-ptr my-vm) 0))
        (println "Result:" (vm/extract-tree my-vm nf)))
      (catch ArrayIndexOutOfBoundsException e
        (println "HEAP EXHAUSTED at" (aget (.-ptr my-vm) 0) "nodes")
        (println "This means the computation is diverging or allocating excessively"))
      (catch Exception e
        (println "ERROR:" (.getMessage e))
        (println "Nodes at crash:" (aget (.-ptr my-vm) 0))))))
