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
           'add '(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))}]

  ;; Warm up
  (vm/reduce-tree 'n)

  ;; Correctness + performance
  (doseq [[label input expected]
          [["I n"             "(I n)"                           'n]
           ["K (n n) n"       "(K (n n) n)"                    '(n n)]
           ["inc nnil"        "(inc nnil)"                     '(n (n (n n)) n)]
           ["add 1 1"         "(add (inc nnil) (inc nnil))"    '(n (n n) (n (n (n n)) n))]]]
    (let [tree (parser/convert-to-tree (native-parser/parse-with-odin input) env)
          t0 (System/nanoTime)
          result (vm/reduce-tree tree)
          dt (/ (- (System/nanoTime) t0) 1e6)]
      (printf "%-15s => %-35s  %6.1f ms  %s%n"
              label (pr-str result) dt
              (if (= result expected) "✓" (str "✗ expected " expected)))))

  (vm/shutdown-reducer!))
