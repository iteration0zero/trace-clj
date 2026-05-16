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

  ;; Warm up: first call starts the subprocess
  (println "=== Warm-up (starts subprocess) ===")
  (time (println "I n =>" (vm/reduce-tree (parser/convert-to-tree (native-parser/parse-with-odin "(I n)") env))))

  ;; Subsequent calls reuse the subprocess — should be fast!
  (println "\n=== K (n n) n ===")
  (time (println "=>" (vm/reduce-tree (parser/convert-to-tree (native-parser/parse-with-odin "(K (n n) n)") env))))

  (println "\n=== (inc nnil) ===")
  (time (println "=>" (vm/reduce-tree (parser/convert-to-tree (native-parser/parse-with-odin "(inc nnil)") env))))

  (println "\n=== (add (inc nnil) (inc nnil)) ===")
  (time (println "=>" (vm/reduce-tree (parser/convert-to-tree (native-parser/parse-with-odin "(add (inc nnil) (inc nnil))") env))))

  ;; Run add again to see steady-state performance
  (println "\n=== (add (inc nnil) (inc nnil)) — 2nd run ===")
  (time (println "=>" (vm/reduce-tree (parser/convert-to-tree (native-parser/parse-with-odin "(add (inc nnil) (inc nnil))") env))))

  (vm/shutdown-reducer!))
