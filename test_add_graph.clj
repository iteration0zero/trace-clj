(require '[trace-clj.reduction-graph :as rg])
(require '[trace-clj.parser :refer :all])

(def env {'K      '(n n)
          'I      '(n (n (n n)) (n n))
          'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
          'nnil   'n
          'cons   '(fn h (fn t (n h t)))
          'bit-0  '(n n)
          'bit-1  '(n (n n))
          't      'K
          'd      '(fn m (fn x (fn y (x y (m y)))))
          'Y      '(fn f ((fn x (x x)) (fn x (f (x x)))))
          'if-bit '(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))
          'inc    '(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))
          'add    '(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))
          })

(let [raw-input '(add (inc nnil) (inc nnil))
      compiled-tree (convert-to-tree raw-input env)]
  (try
    (println "Success:" ((rg/reduce-normal compiled-tree) ""))
    (catch Exception e
      (println "Error:" (.getMessage e)))))
