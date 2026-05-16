(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])

(def test-vm (vm/create-vm 10000000))

(def base-env
  (let [env-0 {'test   'n
               'k      '(n n)
               'K      '(n n)
               'i      '(n (n (n n)) n)
               'I      '(n (n (n n)) n)
               'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
               'd      '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
               'nnil   'n
               'cons   '(fn h (fn t (n h t)))
               'bit-0  '(n n)
               'bit-1  '(n (n n))}]
    (assoc env-0
           's (parser/convert-to-tree (native-parser/parse-with-odin "(fn x (fn y (fn z ((x z) (y z)))))") env-0)
           'S (parser/convert-to-tree (native-parser/parse-with-odin "(fn x (fn y (fn z ((x z) (y z)))))") env-0)
           'if-bit (parser/convert-to-tree (native-parser/parse-with-odin "(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))") env-0)
           'Y      (parser/convert-to-tree (native-parser/parse-with-odin "(fn f ((fn x (x x)) (fn x (f (x x)))))") env-0))))

(def full-env
  (assoc base-env
         'inc (parser/convert-to-tree (native-parser/parse-with-odin "(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))") base-env)
         'add (parser/convert-to-tree (native-parser/parse-with-odin "(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))") base-env)))

(println "Ingesting env...")
(def ptr-env
  (reduce (fn [acc [k v]]
            (assoc acc k (vm/ingest-tree test-vm v)))
          {}
          full-env))

(defn ingest-with-env ^long [^trace_clj.array_vm.ArrayVM vm tree env]
  (cond
    (= tree 'n) vm/SYM-N
    (nil? tree) vm/SYM-NIL
    (and (coll? tree) (empty? tree)) vm/SYM-NIL
    (symbol? tree) (get env tree vm/SYM-NIL)
    (coll? tree)
    (vm/vm-cons vm
      (ingest-with-env vm (first tree) env)
      (ingest-with-env vm (rest tree) env))
    :else vm/SYM-NIL))

(def raw-input "(add (inc nnil) (inc nnil))")
(def ast (native-parser/parse-with-odin raw-input))
(println "Ingesting tree with pointer env...")
(def root-ptr (ingest-with-env test-vm ast ptr-env))
(println "Root ptr:" root-ptr)

(println "Reducing...")
(def nf-ptr (vm/reduce-normal test-vm root-ptr))
(println "Reduced!")
(println (vm/extract-tree test-vm nf-ptr))
