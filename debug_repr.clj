(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])

;; Test what convert-to-tree actually produces for simple expressions
(let [env {'K '(n n)
           'I '(n (n (n n)) (n n))}]
  ;; Identity applied to leaf
  (println "I =" (parser/convert-to-tree 'I env))
  (println "(I n) =" (parser/convert-to-tree (native-parser/parse-with-odin "(I n)") env))
  (println "(K n n) =" (parser/convert-to-tree (native-parser/parse-with-odin "(K n n)") env))
  (println)
  
  ;; Now let's see what get-spine-depth sees in the VM for (I n)
  (let [my-vm (vm/create-vm 10000)
        tree (parser/convert-to-tree (native-parser/parse-with-odin "(I n)") env)
        root (vm/ingest-tree my-vm tree)]
    (println "Ingested (I n), root=" root)
    (println "  car(root)=" (vm/vm-car my-vm root) "  cdr(root)=" (vm/vm-cdr my-vm root))
    (let [l (vm/vm-car my-vm root)]
      (println "  car(l)=" (vm/vm-car my-vm l) "  cdr(l)=" (vm/vm-cdr my-vm l))
      (let [ll (vm/vm-car my-vm l)]
        (println "  car(ll)=" (vm/vm-car my-vm ll) "  cdr(ll)=" (vm/vm-cdr my-vm ll))
        (let [lll (vm/vm-car my-vm ll)]
          (when (> lll 0)
            (println "  car(lll)=" (vm/vm-car my-vm lll) "  cdr(lll)=" (vm/vm-cdr my-vm lll))))))))
