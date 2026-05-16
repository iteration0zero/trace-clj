(require '[trace-clj.array-vm :as vm])
(def test-vm (vm/create-vm 100000))
(let [S '(n (n (n n)) n)
      X '(n (n n) n)
      Y '(n n (n n))
      Z 'n
      expr (list S X Y Z)
      root (vm/ingest-tree test-vm expr)
      nf (vm/reduce-normal test-vm root)]
  (println "S X Y Z ->" (vm/extract-tree test-vm nf))
  (let [expr2 (list X Z (list Y Z))
        root2 (vm/ingest-tree test-vm expr2)
        nf2 (vm/reduce-normal test-vm root2)]
    (println "X Z (Y Z) ->" (vm/extract-tree test-vm nf2))))
