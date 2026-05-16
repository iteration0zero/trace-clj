(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.parser :refer :all])
(require '[trace-clj.reduction :as r])

(def my-vm (vm/create-vm 1000000))

(def env {'K '(n n)
          'I '(n (n (n n)) (n n))
          'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
          'S '(fn x (fn y (fn z ((x z) (y z)))))})

(defn test-expr [raw-ast]
  (let [compiled-tree (convert-to-tree raw-ast env)
        root-ptr (vm/ingest-tree my-vm compiled-tree)
        nf-ptr (vm/reduce-normal my-vm root-ptr)
        array-res (vm/extract-tree my-vm nf-ptr)
        red-res ((r/reduce-normal compiled-tree) "")]
    (println "Testing:" raw-ast)
    (println "  Compiled:" compiled-tree)
    (println "  ArrayVM :" array-res)
    (println "  Reduction:" red-res)
    (println "  Match?   :" (= array-res (first red-res)))))

(test-expr '(K I n))
(test-expr '(S K K n))
(test-expr '(triage n I K S))
(test-expr '(I I))

