(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.parser :refer :all])
(require '[trace-clj.reduction :as r])

(def my-vm (vm/create-vm 1000000))

(def env {'K      '(n n)
          'I      '(n (n (n n)) (n n))
          'S      '(fn x (fn y (fn z ((x z) (y z)))))})

(let [raw-input '(S I I n)
      compiled-tree (convert-to-tree raw-input env)]
  (try
    (let [root-ptr (vm/ingest-tree my-vm compiled-tree)
          nf-ptr (vm/reduce-normal my-vm root-ptr)]
      (println "Success:" (vm/extract-tree my-vm nf-ptr)))
    (catch Exception e
      (println "Error:" (.getMessage e)))))
