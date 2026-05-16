(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])

(let [my-vm (vm/create-vm 1000)
      raw-input     "(I I)"
      ast           (native-parser/parse-with-odin raw-input)
      env           {'I '(n (n (n n)) (n n))}
      compiled-tree (parser/convert-to-tree ast env)
      root-ptr (vm/ingest-tree my-vm compiled-tree)]
  (let [nf-ptr (vm/reduce-normal my-vm root-ptr)
        result (vm/extract-tree my-vm nf-ptr)]
    (println "Result:" result)))
