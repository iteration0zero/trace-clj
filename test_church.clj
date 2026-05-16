(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])

(let [my-vm (vm/create-vm 5000000)
      raw-input     "(add two two)"
      ast           (native-parser/parse-with-odin raw-input)
      env           {'zero '(fn f (fn x x))
                     'one  '(fn f (fn x (f x)))
                     'two  '(fn f (fn x (f (f x))))
                     'add  '(fn m (fn n (fn f (fn x (m f (n f x))))))}
      compiled-tree (parser/convert-to-tree ast env)]
  (let [root-ptr (vm/ingest-tree my-vm compiled-tree)]
    (println "Total VM nodes ingested:" (aget (.-ptr my-vm) 0))
    (println "Reducing...")
    (time
      (let [nf-ptr (vm/reduce-normal my-vm root-ptr)
            result (vm/extract-tree my-vm nf-ptr)]
        (println "Result:" result)))))
