(require '[trace-clj.core :refer [base-env tc-eval tc-eval-int]])
(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.encoding :as enc])

(tc-eval "n") ;; warmup

;; Check what true/false evaluate to
(println "true raw:  " (pr-str (tc-eval "true")))
(println "false raw: " (pr-str (tc-eval "false")))

;; The issue: 'true' and 'false' are Clojure keywords, not symbols!
;; In the env map, 'true and 'false are actually boolean true/false
;; Let me check the env:
(println "env true key: " (pr-str (get base-env 'true)))
(println "env true type:" (type 'true))

;; Check inc result
(println "\ninc nnil raw: " (pr-str (tc-eval "(inc nnil)")))

;; Check if it's a valid binary list
(let [r (tc-eval "(inc nnil)")]
  (println "result type:" (type r))
  (println "result seq:" (seq r))
  (when (coll? r)
    (println "first:" (first r))
    (println "second:" (second r))
    (println "third:" (nth r 2 nil))))

(vm/shutdown-reducer!)
