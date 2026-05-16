(require '[trace-clj.parser :refer :all])
(require '[trace-clj.reduction :as r])

(def env {'K      '(n n)
          'I      '(n (n (n n)) (n n))
          })

(let [raw-input '(n (K I n))
      compiled-tree (convert-to-tree raw-input env)]
  (try
    (println "Reduction:" ((r/reduce-normal compiled-tree) ""))
    (catch Exception e
      (println "Error:" (.getMessage e)))))
