(require '[trace-clj.array-vm :as vm])
(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])

;; For (n a b c), compiled as ((((n . a) . b) . c))
;; spine[0] = root (the outermost app: ((n a b) . c))
;; spine[1] = car(root) = (n a b) = ((n . a) . b)  
;; spine[2] = car(car(root)) = (n . a)
;; spine[3] = car(car(car(root))) = n (leaf, depth stops)
;;
;; So depth = 3 for a 3-argument application (n a b c)
;; cdr(spine[0]) = c  (the 3rd arg)
;; cdr(spine[1]) = b  (the 2nd arg)
;; cdr(spine[2]) = a  (the 1st arg)
;;
;; The reduction rules for (n a b c):
;;   arg1 = a = cdr(spine[d-1]) = cdr(spine[2])
;;   arg2 = b = cdr(spine[d-2]) = cdr(spine[1])
;;   arg3 = c = cdr(spine[d-3]) = cdr(spine[0])
;;   redex3 = spine[d-3] = spine[0] = root node to overwrite

(let [env {'K '(n n)
           'I '(n (n (n n)) (n n))}
      my-vm (vm/create-vm 100000)]
  ;; Test K-rule: (n n b c) -> b
  ;; K = (n n), so (K b c) = (n n b c) 
  ;; After bracket-abstract: convert-to-tree gives us (n n b c) as flat list
  ;; arg1 = first-arg = 'n' (leaf) -> K-rule
  ;; result should be b
  (let [tree (parser/convert-to-tree (native-parser/parse-with-odin "(K (n n) n)") env)
        _ (println "K (n n) n compiled to:" tree)
        root (vm/ingest-tree my-vm tree)
        nf (vm/reduce-normal my-vm root)
        result (vm/extract-tree my-vm nf)]
    (println "K (n n) n => " result)
    (println "Expected: (n n)"))
  
  (println)
  
  ;; Test I-rule: I = (n (n (n n)) (n n))
  ;; (I n) = (n (n (n n)) (n n) n)
  ;; arg1 = (n (n n)) which is a stem -> S-rule
  ;; S-rule: a=(n n), b=(n n), c=n
  ;; result = ((a c) (b c)) = (((n n) n) ((n n) n))
  ;; (n n) applied to n = n (K-rule: result is the discarded arg... wait)
  ;; Actually K-rule: (n n c) -> (nothing, needs 3 args total)
  ;; Wait: (n a b c) where a=leaf -> result = b. 
  ;; So (n n n) has depth 2, which is < 3, no rule fires.
  ;; Hmm, so actually (n n) applied to n = (n n n) which is a normal form.
  ;; No wait: the S-rule for (n (n (n n)) (n n) n):
  ;;   a = (n (n n)), which is stem with value (n n)
  ;;   Wait, let me re-read. arg1 is the "first argument": cdr(spine[d-1])
  ;;   d=3 for root. spine is [root, car(root), car(car(root)), leaf]
  ;;   cdr(spine[2]) = arg from (n . arg) = (n (n n)) 
  ;;   Hmm no. The flat list is (n (n (n n)) (n n) n).
  ;;   ingest-tree does: reduce left-assoc:
  ;;     start: n (=-1)
  ;;     cons(-1, ingest((n (n n)))) -> cons(-1, X) where X = ingest((n (n n)))
  ;;     etc.
  ;; Let me just trace it
  (let [tree (parser/convert-to-tree (native-parser/parse-with-odin "(I n)") env)
        _ (println "(I n) compiled to:" tree)
        root (vm/ingest-tree my-vm tree)
        nf (vm/reduce-normal my-vm root)
        result (vm/extract-tree my-vm nf)]
    (println "(I n) => " result)
    (println "Expected: n")))
