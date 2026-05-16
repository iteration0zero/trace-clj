(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])
(import '[java.io ByteArrayOutputStream ByteArrayInputStream])

;; Binary serialization: 0x00 = leaf (n), 0x01 = application node
(defn tree->bytes ^bytes [tree]
  (let [out (ByteArrayOutputStream.)]
    (letfn [(emit [t]
              (cond
                (= t 'n) (.write out 0)
                (nil? t) (.write out 0)
                (coll? t)
                (let [nodes (seq t)]
                  (if (nil? nodes)
                    (.write out 0)
                    ;; Left-fold into binary apps: (a b c) -> app(app(a,b),c)
                    (let [first-node (first nodes)]
                      (emit first-node)
                      (doseq [child (rest nodes)]
                        ;; We need to emit the app node BEFORE its children
                        ;; But binary format is: 0x01 L R (pre-order)
                        ;; So we need to restructure...
                        nil))))
                :else (.write out 0)))]
      ;; Actually, we need to convert the tree to binary left-assoc first
      ;; The tree from convert-to-tree is a flat list like (n a b c)
      ;; which represents ((((n) a) b) c) in application form
      ;; Binary format: 0x01 L R where L,R are recursively encoded
      ;; So (n a b) = app(app(n, a), b) = 0x01 (0x01 0x00 <a>) <b>
      (letfn [(emit-app [t]
                (cond
                  (= t 'n) (.write out 0)
                  (nil? t) (.write out 0)
                  (coll? t)
                  (let [nodes (seq t)]
                    (if (or (nil? nodes) (empty? nodes))
                      (.write out 0)
                      (loop [acc (first nodes)
                             remaining (rest nodes)]
                        (if (empty? remaining)
                          (emit-app acc)
                          (do
                            (.write out 1) ;; app node
                            ;; But we need to emit L first, then R
                            ;; L = acc folded with all but last of remaining
                            ;; Actually, left-fold: (a b c d) -> app(app(app(a,b),c),d)
                            ;; In pre-order: 0x01 [0x01 [0x01 a b] c] d
                            ;; Hmm, this is tricky with streaming. Let me just recurse.
                            nil)))))
                  :else (.write out 0)))]
        ;; Simpler approach: convert tree to a binary tree first, then serialize
        nil))
    (.toByteArray out)))

;; Actually, let me use a much simpler recursive approach
(defn tree->binary ^bytes [tree]
  (let [out (ByteArrayOutputStream.)]
    (letfn [(emit [t]
              (cond
                (= t 'n) (.write out (int 0))
                (nil? t) (.write out (int 0))
                (coll? t)
                (let [nodes (vec t)]
                  (if (empty? nodes)
                    (.write out (int 0))
                    ;; Left fold: (a b c) -> app(app(a,b),c)
                    ;; We need to emit in pre-order, so build the structure first
                    (let [folded (reduce (fn [acc x] [:app acc x])
                                        (first nodes) (rest nodes))]
                      (emit-node folded))))
                :else (.write out (int 0))))
            (emit-node [n]
              (if (vector? n)
                (do (.write out (int 1))
                    (emit-node (nth n 1))
                    (emit-node (nth n 2)))
                (emit n)))]
      (emit tree))
    (.toByteArray out)))

(defn binary->tree [^bytes data]
  (let [pos (int-array 1 0)]
    (letfn [(read-node []
              (let [p (aget pos 0)
                    tag (aget data p)]
                (aset pos 0 (inc p))
                (if (= tag 0)
                  'n
                  (let [l (read-node)
                        r (read-node)]
                    (if (coll? l)
                      (concat l (list r))
                      (list l r))))))]
      (read-node))))

(defn reduce-with-odin [tree]
  (let [input-bytes (tree->binary tree)
        proc (-> (ProcessBuilder. ["resources/trace_reducer"])
                 (.redirectErrorStream false)
                 (.start))
        os (.getOutputStream proc)
        is (.getInputStream proc)
        es (.getErrorStream proc)]
    (.write os input-bytes)
    (.close os)
    (let [result-bytes (.readAllBytes is)
          err-bytes (.readAllBytes es)
          exit (.waitFor proc)]
      (when (> (alength err-bytes) 0)
        (binding [*out* *err*]
          (print (String. err-bytes))))
      (if (zero? exit)
        (binary->tree result-bytes)
        (throw (Exception. (str "Reducer failed: " (String. err-bytes))))))))

(let [env {'test   'n
           'K      '(n n)
           'f      '(K I)
           't      'K
           'I      '(n (n (n n)) (n n))
           'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
           'd      '(fn m (fn x (fn y (x y (m y)))))
           'Y      '(fn f ((fn x (x x)) (fn x (f (x x)))))
           'and    '(d (K (K I)))
           'or     '((d (K K)) I)
           'if-bit '(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))
           'nnil   'n
           'cons   '(fn h (fn t (n h t)))
           'bit-0  '(n n)
           'bit-1  '(n (n n))
           'inc    '(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))
           'add    '(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))
           'mul    '(Y (fn f (fn a (fn b (triage nnil I (fn ha (fn ta (if-bit ha (cons bit-0 (f ta b)) (add b (cons bit-0 (f ta b)))))) a)))))}]

  (println "=== (inc nnil) ===")
  (let [ast (native-parser/parse-with-odin "(inc nnil)")
        tree (parser/convert-to-tree ast env)
        input-bytes (tree->binary tree)]
    (println "Binary size:" (alength input-bytes) "bytes")
    (time (println "Result:" (reduce-with-odin tree))))

  (println "\n=== (add (inc nnil) (inc nnil)) ===")
  (let [ast (native-parser/parse-with-odin "(add (inc nnil) (inc nnil))")
        tree (parser/convert-to-tree ast env)
        input-bytes (tree->binary tree)]
    (println "Binary size:" (alength input-bytes) "bytes")
    (time (println "Result:" (reduce-with-odin tree)))))
