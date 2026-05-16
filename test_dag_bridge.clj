(require '[trace-clj.native-parser :as native-parser])
(require '[trace-clj.parser :as parser])
(import '[java.io ByteArrayOutputStream])

(defn tree->dag-bytes ^bytes [tree]
  (let [out (ByteArrayOutputStream.)
        bin-cache (java.util.IdentityHashMap.)
        seen (java.util.IdentityHashMap.)
        counter (int-array 1 0)]
    ;; Step 1: convert flat lists to binary app-nodes, preserving identity
    (letfn [(to-bin [t]
              (cond
                (= t 'n) 'n
                (nil? t) 'n
                (coll? t)
                (or (.get bin-cache t)
                    (let [nodes (seq t)
                          result (if (empty? nodes) 'n
                                   (reduce (fn [acc x] (list :app acc (to-bin x)))
                                           (to-bin (first nodes))
                                           (rest nodes)))]
                      (.put bin-cache t result)
                      result))
                :else 'n))]
      (to-bin tree))
    ;; Step 2: emit DAG binary
    (letfn [(next-id [] (let [id (aget counter 0)] (aset counter 0 (inc id)) id))
            (emit [t]
              (cond
                (= t 'n) (do (.write out 0) (next-id))
                (and (coll? t) (= (first t) :app))
                (if (.containsKey seen t)
                  (let [ref (.get seen t)]
                    (.write out 2)
                    (.write out (bit-shift-right (int ref) 8))
                    (.write out (bit-and (int ref) 0xFF)))
                  (do (.write out 1)
                      (emit (second t))
                      (emit (nth t 2))
                      (.put seen t (int (next-id)))))
                :else (do (.write out 0) (next-id))))]
      (emit (.get bin-cache tree)))
    (.toByteArray out)))

(defn dag-bytes->tree [^bytes data]
  (let [pos (int-array 1 0)
        table (java.util.ArrayList.)]
    (letfn [(read-node []
              (let [tag (aget data (aget pos 0))]
                (aset pos 0 (inc (aget pos 0)))
                (cond
                  (= tag 0) (do (.add table 'n) 'n)
                  (= tag 1)
                  (let [l (read-node) r (read-node)
                        node (if (coll? l) (concat l (list r)) (list l r))]
                    (.add table node) node)
                  (= tag 2)
                  (let [hi (bit-and (int (aget data (aget pos 0))) 0xFF)
                        lo (bit-and (int (aget data (+ (aget pos 0) 1))) 0xFF)]
                    (aset pos 0 (+ (aget pos 0) 2))
                    (.get table (bit-or (bit-shift-left hi 8) lo)))
                  :else (throw (Exception. (str "Unknown tag: " tag))))))]
      (read-node))))

(defn reduce-with-odin [tree]
  (let [input-bytes (tree->dag-bytes tree)
        proc (-> (ProcessBuilder. ["resources/trace_reducer"])
                 (.redirectErrorStream false) (.start))
        os (.getOutputStream proc)
        is (.getInputStream proc)
        es (.getErrorStream proc)]
    (.write os input-bytes) (.close os)
    (let [result (.readAllBytes is)
          err (String. (.readAllBytes es))
          _ (.waitFor proc)]
      (when (seq err) (binding [*out* *err*] (print err)))
      (dag-bytes->tree result))))

(let [env {'K '(n n) 'I '(n (n (n n)) (n n))
           'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
           'Y '(fn f ((fn x (x x)) (fn x (f (x x)))))
           'if-bit '(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))
           'nnil 'n  'cons '(fn h (fn t (n h t)))
           'bit-0 '(n n)  'bit-1 '(n (n n))
           'inc '(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))
           'add '(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))}]
  (println "=== (inc nnil) ===")
  (let [ast (native-parser/parse-with-odin "(inc nnil)")
        tree (parser/convert-to-tree ast env)
        bytes (tree->dag-bytes tree)]
    (println "DAG size:" (alength bytes) "bytes")
    (time (println "Result:" (reduce-with-odin tree))))
  (println "\n=== (add (inc nnil) (inc nnil)) ===")
  (let [ast (native-parser/parse-with-odin "(add (inc nnil) (inc nnil))")
        tree (parser/convert-to-tree ast env)
        bytes (tree->dag-bytes tree)]
    (println "DAG size:" (alength bytes) "bytes")
    (time (println "Result:" (reduce-with-odin tree)))))
