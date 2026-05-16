(ns trace-clj.array-vm
  (:import [java.io ByteArrayOutputStream DataInputStream DataOutputStream]))

;; =============================================================================
;; Native Odin Reduction Engine Bridge
;; Uses a persistent subprocess with length-prefixed binary DAG protocol.
;; Process is started once and reused for all reductions — no spawn overhead.
;; =============================================================================

;; --- Persistent Subprocess Management ---

(defonce ^:private reducer-process (atom nil))

(defn- ensure-reducer! []
  (when-not @reducer-process
    (let [proc (-> (ProcessBuilder. ["resources/trace_reducer"])
                   (.redirectErrorStream false)
                   (.start))]
      (reset! reducer-process
              {:process proc
               :out (DataOutputStream. (.getOutputStream proc))
               :in  (DataInputStream. (.getInputStream proc))
               :err (.getErrorStream proc)})))
  @reducer-process)

(defn shutdown-reducer! []
  (when-let [{:keys [^Process process]} @reducer-process]
    (.destroy process)
    (reset! reducer-process nil)))

;; --- DAG Binary Serialization ---
;; Tags: 0x00 = leaf (n), 0x01 = app(L,R), 0x02 HI LO = back-reference

(defn tree->dag-bytes
  "Serialize a pure tree expression to compact DAG binary format.
   Preserves structural sharing via IdentityHashMap → back-references."
  ^bytes [tree]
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
    ;; Step 2: emit DAG binary with back-references for shared subtrees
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

(defn dag-bytes->tree
  "Deserialize DAG binary format back to a tree expression."
  [^bytes data]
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
                  :else (throw (Exception. (str "Unknown DAG tag: " tag))))))]
      (read-node))))

;; --- Reduction via Persistent Subprocess ---

(defn reduce-tree
  "Reduce a pure tree expression to normal form via native Odin engine.
   Uses persistent subprocess with length-prefixed binary protocol.
   Input: a tree expression from convert-to-tree (flat lists of 'n).
   Output: the fully reduced tree expression."
  [tree]
  (let [{:keys [^DataOutputStream out ^DataInputStream in ^java.io.InputStream err]}
        (ensure-reducer!)
        input-bytes (tree->dag-bytes tree)
        len (alength input-bytes)]
    ;; Send length-prefixed message
    (.writeInt out len)
    (.write out input-bytes)
    (.flush out)
    ;; Drain stderr (timing info) non-blocking
    (when (> (.available err) 0)
      (let [buf (byte-array (.available err))]
        (.read err buf)
        (binding [*out* *err*] (print (String. buf)))))
    ;; Read length-prefixed result
    (let [result-len (.readInt in)
          result-bytes (byte-array result-len)]
      (.readFully in result-bytes)
      ;; Drain any remaining stderr
      (when (> (.available err) 0)
        (let [buf (byte-array (.available err))]
          (.read err buf)
          (binding [*out* *err*] (print (String. buf)))))
      (dag-bytes->tree result-bytes))))
