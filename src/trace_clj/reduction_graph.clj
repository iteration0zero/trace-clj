(ns trace-clj.reduction-graph
  (:require [clj-m.core :as m]))

;; =============================================================================
;; 1. PURE TREE UTILITIES
;; =============================================================================

(defn mfoldl [f init s] (if (empty? s) (m/unit init) (m/bind (mfoldl f init (rest s)) (fn [sres] (f (first s) sres)))))
(defn tcoll? [tree] (if (coll? tree) (m/unit tree) m/zero))
(defn parse-leaf [tree] (if (= tree 'n) (m/unit 'n) m/zero))
(defn parse-stem [tree] (m/bind (tcoll? tree) (fn [tree] (m/bind (parse-leaf (first tree)) (fn [_] (if (not (empty? (rest (rest tree)))) m/zero (m/unit (second tree))))))))
(defn parse-fork [tree] (m/bind (tcoll? tree) (fn [tree] (m/bind (parse-leaf (first tree)) (fn [_] (if (and (second tree) (first (rest (rest tree)))) (m/unit [(second tree) (first (rest (rest tree))) (rest (rest (rest tree)))]) m/zero))))))

;; =============================================================================
;; 2. THREAD-SAFE ZERO-ALLOCATION VM
;; =============================================================================

(defrecord VM [^ints L ^ints R ^ints SP ^ints alloc])

(defn create-vm []
  (VM. (int-array 2000000) (int-array 2000000) (int-array 8192) (int-array 1)))

(defn new-app! ^long [vm ^long l ^long r]
  (let [^ints l-arr (:L vm) ^ints r-arr (:R vm) ^ints a-ptr (:alloc vm)
        idx (aget a-ptr 0)]
    (aset l-arr idx (int l))
    (aset r-arr idx (int r))
    (aset a-ptr 0 (inc idx))
    idx))

(defn make-indirection! [vm ^long src ^long target]
  (aset ^ints (:L vm) (int src) (int -1))
  (aset ^ints (:R vm) (int src) (int target)))

(defn resolve-ind ^long [vm ^long idx]
  (let [^ints l-arr (:L vm) ^ints r-arr (:R vm)]
    (loop [curr idx]
      (if (and (>= curr 0) (= (aget l-arr (int curr)) -1))
        (recur (aget r-arr (int curr)))
        curr))))

(defn get-spine-depth ^long [vm ^long root]
  (let [^ints l-arr (:L vm)
        ^ints sp (:SP vm)]
    (loop [curr (resolve-ind vm root) d 0]
      (aset sp (int d) (int curr))
      (if (= curr 0) d (recur (resolve-ind vm (aget l-arr (int curr))) (inc d))))))

(defn ast->graph ^long [vm ast]
  (if (= ast 'n) 0
    (if (seq? ast)
      (let [nodes (map #(ast->graph vm %) ast)]
        (reduce (fn [^long acc ^long child] (new-app! vm acc child))
          (first nodes) (rest nodes)))
      (throw (Exception. (str "Invalid AST node: " ast))))))

(defn graph->ast [vm ^long idx]
  (let [^ints r-arr (:R vm)
        idx (resolve-ind vm idx)]
    (if (= idx 0) 'n
      (let [d (get-spine-depth vm idx)
            ^ints sp (:SP vm)
            spine-nodes (reverse (map #(aget sp %) (range (inc d))))
            head (first spine-nodes)
            args (map #(graph->ast vm (resolve-ind vm (aget r-arr (int %)))) (rest spine-nodes))]
        (if (= head 0) (apply list 'n args) (apply list (graph->ast vm head) args))))))

;; =============================================================================
;; 3. HIGH SPEED REDUCTION CORE (VERIFIED NORMAL ORDER)
;; =============================================================================

(defn reduce-whnf ^long [vm ^long root-idx]
  (let [^ints l-arr (:L vm)
        ^ints r-arr (:R vm)
        ^ints sp (:SP vm)]
    (loop [curr root-idx]
      (let [curr (resolve-ind vm curr)
            d (get-spine-depth vm curr)]
        (if (< d 3)
          curr
          (let [;; 1. Operator (arg1) rigoros evaluieren, um die Regelform zu bestimmen
                arg1-uneval (resolve-ind vm (aget r-arr (int (aget sp 1))))
                arg1 (reduce-whnf vm arg1-uneval)
                d_a1 (get-spine-depth vm arg1)

                ;; 2. A und B aus dem Spine des Operators extrahieren
                A (if (>= d_a1 1) (resolve-ind vm (aget r-arr (int (aget sp 1)))) 0)
                B (if (>= d_a1 2) (resolve-ind vm (aget r-arr (int (aget sp 2)))) 0)

                ;; 3. Spine des aktuellen Knotens wiederherstellen (SP wurde überschrieben)
                d (get-spine-depth vm curr)
                arg2 (resolve-ind vm (aget r-arr (int (aget sp 2))))
                arg3-uneval (resolve-ind vm (aget r-arr (int (aget sp 3))))
                redex3 (aget sp 3)]

            (cond
              ;; K-Rule: (n n B C) -> B
              (= d_a1 0)
              (do (make-indirection! vm redex3 arg2)
                (recur curr))

              ;; S-Rule: (n (n A) B C) -> (A C (B C))
              (= d_a1 1)
              (let [l (new-app! vm A arg3-uneval)
                    r (new-app! vm arg2 arg3-uneval)
                    res (new-app! vm l r)]
                (make-indirection! vm redex3 res)
                (recur curr))

              ;; Triage-Rule: (n (n A B) C Target) -> ...
              :else
              (let [;; 4. Target (arg3) rigoros evaluieren, um die Fallunterscheidung zu treffen
                    arg3 (reduce-whnf vm arg3-uneval)
                    d_arg3 (get-spine-depth vm arg3)

                    ;; 5. X und Y aus dem Spine des Targets extrahieren
                    X (if (>= d_arg3 1) (resolve-ind vm (aget r-arr (int (aget sp 1)))) 0)
                    Y (if (>= d_arg3 2) (resolve-ind vm (aget r-arr (int (aget sp 2)))) 0)

                    ;; 6. Spine des aktuellen Knotens final wiederherstellen
                    _ (get-spine-depth vm curr)]

                (cond
                  ;; Target ist Leaf -> A
                  (= d_arg3 0)
                  (do (make-indirection! vm redex3 A) (recur curr))

                  ;; Target ist Stem -> B X
                  (= d_arg3 1)
                  (let [res (new-app! vm B X)]
                    (make-indirection! vm redex3 res) (recur curr))

                  ;; Target ist Fork -> C X Y (C entspricht arg2)
                  :else
                  (let [cx (new-app! vm arg2 X)
                        res (new-app! vm cx Y)]
                    (make-indirection! vm redex3 res) (recur curr)))))))))))

(defn reduce-nf ^long [vm ^long root]
  (let [^ints l-arr (:L vm)
        ^ints r-arr (:R vm)
        w (reduce-whnf vm root)]
    (if (= w 0) 0
      (let [wl (resolve-ind vm (aget l-arr (int w)))
            wr (resolve-ind vm (aget r-arr (int w)))]
        (aset l-arr (int w) (int (reduce-nf vm wl)))
        (aset r-arr (int w) (int (reduce-nf vm wr)))
        w))))

;; =============================================================================
;; 4. ENTRY POINT
;; =============================================================================

(defn reduce-normal [pure-tree]
  (fn [state]
    (let [vm (create-vm)
          root (ast->graph vm pure-tree)
          nf-root (reduce-nf vm root)
          result (graph->ast vm nf-root)]
      (m/unit result))))