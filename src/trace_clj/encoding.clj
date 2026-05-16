(ns trace-clj.encoding)

(defn bit-to-tree [bit]
  (case bit
    0 'n
    1 '(n n)
    (throw (ex-info "Unsupported bit, expected 0 or 1"
                    {:bit bit}))))

(defn binary-list-to-tree [bits]
  (if-let [bits (seq bits)]
    (list 'n
          (bit-to-tree (first bits))
          (binary-list-to-tree (rest bits)))
    'n))

(defn tree-to-bit [tree]
  (cond (= tree 'n)
        0
        (= tree '(n n))
        1
        :else
        (throw (ex-info "Expected tree bit n or (n n)"
                        {:tree tree}))))

(defn tree-to-binary-list [tree]
  (cond (= tree 'n)
        '()
        (coll? tree)
        (let [[marker bit-tree rest-tree & more] tree]
          (cond (seq more)
                (throw (ex-info "Expected binary-list tree node (n <bit> <rest>)"
                                {:tree tree}))
                (not= marker 'n)
                (throw (ex-info "Expected binary-list tree node to start with n"
                                {:tree tree}))
                :else
                (cons (tree-to-bit bit-tree)
                      (tree-to-binary-list rest-tree))))
        :else
        (throw (ex-info "Expected tree or n"
                        {:tree tree}))))

(defn dec-to-binary [n]
  (cond (= n 0) '(0)
        (< n 2) (list (int n))
        :else (let [res (^[int int] Math/floorDiv n 2)
                    rst (int (mod n 2))
                    res' (dec-to-binary res)]
                (concat res' (list rst)))))

(defn unsigned-int-to-binary-list [n]
  (cond (not (integer? n))
        (throw (ex-info "Expected integer"
                        {:n n}))
        (neg? n)
        (throw (ex-info "Expected non-negative integer"
                        {:n n}))
        (zero? n)
        '()
        :else
        (loop [n (bigint n)
               bits []]
          (if (zero? n)
            (apply list bits)
            (recur (quot n 2)
                   (conj bits (int (mod n 2))))))))

(defn binary-list-to-unsigned-int [bits]
  (loop [bits (seq bits)
         factor 1N
         acc 0N]
    (if bits
      (recur (next bits)
             (*' factor 2N)
             (+ acc (* factor (first bits))))
      acc)))

(defn dec-to-tree [n]
  (cond (not (integer? n))
        (throw (ex-info "Expected an integer"
                        {:n n}))
        (neg? n)
        (throw (ex-info "Expected a non-negative integer"
                        {:n n}))
        (zero? n)
        'n
        :else
        (binary-list-to-tree (reverse (dec-to-binary n)))))

(defn tree-to-unsigned-int [tree]
  (binary-list-to-unsigned-int (tree-to-binary-list tree)))
