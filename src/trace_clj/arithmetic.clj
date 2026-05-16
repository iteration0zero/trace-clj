(ns trace-clj.arithmetic
  (:require [trace-clj.encoding :as encoding]))

(defn- ensure-bit [bit]
  (if (or (= bit 0)
          (= bit 1))
    bit
    (throw (ex-info "Expected bit 0 or 1"
                    {:bit bit}))))

(defn- ensure-bit-list [bits]
  (doseq [bit bits]
    (ensure-bit bit))
  bits)

(defn normalize-binary-list [bits]
  (let [bits (seq (ensure-bit-list bits))]
    (if bits
      (or (seq (reverse (drop-while zero? (reverse bits))))
          '())
      '())))

(defn tree-to-bit [tree]
  (encoding/tree-to-bit tree))

(defn tree-to-binary-list [tree]
  (encoding/tree-to-binary-list tree))

(defn unsigned-int-to-binary-list [n]
  (encoding/unsigned-int-to-binary-list n))

(defn binary-list-to-unsigned-int [bits]
  (encoding/binary-list-to-unsigned-int (ensure-bit-list bits)))

(defn tree-to-unsigned-int [tree]
  (encoding/tree-to-unsigned-int tree))

(defn unsigned-int-to-tree [n]
  (encoding/binary-list-to-tree (unsigned-int-to-binary-list n)))

(defn binary-compare [lhs rhs]
  (let [lhs (normalize-binary-list lhs)
        rhs (normalize-binary-list rhs)
        lhs-len (count lhs)
        rhs-len (count rhs)]
    (cond (< lhs-len rhs-len)
          -1
          (> lhs-len rhs-len)
          1
          :else
          (loop [lhs (seq (reverse lhs))
                 rhs (seq (reverse rhs))]
            (if lhs
              (cond (< (first lhs) (first rhs))
                    -1
                    (> (first lhs) (first rhs))
                    1
                    :else
                    (recur (next lhs) (next rhs)))
              0)))))

(defn binary-zero? [bits]
  (empty? (normalize-binary-list bits)))

(defn binary-shift-left
  ([bits]
   (binary-shift-left bits 1))
  ([bits n]
   (cond (not (integer? n))
         (throw (ex-info "Expected integer shift"
                         {:n n}))
         (neg? n)
         (throw (ex-info "Expected non-negative shift"
                         {:n n}))
         (zero? n)
         (normalize-binary-list bits)
         (binary-zero? bits)
         '()
         :else
         (concat (repeat n 0)
                 (normalize-binary-list bits)))))

(defn binary-shift-right
  ([bits]
   (binary-shift-right bits 1))
  ([bits n]
   (cond (not (integer? n))
         (throw (ex-info "Expected integer shift"
                         {:n n}))
         (neg? n)
         (throw (ex-info "Expected non-negative shift"
                         {:n n}))
         :else
         (normalize-binary-list (drop n (ensure-bit-list bits))))))

(defn binary-inc [bits]
  (let [bits (seq (ensure-bit-list bits))]
    (if bits
      (if (zero? (first bits))
        (cons 1 (rest bits))
        (cons 0 (binary-inc (rest bits))))
      '(1))))

(defn binary-dec [bits]
  (let [bits (normalize-binary-list bits)]
    (if (empty? bits)
      (throw (ex-info "Cannot decrement zero"
                      {:bits bits}))
      (if (= 1 (first bits))
        (normalize-binary-list (cons 0 (rest bits)))
        (cons 1 (binary-dec (rest bits)))))))

(defn binary-add
  ([lhs rhs]
   (binary-add lhs rhs 0))
  ([lhs rhs carry]
   (ensure-bit carry)
   (let [lhs (seq (ensure-bit-list lhs))
         rhs (seq (ensure-bit-list rhs))]
     (if (and (nil? lhs)
              (nil? rhs)
              (zero? carry))
       '()
       (let [sum (+ (or (first lhs) 0)
                    (or (first rhs) 0)
                    carry)]
         (cons (mod sum 2)
               (binary-add (next lhs)
                           (next rhs)
                           (quot sum 2))))))))

(defn binary-sum [& bit-lists]
  (normalize-binary-list
   (reduce binary-add '() bit-lists)))

(defn binary-subtract
  ([lhs rhs]
   (binary-subtract lhs rhs 0))
  ([lhs rhs borrow]
   (ensure-bit borrow)
   (let [lhs (seq (ensure-bit-list lhs))
         rhs (seq (ensure-bit-list rhs))]
     (cond (and (nil? lhs)
                (nil? rhs)
                (zero? borrow))
           '()
           (nil? lhs)
           (throw (ex-info "Unsigned subtraction underflow"
                           {:lhs lhs
                            :rhs rhs
                            :borrow borrow}))
           :else
           (let [diff (- (or (first lhs) 0)
                         (or (first rhs) 0)
                         borrow)
                 bit (if (neg? diff)
                       (+ diff 2)
                       diff)
                 borrow' (if (neg? diff) 1 0)]
             (normalize-binary-list
              (cons bit
                    (binary-subtract (next lhs)
                                     (next rhs)
                                     borrow'))))))))

(defn binary-multiply [lhs rhs]
  (loop [rhs (seq (normalize-binary-list rhs))
         multiplicand (normalize-binary-list lhs)
         acc '()]
    (if rhs
      (recur (next rhs)
             (binary-shift-left multiplicand 1)
             (if (= 1 (first rhs))
               (binary-sum acc multiplicand)
               acc))
      (normalize-binary-list acc))))

(defn binary-divmod [dividend divisor]
  (let [dividend (normalize-binary-list dividend)
        divisor (normalize-binary-list divisor)]
    (cond (binary-zero? divisor)
          (throw (ex-info "Division by zero"
                          {:dividend dividend
                           :divisor divisor}))
          (binary-zero? dividend)
          {:quotient '()
           :remainder '()}
          (< (binary-compare dividend divisor) 0)
          {:quotient '()
           :remainder dividend}
          :else
          (let [{:keys [quotient-msb remainder]} (reduce (fn [{:keys [quotient-msb remainder]} bit]
                                                           (let [remainder' (binary-sum (binary-shift-left remainder 1)
                                                                                        (if (zero? bit) '() '(1)))]
                                                             (if (neg? (binary-compare remainder' divisor))
                                                               {:quotient-msb (conj quotient-msb 0)
                                                                :remainder remainder'}
                                                               {:quotient-msb (conj quotient-msb 1)
                                                                :remainder (binary-subtract remainder' divisor)})))
                                                         {:quotient-msb []
                                                          :remainder '()}
                                                         (reverse dividend))]
            {:quotient (normalize-binary-list (reverse quotient-msb))
             :remainder (normalize-binary-list remainder)}))))

(defn binary-divide [dividend divisor]
  (:quotient (binary-divmod dividend divisor)))

(defn binary-mod [dividend divisor]
  (:remainder (binary-divmod dividend divisor)))

(defn binary<
  [lhs rhs]
  (neg? (binary-compare lhs rhs)))

(defn binary<=
  [lhs rhs]
  (not (pos? (binary-compare lhs rhs))))

(defn binary>
  [lhs rhs]
  (pos? (binary-compare lhs rhs)))

(defn binary>=
  [lhs rhs]
  (not (neg? (binary-compare lhs rhs))))

(defn- pow2 [n]
  (loop [n n
         acc 1N]
    (if (zero? n)
      acc
      (recur (dec n)
             (*' acc 2N)))))

(defn- pad-binary-list [bits width]
  (let [bits (ensure-bit-list bits)
        bit-count (count bits)]
    (cond (not (integer? width))
          (throw (ex-info "Expected integer width"
                          {:width width}))
          (neg? width)
          (throw (ex-info "Expected non-negative width"
                          {:width width}))
          (> bit-count width)
          (throw (ex-info "Bit list does not fit width"
                          {:bits bits
                           :width width}))
          :else
          (concat bits (repeat (- width bit-count) 0)))))

(defn unsigned-int-to-fixed-width-binary-list [n width]
  (pad-binary-list (unsigned-int-to-binary-list n) width))

(defn twos-complement-range [width]
  (cond (not (integer? width))
        (throw (ex-info "Expected integer width"
                        {:width width}))
        (not (pos? width))
        (throw (ex-info "Expected positive width"
                        {:width width}))
        :else
        (let [limit (pow2 (dec width))]
          [(- limit) (dec limit)])))

(defn signed-int-to-binary-list [n width]
  (let [[min-value max-value] (twos-complement-range width)]
    (cond (not (integer? n))
          (throw (ex-info "Expected integer"
                          {:n n
                           :width width}))
          (< n min-value)
          (throw (ex-info "Integer does not fit two's complement width"
                          {:n n
                           :width width
                           :min min-value
                           :max max-value}))
          (> n max-value)
          (throw (ex-info "Integer does not fit two's complement width"
                          {:n n
                           :width width
                           :min min-value
                           :max max-value}))
          :else
          (unsigned-int-to-fixed-width-binary-list
           (if (neg? n)
             (+ (pow2 width) n)
             n)
           width))))

(defn binary-list-to-signed-int [bits]
  (let [bits (apply list (ensure-bit-list bits))
        width (count bits)]
    (cond (zero? width)
          0N
          (zero? (last bits))
          (binary-list-to-unsigned-int bits)
          :else
          (- (binary-list-to-unsigned-int bits)
             (pow2 width)))))

(defn- fixed-width-add [lhs rhs]
  (let [lhs (apply list (ensure-bit-list lhs))
        rhs (apply list (ensure-bit-list rhs))
        width (count lhs)]
    (when (not= width (count rhs))
      (throw (ex-info "Fixed-width addition requires equal widths"
                      {:lhs lhs
                       :rhs rhs})))
    (apply list (take width (concat (binary-add lhs rhs)
                                    (repeat 0))))))

(defn twos-complement-negate [bits]
  (let [bits (apply list (ensure-bit-list bits))]
    (fixed-width-add (map #(if (zero? %) 1 0) bits)
                     (pad-binary-list '(1) (count bits)))))

(defn twos-complement-add [lhs rhs]
  (fixed-width-add lhs rhs))

(defn twos-complement-subtract [lhs rhs]
  (twos-complement-add lhs (twos-complement-negate rhs)))

(defn signed-int-to-tree [n width]
  (encoding/binary-list-to-tree (signed-int-to-binary-list n width)))

(defn tree-to-signed-int [tree]
  (binary-list-to-signed-int (tree-to-binary-list tree)))

(defn- signed-long-to-unsigned-bigint [n width]
  (if (neg? n)
    (+ (pow2 width) (bigint n))
    (bigint n)))

(defn float32-to-binary-list [x]
  (unsigned-int-to-fixed-width-binary-list
   (Integer/toUnsignedLong (Float/floatToRawIntBits (float x)))
   32))

(defn binary-list-to-float32 [bits]
  (let [bits (apply list (ensure-bit-list bits))]
    (when (not= 32 (count bits))
      (throw (ex-info "float32 requires exactly 32 bits"
                      {:bits bits
                       :width (count bits)})))
    (Float/intBitsToFloat
     (unchecked-int (long (binary-list-to-unsigned-int bits))))))

(defn float32-to-tree [x]
  (encoding/binary-list-to-tree (float32-to-binary-list x)))

(defn tree-to-float32 [tree]
  (binary-list-to-float32 (tree-to-binary-list tree)))

(defn float64-to-binary-list [x]
  (unsigned-int-to-fixed-width-binary-list
   (signed-long-to-unsigned-bigint (Double/doubleToRawLongBits (double x)) 64)
   64))

(defn binary-list-to-float64 [bits]
  (let [bits (apply list (ensure-bit-list bits))
        unsigned-value (binary-list-to-unsigned-int bits)]
    (when (not= 64 (count bits))
      (throw (ex-info "float64 requires exactly 64 bits"
                      {:bits bits
                       :width (count bits)})))
    (Double/longBitsToDouble
     (long (if (>= unsigned-value (pow2 63))
             (- unsigned-value (pow2 64))
             unsigned-value)))))

(defn float64-to-tree [x]
  (encoding/binary-list-to-tree (float64-to-binary-list x)))

(defn tree-to-float64 [tree]
  (binary-list-to-float64 (tree-to-binary-list tree)))
