(ns trace-clj.arithmetic-test
  (:require [clojure.test :refer [deftest is testing]]
            [trace-clj.arithmetic :as arithmetic]
            [trace-clj.parser :as parser]))

(deftest tree-binary-conversion-test
  (testing "tree lists decode back into least-significant-bit-first bit lists"
    (is (= '(0 1)
           (arithmetic/tree-to-binary-list '(n n (n (n n) n)))))
    (is (= '(1 0 1 1)
           (arithmetic/tree-to-binary-list
            (parser/binary-list-to-tree '(1 0 1 1)))))
    (is (= 42N
           (arithmetic/tree-to-unsigned-int (parser/dec-to-tree 42))))
    (is (= (parser/dec-to-tree 42)
           (arithmetic/unsigned-int-to-tree 42)))))

(deftest unsigned-binary-arithmetic-test
  (testing "core unsigned arithmetic works on canonical LSB-first bit lists"
    (is (= '(0 0 1)
           (arithmetic/binary-inc '(1 1))))
    (is (= '(1 1)
           (arithmetic/binary-dec '(0 0 1))))
    (is (= '(0 0 0 1)
           (arithmetic/binary-add '(1 0 1) '(1 1))))
    (is (= '(0 1)
           (arithmetic/binary-subtract '(1 0 1) '(1 1))))
    (is (= '(1 1 1 1)
           (arithmetic/binary-multiply '(1 0 1) '(1 1))))
    (is (= '(0 0 1 0 1)
           (arithmetic/binary-shift-left '(1 0 1) 2)))
    (is (= '(1 0 1)
           (arithmetic/binary-shift-right '(0 0 1 0 1) 2)))
    (is (= {:quotient '(0 0 1)
            :remainder '(1)}
           (arithmetic/binary-divmod '(1 0 1 1) '(1 1))))
    (is (arithmetic/binary< '(1 1) '(1 0 1)))
    (is (arithmetic/binary>= '(1 0 1) '(1 0 1)))))

(deftest integer-encoding-test
  (testing "unsigned and signed integer encodings roundtrip"
    (is (= '()
           (arithmetic/unsigned-int-to-binary-list 0)))
    (is (= 42N
           (arithmetic/binary-list-to-unsigned-int '(0 1 0 1 0 1))))
    (is (= '(1 1 0 1 1 1 1 1)
           (arithmetic/signed-int-to-binary-list -5 8)))
    (is (= -5N
           (arithmetic/binary-list-to-signed-int '(1 1 0 1 1 1 1 1))))
    (is (= '(1 1 0 1 1 1 1 1)
           (arithmetic/twos-complement-negate
            (arithmetic/signed-int-to-binary-list 5 8))))
    (is (= -2N
           (arithmetic/binary-list-to-signed-int
            (arithmetic/twos-complement-add
             (arithmetic/signed-int-to-binary-list -5 8)
             (arithmetic/signed-int-to-binary-list 3 8)))))
    (is (= -5N
           (arithmetic/tree-to-signed-int
            (arithmetic/signed-int-to-tree -5 8))))))

(deftest float-encoding-test
  (testing "float32 and float64 roundtrip through bit lists and trees"
    (let [f32 (float -13.25)
          f32-bits (arithmetic/float32-to-binary-list f32)
          f32-roundtrip (arithmetic/binary-list-to-float32 f32-bits)
          f32-tree-roundtrip (arithmetic/tree-to-float32
                              (arithmetic/float32-to-tree f32))
          neg-zero32 (float -0.0)
          neg-zero32-bits (arithmetic/float32-to-binary-list neg-zero32)]
      (is (= 32 (count f32-bits)))
      (is (= (Float/floatToRawIntBits f32)
             (Float/floatToRawIntBits f32-roundtrip)))
      (is (= (Float/floatToRawIntBits f32)
             (Float/floatToRawIntBits f32-tree-roundtrip)))
      (is (= (Float/floatToRawIntBits neg-zero32)
             (Float/floatToRawIntBits
              (arithmetic/binary-list-to-float32 neg-zero32-bits)))))
    (let [f64 -13.25
          f64-bits (arithmetic/float64-to-binary-list f64)
          f64-roundtrip (arithmetic/binary-list-to-float64 f64-bits)
          f64-tree-roundtrip (arithmetic/tree-to-float64
                              (arithmetic/float64-to-tree f64))
          neg-zero64 -0.0
          neg-zero64-bits (arithmetic/float64-to-binary-list neg-zero64)]
      (is (= 64 (count f64-bits)))
      (is (= (Double/doubleToRawLongBits f64)
             (Double/doubleToRawLongBits f64-roundtrip)))
      (is (= (Double/doubleToRawLongBits f64)
             (Double/doubleToRawLongBits f64-tree-roundtrip)))
      (is (= (Double/doubleToRawLongBits neg-zero64)
             (Double/doubleToRawLongBits
              (arithmetic/binary-list-to-float64 neg-zero64-bits)))))))
