(ns trace-clj.core
  (:require [trace-clj.array-vm :as vm]
            [trace-clj.parser :refer [convert-to-tree]]
            [trace-clj.native-parser :refer [parse-with-odin]]))

;; =============================================================================
;; Standard Tree Calculus Environment
;; =============================================================================
;;
;; Tree Calculus has a single constructor △ (written `n` here).
;; All data and computation is encoded as trees built from △.
;;
;; Reduction rules (where a,b,c are trees):
;;   △ △ b c           → b                         (K-rule)
;;   △ (△ a) b c       → ((a c) (b c))             (S-rule)
;;   △ (△ a₁ a₂) b c   → triage on c:
;;                         c = △        → a₁
;;                         c = (△ x)    → (a₂ x)
;;                         c = (△ x y)  → ((b x) y)

(def base-env
  "Core combinators and data constructors for Tree Calculus."
  {;; --- Primitive Combinators ---
   'I      '(n (n (n n)) (n n))                                      ;; Identity: I x = x
   'K      '(n n)                                                     ;; Konstant: K x y = x
   'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))                  ;; Case analysis on tree shape

   ;; --- Fixed-Point Combinator ---
   'Y      '(fn f ((fn x (x x)) (fn x (f (x x)))))                  ;; Y f = f (Y f)

   ;; --- Pair / List Constructors ---
   'cons   '(fn h (fn t (n h t)))                                    ;; cons h t = (△ h t)
   'nnil   'n                                                         ;; nil = △

   ;; --- Accessors via triage ---
   'head   '(triage I I (fn a (fn b a)))
   'tail   '(triage I I (fn a (fn b b)))

   ;; --- Binary Number Encoding ---
   ;; Numbers are little-endian bit-lists using cons/nnil:
   ;;   0 = nnil = △
   ;;   1 = (cons bit-1 nnil)
   ;;   2 = (cons bit-0 (cons bit-1 nnil))
   ;;   3 = (cons bit-1 (cons bit-1 nnil))
   ;; Bits: bit-0 = (△ △) = stem, bit-1 = (△ (△ △)) = fork with empty children
   'bit-0  '(n n)                                                    ;; stem: 0
   'bit-1  '(n (n n))                                                ;; fork-ish: 1

   ;; --- Bit Dispatch ---
   ;; if-bit bit b-zero b-one: dispatches on whether bit is bit-0 or bit-1
   'if-bit '(fn bit (fn b-zero (fn b-one
              (triage I
                (fn inner (triage b-zero (fn _ b-one) I inner))
                I bit))))

   ;; --- Arithmetic ---
   'inc    '(Y (fn f (fn bits
              (triage
                (cons bit-1 nnil)                                     ;; inc 0 = 1
                I
                (fn h (fn t
                  (if-bit h
                    (cons bit-1 t)                                    ;; bit-0 → bit-1, done
                    (cons bit-0 (f t)))))                             ;; bit-1 → bit-0, carry
                bits))))

   'add    '(Y (fn f (fn a (fn b
              (triage b I
                (fn ha (fn ta
                  (triage a I
                    (fn hb (fn tb
                      (if-bit ha
                        (if-bit hb
                          (cons bit-0 (f ta tb))                      ;; 0+0 = 0
                          (cons bit-1 (f ta tb)))                     ;; 0+1 = 1
                        (if-bit hb
                          (cons bit-1 (f ta tb))                      ;; 1+0 = 1
                          (cons bit-0 (inc (f ta tb)))))))            ;; 1+1 = 0, carry
                    b)))
                a)))))

   'mul    '(Y (fn f (fn a (fn b
              (triage nnil I
                (fn ha (fn ta
                  (if-bit ha
                    (cons bit-0 (f ta b))                             ;; bit-0: shift only
                    (add b (cons bit-0 (f ta b))))))                  ;; bit-1: add + shift
                a)))))

   ;; --- Derived combinators ---
   'd      '(fn m (fn x (fn y (x y (m y)))))

   ;; --- Type predicates (return K=true or KI=false) ---
   'is-leaf '(triage K (fn _ (K I)) (fn _ (fn _ (K I))))
   'is-stem '(triage (K I) (fn _ K) (fn _ (fn _ (K I))))
   'is-fork '(triage (K I) (fn _ (K I)) (fn _ (fn _ K)))
   })

;; =============================================================================
;; Decoding Helpers
;; =============================================================================

(defn tc-bit->int
  "Decode a tree bit value to 0 or 1.
   bit-0 = (n n) → 0,  bit-1 = (n (n n)) → 1."
  [tree]
  (cond
    (= tree '(n n))      0   ;; stem = bit-0
    (= tree '(n (n n)))  1   ;; fork = bit-1
    :else (throw (ex-info "Not a valid bit" {:tree tree}))))

(defn tc->int
  "Decode a Tree Calculus binary number to a Clojure integer.
   Numbers are little-endian bit-lists: (n bit rest)."
  [tree]
  (loop [t tree, factor 1N, acc 0N]
    (cond
      (= t 'n) (long acc)                                            ;; nnil = end of number
      (and (coll? t) (= (first t) 'n) (= (count t) 3))
      (let [bit (tc-bit->int (second t))
            rest-bits (nth t 2)]
        (recur rest-bits (*' factor 2) (+ acc (*' factor bit))))
      :else (throw (ex-info "Not a valid binary number" {:tree t})))))

(defn int->tc
  "Encode a non-negative integer as a Tree Calculus expression string."
  [n]
  (if (zero? n) "nnil"
    (let [bit (if (zero? (mod n 2)) "bit-0" "bit-1")]
      (str "(cons " bit " " (int->tc (quot n 2)) ")"))))

;; =============================================================================
;; Evaluation API
;; =============================================================================

(defn tc-eval
  "Parse, compile, and reduce a Tree Calculus expression string.
   Returns the fully normalized tree."
  ([expr-str] (tc-eval expr-str base-env))
  ([expr-str env]
   (vm/reduce-tree (convert-to-tree (parse-with-odin expr-str) env))))

(defn tc-eval-int
  "Evaluate and decode the result as an unsigned integer."
  ([expr-str] (tc-eval-int expr-str base-env))
  ([expr-str env]
   (tc->int (tc-eval expr-str env))))

(defn tc-eval-bool
  "Evaluate and decode: K = true, (K I) = false."
  ([expr-str] (tc-eval-bool expr-str base-env))
  ([expr-str env]
   (let [result (tc-eval expr-str env)]
     (cond
       (= result '(n n))                      true    ;; K
       (= result '(n n (n (n (n n)) (n n))))  false   ;; K I (fully expanded)
       :else result))))

;; =============================================================================
;; REPL Examples — evaluate interactively via (in-ns 'trace-clj.core)
;; =============================================================================

(comment
  ;; Load fresh:
  (in-ns 'trace-clj.core)
  (require '[trace-clj.array-vm :as vm] :reload)
  (require '[trace-clj.parser :refer [convert-to-tree]] :reload)
  (require '[trace-clj.native-parser :refer [parse-with-odin]])

  ;; =========================================================================
  ;; 1. BASIC COMBINATORS
  ;; =========================================================================

  ;; Identity: I x = x
  (tc-eval "(I n)")           ;=> n
  (tc-eval "(I (n n))")       ;=> (n n)
  (tc-eval "(I (n n n))")     ;=> (n n n)

  ;; Konstant: K x y = x  (always returns the first argument)
  (tc-eval "(K n (n n))")     ;=> n
  (tc-eval "(K (n n) n)")     ;=> (n n)
  (tc-eval "(K (n n n) n)")   ;=> (n n n)

  ;; S combinator via bracket abstraction:  S x y z = (x z)(y z)
  ;; S K K = I  (the classical combinator identity)
  (tc-eval "((fn x (fn y (fn z (x z (y z))))) K K n)")       ;=> n
  (tc-eval "((fn x (fn y (fn z (x z (y z))))) K K (n n))")   ;=> (n n)

  ;; =========================================================================
  ;; 2. TRIAGE — the unique power of Tree Calculus
  ;; =========================================================================
  ;;
  ;; triage lf sf ff target:
  ;;   target = △           → lf          (leaf case)
  ;;   target = (△ x)       → (sf x)      (stem case)
  ;;   target = (△ x y)     → (ff x y)    (fork case)

  ;; Detect a leaf:
  (tc-eval "(triage (n n) I I n)")               ;=> (n n)  — leaf matched

  ;; Detect a stem, extract its value:
  (tc-eval "(triage n I I (n (n n)))")            ;=> (n n)  — stem, I applied to (n n)

  ;; Detect a fork, apply K to its children:
  (tc-eval "(triage n n K (n n (n n)))")          ;=> n  — fork, K n (n n) = n

  ;; =========================================================================
  ;; 3. BOOLEANS — K = true, K I = false
  ;; =========================================================================

  ;; Type predicates — returns K (true) or K I (false)
  (tc-eval-bool "(is-leaf n)")          ;=> true
  (tc-eval-bool "(is-leaf (n n))")      ;=> false
  (tc-eval-bool "(is-stem (n n))")      ;=> true
  (tc-eval-bool "(is-stem (n n n))")    ;=> false
  (tc-eval-bool "(is-fork (n n n))")    ;=> true
  (tc-eval-bool "(is-fork n)")          ;=> false

  ;; Boolean selection:
  (tc-eval "(K (n n) n)")               ;=> (n n)   — K selects first = true branch
  (tc-eval "((K I) (n n) n)")           ;=> n       — K I selects second = false branch

  ;; =========================================================================
  ;; 4. PAIRS AND LISTS
  ;; =========================================================================

  ;; cons h t = (△ h t),  a fork
  (tc-eval "(cons n (n n))")               ;=> (n n (n n))

  ;; head/tail extraction
  (tc-eval "(head (cons (n n) n))")        ;=> (n n)
  (tc-eval "(tail (cons (n n) n))")        ;=> n

  ;; Nested list: [a, b] = cons a (cons b nnil)
  (tc-eval "(head (cons (n n) (cons (n n n) nnil)))")
  ;=> (n n)   — first element

  (tc-eval "(head (tail (cons (n n) (cons (n n n) nnil))))")
  ;=> (n n n)   — second element

  (tc-eval "(tail (tail (cons (n n) (cons (n n n) nnil))))")
  ;=> n         — end of list (nnil)

  ;; =========================================================================
  ;; 5. BINARY ARITHMETIC
  ;; =========================================================================
  ;;
  ;; Numbers are little-endian bit-lists:
  ;;   0 = nnil = △
  ;;   1 = (cons bit-1 nnil)     — binary: 1
  ;;   2 = (cons bit-0 (cons bit-1 nnil))   — binary: 10
  ;;   3 = (cons bit-1 (cons bit-1 nnil))   — binary: 11
  ;;   4 = (cons bit-0 (cons bit-0 (cons bit-1 nnil)))  — binary: 100
  ;;   5 = (cons bit-1 (cons bit-0 (cons bit-1 nnil)))  — binary: 101

  ;; --- Increment ---
  (tc-eval-int "(inc nnil)")                    ;=> 1
  (tc-eval-int "(inc (inc nnil))")              ;=> 2
  (tc-eval-int "(inc (inc (inc nnil)))")        ;=> 3
  (tc-eval-int "(inc (inc (inc (inc nnil))))")  ;=> 4

  ;; --- Addition ---
  (tc-eval-int "(add (inc nnil) (inc nnil))")                       ;=> 2   (1+1)
  (tc-eval-int "(add (inc (inc nnil)) (inc nnil))")                 ;=> 3   (2+1)
  (tc-eval-int "(add (inc (inc nnil)) (inc (inc nnil)))")           ;=> 4   (2+2)
  (tc-eval-int "(add (inc (inc (inc nnil))) (inc (inc nnil)))")     ;=> 5   (3+2)

  ;; --- Multiplication ---
  (tc-eval-int "(mul (inc (inc nnil)) (inc (inc nnil)))")           ;=> 4   (2×2)
  (tc-eval-int "(mul (inc (inc nnil)) (inc (inc (inc nnil))))")     ;=> 6   (2×3)
  (tc-eval-int "(mul (inc (inc (inc nnil))) (inc (inc (inc nnil))))")  ;=> 9  (3×3)

  ;; --- Using int->tc helper for larger numbers ---
  (tc-eval-int (str "(add " (int->tc 7) " " (int->tc 5) ")"))      ;=> 12  (7+5)
  (tc-eval-int (str "(mul " (int->tc 4) " " (int->tc 5) ")"))      ;=> 20  (4×5)

  ;; =========================================================================
  ;; 6. HIGHER-ORDER FUNCTIONS
  ;; =========================================================================

  ;; Double: double n = n + n
  (tc-eval-int "((fn x (add x x)) (inc (inc (inc nnil))))")   ;=> 6  (double 3)

  ;; Compose: (f ∘ g)(x) = f(g(x))
  (tc-eval-int "((fn f (fn g (fn x (f (g x))))) inc inc nnil)")  ;=> 2  (inc∘inc)(0)

  ;; Triple increment:
  (tc-eval-int "((fn f (fn g (fn x (f (g x))))) inc
                  ((fn f (fn g (fn x (f (g x))))) inc inc)
                  nnil)")                                           ;=> 3

  ;; Apply-twice:  twice f x = f (f x)
  (tc-eval-int "((fn f (fn x (f (f x)))) inc nnil)")              ;=> 2
  (tc-eval-int "((fn f (fn x (f (f x)))) inc (inc nnil))")        ;=> 3

  ;; =========================================================================
  ;; 7. CHURCH NUMERALS via lambda abstraction
  ;; =========================================================================
  ;;
  ;; Church numerals: zero = λf.λx.x, succ n = λf.λx.f(n f x)
  ;; We apply them to (λx.(n x)) which wraps in a stem, and base case n:

  ;; Church 0: applies f zero times
  (tc-eval "((fn f (fn x x)) (fn x (n x)) n)")
  ;=> n   — zero wraps

  ;; Church 1: applies f once
  (tc-eval "((fn f (fn x (f x))) (fn x (n x)) n)")
  ;=> (n n)   — one wrap

  ;; Church 2: applies f twice
  (tc-eval "((fn f (fn x (f (f x)))) (fn x (n x)) n)")
  ;=> (n (n n))   — two wraps

  ;; Church 3:
  (tc-eval "((fn f (fn x (f (f (f x))))) (fn x (n x)) n)")
  ;=> (n (n (n n)))   — three wraps

  ;; Church addition: add m n = λf.λx. m f (n f x)
  ;; Church 2 + Church 3 = Church 5
  (tc-eval "((fn m (fn nn (fn f (fn x (m f (nn f x))))))
              (fn f (fn x (f (f x))))
              (fn f (fn x (f (f (f x)))))
              (fn x (n x)) n)")
  ;=> (n (n (n (n (n n)))))   — five wraps!

  ;; =========================================================================
  ;; 8. RAW TREE MANIPULATION
  ;; =========================================================================

  ;; Self-application (Ω doesn't terminate, but partial app is fine):
  ;; (fn x (x x)) applied to K = K K = (n n) applied to (n n)
  (tc-eval "((fn x (x x)) K (n n))")
  ;=> (n n)   — K K y = K y = ... K (n n) = (n n)... actually K K y = K

  ;; Build a tree and inspect:
  (tc-eval "(cons (cons n n) (cons n (cons (n n) nnil)))")
  ;=> a nested tree structure

  ;; =========================================================================
  ;; 9. PERFORMANCE BENCHMARKS
  ;; =========================================================================

  ;; Warm up the persistent subprocess first:
  (tc-eval "n")

  (time (tc-eval "(I n)"))                                            ;=> ~0.2ms
  (time (tc-eval "(K (n n) n)"))                                      ;=> ~0.2ms
  (time (tc-eval-int "(inc nnil)"))                                   ;=> ~1.5ms
  (time (tc-eval-int "(add (inc nnil) (inc nnil))"))                  ;=> ~9ms
  (time (tc-eval-int "(mul (inc (inc nnil)) (inc (inc (inc nnil))))")  )  ;=> ~15ms

  ;; Shut down the native subprocess when done:
  (vm/shutdown-reducer!)
  )
