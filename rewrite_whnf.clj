(ns rewrite-whnf
  (:require [clojure.string :as str]))

(def array-vm-code (slurp "src/trace_clj/array_vm.clj"))

(def start-idx (str/index-of array-vm-code "(defn reduce-whnf"))
(def end-idx (str/index-of array-vm-code "(defn reduce-normal"))

(def new-whnf "
(defn reduce-whnf ^long [^ArrayVM vm ^long root-idx]
  (loop [curr root-idx]
    (let [curr (resolve-indir vm curr)
          base-sp (vm-get-spine-ptr vm)
          d (get-spine-depth vm curr base-sp)]
      (if (< d 3)
        curr
        (let [arg1-uneval (resolve-indir vm (vm-cdr vm (aget (.-spine_r vm) (+ base-sp (- d 1)))))
              arg1 (reduce-whnf vm arg1-uneval)
              d-a1 (get-spine-depth vm arg1 base-sp)

              A (if (>= d-a1 1) (resolve-indir vm (vm-cdr vm (aget (.-spine_r vm) (+ base-sp (- d-a1 1))))) 0)
              B (if (>= d-a1 2) (resolve-indir vm (vm-cdr vm (aget (.-spine_r vm) (+ base-sp (- d-a1 2))))) 0)

              _ (get-spine-depth vm curr base-sp)
              arg2 (resolve-indir vm (vm-cdr vm (aget (.-spine_r vm) (+ base-sp (- d 2)))))
              arg3-uneval (resolve-indir vm (vm-cdr vm (aget (.-spine_r vm) (+ base-sp (- d 3)))))
              redex3 (aget (.-spine_r vm) (+ base-sp (- d 3)))]

          (cond
            ;; K-Rule
            (= d-a1 0)
            (do (make-indirection! vm redex3 arg2)
                (recur curr))

            ;; S-Rule
            (= d-a1 1)
            (let [l (vm-cons vm A arg3-uneval)
                  r (vm-cons vm arg2 arg3-uneval)
                  res (vm-cons vm l r)]
              (make-indirection! vm redex3 res)
              (recur curr))

            ;; Triage-Rule
            :else
            (let [arg3 (reduce-whnf vm arg3-uneval)
                  d-arg3 (get-spine-depth vm arg3 base-sp)

                  X (if (>= d-arg3 1) (resolve-indir vm (vm-cdr vm (aget (.-spine_r vm) (+ base-sp (- d-arg3 1))))) 0)
                  Y (if (>= d-arg3 2) (resolve-indir vm (vm-cdr vm (aget (.-spine_r vm) (+ base-sp (- d-arg3 2))))) 0)

                  _ (get-spine-depth vm curr base-sp)]

              (cond
                ;; Target is Leaf -> A
                (= d-arg3 0)
                (do (make-indirection! vm redex3 A) (recur curr))

                ;; Target is Stem -> B X
                (= d-arg3 1)
                (let [res (vm-cons vm B X)]
                  (make-indirection! vm redex3 res) (recur curr))

                ;; Target is Fork -> C X Y (C is arg2)
                :else
                (let [cx (vm-cons vm arg2 X)
                      res (vm-cons vm cx Y)]
                  (make-indirection! vm redex3 res) (recur curr))))))))))

")

(def pre-str (subs array-vm-code 0 start-idx))
(def post-str (subs array-vm-code end-idx))

(spit "src/trace_clj/array_vm.clj" (str pre-str new-whnf post-str))
