(ns rewrite-normal
  (:require [clojure.string :as str]))

(def array-vm-code (slurp "src/trace_clj/array_vm.clj"))

(def start-idx (str/index-of array-vm-code "(defn reduce-normal"))

(def new-normal "
(defn reduce-normal ^long [^ArrayVM vm ^long root]
  (let [w (reduce-whnf vm root)]
    (if (<= w 0)
      w
      (let [wl (resolve-indir vm (vm-car vm w))
            wr (resolve-indir vm (vm-cdr vm w))]
        (aset (.-mem vm) (bit-shift-left w 1) (reduce-normal vm wl))
        (aset (.-mem vm) (unchecked-inc (bit-shift-left w 1)) (reduce-normal vm wr))
        w))))
")

(def pre-str (subs array-vm-code 0 start-idx))

(spit "src/trace_clj/array_vm.clj" (str pre-str new-normal))
