(ns rewrite-spine
  (:require [clojure.string :as str]))

(def array-vm-code (slurp "src/trace_clj/array_vm.clj"))

(def new-code (str/replace array-vm-code "(vm-set-spine-r vm (+ base-sp d) curr)" "(aset (.-spine vm) (bit-shift-left (+ base-sp d) 1) curr)"))
(def new-code2 (str/replace new-code "(vm-get-spine-r vm (+ base-sp 1))" "(aget (.-spine vm) (bit-shift-left (+ base-sp 1) 1))"))
(def new-code3 (str/replace new-code2 "(vm-get-spine-r vm (+ base-sp 2))" "(aget (.-spine vm) (bit-shift-left (+ base-sp 2) 1))"))
(def new-code4 (str/replace new-code3 "(vm-get-spine-r vm (+ base-sp 3))" "(aget (.-spine vm) (bit-shift-left (+ base-sp 3) 1))"))

(spit "src/trace_clj/array_vm.clj" new-code4)
