(ns rewrite-spine2
  (:require [clojure.string :as str]))

(def array-vm-code (slurp "src/trace_clj/array_vm.clj"))

(def new-code (str/replace array-vm-code "(.-spine vm)" "(.-spine_r vm)"))
;; Wait, I used (bit-shift-left ... 1) because I thought it was a flat memory array!
;; But spine_r is a NORMAL array of pointers!
;; So it shouldn't be bit-shift-left 1! It should just be the index!
(def new-code2 (str/replace new-code "(bit-shift-left (+ base-sp d) 1)" "(+ base-sp d)"))
(def new-code3 (str/replace new-code2 "(bit-shift-left (+ base-sp 1) 1)" "(+ base-sp 1)"))
(def new-code4 (str/replace new-code3 "(bit-shift-left (+ base-sp 2) 1)" "(+ base-sp 2)"))
(def new-code5 (str/replace new-code4 "(bit-shift-left (+ base-sp 3) 1)" "(+ base-sp 3)"))

(spit "src/trace_clj/array_vm.clj" new-code5)
