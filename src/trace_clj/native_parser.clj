(ns trace-clj.native-parser
  (:require [clojure.java.shell :as sh]
            [clojure.edn :as edn]))

(defn parse-with-odin [input-string]
  (let [result (sh/sh "resources/trace_parser" :in input-string)]
    (if (zero? (:exit result))
      ;; Der Odin-Parser liefert einen sauberen String,
      ;; edn/read-string wandelt ihn sofort in Clojure-Listen und Symbole um.
      (edn/read-string (:out result))
      (throw (Exception. (str "Odin Parser Error: " (:err result)))))))


(comment
  (in-ns 'trace-clj.native-parser)
  (def raw-input "(add (inc nnil) (inc nnil))")
  (def ast (parse-with-odin raw-input)))
  ;; ast ist nun eine echte Clojure-Liste: (add (inc nnil) (inc nnil))
  ;; Bereit für deine High-Speed reduce-normal VM!
