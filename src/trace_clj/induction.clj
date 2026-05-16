(ns trace-clj.induction
  (:require [trace-clj.reduction-graph :as r]
            [trace-clj.parser :as p]))

;; =============================================================================
;; 1. METRIKEN: Tree-Edit-Distance & Komplexität
;; =============================================================================

(defn tree-size [t]
  (if (coll? t)
    (reduce + 1 (map tree-size t))
    1))

;; Einfache, rekursive strukturelle Distanz (MVP für TED)
(defn tree-dist [t1 t2]
  (cond
    (= t1 t2) 0
    (and (coll? t1) (coll? t2))
    (let [c1 (count t1) c2 (count t2)
          diff (Math/abs (- c1 c2))]
      (+ diff (reduce + (map tree-dist t1 t2))))
    :else 1))

;; =============================================================================
;; 2. EVALUIERUNG: Anbindung an die Flat-Heap-VM
;; =============================================================================

(defn evaluate-candidate [env p [x y-target]]
  (let [;; Applikation bauen: (p x)
        app-ast (list p x)
        ;; Schnelle monadenfreie Kompilierung aus dem Parser
        compiled (p/convert-to-tree app-ast env)
        ;; Ausführung in der Flat-Heap-VM (Der leere String ist der Dummy-State)
        result ((r/reduce-normal compiled) "")]
    (tree-dist result y-target)))

(defn evaluate-pool [env candidates dataset]
  ;; pmap nutzt alle CPU-Kerne! Da die VM allokationsfrei ist, skaliert das linear.
  (pmap (fn [p]
          (let [losses (map #(evaluate-candidate env p %) dataset)
                n (count losses)
                mu (double (/ (reduce + losses) n))
                var (double (/ (reduce + (map #(Math/pow (- % mu) 2) losses)) n))
                size (tree-size p)]
            {:p p :mu mu :var var :size size}))
    candidates))

;; =============================================================================
;; 3. DIE MONADISCHEN OPERATOREN (Mutation)
;; =============================================================================

(defn expand-gen [p]
  ;; Generalisierung: Argumentabschirmung (K) und Pfadkopplung (S)
  [(list 'K p)
   (list 'S p 'I)
   (list 'S 'I p)])

(defn expand-spec [p]
  ;; Spezialisierung: Fallunterscheidung einziehen
  [(list 'triage p 'I 'I)
   (list 'triage 'I p 'I)
   (list 'triage 'I 'I p)])

(defn mutate [mode p]
  ;; Hier ließe sich später die Meta-Policy (RL) einhängen
  (if (= mode :generalize)
    (expand-gen p)
    (expand-spec p)))

;; =============================================================================
;; 4. DIE SUCH-ENGINE (Beam Search via List Monad)
;; =============================================================================

(defn induce [env dataset initial-candidates beam-width max-iters epsilon]
  (println "\nStarte holistische Programmsuche...")
  (loop [iter 0
         ;; Die Start-Hypothesen kommen jetzt dynamisch vom Meta-Loop
         candidates initial-candidates
         mode :generalize]

    (let [evaluated (evaluate-pool env candidates dataset)
          ;; Ockhams Rasiermesser: Sortiere primär nach Fehler, sekundär nach Größe
          sorted (sort-by (juxt :mu :size) evaluated)
          best (first sorted)
          best-p (:p best)
          mu (:mu best)
          variance (:var best)]

      (println (format "Iter %03d | Mode: %-10s | Mu: %.2f | Var: %.2f | Size: %2d | Best: %s"
                 iter (name mode) mu (double variance) (:size best) best-p))

      (cond
        ;; 1. Abbruchbedingung: Perfektes Programm gefunden
        (== mu 0.0)
        (do (println "\n=> ERFOLG: Perfektes Programm induziert!")
          best-p)

        ;; 2. Abbruchbedingung: Timeout
        (>= iter max-iters)
        (do (println "\n=> TIMEOUT: Keine exakte Lösung in vorgegebener Zeit.")
          best-p)

        ;; 3. Monadische Expansion
        :else
        (let [;; Plateau-Detektion: Wenn Varianz unter Epsilon fällt, wechsle auf Spezialisierung
              next-mode (if (and (> mu 0) (< variance epsilon))
                          :specialize
                          :generalize)

              ;; Selektion (Beam)
              survivors (map :p (take beam-width sorted))

              ;; List-Monade: mapcat über Mutationen
              next-gen (mapcat #(mutate next-mode %) survivors)

              ;; Elitismus
              new-candidates (distinct (concat survivors next-gen))]

          (recur (inc iter) new-candidates next-mode))))))