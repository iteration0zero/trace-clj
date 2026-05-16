(ns trace-clj.curriculum
  (:require [trace-clj.induction :as ind]
            [trace-clj.parser :as p]))

;; =============================================================================
;; 1. DATEN-GENERATOREN
;; =============================================================================

;; Hilfsfunktion, um Clojure-Listen in die Tree Calculus Listenstruktur zu überführen
;; (make-list 'A 'B) -> '(n A B)
(defn make-list [head tail]
  (list 'n head tail))

;; Symbole für die Testdaten
(def bit-0 '(n n))
(def bit-1 '(n (n n)))
(def A '(n (n (n n))))
(def B '(n (n (n (n n)))))

;; =============================================================================
;; 2. DAS CURRICULUM (Die Lehrpläne)
;; =============================================================================

(def curriculum-stages
  [
   ;; ---------------------------------------------------------
   ;; STUFE 1: Identität (I)
   ;; ---------------------------------------------------------
   {:name "Level 1: Identität sichern"
    :dataset [[bit-0 bit-0]
              [bit-1 bit-1]
              [A A]]
    :beam-width 5
    :max-iters 10
    :epsilon 0.1}

   ;; ---------------------------------------------------------
   ;; STUFE 2: Omega Kombinator (S I I)
   ;; ---------------------------------------------------------
   {:name "Level 2: Selbstapplikation (Omega)"
    :dataset [[bit-0 (list bit-0 bit-0)]
              [bit-1 (list bit-1 bit-1)]
              [A (list A A)]]
    :beam-width 5
    :max-iters 15
    :epsilon 0.1}

   ;; ---------------------------------------------------------
   ;; STUFE 3: Konstant 'I' ignorierer (K I) -> Vorstufe für Tail
   ;; ---------------------------------------------------------
   {:name "Level 3: Konstante Projektion (K I)"
    :dataset [[bit-0 'I]
              [bit-1 'I]
              [A 'I]
              [B 'I]]
    :beam-width 5
    :max-iters 10
    :epsilon 0.1}

   ;; ---------------------------------------------------------
   ;; STUFE 4: Listen-Dekonstruktion 'first' (Head)
   ;; ---------------------------------------------------------
   {:name "Level 4: Listen Head (first)"
    :dataset [;; Randfälle (werden von I gelöst)
              ['n 'n]
              [bit-1 bit-1]
              ;; Listen-Fälle: (n head tail) -> head
              [(make-list bit-0 bit-1) bit-0]
              [(make-list bit-1 bit-0) bit-1]
              [(make-list A B) A]
              [(make-list B A) B]]
    :beam-width 10
    :max-iters 20
    :epsilon 0.1}

   ;; ---------------------------------------------------------
   ;; STUFE 5: Listen-Dekonstruktion 'rest' (Tail)
   ;; ---------------------------------------------------------
   {:name "Level 5: Listen Tail (rest)"
    :dataset [;; Randfälle (werden von I gelöst)
              ['n 'n]
              [bit-1 bit-1]
              ;; Listen-Fälle: (n head tail) -> tail
              [(make-list bit-0 bit-1) bit-1]
              [(make-list bit-1 bit-0) bit-0]
              [(make-list A B) B]
              [(make-list B A) A]]
    :beam-width 10
    :max-iters 20
    :epsilon 0.1}])


;; =============================================================================
;; 3. DER META-LOOP (Lifelong Learning)
;; =============================================================================

;; Wir wrappen deine induce-Funktion, um ihr die Candidates explizit zu übergeben.
;; Hinweis: Du musst in `trace-clj.induction/induce` die Signatur ändern zu:
;; (defn induce [env dataset candidates beam-width max-iters epsilon] ...)

(defn run-meta-loop [env initial-candidates stages]
  (println "===========================================================")
  (println " INITIALISIERE META-LOOP (CURRICULUM LEARNING)")
  (println " Start-Kandidaten:" initial-candidates)
  (println "===========================================================\n")

  (loop [remaining-stages stages
         current-candidates initial-candidates
         learned-library {}]

    (if (empty? remaining-stages)
      (do
        (println "\n===========================================================")
        (println " CURRICULUM ABGESCHLOSSEN!")
        (println " Gelernte Bibliothek:")
        (clojure.pprint/pprint learned-library)
        (println "===========================================================")
        learned-library)

      (let [stage (first remaining-stages)
            stage-name (:name stage)
            dataset (:dataset stage)]

        (println "\n>>> STARTE STUFE:" stage-name)
        (println ">>> Datensatz Größe:" (count dataset) "Samples")

        ;; Aufruf der Induktions-Engine
        (let [best-program (ind/induce env
                             dataset
                             current-candidates
                             (:beam-width stage)
                             (:max-iters stage)
                             (:epsilon stage))]

          (println "\n<<< STUFE BEENDET:" stage-name)
          (println "<<< Induziertes Programm:" best-program)

          (recur (rest remaining-stages)
            ;; Elitismus auf Meta-Ebene: Das gelernte Programm wird
            ;; ein neuer Baustein für die nächste Stufe!
            (distinct (conj current-candidates best-program))
            ;; Speichere das Ergebnis im Lexikon
            (assoc learned-library stage-name best-program)))))))

;; =============================================================================
;; 4. ENTRY POINT
;; =============================================================================

(comment
  (in-ns 'trace-clj.curriculum)
  (def base-env {'K '(n n)
                 'I '(n (n (n n)) (n n))
                 'S '(n (n n))
                 'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))})

  (def primitives ['I 'K 'S 'triage])

  ;; Startet den kompletten Lernprozess
  (run-meta-loop base-env primitives curriculum-stages))
