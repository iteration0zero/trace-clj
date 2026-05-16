(ns trace-clj.reduction
  (:require [clj-m.core :as m]))

(defn mfoldl
  ([f init s]
   (if (empty? s)
     (m/unit init)
     (m/bind (mfoldl f init (rest s))
       (fn [sres]
         (f (first s) sres)))))
  ([f s]
   (if (empty? s)
     m/zero
     (m/dplus
       (m/bind (mfoldl f (rest s))
         (fn [sres]
           (m/bind (f (first s) sres)
             (fn [res]
               (m/unit res)))))
       (m/unit (first s))))))

(defn mfoldr [f init s]
  (if (empty? s)
    (m/unit init)
    (m/bind (f init (first s))
      (fn [res]
        (mfoldr f res (rest s))))))

(defn tcoll? [tree]
  (if (coll? tree)
    (m/unit tree)
    m/zero))

(defn parse-leaf [tree]
  (if (= tree 'n)
    (m/unit 'n)
    m/zero))

(defn parse-stem [tree]
  (m/bind (tcoll? tree)
    (fn [tree]
      (m/bind (parse-leaf (first tree))
        (fn [_]
          (if (not (empty? (rest (rest tree))))
            m/zero
            (m/unit (second tree))))))))

(defn parse-fork [tree]
  (m/bind (tcoll? tree)
    (fn [tree]
      (m/bind (parse-leaf (first tree))
        (fn [_]
          (if (and (second tree)
                (first (rest (rest tree))))
            (m/unit [(second tree)
                     (first (rest (rest tree)))
                     (rest (rest (rest tree)))])
            m/zero))))))

(defn tcons [t1 t2]
  (if (nil? t2)
    (m/unit t1)
    (m/dplus
      (m/dplus
        (m/bind (parse-leaf t1)
          (fn [_]
            (m/unit (list 'n t2))))
        (m/bind (parse-stem t1)
          (fn [t1']
            (m/unit (list 'n t1' t2)))))
      (m/bind (parse-fork t1)
        (fn [[t1' t1'' t1''']]
          (m/unit (concat (list 'n t1' t1'')
                          (concat t1''' (list t2)))))))))

(defn k-rule [tree]
  (m/bind (parse-fork tree)
    (fn [[l r r']]
      (m/bind (parse-leaf l)
        (fn [_]
          (if (empty? r')
            m/zero
            (mfoldr tcons r (rest r'))))))))

(defn s-rule [tree]
  (m/bind (parse-fork tree)
    (fn [[l r r']]
      (if (empty? r')
        m/zero
        (let [r'f (first r')
              r'r (rest r')]
          (m/bind (parse-stem l)
            (fn [l']
              (m/bind (tcons l' r'f)
                (fn [r_]
                  (m/bind (tcons r r'f)
                    (fn [r__]
                      (m/bind (tcons r_ r__)
                        (fn [r___]
                          (mfoldr tcons r___ r'r))))))))))))))

(defn triage-rule [tree]
  (m/bind (parse-fork tree)
    (fn [[l r r']]
      (if (empty? r')
        m/zero
        (let [r'f (first r')
              r'r (rest r')]
          (m/bind (parse-fork l)
            (fn [[lf lr lr']]
              (if (not (empty? lr'))
                m/zero
                (m/bind
                  (m/dplus
                    (m/dplus
                      (m/bind (parse-leaf r'f)
                        (fn [_]
                          (m/unit lf)))

                      (m/bind (parse-stem r'f)
                        (fn [r'f']
                          (tcons lr r'f'))))
                    (m/bind (parse-fork r'f)
                      (fn [[r'ff r'fr r'fr']]
                        (if (not (empty? r'fr'))
                          m/zero
                          (m/bind (tcons r r'ff)
                            (fn [r_]
                              (tcons r_ r'fr)))))))
                  (fn [r]
                    (mfoldr tcons r r'r)))))))))))

(defn nf? [tree]
  (m/dplus
    (parse-leaf tree)
    (m/dplus
      (m/bind (parse-stem tree)
        (fn [t]
          (m/bind (nf? t)
            (fn [_]
              (m/unit tree)))))
      (m/bind (parse-fork tree)
        (fn [[l r r']]
          (m/bind (nf? l)
            (fn [_]
              (m/bind (nf? r)
                (fn [_]
                  (if (empty? r')
                    (m/unit tree)
                    m/zero))))))))))

(declare reduce-step)

(defn reduce-args [args]
  (if (empty? args)
    m/zero
    (m/dplus (m/bind (reduce-step (first args))
               (fn [farg]
                 (m/unit (cons farg (rest args)))))
      (m/bind (reduce-args (rest args))
        (fn [rargs]
          (m/unit (cons (first args) rargs)))))))

(defn reduce-step [tree]
  (m/dplus
    (m/dplus
      ;; 1. Normal Order: Top-Level Regeln zwingend zuerst anwenden (löscht unendliche Pfade)
      (m/dplus
        (m/dplus
          (k-rule tree)
          (s-rule tree))
        (triage-rule tree))
      ;; 2. Fallback: Erst in die Kinder absteigen, wenn der Knoten selbst in Normalform ist
      (m/bind (parse-fork tree)
        (fn [[l r r']]
          (m/dplus (m/bind (reduce-step l)
                     (fn [l_]
                       (m/unit (concat (list 'n l_ r) r'))))
            (m/bind (reduce-step r)
              (fn [r_]
                (m/unit (concat (list 'n l r_) r'))))))))
    (m/bind (parse-fork tree)
      (fn [[l r r']]
        (m/bind (reduce-args r')
          (fn [r']
            (m/unit (concat (list 'n l r) r'))))))))

(defn tree? [expr]
  (m/bind (m/dplus (m/dplus (parse-leaf expr)
                     (m/bind (parse-stem expr)
                       tree?))
            (m/bind (parse-fork expr)
              (fn [[l r r']]
                (m/bind (tree? l)
                  (fn [_]
                    (m/bind (tree? r)
                      (fn [_]
                        (mfoldl (fn [e acc]
                                  (m/bind (tree? e)
                                    (fn [_]
                                      (m/unit true))))
                                r'))))))))
    (fn [_]
      (m/unit expr))))

(defn reduce-normal [expr]
  (fn [state]
    (loop [curr-expr expr]
      ;; Wir erzeugen die monadische Aktion für einen Schritt und führen sie direkt mit dem state aus.
      (let [step-action (reduce-step curr-expr)
            step-result (step-action state)]
        (if (empty? step-result)
          ;; Wenn der Schritt fehlschlägt (m/zero), sind wir am Ende.
          ;; Wir übergeben an nf?, um zu prüfen, ob es eine gültige Normalform ist.
          ((nf? curr-expr) state)
          ;; Wenn der Schritt erfolgreich war, extrahieren wir den neuen Baum
          ;; und iterieren per recur, ohne den JVM-Stack zu belasten.
          (let [[next-expr next-state] (first step-result)]
            (recur next-expr)))))))

(def reduce-normal (memoize reduce-normal))