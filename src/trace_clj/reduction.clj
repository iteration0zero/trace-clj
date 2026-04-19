(ns trace-clj.reduction
  (:require [clj-m.core :as m]))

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
        (m/unit [(second tree)
                 (first (rest (rest tree)))
                 (rest (rest (rest tree)))])))))

(defn tcons [t1 t2]
  (let [[t2f & t2r] (or (and (coll? t2)
                             t2)
                        (list t2))]
    (if (nil? t2f)
      (m/unit t1)
      (m/dplus
        (m/dplus
          (m/bind (parse-leaf t1)
            (fn [_]
              (tcons (list 'n t2f) t2r)))
          (m/bind (parse-stem t1)
            (fn [t1']
              (m/unit (tcons (list 'n t1' t2r) t2r)))))
        (m/bind (parse-fork t1)
          (fn [[t1' t1'']]
            (m/unit (list 'n t1' t1'' t2))))))))

(defn k-rule [tree]
  (m/bind (parse-fork tree)
    (fn [[l r r']]
      (m/bind (parse-leaf l)
        (fn [_]
          (m/unit (tcons r r')))))))

(defn s-rule [tree]
  (m/bind (parse-fork tree)
    (fn [[l r r']]
      (let [[r'f r'r] (or (and (coll? r')
                               r')
                          (list r'))]
        (m/bind (parse-stem l)
          (fn [l']
            (tcons (tcons (tcons l' r'f) (tcons r r'f))
                   r'r)))))))

(defn triage-rule [tree]
  (m/bind (parse-fork tree)
    (fn [[l r r']]
      (let [[r'f r'r] (or (and (coll? r')
                            r')
                        (list r'))]
        (tcons (m/bind (parse-fork l)
                 (fn [[lf lr]]
                   (m/dplus (m/dplus (m/bind (parse-leaf r'f)
                                       (fn [_]
                                         (m/unit lf)))
                              (m/bind (parse-stem r'f)
                                (fn [r'f']
                                  (tcons lr r'f'))))
                     (m/bind (parse-fork r'f)
                       (fn [[r'ff r'fr]]
                         (tcons (tcons r r'ff) r'fr))))))
               r'r)))))

(defn reduce-step [tree]
  (m/bind (parse-fork tree)
    (fn [_]
      (m/dplus (m/dplus (k-rule tree)
                 (s-rule tree))
        (triage-rule tree)))))