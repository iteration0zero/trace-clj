(ns trace-clj.parser
  (:require [clj-m.core :as m]))

(defn mfoldl [f init s]
  (if (empty? s)
    (m/unit init)
    (m/bind (mfoldl f init (rest s))
      (fn [sres]
        (f (first s) sres)))))

(defn mfoldr [f init s]
  (if (empty? s)
    (m/unit init)
    (m/bind (f init (first s))
      (fn [res]
        (mfoldr f res (rest s))))))

(defn subst [substm s]
  (mfoldl (fn [e acc]
            (if (coll? e)
              (m/bind (subst substm e)
                (fn [eres]
                  (m/unit (cons eres acc))))
              (if (get substm e)
                (m/unit (cons (get substm e) acc))
                (m/unit (cons e acc)))))
          '()
          s))

(defn gseq [gparsef s]
  (mfoldl (fn [e cp]
            (m/bind (gparsef e)
              (fn [ep]
                (m/unit (m/bind ep
                          (fn [eres]
                            (m/bind cp
                              (fn [cres]
                                (prn "parsed seq element: " cres)
                                (m/unit (cons eres cres))))))))))
          (m/unit '())
          s))

(defn galt [gparsef s]
  (m/bind (gparsef (first s))
    (fn [fs]
      (mfoldl (fn [e cp]
                (m/bind (gparsef e)
                  (fn [ep]
                    (m/unit (m/dplus cp
                                     ep)))))
        fs
        (rest s)))))

(defn gcoll? [e]
  (if (coll? e)
    (m/unit e)
    m/zero))

(defn geq [e1 e2]
  (if (= e1 e2)
    (m/unit true)
    m/zero))

(defn gand [gparsef & gpart]
  (gseq gparsef gpart))

(defn gor [gparsef & gpart]
  (galt gparsef gpart))

(defn gopt [gparsef & gpart]
  (m/bind (gparsef (first gpart))
    (fn [ip]
      (prn "opt ip: " ip)
      (m/unit (m/dplus ip
                       (m/unit ""))))))

(defn gchar [_ c]
  (m/unit (m/bind (m/fetch 0)
            (fn [s]
              (prn "parsing char:" c)
              (if (and (not (empty? s))
                       (= (first s) c))
                (m/bind (m/p-update 0 rest)
                  (fn [_]
                    (m/unit c)))
                m/zero)))))

(defn gref [_ & gpart]
  (m/unit (m/bind (m/fetch 1)
            (fn [g]
              (get g (first gpart))))))

(defn gunit [gparsef & gpart]
  (m/unit (m/bind (m/fetch 0)
            (fn [_]
              (prn "unit called with: " (first gpart))
              (m/unit (first gpart))))))

(defn gbind [gparsef & gpart]
  (m/bind (gparsef (first gpart))
    (fn [a]
      (m/bind (gparsef (first (rest gpart)))
        (fn [f]
          (m/unit (m/bind a f)))))))

(defn gdplus [gparsef & gpart]
  (m/bind (gparsef (first gpart))
    (fn [a]
      (m/bind (gparsef (first (rest gpart)))
        (fn [b]
          (m/unit (m/dplus a b)))))))

(defn gfn [gparsef & gpart]
  (m/unit (fn [arg]
            (m/bind (subst {(first gpart) arg}
                           (first (rest gpart)))
                    (fn [f]
                      (m/bind (gparsef f)
                        (fn [fp]
                          fp)))))))

(defn gzero [_]
  m/zero)

(defn gparse-r [rhs]
  (if (char? rhs)
    (gchar gparse-r rhs)
    (if (coll? rhs)
      (m/bind (m/fetch 1)
        (fn [g]
          (prn "calling nt: " (first rhs))
          (prn rhs)
          (if (get g (first rhs))
            (apply (partial (get g (first rhs)) gparse-r) (rest rhs))
            m/zero)))
      m/zero)))

(def gparse-g
  (partial mfoldl
           (fn [[nt rhs] acc]
             (m/bind (gparse-r rhs)
               (fn [rhsp]
                 (m/unit (assoc acc nt rhsp)))))
           {}))

(defn refp [r]
  (m/bind (m/fetch 1)
    (fn [g]
      (get g r))))

(defn coll?p [_ e]
  (m/unit (if (coll? e)
            (m/unit true)
            (m/unit false))))

(defn ifp [parsef & [t c a & _]]
  (m/unit
    (m/bind (parsef c)
      (fn [c]
        (m/bind (parsef a)
          (fn [a]
            (m/unit
              (if t
                c
                a))))))))

(defn mfoldlp [_ & args]
  (m/unit (apply mfoldl args)))

(defn mfoldrp [_ & args]
  (m/unit (apply mfoldr args)))

(defn zipmapp [_ & args]
  (m/unit (try (m/unit (apply zipmap args))
               (catch Exception e m/zero))))

(defn getp [_ & args]
  (m/unit (try (m/unit (apply get args))
               (catch Exception e m/zero))))

(defn consp [_ & args]
  (m/unit (try (m/unit (apply cons args))
               (catch Exception e m/zero))))

(defn listp [_ & args]
  (m/unit (try (m/unit (apply list args))
               (catch Exception e m/zero))))

(defn firstp [_ & args]
  (m/unit (try (m/unit (apply first args))
               (catch Exception e m/zero))))

(defn restp [_ & args]
  (m/unit (try (m/unit (apply rest args))
               (catch Exception e m/zero))))

(defn prodp [ps]
  (mfoldl (fn [e acc]
            (m/bind e
              (fn [eres]
                (m/unit (cons eres acc)))))
          '()
          ps))

(defn sump [ps]
  (mfoldl (fn [e acc]
            (m/dplus acc
                    e))
          (first ps)
          (rest ps)))

(defn optp [p]
  (m/dplus p
          (m/unit "")))


(defn letp [bnds f]
  (m/bind (mfoldr (fn [acc [bnd p]]
                    (m/bind p
                      (fn [res]
                        (m/unit (assoc acc bnd res)))))
                  {}
                  bnds)
          f))

(defn charp [c]
  (m/bind (m/fetch 0)
    (fn [s]
      (prn "parsing char:" c)
      (if (and (not (empty? s))
               (= (first s) c))
          (m/bind (m/p-update 0 rest)
            (fn [_]
              (m/unit c)))
          m/zero))))

(comment
  (in-ns 'trace-clj.parser)
  (let [grammar (eval (read-string (slurp "resources/grammar.edn")))
        parser (eval (read-string (slurp "resources/parser.edn")))
        g {:coll? coll?p
           :mfoldl mfoldlp
           :mfoldr mfoldrp
           :unit gunit
           :bind gbind
           :zero gzero
           :dplus gdplus
           :fn gfn
           :if ifp
           :zipmap zipmapp
           :first firstp
           :rest restp
           :cons consp
           :list listp
           :get getp
           :and gand
           :or gor
           :opt gopt
           :ref gref}
        g' (ffirst ((m/bind (m/fetch 0) gparse-g)
                    [grammar
                     g]))
        g'' (ffirst ((m/bind (m/fetch 0) gparse-g)
                     [parser
                      (merge g g')]))
        g''' (merge g g' g'')]
    (prn "executing")
    (prn (get g''' :m-numeric'))
    ((m/bind (gparse-r [:ref :integer'])
       (fn [p] p))
     ["12345"
      g'''])))

