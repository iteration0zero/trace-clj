(ns trace-clj.parser
  (:require [clj-m.core :as m]
            [trace-clj.encoding :as encoding]
            [trace-clj.reduction :as r']
            [trace-clj.reduction-graph :as r]
            [trace-clj.native-parser :refer :all]))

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

(defn occurs? [e s]
  (if (coll? s)
    (if (empty? s)
      false
      (or (occurs? e (first s))
        (occurs? e (rest s))))
    (= e s)))

(defn tfn? [e]
  (and (coll? e) (= (first e) 'fn)))

;; Reine Bracket-Abstraktion nach Turner / Barry Jay
(defn bracket-abstract [param body]
  (let [body (if (tfn? body)
               (bracket-abstract (second body) (first (rest (rest body))))
               body)]
    (cond
      (coll? body)
      (cond
        (empty? body) nil
        (= (count body) 1) (bracket-abstract param (first body))
        (and (= (count body) 2)
          (not (occurs? param (first body)))
          (= param (second body)))
        (first body)
        :else
        (let [fb (bracket-abstract param (first body))]
          (reduce (fn [acc e]
                    (list 'n (list 'n acc) (bracket-abstract param e)))
            fb
            (rest body))))
      :else
      (if (= body param)
        'I
        (list 'K body)))))

;; Die pure Entsprechung zu deinem monadischen tcons
(defn pure-tcons [t1 t2]
  (if (nil? t2)
    t1
    (cond
      (= t1 'n)
      (list 'n t2)

      (and (coll? t1) (= (first t1) 'n) (= (count t1) 2))
      (list 'n (second t1) t2)

      (and (coll? t1) (= (first t1) 'n) (>= (count t1) 3))
      (concat (list 'n (second t1) (nth t1 2)) (drop 3 t1) (list t2))

      :else
      (list t1 t2))))

;; Monadenfreie Kompilierung: Nimmt den AST und das Environment explizit entgegen
(defn convert-to-tree
  ([e] (convert-to-tree e {}))
  ([e env]
   (let [cache (java.util.HashMap.)]
     (letfn [(conv [x]
               (if (.containsKey cache x)
                 (.get cache x)
                 (let [res (cond
                             (= x 'n) 'n

                             (symbol? x)
                             (if (contains? env x)
                               (conv (get env x))
                               x)

                             (tfn? x)
                             (conv (bracket-abstract (second x) (first (rest (rest x)))))

                             (coll? x)
                             (let [es (remove nil? (map conv x))]
                               (if (empty? es)
                                 nil
                                 (reduce pure-tcons (first es) (rest es))))

                             :else x)]
                   (.put cache x res)
                   res)))]
       (conv e)))))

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
                                (m/unit (cons eres cres))))))))))
          (m/unit '())
          s))

(defn galt [gparsef s]
  (m/bind (gparsef (first s))
    (fn [fs]
      (mfoldl (fn [e cp]
                (m/bind (gparsef e)
                  (fn [ep]
                    (m/unit (m/dplus ep
                                     cp)))))
        m/zero
        s))))

(defn gand [gparsef & gpart]
  (gseq gparsef gpart))

(defn gor [gparsef & gpart]
  (galt gparsef gpart))

(defn gopt [gparsef & gpart]
  (m/bind (gparsef (first gpart))
    (fn [ip]
      (m/unit (m/dplus ip
                       (m/unit ""))))))

(defn gchar [_ c]
  (m/unit (m/bind (m/fetch 0)
            (fn [s]
              (if (and (not (empty? s))
                       (= (first s) c))
                (m/bind (m/p-update 0 rest)
                  (fn [_]
                    (m/unit c)))
                m/zero)))))

(defn gref [_ & gpart]
  (m/unit (m/bind (m/fetch 1)
            (fn [g]
              (if-let [r
                       (get g (first gpart))]
                r
                m/zero)))))

(defn gunit [gparsef & gpart]
  (m/unit (m/bind (m/fetch 0)
            (fn [_]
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

(defn lst-to-dec [lst]
  (reduce (fn [acc digit]
            (+ (*' acc 10) digit))
          0
          lst))

(defn dec-to-binary [n]
  (encoding/dec-to-binary n))

(defn bit-to-tree [bit]
  (encoding/bit-to-tree bit))

(defn binary-list-to-tree [bits]
  (encoding/binary-list-to-tree bits))

(defn dec-to-tree [n]
  (encoding/dec-to-tree n))

(defn read-expr [e]
  (cond (coll? e)
        (cond
              (= (first e) :expr)
              (read-expr (first (rest (rest (first (rest e))))))
              (= (first e) :ident)
              (symbol (apply str (flatten (second e))))
              (= (first e) :int)
              (dec-to-tree (lst-to-dec (map (comp (fn [e] (- e 48))
                                                  int)
                                            (second e))))
              (= (first e) \n)
              'n
              (= (count e) 1)
              (read-expr (first e))
              (= (count e) 0)
              nil
              :else
              (let [r (map read-expr e)
                    r' (->> r
                            (filter (fn [e]
                                      (and (not (nil? e))
                                           (or (not (coll? e))
                                               (not (empty? e))))))
                            (map (fn [e]
                                   (or (and (not (coll? e)) e)
                                       (or (and (= (count e) 1) (first e))
                                           e)))))]
                r'))
        (= e \n)
        'n))

(defn lookup-sym [sym]
  (m/bind (m/fetch 1)
    (fn [env]
      (let [lres (get env sym)]
        (if lres
          (m/unit lres)
          m/zero)))))

(comment
  (in-ns 'trace-clj.parser)
  (let [raw-input     "(add (inc nnil) (inc nnil))"
        ast           (parse-with-odin raw-input)
        env           {'test   'n
                       'K      '(n n)
                       'f      '(K I)
                       't      'K
                       'I      '(n (n (n n)) (n n))
                       'triage '(fn lf (fn sf (fn ff (n (n lf sf) ff))))
                       'd      '(fn m (fn x (fn y (x y (m y)))))
                       'Y      '(fn f ((fn x (x x)) (fn x (f (x x)))))
                       'and    '(d (K (K I)))
                       'or     '((d (K K)) I)
                       'if-bit '(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))
                       'nnil   'n
                       'cons   '(fn h (fn t (n h t)))
                       'bit-0  '(n n)
                       'bit-1  '(n (n n))
                       'inc    '(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))
                       'add    '(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))
                       'mul    '(Y (fn f (fn a (fn b (triage nnil I (fn ha (fn ta (if-bit ha (cons bit-0 (f ta b)) (add b (cons bit-0 (f ta b)))))) a)))))}
        compiled-tree (convert-to-tree ast env)]
    ((r/reduce-normal compiled-tree) "")))


