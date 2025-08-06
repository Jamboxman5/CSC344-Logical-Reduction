(ns clojuremain.core)

(defn  not-nor [m]
(cond
  (= (first m) 'not) (conj (rest m) 'nor)
  (not= (first m) 'not) (identity m)
  ))

(defn or-nor [m]
  (cond
    (= (first m) 'or) (conj (conj () (conj (rest m) 'nor)) 'nor)
    (not= (first m) 'not) (identity m)
    ))

(defn norify [m]
  (conj (conj () m) 'nor)
  )

(defn and-nor [m]
  (cond
    (= (first m) 'and) (conj (map norify (rest m)) 'nor)
    (not= (first m) 'not) (identity m)
    ))

(defn nor-replace [m]
  (cond
    (= (first m) 'and) (and-nor m)
    (= (first m) 'not) (not-nor m)
    (= (first m) 'or) (or-nor m)
    )
  )

(defn check-base [m]
  (= (count (filter seq? m)) 0)
  )


(defn lookup
  "Look up a value, i, in map m and returns the result if it exists. Otherwise returns i."
  [i m]
  (get m i i))

(defn substitute
  "Given a map of replacement key/value pairs, m, and a list, l, returns a list with values from l,
   but with any elements equal to a key in m replaced with the corresponding val in m."
  [l m]
  (map (fn [i] (lookup i m)) l))

(defn nor-convert [m]

  (if (check-base m)
    (nor-replace m)
    (nor-replace (map (fn [i] (if (seq? i) (nor-convert i) (identity i))) m))
    )
  )

(defn deep-substitute
  "Given a map of replacement key/value pairs, m, and a list, l, returns a list with values from l,
   but with any elements equal to a key in m replaced with the corresponding val in m.
   If l contains nested lists, recursively performs replacement in those lists as well."
  [l m]
  (map (fn [i]
         (if (seq? i)
           (deep-substitute i m)
           (lookup i m)))
       l))

(defn bind-values [b exp]
  (deep-substitute exp b))

(defn is-symbol [m]
  (and (not= m true) (not= m false))
  )

(defn check-elements [m]
  (cond
    (seq? m)
    (cond
      (some is-symbol m)
      (cond
        (some true? m) false
        (some false? m) (remove false? m)
        :else (distinct m)
        )
      (some true? m) false
      (some false? m) true

      :else (identity (distinct m))
      )
    :else m
    )
  )

(defn is-true [m]
  (= m '(nor false)))

(defn double-nor [m]
  (if (seq? m)
    (if (= 'nor (first m))
      (if (seq? (second m))
        (if (some is-true m) false
                           (if (= 'nor (first (second m)))
                             (second (second m))
                             )   )
        )))



  )





(defn nor-reduce [m]

  (check-elements (if (not (seq? m))
                    m

                    (let [x (second m)]

                      (cond
                        (false? x) true
                        (true? x) false
                        (seq? x)
                          (if (= 'nor (first x))
                            (nor-reduce (double-nor m)))
                        :else m)
                      )

                    )
                  )

  )



(defn simplify [m]
  (nor-reduce (distinct m))
  )

(defn evalexp [exp bindings]
  (simplify (nor-convert (bind-values bindings exp))))
