(ns cljpd.builtins.vectors
  "Loops, and functions of vectors. Where Clojure gives a sequence, these give a vector."
  (:require [cljpd.context :as ctx :refer [fail unique]]
            [cljpd.emit :as emit :refer [all-once build convert each item-at once once-items place push size]]
            [cljpd.expr :as expr :refer [coerce ex expansion function special]]
            [cljpd.types :as t]
            [clojure.string :as str]))

(def unknown-size "The most items that `for` can give when the size of one of its loops is only known in the game." 128)

(defn- whole [n] {:c (convert n "int") :t "int"})

;; ---------------------------------------------------------------------------
;; Loops
;; ---------------------------------------------------------------------------

(defn- range-size
  "How many numbers a range has, or nil when that is only known in the game."
  [from to step]
  (when (and (every? int? [from to step]) (not= 0 step))
    (max 0 (quot (+ (- to from) step (if (pos? step) -1 1)) step))))

(defn- range-parts [args]
  (case (count args)
    1 [0 (first args) 1]
    2 [(first args) (second args) 1]
    3 (vec args)
    (fail "range needs an end")))

(defn- loops
  "C loops for the bindings of a `for`: [code most-rounds], or nil when that is not known.
  `inner` gives the code inside, from env."
  [bindings env inner]
  (if (empty? bindings)
    [(inner env) 1]
    (let [[pattern form & more] bindings
          times (fn [n [code rounds]] [code (when (and n rounds) (* rounds n))])]
      (cond
        (= pattern :when) (let [test (expr/condition form env), [code n] (loops more env inner)]
                            [(str "if (!!(" test ")) { " code "} ") n])
        (= pattern :let) (let [[start env] (expr/bind-all form env), [code n] (loops more env inner)]
                           [(str "{ " start code "} ") n])
        (keyword? pattern) (fail (ctx/op) "has no " pattern)

        (= 'range (expr/built-in-op form env))
        (let [parts (range-parts (rest form))
              [from to step] (mapv #(coerce % "int" env) parts)
              i (unique "i"), end (unique "end"), by (unique "step")
              [start env] (expr/bind pattern {:c i :t "int"} env)
              [code n] (times (apply range-size parts) (loops more env inner))]
          [(str "for (int " i " = " from ", " end " = " to ", " by " = " step "; "
                by " > 0 ? " i " < " end " : " by " < 0 && " i " > " end "; " i " += " by ") { " start code "} ")
           n])

        :else
        (let [{:keys [c t] :as coll} (ex form env nil)
              _ (emit/need-items coll)
              xs (place (unique "items") t)
              [inside n] [(unique "i") (t/capacity t)]
              [start env] (expr/bind pattern (item-at xs inside) env)
              [code n] (times n (loops more env inner))]
          [(str "{ " (emit/declare-c t (:c xs) c) (emit/count-up inside 0 (size xs) (str start code)) "} ") n])))))

(defn- compile-for [env _ bindings & forms]
  (let [out (unique "out"), item (atom nil)
        [code most] (loops bindings env (fn [env]
                                          (let [{:keys [t] :as value} (expr/body forms env nil)]
                                            (when (#{"void" "nil"} t) (fail "for needs a value for each item"))
                                            (reset! item t)
                                            (push (place out (t/list-type t 0)) value))))
        t (t/list-type @item (max 1 (or most unknown-size)))]
    {:c (emit/block (emit/declare-c t out "{ }") code out) :t t}))

(defn- compile-doseq [env _ bindings & forms]
  {:c (emit/block (first (loops bindings env #(str (convert (expr/body forms % "void") "void") "; ")))) :t "void"})

(defn- reduce-from [f init coll env]
  (expr/caller f env
    (fn [call]
      (let [start (ex init env nil)
            acc (unique "acc"), item (gensym "item")
            step (fn [t use] (first (loops [item coll] env (fn [env] (use (call [(place acc t) (env item)]))))))
            ;; From 0 over floats, the total is a float.
            t (let [found (atom nil)]
                (ctx/trial #(step (:t start) (fn [value] (reset! found (:t value)) "")))
                (or (t/unify (:t start) @found) (:t start)))]
        {:c (emit/block (emit/declare-c t acc (convert start t))
                        (step t (fn [value] (str acc " = " (convert value t) "; ")))
                        acc)
         :t t}))))

(defn- compile-reduce
  ([env _ f coll]
   (ex (if-let [start ('{+ 0 * 1} (expr/built-in-name f env))]
         `(reduce ~f ~start ~coll)
         `(let [v# ~coll] (reduce ~f (nth v# 0) (rest v#))))
       env nil))
  ([env _ f init coll] (reduce-from f init coll env)))

;; ---------------------------------------------------------------------------
;; Functions over the items
;; ---------------------------------------------------------------------------

(defn- over-items
  "A function of [f coll]. `compile` gets the call of f and the place of the items."
  [compile]
  (special (fn [env _ f coll]
             (once-items (ex coll env nil) (fn [xs] (expr/caller f env (fn [call] (compile call xs))))))))

(defn- mapped [arguments]
  (over-items (fn [call xs]
                (let [i (unique "i"), value (call (arguments (item-at xs i) {:c i :t "int"}))]
                  (when (#{"void" "nil"} (:t value)) (fail (ctx/op) "needs a function that returns a value"))
                  (build (t/with-item (:t xs) (:t value))
                         (fn [out]
                           (str (emit/count-up i 0 (size xs) (str (:c (item-at out i)) " = " (:c value) "; "))
                                (when (t/list-type? (:t xs)) (str (size out) " = " (size xs) "; ")))))))))

(defn- kept [prefix]
  (over-items (fn [call xs]
                (build (t/growing (:t xs))
                       (fn [out] (each xs (fn [x _] (str "if (" prefix "(" (emit/truth (call [x])) ")) { " (push out x) "} "))))))))

(defn- any
  "Whether an item passes, as true or false. `stop` and `answer` are \"\" or \"!\"."
  [stop answer]
  (over-items (fn [call xs]
                (let [found (unique "found")]
                  {:c (emit/block "bool " found " = false; "
                                  (each xs (fn [x _] (str "if (" stop "!!(" (emit/truth (call [x])) ")) { " found " = true; break; } ")))
                                  answer found)
                   :t "bool"}))))

(defn- sorted
  "ponytail: an insertion sort, which keeps equal items in order. Fine for the short
  vectors of a game; use a merge sort when one holds more than a few hundred items."
  [key-fn by coll env]
  (once-items (ex coll env nil)
              (fn [xs]
                (expr/caller key-fn env
                  (fn [key-of]
                    (expr/caller by env
                      (fn [compare]
                        (let [i (unique "i"), j (unique "j"), x (place (unique "item") (t/item (:t xs)))
                              left (item-at xs (str j " - 1"))
                              {:keys [c t] :as answer} (compare [(key-of [x]) (key-of [left])])
                              before (if (= t "int") (str c " < 0") (emit/truth answer))]
                          {:c (str (emit/count-up i 1 (size xs)
                                     (str (emit/declare-c (:t x) (:c x) (:c (item-at xs i)))
                                          "int " j " = " i "; while (" j " > 0 && (" before ")) { "
                                          (:c (item-at xs j)) " = " (:c left) "; " j "--; } "
                                          (:c (item-at xs j)) " = " (:c x) "; "))
                                   (:c xs))
                           :t (:t xs)}))))))))

;; ---------------------------------------------------------------------------
;; Parts of vectors
;; ---------------------------------------------------------------------------

(defn- slice
  "The items between two indexes, which `bounds` gives as C from the size."
  [coll bounds]
  (once-items coll (fn [xs]
                     (all-once (map (fn [c] {:c c :t "int"}) (bounds (size xs)))
                               (fn [[from to]]
                                 (build (t/growing (:t xs))
                                        (fn [out] (emit/count-up "i" (:c from) (:c to) (push out (item-at xs "i"))))))))))

(defn- between [n size] (str "cljpd_between(" (:c (whole n)) ", 0, " size ")"))

(defn- subvec-of
  ([coll from] (once-items coll (fn [xs] (subvec-of xs from {:c (size xs) :t "int"}))))
  ([coll from to]
   (slice coll (fn [n] (for [i [from to]] (str "cljpd_index(" (:c (whole i)) ", " n " + 1)"))))))

(defn- reversed [coll]
  (once-items coll (fn [xs]
                     (once xs "reversed"
                           (fn [out] {:c (str (each xs (fn [x i] (str (:c (item-at out (str (size xs) " - 1 - " i))) " = " (:c x) "; ")))
                                              (:c out))
                                      :t (:t out)})))))

(defn- last-item
  "The arguments of cljpd_index make an empty vector an error."
  [coll]
  (once-items coll (fn [xs] (emit/checked-item xs (str (size xs) " - 1")))))

(defn- counted [{:keys [c t] :as value}]
  (if (t/text? t)
    {:c (str "(int)cljpd_length(" c ")") :t "int"}
    (once-items value (fn [xs] {:c (size xs) :t "int"}))))

;; ---------------------------------------------------------------------------
;; Vectors that grow
;; ---------------------------------------------------------------------------

(defn- need-list [{:keys [t]}]
  (when-not (t/list-type? t)
    (fail (ctx/op) "needs a vector that can grow, such as ^{:max 20} [1 2], got " (t/type-name t))))

(defn- compile-conj [env _ coll & items]
  (let [coll (ex coll env nil)]
    (need-list coll)
    (once coll "all" (fn [{:keys [c t] :as all}]
                       {:c (str (str/join (for [item items] (push all (ex item env (t/item t))))) c) :t t}))))

(defn- popped [coll]
  (need-list coll)
  (once coll "all" (fn [{:keys [c t] :as all}]
                     {:c (str (size all) " = cljpd_index(" (size all) " - 1, " (size all) "); " c) :t t})))

(defn- concatenated [& colls]
  (run! emit/need-items colls)
  (let [item (expr/common-type (map #(update % :t t/item) colls))]
    (all-once colls (fn [colls]
                      (build (t/list-type item (reduce + (map (comp t/capacity :t) colls)))
                             (fn [out] (str/join (map (fn [xs] (each xs (fn [x _] (push out x)))) colls))))))))

(defn- compile-into [env _ to from]
  (let [from (ex from env nil)]
    (emit/need-items from)
    (if (and (= [] to) (nil? (:of (meta to))))
      (let [t (t/list-type (t/item (:t from)) (:max (meta to) (t/capacity (:t from))))] {:c (convert from t) :t t})
      (let [to (ex to env nil)]
        (if-not (t/list-type? (:t to))
          (concatenated to from)
          (all-once [to from] (fn [[to from]] {:c (str (each from (fn [x _] (push to x))) (:c to)) :t (:t to)})))))))

(def forms
  {'for (special compile-for)
   'doseq (special compile-doseq)
   'dotimes (expansion (fn [[i n] & forms] `(doseq [~i (range ~n)] ~@forms)))
   'reduce (special compile-reduce)
   'range (expansion (fn [& args] `(for [i# (range ~@args)] i#)))
   'repeat (expansion (fn [n x] `(let [x# ~x] (for [i# (range ~n)] x#))))

   'map (mapped (fn [x _] [x])), 'mapv (mapped (fn [x _] [x]))
   'map-indexed (mapped (fn [x i] [i x]))
   'filter (kept "!!"), 'filterv (kept "!!"), 'remove (kept "!")
   'some (any "" ""), 'every? (any "!" "!"), 'not-any? (any "" "!"), 'not-every? (any "!" "")
   'sort (special (fn
                    ([env _ coll] (sorted `identity `compare coll env))
                    ([env _ by coll] (sorted `identity by coll env))))
   'sort-by (special (fn
                       ([env _ key-fn coll] (sorted key-fn `compare coll env))
                       ([env _ key-fn by coll] (sorted key-fn by coll env))))

   'count (function counted)
   'empty? (expansion (fn [coll] `(= 0 (count ~coll))))
   'seq (expansion (fn [coll] `(not= 0 (count ~coll))))
   'vec (function (fn [coll] (emit/need-items coll) coll))
   'first (expansion (fn [coll] `(nth ~coll 0)))
   'second (expansion (fn [coll] `(nth ~coll 1)))
   'last (function last-item), 'peek (function last-item)
   'rest (function (fn [coll] (slice coll (fn [n] ["1" n]))))
   'take (function (fn [k coll] (slice coll (fn [n] ["0" (between k n)]))))
   'drop (function (fn [k coll] (slice coll (fn [n] [(between k n) n]))))
   'subvec (function subvec-of)
   'reverse (function reversed)
   'rand-nth (expansion (fn [coll] `(let [v# ~coll] (nth v# (clojure.core/rand-int (count v#))))))
   'conj (special compile-conj), 'pop (function popped)
   'concat (function concatenated), 'into (special compile-into)})
