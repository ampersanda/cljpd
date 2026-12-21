(ns cljpd.builtins.control
  "Choices, locals, recur, functions of functions, and atoms."
  (:require [cljpd.context :as ctx :refer [fail unique]]
            [cljpd.emit :as emit :refer [convert]]
            [cljpd.expr :as expr :refer [coerce condition ex expansion function special tail]]
            [cljpd.types :as t]
            [clojure.string :as str]))

(defn- compile-let [env want bindings & forms]
  (let [[code env] (expr/bind-all bindings env)
        result (expr/body forms env want)]
    {:c (emit/block code (:c result)) :t (:t result)}))

(defn- compile-loop [env want bindings & forms]
  (when (odd? (count bindings)) (fail "loop needs pairs of a name and a value"))
  (let [pairs (partition 2 bindings)
        [code env places]
        (binding [expr/*recur* nil]
          (reduce (fn [[code env places] [pattern form]]
                    (let [{:keys [c t]} (ex form env nil)
                          _ (when (= t "void") (fail (pr-str pattern) " has no value"))
                          here (emit/place (unique (if (symbol? pattern) pattern "loop")) (if (t/text? t) "tmp" t))
                          [parts env] (expr/name-place pattern here env)]
                      [(str code (emit/declare-c t (:c here) c) parts) env (conj places here)]))
                  ["" env []] pairs))
        [start result] (expr/restartable (map first pairs) places forms env want)]
    {:c (emit/block code start (:c result)) :t (:t result)}))

(defn- compile-recur [env _ & args]
  (let [{:keys [label locals used]} (or expr/*recur* (fail "recur must be the last thing that a loop or function does"))
        _ (when (not= (count args) (count locals))
            (fail "recur needs " (count locals) " values, got " (count args)))
        ;; All values are ready before the first local changes.
        values (binding [expr/*recur* nil] (mapv (fn [arg {:keys [t]}] (coerce arg t env)) args locals))
        news (mapv (fn [_] (unique "next")) locals)]
    (reset! used true)
    {:c (emit/block (str/join (map #(emit/declare-c (:t %1) %2 %3) locals news values))
                    (str/join (map #(str (:c %1) " = " %2 "; ") locals news))
                    "goto " label)
     :t "recur"}))

;; The !! in `if (!!(a == b))` keeps C from warning about double parentheses.
(defn- compile-if [env want test then & [else & more]]
  (when more (fail "if takes a test and two forms"))
  (if (keyword? test) ; as in the :else of cond
    (ex then env want)
    (let [c (binding [expr/*recur* nil] (condition test env))
          a (ex then env want), b (ex else env want)
          both (t/unify (:t a) (:t b))
          ;; A branch that ends in recur never gives a value.
          [a b] (map #(if (= "recur" (:t %)) (assoc % :c (str (:c %) "; ")) %) [a b])]
      (cond
        (= "recur" both) {:c (emit/block "if (!!(" c ")) { " (:c a) "} else { " (:c b) "} ") :t "recur"}
        (= "recur" (:t a)) {:c (emit/block "if (!!(" c ")) { " (:c a) "} " (:c b)) :t (:t b)}
        (= "recur" (:t b)) {:c (emit/block "if (!(" c ")) { " (:c b) "} " (:c a)) :t (:t a)}

        ;; Nothing can be both a number and nil, so a `when` around one has no value.
        (or (some #{"void"} [want (:t a) (:t b)])
            (and (not both) (some #{"nil"} [(:t a) (:t b)])))
        {:c (emit/block "if (!!(" c ")) { " (convert a "void") "; } else { " (convert b "void") "; } ") :t "void"}

        both {:c (str "(" c " ? " (convert a both) " : " (convert b both) ")") :t both}
        :else (fail "both sides of if must have one type, got " (t/type-name (:t a)) " and " (t/type-name (:t b)))))))

(defn- logic
  "`and` and `or`. Text and pointers can be nil, so there they give one of the values.
  Not a `function`, as that may run all the values first."
  [join test empty]
  (special
   (fn [env _ & forms]
     (let [values (mapv #(ex % env nil) forms), t (t/unify-all (map :t values))]
       (cond
         (empty? values) empty
         (and t (not= t "bool") (every? t/nullable? (map :t (butlast values))))
         {:c (reduce (fn [more v]
                       (let [x (unique "x")]
                         (emit/block (emit/declare-c t x (convert v t)) x test " ? " x " : " more)))
                     (convert (last values) t) (reverse (butlast values)))
          :t t}
         :else {:c (str "(" (str/join join (map emit/truth values)) ")") :t "bool"})))))

(defn- compile-case [value & clauses]
  (when (even? (count clauses)) (fail "case needs a value for when nothing matches, as its last form"))
  (let [v (gensym "case")]
    `(let [~v ~value]
       ~(reduce (fn [else [test then]]
                  `(if (or ~@(map (fn [x] `(= ~v ~x)) (if (seq? test) test [test]))) ~then ~else))
                (last clauses)
                (reverse (partition 2 clauses))))))

(defn- core-macro [sym]
  (expansion (fn [& args] (macroexpand-1 (cons (symbol "clojure.core" (name sym)) args)))))

;; ---------------------------------------------------------------------------
;; Functions of functions
;; ---------------------------------------------------------------------------

(defn- compile-apply
  "The number of arguments must be known, except for a few functions that go item by item."
  [env want f & args]
  (let [before (butlast args), xs (last args), v (gensym "v")
        t (:t (ctx/trial #(ex xs env nil)))
        op (expr/built-in-name f env)]
    (ex (cond
          (t/map-type? t) `(let [~v ~xs]
                             (~f ~@before ~@(map (fn [i] `(get ~v ~(expr/each-key i))) (range (count (t/fields t))))))
          (t/vec-type? t) `(let [~v ~xs] (~f ~@before ~@(map (fn [i] `(nth ~v ~i)) (range (t/capacity t)))))
          (= 'str op) `(str ~@before (clojure.string/join ~xs))
          (contains? '#{+ * min max} op) (if (seq before) `(reduce ~f (~f ~@before) ~xs) `(reduce ~f ~xs))
          :else (fail "apply with " (pr-str f) " needs a vector of a fixed size"))
        env want)))

(defn- each-of [f]
  (let [xs (with-meta (gensym "xs") {:each true})] `(fn [& ~xs] ~(f xs))))

(defn- with-values
  "Runs forms once, before what `f` makes of their names. A keyword or set stays, as it
  can only be called by itself."
  [forms f]
  (let [names (map #(if (or (keyword? %) (set? %)) % (gensym "arg")) forms)]
    `(let [~@(mapcat #(when (symbol? %1) [%1 %2]) names forms)] ~(f names))))

(defn- compile-partial [& f-and-args]
  (with-values f-and-args (fn [names] (each-of (fn [xs] `(apply ~@names ~xs))))))

(defn- compile-comp [& fs]
  (with-values fs (fn [fs] (each-of (fn [xs] (reduce (fn [inner f] (list f inner)) `(apply ~(last fs) ~xs) (reverse (butlast fs))))))))

;; ---------------------------------------------------------------------------
;; Atoms
;; ---------------------------------------------------------------------------

(defn- set-atom [{:keys [c t]} value]
  {:c (str "(" c " = " value ")") :t t})

(defn- compile-swap
  "The arguments run before the atom is read, as they may change it. One that only has a type
  in its place, such as [], runs there."
  [env _ a f & args]
  (let [a (expr/atom-place a)
        first? (fn [arg] (and (or (map? arg) (seq? arg))
                              (not (contains? '#{fn fn*} (expr/built-in-op arg env)))
                              (try (ctx/trial #(ex arg env nil)) (catch Exception _ false))))
        [code env args] (reduce (fn [[code env args] arg]
                                  (if (first? arg)
                                    (let [sym (gensym "arg"), [more env] (expr/bind sym (ex arg env nil) env)]
                                      [(str code more) env (conj args sym)])
                                    [code env (conj args arg)]))
                                ["" env []] args)
        {:keys [c t]} (expr/caller f env (fn [call] (set-atom a (convert (apply call [a] args) (:t a)))))]
    {:c (if (= "" code) c (emit/block code c)) :t t}))

(def forms
  (merge
   (into {} (for [m '[when when-not if-not cond -> ->> if-let when-let as-> cond-> cond->> some-> some->>
                      if-some when-some doto while]]
              [m (core-macro m)]))
   {'do (tail (fn [env want & forms] (expr/body forms env want)))
    'let (tail compile-let)
    'let* (tail compile-let)
    'if (tail compile-if)
    'loop (tail compile-loop)
    'recur (tail compile-recur)
    'case (expansion compile-case)
    'and (logic " && " " == NULL" {:c "true" :t "bool"})
    'or (logic " || " " != NULL" {:c "NULL" :t "nil"})
    'identity (function identity)

    'fn (special (fn [env _ & args] (expr/closure args env)))
    'fn* (special (fn [env _ & args] (expr/closure args env)))
    'apply (special compile-apply)
    'partial (expansion compile-partial)
    'comp (expansion compile-comp)
    'constantly (expansion (fn [x] `(let [x# ~x] (fn [& _#] x#))))
    'complement (expansion (fn [f] (with-values [f] (fn [[f]] (each-of (fn [xs] `(not (apply ~f ~xs))))))))

    'atom (special (fn [& _] (fail "an atom needs a name: (def x (atom ...)), outside functions")))
    'deref (special (fn [_ _ a] (expr/atom-place a)))
    'reset! (special (fn [env _ a value]
                       (let [a (expr/atom-place a)] (set-atom a (coerce value (:t a) env)))))
    'swap! (special compile-swap)}))
