(ns cljpd.builtins.maps
  "Reading and changing what is inside maps and vectors."
  (:require [cljpd.context :as ctx :refer [fail]]
            [cljpd.emit :as emit :refer [convert once]]
            [cljpd.expr :as expr :refer [coerce ex function special]]
            [cljpd.types :as t]))

(defn- known-key [k]
  (if (keyword? k) k (fail "a key of a map must be written out, like :x, got " (pr-str k))))

(defn- inside
  "The place of one key or index in a place."
  [{:keys [t] :as whole} k env]
  (if (t/items? t)
    (emit/checked-item whole (coerce k "int" env))
    (do (when-not (t/fields t) (fail (ctx/op) "needs a map or a vector, got " (t/type-name t)))
        (emit/field whole (known-key k)))))

(defn- path [value ks env]
  (let [part (fn [whole] (reduce #(inside %1 %2 env) whole ks))]
    ;; An index that acts may change the value, and must not run again with the place.
    (if (and (:place value) (not (emit/acts? (ctx/trial #(part value)))))
      (part value)
      (once value "whole" part))))

(defn- get-or
  "One key or index of a value, or a default when it is not there."
  [{:keys [t] :as value} k default env]
  (let [other (ex default env (when (t/items? t) (t/item t)))]
    (cond
      (t/items? t)
      (let [both (or (t/unify (t/item t) (:t other))
                     (fail "the default must have the type of the items, " (t/type-name (t/item t))
                           ", got " (t/type-name (:t other))))]
        (emit/all-once [value {:c (coerce k "int" env) :t "int"}]
                       (fn [[xs {i :c}]]
                         {:c (str "(" i " >= 0 && " i " < " (emit/size xs) " ? " (convert (emit/item-at xs i) both) " : "
                                  (convert other both) ")")
                          :t both})))
      (contains? (t/fields t) (known-key k)) (path value [k] env)
      :else other)))

(defn- compile-get [env _ value k & [default :as defaults]]
  (let [value (ex value env nil)]
    (if defaults
      (get-or value k default env)
      (path value [k] env))))

(defn- path-once
  "[declarations place], where the place can be repeated without running its indexes again."
  [whole ks env]
  (reduce (fn [[code here] k]
            (if (t/items? (:t here))
              (let [i (ctx/unique "i"), k-form (gensym "i")]
                [(str code (emit/declare-c "int" i (coerce k "int" env)))
                 (inside here k-form {k-form (emit/place i "int")})])
              [code (inside here k env)]))
          ["" whole] ks))

(defn- change
  "A copy of a value with changes: [[path f] ...]. `f` gives the new value from the place."
  [value changes env]
  (once (ex value env nil) "copy"
        (fn [{:keys [c t] :as copy}]
          {:c (str (apply str (for [[ks f] changes :let [[code here] (path-once copy ks env)]]
                                (str code (:c here) " = " (convert (f here) (:t here)) "; ")))
                   c)
           :t t})))

(defn- updated [value ks f args env]
  (expr/caller f env (fn [call] (change value [[ks (fn [here] (apply call [here] args))]] env))))

(defn- need-map [{:keys [t]}]
  (when-not (t/map-type? t) (fail (ctx/op) "needs a map, got " (t/type-name t))))

(defn- merged
  ([a] a)
  ([a b & more]
   (run! need-map [a b])
   (let [fa (t/fields (:t a)), fb (t/fields (:t b))
         t (t/map-type (for [k (keys (merge fa fb))]
                         [k (or (t/unify (fa k (fb k)) (fb k (fa k))) (fail "merge changes the type of " k))]))]
     (apply merged
            (emit/all-once [a b] (fn [[a b]]
                                   {:c (emit/struct-c t (for [[k ft] (t/fields t)] [k (convert (emit/field (if (fb k) b a) k) ft)])) :t t}))
            more))))

(defn- selected [value keep? env]
  (let [value (ex value env nil)]
    (need-map value)
    (once value "map"
          (fn [{:keys [t] :as whole}]
            (let [kept (t/map-type (filter (comp keep? key) (t/fields t)))]
              (when (empty? (t/fields kept)) (fail (ctx/op) "leaves no keys"))
              {:c (emit/struct-c kept (for [k (keys (t/fields kept))] [k (:c (emit/field whole k))])) :t kept})))))

(defn- compile-contains [env want coll x]
  (if (set? coll)
    (let [v (gensym "v")]
      (ex `(let [~v ~x] (or false ~@(map (fn [item] `(= ~v ~item)) coll))) env want))
    (let [{:keys [t] :as value} (ex coll env nil)]
      (cond
        (t/items? t) (emit/all-once [value {:c (coerce x "int" env) :t "int"}]
                                    (fn [[xs {i :c}]] {:c (str "(" i " >= 0 && " i " < " (emit/size xs) ")") :t "bool"}))
        (t/fields t) {:c (str (contains? (t/fields t) (known-key x))) :t "bool"}
        :else (fail "contains? needs a map, a set or a vector, got " (t/type-name t))))))

(def forms
  {'get (special compile-get), 'nth (special compile-get)
   'get-in (special (fn [env _ value ks] (path (ex value env nil) ks env)))
   'assoc (special (fn [env _ value & kvs]
                     (when (odd? (count kvs)) (fail "assoc needs pairs of a key and a value"))
                     (change value (for [[k v] (partition 2 kvs)] [[k] #(ex v env (:t %))]) env)))
   'assoc-in (special (fn [env _ value ks v] (change value [[ks #(ex v env (:t %))]] env)))
   'update (special (fn [env _ value k f & args] (updated value [k] f args env)))
   'update-in (special (fn [env _ value ks f & args] (updated value ks f args env)))
   'contains? (special compile-contains)
   'merge (function merged)
   'dissoc (special (fn [env _ value & ks] (selected value (complement (set (map known-key ks))) env)))
   'select-keys (special (fn [env _ value ks] (selected value (set (map known-key ks)) env)))})
