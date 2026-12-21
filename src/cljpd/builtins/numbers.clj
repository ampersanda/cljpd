(ns cljpd.builtins.numbers
  "Arithmetic, and the comparison of values."
  (:require [cljpd.context :as ctx :refer [fail]]
            [cljpd.emit :as emit :refer [all-once convert]]
            [cljpd.expr :refer [expansion function]]
            [cljpd.types :as t]
            [clojure.string :as str]))

(defn- need-numbers [values]
  (doseq [{:keys [t]} values]
    (when-not (t/number? t) (fail (ctx/op) "needs numbers, got " (t/type-name t)))))

(defn- whole [value] (convert value "int"))

(defn- joined [op values t]
  {:c (str "(" (str/join op (map #(convert % t) values)) ")") :t t})

(defn- arithmetic
  "`alone` is the number that a single value is combined with."
  [op alone]
  (function (fn [& values]
              (need-numbers values)
              (let [t (if (or (= op " / ") (some #(= "float" (:t %)) values)) "float" "int")
                    alone {:c (str alone) :t "int"}]
                (case (count values)
                  0 alone
                  1 (joined op (cons alone values) t)
                  (joined op values t))))))

(defn- on-whole-numbers [op]
  (function (fn [& values] {:c (str "(" (str/join op (map whole values)) ")") :t "int"})))

(defn- test-number [code]
  (function (fn [x] (need-numbers [x]) {:c (str "(" (:c x) code ")") :t "bool"})))

(defn- test-whole [code]
  (function (fn [x] {:c (str "(" (whole x) code ")") :t "bool"})))

(defn- extreme [op]
  (function (fn [& values]
              (need-numbers values)
              (reduce (fn [a b]
                        (let [t (t/unify (:t a) (:t b))]
                          (all-once [a b] (fn [[a b]] {:c (str "(" (:c a) op (:c b) " ? " (convert a t) " : " (convert b t) ")") :t t}))))
                      values))))

(defn- math [c & params]
  (function (fn [& args]
              (when (not= (count args) (count params)) (fail (ctx/op) "needs " (count params) " numbers"))
              {:c (str c "(" (str/join ", " (map #(convert % "float") args)) ")") :t "float"})))

;; ---------------------------------------------------------------------------
;; Comparison
;; ---------------------------------------------------------------------------

(defn- same
  "C that is true where Clojure's = is, for two places."
  [{tx :t :as x} {ty :t :as y}]
  (let [t (t/unify tx ty)]
    (cond
      (t/text? t) (str "cljpd_same_text(" (:c x) ", " (:c y) ")")
      (or (t/number? t) (t/pointer? t) (#{"bool" "kw" "nil"} t) (get-in ctx/*api* [:enums t])) (str "(" (:c x) " == " (:c y) ")")

      (and (t/items? tx) (t/items? ty))
      (let [r (ctx/unique "same")]
        (emit/block "bool " r " = " (emit/size x) " == " (emit/size y) "; if (" r ") "
                    (emit/each x (fn [item i] (str r " = " r " && " (same item (emit/item-at y i)) "; ")))
                    r))

      (and (t/map-type? tx) (t/map-type? ty))
      (let [ks (keys (t/fields tx))]
        (if (= (set ks) (set (keys (t/fields ty))))
          (str "(" (str/join " && " (cons "true" (map #(same (emit/field x %) (emit/field y %)) ks))) ")")
          "false"))

      :else (fail "= cannot compare " (t/type-name tx) " and " (t/type-name ty)))))

(defn- in-pairs [test]
  (function (fn [& values]
              (all-once values (fn [xs] {:c (str "(" (str/join " && " (cons "true" (map test xs (rest xs)))) ")") :t "bool"})))))

(defn- ordered [op]
  (in-pairs (fn [a b] (need-numbers [a b]) (str (:c a) op (:c b)))))

(defn- order
  "Below, equal to or above 0."
  [a b]
  (let [t (t/unify (:t a) (:t b))]
    (all-once [a b]
              (fn [[{a :c} {b :c}]]
                {:t "int"
                 :c (cond
                      (t/text? t) (str "cljpd_compare_text(" a ", " b ")")
                      (t/number? t) (str "(" a " > " b ") - (" a " < " b ")")
                      :else (fail "cannot order " (t/type-name t)))}))))

(defn- none?
  "A value of a type that has no nil is still run."
  [{:keys [c t]}]
  {:c (if (t/nullable? t) (str "((void*)" c " == NULL)") (str "((void)(" c "), false)")) :t "bool"})

(def forms
  {'+ (arithmetic " + " 0), '- (arithmetic " - " 0), '* (arithmetic " * " 1), '/ (arithmetic " / " 1)
   'inc (expansion (fn [x] `(+ ~x 1)))
   'dec (expansion (fn [x] `(- ~x 1)))
   'quot (on-whole-numbers " / ")
   'rem (on-whole-numbers " % ")
   'mod (function (fn [a b]
                    (need-numbers [a b])
                    (let [t (t/unify (:t a) (:t b))]
                      {:c (str ({"float" "cljpd_modf"} t "cljpd_mod") "(" (convert a t) ", " (convert b t) ")") :t t})))
   'bit-and (on-whole-numbers " & "), 'bit-or (on-whole-numbers " | "), 'bit-xor (on-whole-numbers " ^ ")
   'bit-shift-left (on-whole-numbers " << "), 'bit-shift-right (on-whole-numbers " >> ")
   'bit-not (function (fn [x] {:c (str "(~" (whole x) ")") :t "int"}))
   'zero? (test-number " == 0"), 'pos? (test-number " > 0"), 'neg? (test-number " < 0")
   'even? (test-whole " % 2 == 0"), 'odd? (test-whole " % 2 != 0")
   'min (extreme " < "), 'max (extreme " > ")
   'abs (expansion (fn [x] `(let [x# ~x] (max x# (- x#)))))
   'int (function (fn [x]
                    (when-not (get-in ctx/*api* [:enums (:t x)]) (need-numbers [x]))
                    {:c (str "(int)(" (:c x) ")") :t "int"}))
   'float (function (fn [x] {:c (convert x "float") :t "float"}))
   'double (function (fn [x] {:c (convert x "float") :t "float"}))
   'rand (function (fn
                     ([] {:c "cljpd_rand()" :t "float"})
                     ([n] {:c (str "(cljpd_rand() * " (convert n "float") ")") :t "float"})))

   'Math/PI {:value {:c "3.14159265f" :t "float"}}
   'Math/sin (math "sinf" :x), 'Math/cos (math "cosf" :x), 'Math/tan (math "tanf" :x)
   'Math/asin (math "asinf" :x), 'Math/acos (math "acosf" :x), 'Math/atan (math "atanf" :x)
   'Math/sqrt (math "sqrtf" :x), 'Math/exp (math "expf" :x), 'Math/log (math "logf" :x)
   'Math/floor (math "floorf" :x), 'Math/ceil (math "ceilf" :x), 'Math/abs (math "fabsf" :x)
   'Math/pow (math "powf" :x :y), 'Math/atan2 (math "atan2f" :y :x)
   'Math/round (function (fn [x] {:c (str "(int)floor((double)" (convert x "float") " + 0.5)") :t "int"}))

   '= (in-pairs same)
   '== (in-pairs same)
   'not= (expansion (fn [& xs] `(not (= ~@xs))))
   '< (ordered " < "), '> (ordered " > "), '<= (ordered " <= "), '>= (ordered " >= ")
   'compare (function order)
   'not (function (fn [x] {:c (str "!" (emit/truth x)) :t "bool"}))
   'boolean (function (fn [x] {:c (emit/truth x) :t "bool"}))
   'nil? (function none?)
   'some? (expansion (fn [x] `(not (nil? ~x))))})
