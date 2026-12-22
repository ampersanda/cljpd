(ns cljpd.emit
  "Writes C. Compiled code is {:c code :t type}. With :place true, the code
  names a variable or a part of one, so it can be repeated without running
  anything twice."
  (:require [cljpd.context :as ctx :refer [*api* fail unique]]
            [cljpd.types :as t :refer [c-type]]
            [clojure.string :as str]))

(defn place [c t] {:c c :t t :place true})

(defn block
  "Statements that end in a value, as one expression."
  [& statements]
  (str "({ " (str/join statements) "; })"))

(defn declare-c [t local value]
  (str (c-type t) " " local " = " value "; "))

(defn once
  "Runs a value once. `f` gives the code that uses it, from its place: statements, if
  any, and then a value."
  [{:keys [c t]} prefix f]
  (when (= "void" t) (fail prefix " has no value"))
  (let [local (unique prefix), result (f (place local t))]
    {:c (block (declare-c t local c) (:c result)) :t (:t result)}))

(defn all-once
  "Like `once` for several values, in order."
  [values f]
  (if-let [[value & more] (seq values)]
    (once value "x" (fn [x] (all-once more #(f (cons x %)))))
    (f nil)))

;; C calls that change nothing and give the same answer whenever they run.
(def ^:private pure
  #"\b(?:cljpd_(?:index|modf?|length|shown|same_text|compare_text)|a?(?:sin|cos|tan)f|(?:sqrt|exp|log|ceil|fabs|pow|atan2)f|floorf?)\(")

(defn acts?
  "Whether code may do more than give a value: it calls something, or it changes a variable."
  [{:keys [c]}]
  (let [c (-> c (str/replace #"\"(?:\\.|[^\"\\])*\"" "\"\"") (str/replace pure "("))]
    (boolean (re-find #"\w\(|[({;] ?\w[\w.]* = " c))))

(defn constant? [{:keys [c t]}]
  (or (t/plain-fn? t) (boolean (re-matches #"\(?-?[\d.]+f?\)?|\"(?:\\.|[^\"\\])*\"|NULL|true|false" c))))

(defn in-order
  "Gives `f` values that it can put side by side in one C expression. C runs the parts of
  one in any order, so a value is run before it where the order can be seen."
  [values f]
  (if-let [[value & more] (seq values)]
    (let [rest-of (fn [x] (in-order more #(f (cons x %))))]
      (if (and (not= "void" (:t value))
               (or (and (acts? value) (not-every? constant? more))
                   (and (not (constant? value)) (some acts? more))))
        (once value "x" rest-of)
        (rest-of value)))
    (f nil)))

;; ---------------------------------------------------------------------------
;; Vectors and maps, from their places
;; ---------------------------------------------------------------------------

(defn size
  "How many items are in a vector now."
  [{:keys [c t]}]
  (if (t/list-type? t) (str c ".count") (str (t/capacity t))))

(defn item-at [{:keys [c t place]} i]
  {:c (str c ".v[" i "]") :t (t/item t) :place place})

(defn checked-item
  "The item at a C index, or an error in the game when it is outside the vector."
  [xs i]
  (item-at xs (str "cljpd_index(" i ", " (size xs) ")")))

(defn field [{:keys [c t place]} k]
  {:c (str c "." (ctx/c-name k))
   :t (or (get (t/fields t) k) (fail (t/type-name t) " has no " k))
   :place place})

(defn count-up [i from to body]
  (str "for (int " i " = " from "; " i " < " to "; " i "++) { " body "} "))

(defn each
  "A loop over a vector. `f` gives the statements for an item and its index."
  [xs f]
  (let [i (unique "i")]
    (count-up i 0 (size xs) (f (item-at xs i) i))))

(defn build
  "A new value that starts empty. `f` gives the statements that fill its place."
  [t f]
  (let [out (unique "out")]
    {:c (block (declare-c t out "{ }") (f (place out t)) out) :t t}))

(defn struct-c [t values]
  (str "(" (c-type t) "){ " (str/join ", " (for [[k c] values] (str "." (ctx/c-name k) " = " c))) " }"))

;; ---------------------------------------------------------------------------
;; Conversion
;; ---------------------------------------------------------------------------

(declare push)

(defn convert
  "The C code of a value where the type `want` belongs."
  [{:keys [c t] :as value} want]
  (cond
    (= t "recur") (fail "recur must be the last thing that a loop or function does")
    (= t want) c
    (= want "void") (str "(void)(" c ")")
    (and (= want "tmp") (= t "str")) c
    (and (= want "str") (= t "tmp"))
    (fail "text made with str lives for one frame, so the text cannot be stored. Store the parts instead")
    (and (= want "float") (= t "int")) (str "(float)(" c ")")
    (and (= want "int") (= t "float")) (fail "needs a whole number, got a float: use (int ...)")
    (and (= want "int") (= t "bool")) c
    (and (= t "nil") (t/nullable? want)) (if (= c "NULL") c (str "(" (c-type want) ")(" c ")"))
    (and (= want "void*") (t/pointer? t)) c
    (contains? (get-in *api* [:parents want]) t) (str "(" want ")(" c ")")

    (and (t/items? want) (t/items? t)
         (or (t/list-type? want) (and (t/vec-type? t) (= (t/capacity want) (t/capacity t)))))
    (:c (once value "from"
              (fn [from]
                (build want (fn [to]
                              (each from (fn [x i]
                                           (if (t/list-type? want)
                                             (push to x)
                                             (str (:c (item-at to i)) " = " (convert x (t/item want)) "; ")))))))))

    (and (t/map-type? want) (t/map-type? t))
    (let [wanted (t/fields want)]
      (when-not (= (set (keys wanted)) (set (keys (t/fields t))))
        (fail "needs the keys " (str/join " " (keys wanted)) ", got " (str/join " " (keys (t/fields t)))))
      (:c (once value "from" (fn [from]
                               {:c (struct-c want (for [[k ft] wanted] [k (convert (field from k) ft)])) :t want}))))

    :else (fail "needs " (t/type-name want) ", got " (t/type-name t))))

(defn push
  "Adds an item to the place of a vector that grows."
  [{:keys [c t]} value]
  (str "if (CLJPD_ROOM(" c ")) " c ".v[" c ".count++] = " (convert value (t/item t)) "; "))

(defn need-items [{:keys [t]}]
  (when-not (t/items? t) (fail (ctx/op) "needs a vector, got " (t/type-name t))))

(defn once-items [v f]
  (need-items v)
  (once v "items" f))

(defn truth
  "C that is true where Clojure treats this value as true."
  [{:keys [c t]}]
  (cond
    (= t "bool") c
    (= t "nil") (str "((void)(" c "), false)")
    (= t "kw") (str "((void)(" c "), true)")
    (t/nullable? t) (str "(" c " != NULL)")
    (t/number? t) (fail "a number is always true in Clojure: use (not= 0 ...) or (pos? ...)")
    (t/items? t) (fail "a vector is always true in Clojure: use (seq ...)")
    :else (fail "needs true or false, got " (t/type-name t))))
