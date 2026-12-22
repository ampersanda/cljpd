(ns cljpd.expr
  "Turns forms into C: literals, names, calls and functions.

  `env` maps local names to compiled code. `want` is the type that the place of
  a form needs, if known. The other names of a program map to one of
    {:value place}, {:atom place}
    {:call (fn [args env want]) :tail? whether its last form can be a recur}
    {:expand f}   a macro of the program"
  (:require [cljpd.context :as ctx :refer [*at* *state* fail unique]]
            [cljpd.emit :as emit :refer [convert once place]]
            [cljpd.types :as t :refer [c-type]]
            [clojure.string :as str]))

(def ^:dynamic *recur*
  "Where `recur` goes: {:label :locals :used atom}. nil where it is not the last thing."
  nil)

(declare ex)

(defn coerce [form want env]
  (convert (ex form env want) want))

(defn condition [form env]
  (emit/truth (ex form env nil)))

;; ---------------------------------------------------------------------------
;; Names
;; ---------------------------------------------------------------------------

(defn plain
  "The name behind an alias. Names from clojure.core have no namespace."
  [sym]
  (let [ns (get-in @*state* [:aliases (namespace sym)] (namespace sym))]
    (if (contains? #{nil "clojure.core"} ns) (symbol (name sym)) (symbol ns (name sym)))))

(defn- resolve-name
  "What a name that is not a local stands for. clojure.core/x is never what a
  program calls x, so expansions use such names."
  [sym]
  (let [{:keys [names built-in]} @*state*]
    (or (when-not (= "clojure.core" (namespace sym)) (names (plain sym)))
        (built-in (plain sym)))))

(defn built-in-name
  "The plain name of a symbol that stands for something built in, or nil."
  [sym env]
  (when (symbol? sym)
    (let [thing (when-not (env sym) (resolve-name sym))]
      (when (and thing (= thing ((:built-in @*state*) (plain sym)))) (plain sym)))))

(defn built-in-op
  "The name of the built-in function that a form calls, or nil."
  [form env]
  (when (seq? form) (built-in-name (first form) env)))

(defn define! [sym thing]
  (swap! *state* assoc-in [:names sym] thing))

(defn atom-place [sym]
  (or (when (symbol? sym) (:atom (resolve-name sym)))
      (fail (pr-str sym) " is not an atom")))

(defn- plain-fn [t] {:c (emit/struct-c t nil) :t t})

(defn- symbol-value [sym env want]
  (let [{:keys [gone] :as local} (env sym)
        {:keys [value call] a :atom} (when-not local (resolve-name sym))]
    (cond
      gone (fail gone)
      (t/plain-fn? (:t local)) (plain-fn (:t local)) ; the same in each C function
      local local
      value value
      call (plain-fn (t/fn-type (plain sym) nil))
      (and a (= want (str (:t a) "*"))) {:c (str "&" (:c a)) :t want}
      a (fail sym " is an atom: read the value with @" sym)
      :else (fail "there is no " sym))))

;; ---------------------------------------------------------------------------
;; Locals
;; ---------------------------------------------------------------------------

(declare bind)

(defn name-place
  "Names a place, or the parts of one: [code env]."
  [pattern {:keys [t] :as whole} env]
  (let [parts (fn [env pairs]
                (reduce (fn [[code env] [p part]]
                          (let [[more env] (bind p part env)] [(str code more) env]))
                        ["" env] pairs))]
    (cond
      (symbol? pattern) ["" (assoc env pattern whole)]

      (and (map? pattern) (every? #{:keys :as} (keys pattern)))
      (parts (if-let [all (:as pattern)] (assoc env all whole) env)
             (for [sym (:keys pattern)] [sym (emit/field whole (keyword sym))]))

      (vector? pattern)
      (let [[names [_ all]] (split-with #(not= :as %) pattern)]
        (when-not (t/items? t) (fail "binding " pattern " needs a vector, got " (t/type-name t)))
        (when (some #{'&} names) (fail "[a & more] is only for the parameters of a function: use rest"))
        (when (and (t/vec-type? t) (> (count names) (t/capacity t)))
          (fail pattern " has " (count names) " names, but the vector has " (t/capacity t) " items"))
        (parts (if all (assoc env all whole) env)
               (map-indexed (fn [i p] [p (if (t/list-type? t) (emit/checked-item whole i) (emit/item-at whole i))])
                            names)))

      :else (fail "cannot bind " (pr-str pattern) ": use a name, [a b] or {:keys [...]}"))))

(defn bind
  "Binds a name or the parts of a value to compiled code: [declarations env]."
  [pattern {:keys [c t] :as value} env]
  (cond
    (= t "void") (fail (pr-str pattern) " has no value")
    (t/plain-fn? t) (name-place pattern value env)
    :else (let [local (unique (if (symbol? pattern) pattern "whole"))
                [more env] (name-place pattern (place local t) env)]
            [(str (emit/declare-c t local c) more) env])))

(defn bind-all
  "The bindings of a `let`: [declarations env]."
  [bindings env]
  (when (odd? (count bindings)) (fail "needs pairs of a name and a value"))
  (binding [*recur* nil]
    (reduce (fn [[code env] [pattern form]]
              (let [[more env] (bind pattern (ex form env nil) env)] [(str code more) env]))
            ["" env] (partition 2 bindings))))

(defn body
  "Several forms, of which the last is the value."
  [forms env want]
  (let [before (binding [*recur* nil] (mapv #(coerce % "void" env) (butlast forms)))
        result (if (seq forms) (ex (last forms) env want) {:c "NULL" :t "nil"})]
    (if (empty? before)
      result
      {:c (emit/block (str/join (map #(str % "; ") before)) (:c result)) :t (:t result)})))

(defn restartable
  "A body that `recur` can start again with new values in `places`, which `patterns`
  name. [code result], where the code comes before the result."
  [patterns places forms env want]
  (let [label (unique "again"), used (atom false)
        [parts env] (reduce (fn [[code env] [p whole]]
                              (let [[more env] (name-place p whole env)] [(str code more) env]))
                            ["" env] (map vector patterns places))
        result (binding [*recur* {:label label :locals places :used used}] (body forms env want))]
    (when (= "recur" (:t result)) (fail "this never ends: the loop only calls recur"))
    [(str (when @used (str label ":; ")) parts) result]))

;; ---------------------------------------------------------------------------
;; Functions
;;
;; A function has no type of its own, so each call compiles it for the types of
;; its arguments, once. Its value is a struct of the locals that it uses, and the
;; type of that value says which function it is.
;; ---------------------------------------------------------------------------

(defn parse-fn
  "The arities of ([x] ...) or (([x] ...) ([x & more] ...))."
  [tail hint]
  (vec (for [[params & forms] (if (vector? (first tail)) [tail] tail)]
         (do (when-not (vector? params) (fail "a function needs a vector of parameters"))
             (let [[fixed [_ more]] (split-with #(not= '& %) params)]
               {:params (cond-> (vec fixed) more (conj more))
                :fixed (count fixed) :more? (some? more)
                :forms forms :hint (or (t/hint-type (:tag (meta params))) hint)})))))

(defn- arity-for [arities n what]
  (or (first (filter #(and (not (:more? %)) (= n (:fixed %))) arities))
      (first (filter #(and (:more? %) (>= n (:fixed %))) arities))
      (fail what " takes " (str/join " or " (map #(str (:fixed %) (when (:more? %) " or more")) arities))
            " arguments, got " n)))

(defn each-key [i] (keyword (str "arg" i)))

(defn vector-of [values t]
  {:c (str "(" (c-type t) "){ { " (str/join ", " (map #(convert % (t/item t)) values)) " } }") :t t})

(defn common-type [values]
  (or (t/unify-all (map :t values))
      (fail "the items of a vector must have one type, got "
            (str/join ", " (distinct (map (comp t/type-name :t) values))))))

(defn- pack
  "One value for each parameter: those for `& more` go in a vector. With ^:each they go in
  a map with the keys that `each-key` gives, so that each keeps its own type for `apply`."
  [{:keys [fixed more? params]} values]
  (let [[values more] (split-at fixed values)]
    (concat values
            (cond
              (not more?) nil
              (:each (meta (peek params)))
              (let [t (t/map-type (map-indexed (fn [i {:keys [t]}] [(each-key i) t]) more))]
                [{:c (emit/struct-c t (map-indexed (fn [i {:keys [c]}] [(each-key i) c]) more)) :t t}])
              ;; An empty vector needs some type for its items, and int fits the most code.
              :else [(vector-of more (t/vec-type (if (seq more) (common-type more) "int") (count more)))]))))

(defn- arguments [{:keys [fixed params]} args env]
  (vec (map-indexed (fn [i arg]
                      (let [hint (when (< i fixed) (t/hint-type (:tag (meta (params i)))))
                            value (if hint {:c (coerce arg hint env) :t hint} (ex arg env nil))]
                        (when (= "void" (:t value)) (fail (pr-str arg) " has no value"))
                        value))
                    args)))

(defn- instance
  "The C function for these types: {:c name :ret type}. `ret` is the type that the caller
  needs, if it does."
  [{:keys [id form arities env]} {:keys [params forms hint] :as arity} types self-t ret]
  (let [ret (or hint ret)
        key [id (.indexOf arities arity) types ret]]
    (or (get-in @*state* [:instances key])
        (let [c (if (symbol? id) (ctx/global-name id) (unique id))
              places (mapv #(place (unique (if (symbol? %1) %1 "arg")) %2) params types)]
          (swap! *state* assoc-in [:instances key] {:c c :ret (or ret :unknown)})
          (binding [*at* form]
            (let [[code result] (restartable params places forms env ret)
                  ret (or ret (:t result))
                  head (str "static " (c-type ret) " " c "("
                            (str/join ", " (or (seq (concat (when-not (t/plain-fn? self-t) [(str "const " (c-type self-t) "* env")])
                                                            (map #(str (c-type (:t %)) " " (:c %)) places)))
                                               ["void"]))
                            ")")]
              (ctx/write! :prototypes (str head ";"))
              (ctx/write! :functions
                          (str "#line " (:row (meta form) 1) " " (ctx/c-string (:file @*state*)) "\n" head " { " code
                               (when-not (= ret "void") "return ") (convert result ret) "; }"))
              (swap! *state* assoc-in [:instances key :ret] ret)))
          (get-in @*state* [:instances key])))))

(defn- call-packed
  "`values` has one value for each parameter."
  [{:keys [id arities] :as f} self values arity ret]
  (let [self-t (:t self (t/fn-type id nil))
        {:keys [c ret]} (instance f arity (mapv :t values) self-t ret)
        call (fn [self]
               {:c (str c "(" (str/join ", " (concat (when self [(str "&" (:c self))]) (map :c values))) ")") :t ret})]
    (when (= ret :unknown)
      (fail (or (:name f) "this function") " calls itself, so the function needs a return type: (defn ^int " (or (:name f) "f") " ...)"))
    (cond
      (t/plain-fn? self-t) (call nil)
      (:place self) (call self)
      :else (once self "f" call))))

(defn- call-closure
  "Calls a function of the program. `self` is its value, and nil for one from `defn`."
  [f self values arity ret]
  (emit/in-order (cond->> values self (cons self))
                 (fn [values]
                   (let [[self values] (if self [(first values) (rest values)] [nil values])]
                     (emit/in-order (pack arity values) #(call-packed f self % arity ret))))))

(defn- call-with-forms [f self args env]
  (let [arity (arity-for (:arities f) (count args) (or (:name f) "this function"))]
    (call-closure f self (arguments arity args env) arity nil)))

(defn define-fn! [sym tail form]
  (let [f {:id sym :name sym :form form :env {} :arities (parse-fn tail (t/hint-type (:tag (meta sym))))}]
    (swap! *state* assoc-in [:closures sym] f)
    (define! sym {:call (fn [args env _] (call-with-forms f nil args env))})))

(defn- symbols
  "The names in a form, also in what the macros of the program make of it."
  [form]
  (let [expand (when (and (seq? form) (symbol? (first form))) (:expand (resolve-name (first form))))]
    (cond
      (symbol? form) #{form}
      expand (symbols (apply expand (rest form)))
      (coll? form) (into #{} (mapcat symbols) form)
      :else nil)))

(defn closure
  "The value of (fn name? [x] ...), from what follows fn."
  [tail env]
  (let [self (when (symbol? (first tail)) (first tail))
        tail (if self (rest tail) tail)
        id (unique (or self "fn"))
        nothing? (fn [{:keys [t gone]}] (or gone (t/plain-fn? t)))
        used (for [sym (disj (set (symbols tail)) self) :let [local (env sym)] :when (and local (not (nothing? local)))]
               [sym local])
        t (t/fn-type id (for [[sym local] used] [(keyword (name sym)) (:t local)]))
        value (if (seq used) {:c (emit/struct-c t (for [[sym local] used] [(name sym) (:c local)])) :t t} (plain-fn t))
        inside (into (into {} (filter (comp nothing? val) env))
                     (for [[sym local] used] [sym (place (str "env->" (ctx/c-name sym)) (:t local))]))]
    (swap! *state* assoc-in [:closures id]
           {:id id :name self :form *at*
            :arities (parse-fn tail (t/hint-type (:tag (meta self))))
            :env (cond-> inside self (assoc self (if (seq used) (place "(*env)" t) value)))})
    value))

(defn call-from-c
  "Calls the value of a function with what C gives, of which it may take fewer."
  [{:keys [t] :as self} values ret]
  (let [arities (:arities (get-in @*state* [:closures (t/fn-id t)]) [{:fixed 0}])
        n (count values)
        arity (or (last (sort-by :fixed (filter #(<= (:fixed %) n) arities)))
                  (fail "this function gets " n " arguments"))
        values (if (:more? arity) values (take (:fixed arity) values))]
    (if-let [f (get-in @*state* [:closures (t/fn-id t)])]
      (call-closure f self values arity ret)
      (ex (list (t/fn-id t)) {} ret))))

(defn- call-value [{:keys [t] :as f} args env want]
  (when-not (t/fn-type? t) (fail "needs a function, got " (t/type-name t)))
  (if-let [closure (get-in @*state* [:closures (t/fn-id t)])]
    (call-with-forms closure f args env)
    ((:call (resolve-name (t/fn-id t))) args env want)))

(defn- literal-fn?
  "A function that is only called here, so it needs no value and no C function."
  [form env]
  (and (contains? '#{fn fn*} (built-in-op form env)) (vector? (second form))))

(defn- enter
  "((fn [x] ...) value), as a loop that runs once."
  [[_ & tail] args env want]
  (let [arities (parse-fn tail nil)
        arity (arity-for arities (count args) "this function")
        values (binding [*recur* nil] (arguments arity args env))]
    (emit/in-order
     values
     (fn [values]
       (let [values (vec (pack arity values))
             places (mapv #(if (t/plain-fn? (:t %2)) %2 (place (unique (if (symbol? %1) %1 "arg")) (:t %2))) (:params arity) values)
             [code result] (restartable (:params arity) places (:forms arity) env want)]
         {:c (emit/block (str/join (map (fn [{:keys [c t] :as p} v] (when-not (= p v) (emit/declare-c t c (:c v)))) places values))
                         code (:c result))
          :t (:t result)})))))

(defn caller
  "Gives `then` a function that calls the function form `f` with compiled values, and
  then forms."
  [f env then]
  (let [call (fn [f env]
               (fn [values & forms]
                 (let [syms (map (fn [_] (gensym "value")) values)]
                   (ex (concat [f] syms forms) (into env (map vector syms values)) nil))))]
    (if (or (symbol? f) (keyword? f) (set? f) (literal-fn? f env))
      (then (call f env))
      (once (ex f env nil) "f" (fn [value]
                                 (let [sym (gensym "f")] (then (call sym (assoc env sym value)))))))))

;; ---------------------------------------------------------------------------
;; Literals
;; ---------------------------------------------------------------------------

(defn with-flags
  "Sets `has_x` along with `x`, where C has both."
  [options known]
  (into options (for [k (keys options) :let [flag (keyword (str "has-" (name k)))]
                      :when (and (contains? known flag) (not (contains? options flag)))]
                  [flag 1])))

(defn- struct-literal [form struct env]
  (let [types (t/fields struct)]
    (if (empty? form)
      {:c (str "(" struct "){ 0 }") :t struct}
      (let [form (with-flags form types)]
        (emit/in-order (vec (for [[k v] form
                                  :let [t (or (types k) (fail k " is not a field; there are " (str/join " " (keys types))))]]
                              {:c (coerce v t env) :t t}))
                       (fn [values] {:c (emit/struct-c struct (map vector (keys form) (map :c values))) :t struct}))))))

(defn- map-literal [form env want]
  (when-not (every? keyword? (keys form)) (fail "the keys of a map must be keywords"))
  (let [values (for [[k v] form] [k (ex v env (get (t/fields want) k))])
        t (t/map-type (for [[k {:keys [t]}] values]
                        (if (#{"nil" "void"} t) (fail k " cannot hold " (t/type-name t)) [k t])))]
    (emit/in-order (map second values)
                   (fn [vs] {:c (emit/struct-c t (map vector (map first values) (map :c vs))) :t t}))))

(defn- vector-literal [form env want]
  (let [{:keys [max of]} (meta form)
        want-item (when (t/items? want) (t/item want))
        example (when (some? of) (ctx/trial #(ex of env nil)))
        values (mapv #(ex % env want-item) form)
        max (or max (when (and (empty? form) want-item) (t/capacity want)))
        item (if (or example (seq values))
               (common-type (cond->> values example (cons example)))
               (or want-item
                   (fail "an empty vector needs a maximum size and an example of an item: ^{:max 20 :of 0} []")))]
    (when (and max (> (count form) max)) (fail "has " (count form) " items, but :max is " max))
    (emit/in-order
     values
     (fn [values]
       (if max
         (let [t (t/list-type item max)]
           {:c (str "(" (c-type t) "){ " (count form)
                    (when (seq form) (str ", { " (str/join ", " (map #(convert % item) values)) " }")) " }")
            :t t})
         (vector-of values (t/vec-type item (count form))))))))

(defn- literal [form env want]
  (let [struct (or (t/hint-type (:tag (meta form))) (when (string? want) want))]
    (cond
      (set? form) (fail "a set is only a function here, as in (contains? #{1 2} x)")
      (and (map? form) (t/fields struct)) (struct-literal form struct env)
      (map? form) (map-literal form env want)
      :else (vector-literal form env want))))

(defn- float-c [x]
  (let [c (.toPlainString (bigdec x))]
    (str "(" c (when-not (str/includes? c ".") ".0") "f)")))

(defn- keyword-value [k want]
  (if-let [constants (get-in ctx/*api* [:enums want])]
    {:c (or (constants k) (fail k " is not one of " (str/join " " (sort (keys constants))))) :t want}
    {:c (ctx/keyword-c k) :t "kw"}))

;; ---------------------------------------------------------------------------
;; Forms
;; ---------------------------------------------------------------------------

(defn- call-form [[head & args] env want]
  (let [{:keys [call tail? expand]} (when (and (symbol? head) (not (env head))) (resolve-name head))]
    (binding [*recur* (when (or tail? expand) *recur*)]
      (cond
        expand (ex (apply expand args) env want)
        call (call args env want)
        (keyword? head) (ex (list* `get (first args) head (rest args)) env want)
        (set? head) (ex (list* `contains? head args) env want)
        (literal-fn? head env) (enter head args env want)
        (and (symbol? head) (not (env head)) (not (resolve-name head))) (fail "there is no function " head)
        :else (call-value (ex head env nil) args env want)))))

(defn- int-value [n]
  (when-not (<= Integer/MIN_VALUE n Integer/MAX_VALUE) (fail n " is too large: whole numbers have 32 bits"))
  {:c (if (neg? n) (str "(" n ")") (str n)) :t "int"})

(defn ex
  "Compiles a form."
  [form env want]
  (binding [*at* (if (:row (meta form)) form *at*)]
    (ctx/explain-errors form
     (fn []
      (cond
      (nil? form) {:c "NULL" :t "nil"}
      (boolean? form) {:c (str form) :t "bool"}
      (int? form) (int-value form)
      (float? form) {:c (float-c form) :t "float"}
      (string? form) {:c (ctx/c-string form) :t "str"}
      (keyword? form) (keyword-value form want)
      (symbol? form) (symbol-value form env want)
      (seq? form) (call-form form env want)
      (coll? form) (literal form env want)
      :else (fail "cannot compile " (pr-str form)))))))

;; ---------------------------------------------------------------------------
;; What the built-in functions are made of
;; ---------------------------------------------------------------------------

(defn special "Gets env, want, and its arguments as forms." [f]
  {:call (fn [args env want] (apply f env want args))})
(defn tail "Like special, and its last form is in the place of the whole form." [f]
  (assoc (special f) :tail? true))
(defn function "Gets its arguments compiled." [f]
  {:call (fn [args env _] (emit/in-order (mapv #(ex % env nil) args) #(apply f %)))})
(defn expansion "Stands for another form." [f]
  {:call (fn [args env want] (ex (apply f args) env want)) :tail? true})
