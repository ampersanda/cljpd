(ns cljpd.compiler
  "Turns Clojure syntax into C.

  An expression becomes {:c code :t type}. Types are C type names, except:
    \"str\"  text that lives forever       \"tmp\"  text that lives for one frame
    \"kw\"   a keyword                     \"nil\", \"void\"
    [:map [[field type] ...]]            [:vec type count]
    [:list type max]                     a vector that grows, from ^{:max 20} [...]
  Maps and vectors are C structs, so they are copied like any other value.

  :place true marks C code that names a variable or a part of one. Such code can
  be repeated without running anything twice."
  (:require [clojure.string :as str]
            [edamame.core :as edamame]))

(def ^:dynamic *api*)
(def ^:dynamic *state* "An atom with everything the program has defined so far.")
(def ^:dynamic *at* "The form being compiled, for error messages." nil)
(def ^:dynamic *captured* "In a callback, an atom of the outer locals it uses." nil)
(def ^:dynamic *recur*
  "Where `recur` goes: {:label :locals [[c type] ...] :used atom}. nil where it is not the last thing."
  nil)

(defn- fail [& message]
  (throw (ex-info (apply str message) (merge {:cljpd true} (meta *at*)))))

(declare ex coerce)

;; ---------------------------------------------------------------------------
;; Names and types
;; ---------------------------------------------------------------------------

(defn- munge-name [sym]
  (-> (name sym)
      (str/replace "->" "_to_")
      (str/replace #"[-.]" "_")
      (str/replace #"[^\w]" "")
      (str/replace #"^(?=\d|$)" "arg"))) ; %1 of #(...)

(defn- unique [prefix]
  (let [n (:counter (swap! *state* update :counter inc))]
    (str (munge-name prefix) "_" n)))

(defn- global-name [sym]
  (str (:ns @*state*) "_" (munge-name sym)))

(defn- struct-name
  "The C name of a map or vector type. Equal types share one struct."
  [t]
  (or (get-in @*state* [:structs t])
      (let [[kind] t
            fields (if (= kind :map) (second t) [[:v (second t)]])
            c-names (doall (for [[_ ft] fields] (if (vector? ft) (struct-name ft) nil)))
            c (str "struct " (unique kind))]
        (swap! *state* (fn [s] (-> s (assoc-in [:structs t] c) (update :struct-order conj t))))
        (dorun c-names)
        c)))

(defn- c-type [t]
  (cond
    (vector? t) (struct-name t)
    (#{"str" "tmp"} t) "const char*"
    (= t "kw") "int"
    (= t "nil") "void*"
    :else t))

(defn- type-name [t]
  (cond
    (and (vector? t) (= :map (first t))) (str "a map of " (str/join " " (map first (second t))))
    (vector? t) (str "a vector of " (when (= :list (first t)) "up to ") (nth t 2))
    :else (get {"str" "text" "tmp" "text" "kw" "a keyword" "PduiWidget*" "a widget" "void" "nothing"} t t)))

(defn- pointer? [t] (and (string? t) (str/ends-with? t "*")))
(defn- text? [t] (contains? #{"str" "tmp"} t))
(defn- text-param? [t] (= t "const char*"))
(defn- number? [t] (contains? #{"int" "float"} t))
(defn- widget? [t] (= t "PduiWidget*"))
(defn- sdk-pointer?
  "Sprites, bitmaps, files and so on live until the program frees them. Widgets live for one frame."
  [t] (contains? (:pointers *api*) t))

(def ^:private parents
  "The SDK takes these in place of the first one, after a cast."
  {"SoundSource*" #{"FilePlayer*" "SamplePlayer*" "PDSynth*" "PDSynthInstrument*" "DelayLineTap*"}
   "PDSynthSignalValue*" #{"PDSynthSignal*" "PDSynthLFO*" "PDSynthEnvelope*" "ControlSignal*"}
   "PDSynthSignal*" #{"PDSynthLFO*" "PDSynthEnvelope*"}
   "SoundEffect*" #{"TwoPoleFilter*" "OnePoleFilter*" "BitCrusher*" "RingModulator*" "Overdrive*" "DelayLine*"}})

(defn- list-type? [t] (and (vector? t) (= :list (first t))))
(defn- items? [t] (and (vector? t) (contains? #{:vec :list} (first t))))

(defn- need-items [t what]
  (when-not (items? t) (fail what " needs a vector, got " (type-name t))))

(defn- size
  "How many items are in a compiled vector now."
  [{:keys [c t]}]
  (if (list-type? t) (str c ".count") (str (nth t 2))))

(defn- unify [a b]
  (cond
    (= a b) a
    (and (number? a) (number? b)) "float"
    (and (text? a) (text? b)) "tmp"
    (and (= a "nil") (or (pointer? b) (text? b))) b
    (and (= b "nil") (or (pointer? a) (text? a))) a
    :else nil))

(defn- fields
  "{field type} of a map or a C struct."
  [t]
  (if (vector? t)
    (when (= :map (first t)) (into {} (second t)))
    (some->> (get-in *api* [:structs t]) (into {}))))

(defn- field-c [k] (munge-name k))

(defn- keyword-id [k]
  (swap! *state* update :keywords (fnil conj #{}) k)
  (str "KW_" (munge-name k)))

;; ---------------------------------------------------------------------------
;; Conversion
;; ---------------------------------------------------------------------------

(defn- struct-literal
  "A map as the C struct `t`. A field `has_x` is set along with `x`."
  [m t env]
  (let [types (fields t)
        flags (for [k (keys m) :let [flag (keyword (str "has-" (name k)))]
                    :when (and (types flag) (not (m flag)))]
                (str "." (field-c flag) " = 1"))
        values (for [[k v] m]
                 (str "." (field-c k) " = "
                      (coerce v (or (types k)
                                    (fail k " is not a field; there are "
                                          (str/join " " (keys types))))
                              env)))]
    (str "(" (c-type t) "){ " (if (seq m) (str/join ", " (concat values flags)) "0") " }")))

(defn- convert
  "The C code of a compiled expression where a value of type `want` belongs."
  [{:keys [c t]} want]
  (cond
    (= t "recur") (fail "recur must be the last thing that a loop or function does")
    (= t want) c
    (and (= want "tmp") (= t "str")) c
    (= want "void") (str "(void)(" c ")")
    (and (= want "float") (= t "int")) (if (re-matches #"\(?-?\d+\)?" c) (str (str/replace c #"[()]" "") ".0f") (str "(float)(" c ")"))
    (and (= want "int") (= t "bool")) c
    (and (= want "int") (= t "float")) (fail "needs a whole number, got a float: use (int ...)")
    (and (text? want) (text? t))
    (fail "text made with str lives for one frame, so it cannot be stored. Store the parts instead")
    (and (text-param? want) (text? t)) c
    (and (= t "nil") (or (pointer? want) (text? want) (text-param? want))) "NULL"
    (and (= want "void*") (pointer? t)) c
    (contains? (parents want) t) (str "(" want ")(" c ")")
    (and (list-type? want) (items? t) (= (second want) (second t)))
    (let [from (unique "from"), to (unique "list"), i (unique "i")]
      (str "({ " (c-type t) " " from " = " c "; " (c-type want) " " to " = { 0 }; for (int " i " = 0; " i " < "
           (size {:c from :t t}) "; " i "++) if (cljpd_room(" i ", " (nth want 2) ")) " to ".v[" to ".count++] = "
           from ".v[" i "]; " to "; })"))
    :else (fail "needs " (type-name want) ", got " (type-name t))))

(defn- coerce [form want env]
  (convert (ex form env want) want))

(defn- truth
  "C that is true where Clojure treats this value as true."
  [{:keys [c t]}]
  (cond
    (= t "bool") c
    (= t "nil") "false"
    (= t "kw") "true"
    (or (pointer? t) (text? t)) (str "(" c " != NULL)")
    (number? t) (fail "a number is always true in Clojure: use (not= 0 ...) or (pos? ...)")
    :else (fail "needs true or false, got " (type-name t))))

(defn- condition [form env]
  (truth (ex form env nil)))

;; ---------------------------------------------------------------------------
;; Locals
;; ---------------------------------------------------------------------------

(defn- bind
  "Binds a name or {:keys [...]} to compiled code. Returns [declarations env]."
  [pattern {:keys [c t] :as value} env]
  (cond
    (symbol? pattern)
    (let [local (unique pattern)]
      (when (= t "void") (fail pattern " has no value"))
      [(str (c-type t) " " local " = " c "; (void)" local "; ")
       (assoc env pattern {:c local :t t :place true})])

    (and (map? pattern) (= [:keys] (keys pattern)))
    (let [whole (unique "map")]
      (reduce (fn [[code env] sym]
                (let [ft (or (get (fields t) (keyword sym)) (fail (type-name t) " has no :" sym))
                      [more env] (bind sym {:c (str whole "." (field-c sym)) :t ft} env)]
                  [(str code more) env]))
              [(str (c-type t) " " whole " = " c "; ") env] (:keys pattern)))

    (vector? pattern)
    (let [whole (unique "vector")
          [names [_ all]] (split-with #(not= :as %) pattern)
          here {:c whole :t t :place true}]
      (need-items t (str "binding " pattern))
      (when (some #{'&} names) (fail "[a & more] is not supported: use nth or a loop"))
      (when (and (= :vec (first t)) (> (count names) (nth t 2)))
        (fail pattern " has " (count names) " names, but the vector has " (nth t 2) " items"))
      (reduce (fn [[code env] [i sub]]
                (let [item (if (list-type? t) (str "cljpd_index(" i ", " (size here) ")") i)
                      [more env] (bind sub {:c (str whole ".v[" item "]") :t (second t)} env)]
                  [(str code more) env]))
              [(str (c-type t) " " whole " = " c "; (void)" whole "; ") (if all (assoc env all here) env)]
              (map-indexed vector names)))

    :else (fail "cannot bind " pattern ": use a name, [a b] or {:keys [...]}")))

(defn- lookup [sym env]
  (when-let [{:keys [c t outer] :as local} (env sym)]
    (when outer
      (swap! *captured* assoc sym local))
    {:c c :t t :place true}))

(defn- body
  "Several forms, of which the last is the value."
  [forms env want]
  (let [values (binding [*recur* nil] (doall (map #(coerce % "void" env) (butlast forms))))
        result (if (seq forms) (ex (last forms) env want) {:c "NULL" :t "nil"})]
    (if (empty? values)
      result
      (assoc result :c (str "({ " (str/join (map #(str % "; ") values)) (:c result) "; })")))))

(defn- compile-let [bindings forms env want]
  (when (odd? (count bindings)) (fail "let needs pairs of a name and a value"))
  (let [[code env] (binding [*recur* nil]
                     (reduce (fn [[code env] [pattern form]]
                               (let [[more env] (bind pattern (ex form env nil) env)]
                                 [(str code more) env]))
                             ["" env] (partition 2 bindings)))
        result (body forms env want)]
    (assoc result :c (str "({ " code (:c result) "; })"))))

;; ---------------------------------------------------------------------------
;; Loops
;; ---------------------------------------------------------------------------

(defn- with-recur
  "Compiles code that `recur` can start again. Returns [label-code result]."
  [locals compile]
  (let [label (unique "again"), used (atom false)
        result (binding [*recur* {:label label :locals locals :used used}] (compile))]
    (when (= "recur" (:t result)) (fail "this never ends: recur is all that it does"))
    [(when @used (str label ":; ")) result]))

(defn- compile-recur [args env]
  (let [{:keys [label locals used]} (or *recur* (fail "recur must be the last thing that a loop or function does"))
        _ (when (not= (count args) (count locals))
            (fail "recur needs " (count locals) " values, got " (count args)))
        ;; All values are ready before the first local changes.
        values (binding [*recur* nil] (doall (map (fn [arg [_ t]] (coerce arg t env)) args locals)))
        news (doall (map (fn [_] (unique "next")) locals))]
    (reset! used true)
    {:c (str "({ " (str/join (map (fn [[_ t] n v] (str (c-type t) " " n " = " v "; ")) locals news values))
             (str/join (map (fn [[c] n] (str c " = " n "; ")) locals news)) "goto " label "; })")
     :t "recur"}))

(defn- compile-loop [bindings forms env want]
  (when (odd? (count bindings)) (fail "loop needs pairs of a name and a value"))
  (let [[code env locals]
        (binding [*recur* nil]
          (reduce (fn [[code env locals] [pattern form]]
                    (let [{:keys [c t]} (ex form env nil)
                          t (if (text? t) "tmp" t)
                          local (unique (if (symbol? pattern) pattern "loop"))
                          _ (when (= t "void") (fail pattern " has no value"))
                          [more env] (if (symbol? pattern)
                                       ["" (assoc env pattern {:c local :t t :place true})]
                                       (bind pattern {:c local :t t} env))]
                      [(str code (c-type t) " " local " = " c "; (void)" local "; " more) env
                       (conj locals [local t pattern])]))
                  ["" env []] (partition 2 bindings)))
        ;; [a b] and {:keys [...]} are taken apart again in each round.
        [parts env] (reduce (fn [[code env] [local t pattern]]
                              (if (symbol? pattern)
                                [code env]
                                (let [[more env] (bind pattern {:c local :t t} env)] [(str code more) env])))
                            ["" env] locals)
        [label result] (with-recur locals #(body forms env want))]
    (assoc result :c (str "({ " code label parts (:c result) "; })"))))

(defn- loops
  "C loops for the bindings of a `for`. `inner` gives the code inside, from env."
  [bindings env inner]
  (if (empty? bindings)
    (inner env)
    (let [[pattern form & more] bindings]
      (cond
        (= pattern :when) (str "if (!!(" (condition form env) ")) { " (loops more env inner) "} ")
        (= pattern :let) (let [[code env] (reduce (fn [[code env] [p f]]
                                                    (let [[d env] (bind p (ex f env nil) env)]
                                                      [(str code d) env]))
                                                  ["" env] (partition 2 form))]
                           (str "{ " code (loops more env inner) "} "))
        (keyword? pattern) (fail "for has no " pattern)

        (and (seq? form) (= 'range (first form)))
        (let [args (map #(coerce % "int" env) (rest form))
              [from to step] (case (count args)
                               1 ["0" (first args) "1"]
                               2 [(first args) (second args) "1"]
                               3 args
                               (fail "range needs an end"))
              i (unique pattern), end (unique "end"), by (unique "step")]
          (str "for (int " i " = " from ", " end " = " to ", " by " = " step "; "
               by " > 0 ? " i " < " end " : " by " < 0 && " i " > " end "; " i " += " by ") { "
               (loops more (assoc env pattern {:c i :t "int"}) inner) "} "))

        :else
        (let [{:keys [c t]} (ex form env nil)
              _ (need-items t "a loop")
              xs (unique "items"), i (unique "i")
              [code env] (bind pattern {:c (str xs ".v[" i "]") :t (second t)} env)]
          (str "{ " (c-type t) " " xs " = " c "; for (int " i " = 0; " i " < " (size {:c xs :t t}) "; " i "++) { "
               code (loops more env inner) "} } "))))))

(defn- as-for
  "`map` and `map-indexed` over widgets, as a `for`."
  [form]
  (case (when (seq? form) (first form))
    for form
    map (let [[_ f coll] form] `(~'for [x# ~coll] (~f x#)))
    map-indexed (let [[_ f coll] form] `(~'for [i# (~'range (~'count ~coll))] (~f i# (~'nth ~coll i#))))
    nil))

(defn- children
  "The (array, count) pair of a list of children."
  [forms env]
  (if-not (some as-for forms)
    {:args [(if (seq forms)
              (str "(PduiWidget* const[]){ " (str/join ", " (map #(coerce % "PduiWidget*" env) forms)) " }")
              "NULL")
            (str (count forms))]}
    (let [kids (unique "children"), n (unique "count")
          add #(str "cljpd_add(" kids ", &" n ", " (coerce %1 "PduiWidget*" %2) "); ")]
      {:before (str "PduiWidget* " kids "[CLJPD_MAX_CHILDREN]; int " n " = 0; "
                    (str/join (for [form forms]
                                (if-let [[_ bindings & forms] (as-for form)]
                                  (loops bindings env (fn [env] (add (cons 'do forms) env)))
                                  (add form env)))))
       :args [kids n]})))

;; ---------------------------------------------------------------------------
;; Functions
;; ---------------------------------------------------------------------------

(defn- instance
  "Compiles a function for these argument types, once. A function that is called
  with other types is compiled again, so no function needs type hints."
  [sym types]
  (let [{:keys [params forms hint] :as f} (get-in @*state* [:functions sym])
        id [sym types]]
    (when (not= (count params) (count types))
      (fail sym " takes " (count params) " arguments, got " (count types)))
    (or (get-in @*state* [:instances id])
        (let [again? (some #(= sym (first %)) (keys (:instances @*state*)))
              c (if again? (unique (global-name sym)) (global-name sym))
              names (map (fn [p] (unique (if (symbol? p) p "arg"))) params)]
          (swap! *state* assoc-in [:instances id] {:c c :ret (or hint :unknown)})
          (binding [*captured* nil, *at* (:form f)]
            (let [[code env] (reduce (fn [[code env] [p n t]]
                                       (if (symbol? p)
                                         [code (assoc env p {:c n :t t})]
                                         (let [[d env] (bind p {:c n :t t} env)] [(str code d) env])))
                                     ["" {}] (map vector params names types))
                  [label {:keys [c t] :as result}] (with-recur (map vector names types) #(body forms env hint))
                  ret (or hint t)
                  head (str "static " (c-type ret) " " (get-in @*state* [:instances id :c]) "("
                            (if (seq params)
                              (str/join ", " (map #(str (c-type %1) " " %2) types names))
                              "void")
                            ")")]
              (swap! *state* assoc-in [:instances id :ret] ret)
              (swap! *state* update :prototypes conj (str head ";"))
              (swap! *state* update :code conj
                     (str "#line " (:row (meta (:form f)) 1) " \"" (:file @*state*) "\"\n" head " { "
                          (str/join (map #(str "(void)" % "; ") names)) label code
                          (if (= ret "void") (str c "; }") (str "return " (convert result ret) "; }"))))))
          (get-in @*state* [:instances id])))))

(defn- call-user [sym args env]
  (let [hints (map #(some-> % meta :tag str) (get-in @*state* [:functions sym :params]))
        hints (map #(get {"String" "tmp" "Widget" "PduiWidget*"} % %) hints)
        values (doall (map (fn [arg hint]
                             (let [v (ex arg env hint)]
                               (if hint {:c (convert v hint) :t hint} v)))
                           args (concat hints (repeat nil))))
        {:keys [c ret]} (instance sym (vec (map :t values)))]
    (when (= ret :unknown)
      (fail sym " calls itself, so it needs its type: (defn ^int " sym " ...)"))
    {:c (str c "(" (str/join ", " (map :c values)) ")") :t ret}))

(defn- fn-form? [form]
  (and (seq? form) (contains? #{'fn 'fn*} (first form))))

(defn- callback
  "A function or (fn [...] ...) as a C callback. Locals that it uses are copied
  into the arena, and reach it through userdata."
  [form type env]
  (let [{:keys [ret params]} (get-in *api* [:callbacks type])
        given (remove #(or (= "userdata" (:name %)) (#{"PduiArena*" "PlaydateAPI*"} (:type %))) params)
        c (unique "callback")
        names (into {} (for [p given] [p (unique (:name p))]))
        [fn-params forms] (cond
                            (symbol? form) (let [args (map #(symbol (:name %)) given)
                                                 used (count (get-in @*state* [:functions form :params]))]
                                             [(vec args) [(cons form (take used args))]])
                            (fn-form? form) [(second form) (drop 2 form)]
                            :else (fail "needs a function"))
        _ (when (> (count fn-params) (count given))
            (fail "this function gets " (count given) " arguments"))
        captured (atom {})
        outer (into {} (for [[sym local] env]
                         [sym (assoc local :c (str "env->" (munge-name (:c local))) :outer local)]))
        inner (into outer (map (fn [sym p] [sym {:c (names p) :t (let [t (:type p)] (if (text-param? t) "tmp" t))}])
                               fn-params given))
        code (binding [*captured* captured]
               (coerce (cons 'do forms) ret inner))
        struct (str "struct " c "_env")
        _ (when (and (seq @captured) (get-in *api* [:callbacks type :later]))
            (fail "the Playdate calls this function in a later frame, when the local "
                  (str/join ", " (keys @captured)) " is gone: use an atom"))
        head (str "static " ret " " c "("
                  (str/join ", " (map #(str (:raw %) " " (or (names %) (:name %))) params)) ")")]
    (swap! *state* update :prototypes conj (str head ";"))
    (swap! *state* update :code conj
           (str (when (seq @captured)
                  (str struct " { " (str/join (for [[_ l] @captured]
                                                (str (c-type (:t l)) " " (munge-name (:c (:outer l))) "; "))) "};\n"))
                head " { "
                (str/join (map #(str "(void)" (or (names %) (:name %)) "; ") params))
                (when (some #(= "arena" (:name %)) params) "cljpd_arena = arena; ")
                (when (seq @captured)
                  (str "const " struct "* env = userdata; if (env == NULL) return"
                       (when-not (= ret "void") (str " (" ret "){ 0 }")) "; "))
                (when-not (= ret "void") "return ") code "; }"))
    {:c c
     :capture (when (seq @captured)
                ;; Going through lookup marks the locals that an outer callback must capture too.
                (str "cljpd_capture(&(" struct "){ "
                     (str/join ", " (for [[sym _] @captured] (:c (lookup sym env))))
                     " }, sizeof(" struct "))"))
     :struct struct}))

;; ---------------------------------------------------------------------------
;; Calling C
;; ---------------------------------------------------------------------------

(defn- sdk? [c] (str/starts-with? c "cljpd_pd->"))

(def ^:private unset-floats #{"width" "height" "left" "top" "right" "bottom"})
(def ^:private optional-ints #{"focused" "maintain_size" "tile" "loop" "has_scrim" "x_offset"})

(defn- default [{:keys [type name]} props]
  (cond
    (and (str/starts-with? name "has_") (contains? props (keyword (subs name 4)))) "1"
    (or (pointer? type) (get-in *api* [:callbacks type])) "NULL"
    (and (= type "float") (unset-floats name)) "PDUI_UNSET"
    (= name "flex") "1"
    (optional-ints name) "0"
    (get-in *api* [:structs type]) (str "(" type "){ 0 }")
    (get-in *api* [:enums type]) (str "(" type ")0")
    :else (fail "needs :" (str/replace name "_" "-"))))

(defn- vector-arg [form env]
  (let [{:keys [c t place] :as items} (ex form env nil)]
    (need-items t "this argument")
    (when (and (list-type? t) (not place)) (fail "give this vector a name with let or def first"))
    [(str c ".v") (size items)]))

(defn- sdk-vector-arg
  "Like vector-arg, with code that comes before the call. Numbers of another size, such
  as uint16_t, are copied."
  [form type env]
  (let [{item :t} (update (ex form env nil) :t #(when (items? %) (second %)))
        c-item (subs type 0 (dec (count type)))
        [items n] (vector-arg form env)]
    (cond
      (or (= c-item item) (and (text? item) (= c-item "const char*"))) [(str "(" type ")" items) n]
      (and (= "int" item) (re-matches #"u?int\d+_t" c-item))
      (let [numbers (unique "numbers"), i (unique "i"), max (nth (:t (ex form env nil)) 2)]
        [numbers n (str c-item " " numbers "[" max "]; for (int " i " = 0; " i " < " n "; " i "++) " numbers "[" i "] = ("
                        c-item ")" items "[" i "]; ")])
      :else (fail "needs a vector of " c-item ", got " (type-name item)))))

(defn- type-only
  "Runs `f` for the type it finds, without keeping the code it generated."
  [f]
  (let [before @*state*]
    (binding [*captured* (when *captured* (atom {}))]
      (let [t (f)]
        (reset! *state* before)
        t))))

(defn- arg-type
  "The type of an argument, without keeping what compiling it generated."
  [form env]
  (type-only #(:t (ex form env nil))))

(defn- call-c*
  "Calls a C function. A map in front gives arguments by name, and the fields of
  a style struct. The other arguments follow in order; a widget goes to the next
  parameter that takes one."
  [{:keys [c ret params outs]} args env]
  (let [[props args] (if (and (map? (first args)) (every? keyword? (keys (first args)))
                              (not (get-in *api* [:structs (:type (first params))])))
                       [(first args) (rest args)] [{} args])
        prop-name #(keyword (str/replace (:name %) "_" "-"))
        styles (filter #(get-in *api* [:structs (:type %)]) params)
        style-of (fn [k] (first (filter #(contains? (fields (:type %)) k) styles)))
        named (set (map prop-name params))
        _ (doseq [k (keys props)]
            (when-not (or (named k) (style-of k))
              (fail k " is not an option; there are "
                    (str/join " " (sort (concat (remove #{:arena :userdata :children :count :child} named)
                                                (mapcat #(keys (fields (:type %))) styles)))))))
        style-props (group-by #(style-of (key %)) (remove #(named (key %)) props))]
    (loop [params params, args args, out [], before nil, capture nil]
      (if (empty? params)
        (do
          (when (seq args) (fail "too many arguments: " (str/join " " args)))
          (let [call (str c "(" (str/join ", " (concat out outs)) ")")]
            {:c (if before (str "({ " before call "; })") call)
             :t (if (text-param? ret) "tmp" ret)}))
        (let [{:keys [type name] :as p} (first params)
              more (rest params)
              k (prop-name p)
              given? (contains? props k)
              value (if given? (props k) (first args))
              args' (if given? args (rest args))]
          (cond
            (= type "PduiArena*") (recur more args (conj out "cljpd_arena") before capture)
            (= type "PlaydateAPI*") (recur more args (conj out "cljpd_pd") before capture)
            (= name "userdata") (recur more args (conj out (or capture "NULL")) before nil)

            (= type "PduiWidget* const*")
            (let [{b :before a :args} (children args env)]
              (recur (rest more) [] (into out a) (str before b) capture))

            (and (str/ends-with? type "*") (= "int" (:type (first more)))
                 (re-find #"^count$|Count$" (:name (first more))) (or given? (seq args)))
            (let [[items n code] (if (sdk? c) (sdk-vector-arg value type env) (vector-arg value env))]
              (recur (rest more) args' (conj out items n) (if code (str before code) before) capture))

            ;; Text as bytes and a length: the length needs no argument.
            (and (sdk? c) (#{"void*" "const char*"} type) (re-find #"^const" (:raw p ""))
                 (#{"len" "length" "headerlen" "bodylen"} (:name (first more))) (seq args)
                 (or (nil? value) (text? (arg-type value env))))
            (let [text (unique "text")]
              (recur (rest more) args' (conj out text (str "cljpd_length(" text ")"))
                     (str before "const char* " text " = " (:c (ex value env nil)) "; ") capture))

            (seq (style-props p))
            (recur more args (conj out (struct-literal (into {} (style-props p)) type env)) before capture)

            (and (not given?) (or (empty? args)
                                  (and (not (widget? type)) (seq? value) (not (fn-form? value)) (widget? (arg-type value env)))
                                  (and (get-in *api* [:structs type]) (not (map? value)) (not (symbol? value))
                                       (not= type (arg-type value env)))))
            (recur more args (conj out (default p props)) before capture)

            (get-in *api* [:callbacks type])
            (if (nil? value)
              (recur more args' (conj out "NULL") before capture)
              (let [cb (callback value type env)]
                (when (and capture (:capture cb))
                  (fail "only one function of this widget can use locals"))
                (recur more args' (conj out (:c cb)) before (or (:capture cb) capture))))

            :else (recur more args' (conj out (coerce value type env)) before capture)))))))

(defn- call-c
  "An SDK function that answers through pointers at its end, such as
  getPosition(sprite, float* x, float* y), gives a map: {:x :y}."
  [{:keys [c ret params] :as f} args env]
  (let [outs (when (and (sdk? c) (= ret "void"))
               (reverse (take-while #(#{"int*" "float*"} (:type %)) (reverse params))))]
    (if (and (seq outs) (= (count args) (- (count params) (count outs))))
      (let [t [:map (vec (sort-by (comp str first) (for [{:keys [type name]} outs]
                                                     [(keyword name) (subs type 0 (dec (count type)))])))]
            m (unique "answer")
            call (call-c* (assoc f :params (drop-last (count outs) params)
                                 :outs (map #(str "&" m "." (field-c (keyword (:name %)))) outs))
                          args env)]
        {:c (str "({ " (c-type t) " " m " = { 0 }; " (:c call) "; " m "; })") :t t})
      (call-c* f args env))))

;; ---------------------------------------------------------------------------
;; Values
;; ---------------------------------------------------------------------------

(defn- c-string [s]
  (str "\"" (-> s (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")
                (str/replace "\n" "\\n") (str/replace "\t" "\\t")) "\""))

(defn- list-code [values max]
  (when (> (count values) max) (fail "has " (count values) " items, but :max is " max))
  (str "{ .count = " (count values) (when (seq values) (str ", .v = { " (str/join ", " values) " }")) " }"))

(defn- literal
  "A map or vector. `initializer?` leaves out the type, for C globals."
  [form env initializer?]
  (let [part (fn [f] (if (coll? f)
                       (if (seq? f) (ex f env nil) (literal f env initializer?))
                       (ex f env nil)))
        wrap (fn [t code] {:c (if initializer? code (str "((" (c-type t) ")" code ")")) :t t})]
    (if (map? form)
      (let [values (sort-by (comp str first) (for [[k v] form] [k (part v)]))]
        (when-not (every? keyword? (keys form)) (fail "the keys of a map must be keywords"))
        (doseq [[k v] values]
          (when (or (#{"tmp" "nil" "void"} (:t v)) (and (pointer? (:t v)) (not (sdk-pointer? (:t v)))))
            (fail k " cannot hold " (if (= "tmp" (:t v)) "text made with str, which lives for one frame"
                                        (type-name (:t v))))))
        (wrap [:map (vec (for [[k v] values] [k (:t v)]))]
              (str "{ " (str/join ", " (for [[k v] values] (str "." (field-c k) " = " (:c v)))) " }")))
      (let [{:keys [max of]} (meta form)
            values (doall (map part form))
            types (concat (when (some? of) [(:t (part of))]) (map :t values))
            t (when (seq types) (reduce #(when %1 (unify %1 %2)) types))]
        (when (and (empty? form) (not (:of (meta form))))
          (fail "an empty vector needs a maximum size and an example of an item: "
                "^{:max 20 :of 0} []"))
        (when-not t (fail "the items of a vector must have one type, got "
                          (str/join ", " (distinct (map (comp type-name :t) values)))))
        (if max
          (wrap [:list t max] (list-code (map #(convert % t) values) max))
          (wrap [:vec t (count values)] (str "{ { " (str/join ", " (map #(convert % t) values)) " } }")))))))

(defn- typed-literal
  "A map or vector where its type is known, so 0 can fill a float and [] a list."
  [form [kind items max :as t] env]
  (cond
    (and (= kind :map) (map? form))
    (let [types (into {} items)]
      (when (not= (set (keys form)) (set (keys types)))
        (fail "needs the keys " (str/join " " (keys types)) ", got " (str/join " " (keys form))))
      {:c (struct-literal form t env) :t t})

    (and (= kind :list) (vector? form))
    {:c (str "((" (c-type t) ")" (list-code (doall (map #(coerce % items env) form)) max) ")") :t t}

    :else (literal form env false)))

(defn- text-of [form env]
  (let [{:keys [c t]} (ex form env nil)]
    (cond
      (text? t) ["%s" (if (str/starts-with? c "\"") c (str "({ const char* s = " c "; s != NULL ? s : \"\"; })"))]
      (= t "int") ["%d" c]
      (= t "float") ["%g" (str "(double)(" c ")")]
      (= t "bool") ["%s" (str "(" c " ? \"true\" : \"false\")")]
      (= t "nil") ["" nil]
      (= t "kw") [":%s" (str "KW_NAMES[" c "]")]
      :else (fail "str cannot show " (type-name t)))))

(defn- printf [parts]
  {:c (str "pdui_arena_printf(cljpd_arena, " (c-string (str/join (map first parts)))
           (str/join (keep #(some->> (second %) (str ", ")) parts)) ")")
   :t "tmp"})

(defn- path
  "A place inside a value, for a list of keys and indexes."
  [value ks env]
  (reduce (fn [{:keys [c t place] :as value} k]
            (cond
              (and (list-type? t) (not place))
              (let [whole (unique "list")
                    item (path {:c whole :t t :place true} [k] env)]
                {:c (str "({ " (c-type t) " " whole " = " c "; " (:c item) "; })") :t (:t item)})

              (items? t)
              {:c (str c ".v[cljpd_index(" (coerce k "int" env) ", " (size value) ")]")
               :t (second t) :place place}

              :else
              (let [ft (or (get (fields t) k) (fail (type-name t) " has no " k))]
                {:c (str c "." (field-c k)) :t (if (text-param? ft) "tmp" ft) :place place})))
          value ks))

(defn- path-or
  "One key or index inside a value, or `default` when it is not there."
  [{:keys [c t] :as value} k default env]
  (cond
    (items? t)
    (let [xs (unique "items"), i (unique "i")
          other (ex default env (second t))
          both (or (unify (second t) (:t other))
                   (fail "the default must have the type of the items, " (type-name (second t))
                         ", got " (type-name (:t other))))]
      {:c (str "({ " (c-type t) " " xs " = " c "; int " i " = " (coerce k "int" env) "; "
               i " >= 0 && " i " < " (size {:c xs :t t}) " ? " (convert {:c (str xs ".v[" i "]") :t (second t)} both)
               " : " (convert other both) "; })")
       :t both})
    (and (fields t) (not (contains? (fields t) k))) (ex default env nil)
    :else (path value [k] env)))

(defn- change
  "A copy of a map with changes: [[path value-fn] ...]."
  [value changes env]
  (let [copy (unique "copy")
        {:keys [t] :as value} (if (map? value) value (ex value env nil))
        ;; Several changes all see the value from before the first one.
        old (if (next changes) (unique "old") copy)]
    {:c (str "({ " (c-type t) " " old " = " (:c value) "; "
             (when (next changes) (str (c-type t) " " copy " = " old "; "))
             (str/join (for [[ks f] changes]
                         (let [{from :c ft :t} (path {:c old :t t :place true} ks env)
                               {to :c} (path {:c copy :t t :place true} ks env)]
                           (str to " = " (f {:c from :t ft :place true}) "; "))))
             copy "; })")
     :t t}))

(defn- apply-form
  "Calls a function form on a value that is already compiled."
  [f value args env]
  (let [sym (gensym "value")]
    (cond
      (fn-form? f) (compile-let (vec (interleave (second f) (cons sym args))) (drop 2 f) (assoc env sym value) nil)
      (or (keyword? f) (set? f) (symbol? f)) (ex (list* f sym args) (assoc env sym value) nil)
      :else (fail "needs a function, got " (pr-str f)))))

(defn- arithmetic [op forms env]
  (let [values (doall (map #(ex % env nil) forms))]
    (doseq [v values]
      (when-not (number? (:t v)) (fail op " needs numbers, got " (type-name (:t v)))))
    (let [t (if (or (= op '/) (some #(= "float" (:t %)) values)) "float" "int")]
      {:c (str "(" (when (= 1 (count values)) (if (= op '-) "-" (if (= op '/) "1.0f / " "")))
               (str/join (str " " op " ") (map #(convert % t) values)) ")")
       :t t})))

(defn- same
  "C that is true where Clojure's = is, for two places in C."
  [x tx y ty]
  (let [t (unify tx ty)]
    (cond
      (text? t) (str "cljpd_same_text(" x ", " y ")")
      (or (number? t) (pointer? t) (#{"bool" "kw" "nil"} t)) (str "(" x " == " y ")")

      (and (items? tx) (items? ty))
      (let [r (unique "same"), i (unique "i")]
        (str "({ bool " r " = " (size {:c x :t tx}) " == " (size {:c y :t ty}) "; for (int " i " = 0; " r " && "
             i " < " (size {:c x :t tx}) "; " i "++) " r " = "
             (same (str x ".v[" i "]") (second tx) (str y ".v[" i "]") (second ty)) "; " r "; })"))

      (and (vector? tx) (vector? ty) (= :map (first tx) (first ty)))
      (let [a (fields tx), b (fields ty)]
        (if (= (set (keys a)) (set (keys b)))
          (str "(" (str/join " && " (cons "true" (for [[k t] a]
                                                    (same (str x "." (field-c k)) t (str y "." (field-c k)) (b k)))))
               ")")
          "false"))

      :else (fail "= cannot compare " (type-name tx) " and " (type-name ty)))))

(defn- compare-all [op forms env]
  (let [values (doall (map #(ex % env nil) forms))
        locals (map (fn [_] (unique "x")) values)
        pair (fn [[a x] [b y]]
               (cond
                 (= op '=) (same x (:t a) y (:t b))
                 (number? (unify (:t a) (:t b))) (str x " " op " " y)
                 :else (fail op " cannot compare " (type-name (:t a)) " and " (type-name (:t b)))))]
    (if (and (= 2 (count values)) (not-any? (comp vector? :t) values))
      {:c (str "(" (apply pair (map #(vector % (:c %)) values)) ")") :t "bool"}
      {:c (str "({ " (str/join (map #(str (c-type (:t %1)) " " %2 " = " (:c %1) "; ") values locals))
               (str/join " && " (map pair (map vector values locals) (rest (map vector values locals)))) "; })")
       :t "bool"})))

(defn- extreme [op forms env]
  (reduce (fn [a b]
            (let [t (unify (:t a) (:t b)), x (unique "x"), y (unique "y")]
              (when-not (number? t) (fail op " needs numbers"))
              {:c (str "({ " t " " x " = " (convert a t) ", " y " = " (convert b t) "; "
                       x (if (= op 'min) " < " " > ") y " ? " x " : " y "; })")
               :t t}))
          (doall (map #(ex % env nil) forms))))

;; The !! in `if (!!(a == b))` keeps C from warning about double parentheses.
(defn- compile-if [[test then else] env want]
  (let [c (binding [*recur* nil] (condition test env))
        a (ex then env want), b (ex else env want)]
    (cond
      (= "recur" (:t a) (:t b)) {:c (str "({ if (!!(" c ")) { " (:c a) "; } else { " (:c b) "; } })") :t "recur"}
      (= "recur" (:t a)) {:c (str "({ if (!!(" c ")) { " (:c a) "; } " (:c b) "; })") :t (:t b)}
      (= "recur" (:t b)) {:c (str "({ if (!(" c ")) { " (:c b) "; } " (:c a) "; })") :t (:t a)}

      (or (= want "void") (= "void" (:t a)) (= "void" (:t b)))
      {:c (str "({ if (!!(" c ")) { (void)(" (:c a) "); } else { (void)(" (:c b) "); } })") :t "void"}

      ;; Nothing can be both a number and nil, so a `when` around one has no value.
      (and (not (unify (:t a) (:t b))) (some #{"nil"} [(:t a) (:t b)]))
      {:c (str "({ if (!!(" c ")) { (void)(" (:c a) "); } else { (void)(" (:c b) "); } })") :t "void"}

      :else
      (let [t (or (unify (:t a) (:t b))
                  (fail "both sides of if must have one type, got "
                        (type-name (:t a)) " and " (type-name (:t b))))]
        {:c (str "(" c " ? " (convert a t) " : " (convert b t) ")") :t t}))))

(defn- atom-of [sym]
  (or (when (symbol? sym) (get-in @*state* [:atoms sym]))
      (fail sym " is not an atom")))

(defn- compile-swap [[target f & args] env]
  (let [a (atom-of target)
        value (apply-form f a args env)]
    {:c (str "(" (:c a) " = " (convert value (:t a)) ")") :t (:t a)}))

(defn- compile-reduce [[f init coll] env]
  (let [init-type (arg-type init env)
        ;; From 0 over floats, the total is a float.
        item (gensym "item"), acc (gensym "acc")
        step-type (when (= "int" init-type)
                    (type-only
                     #(let [t (atom nil)]
                        (loops [item coll] (assoc env acc {:c "acc" :t "int"})
                               (fn [env] (reset! t (:t (apply-form f (env acc) [item] env))) ""))
                        @t)))
        init (if (= "float" step-type) (list 'float init) init)
        acc (unique "acc"), sym (gensym "acc"), item (gensym "item")
        start (let [s (ex init env nil)] (if (text? (:t s)) (assoc s :t "tmp") s))
        env (assoc env sym {:c acc :t (:t start)})
        step (fn [env] (str acc " = " (convert (apply-form f (env sym) [item] env) (:t start)) "; "))]
    {:c (str "({ " (c-type (:t start)) " " acc " = " (:c start) "; "
             (loops [item coll] env step) acc "; })")
     :t (:t start)}))

(defn- compile-conj [[coll & items] env]
  (let [{:keys [c t]} (ex coll env nil), copy (unique "list")]
    (when-not (list-type? t)
      (fail "conj needs a vector that can grow, such as ^{:max 20} [1 2], got " (type-name t)))
    {:c (str "({ " (c-type t) " " copy " = " c "; "
             (str/join (for [item items]
                         (str "if (cljpd_room(" copy ".count, " (nth t 2) ")) " copy ".v[" copy ".count++] = "
                              (coerce item (second t) env) "; ")))
             copy "; })")
     :t t}))

(defn- compile-pop [value]
  (let [t (:t value), copy (unique "list")]
    (when-not (list-type? t) (fail "pop needs a vector that can grow, got " (type-name t)))
    {:c (str "({ " (c-type t) " " copy " = " (:c value) "; " copy ".count = cljpd_index(" copy ".count - 1, "
             copy ".count); " copy "; })")
     :t t}))

(defn- compile-peek
  "The last item. The arguments of cljpd_index make an empty vector an error."
  [{:keys [c t] :as value}]
  (need-items t "peek")
  (let [xs (unique "items"), n (size {:c xs :t t})]
    {:c (str "({ " (c-type t) " " xs " = " (:c value) "; " xs ".v[cljpd_index(" n " - 1, " n ")]; })")
     :t (second t)}))

(defn- compile-filterv [keep? [f coll] env]
  (let [{:keys [c t]} (ex coll env nil)
        _ (need-items t "filterv")
        out-type [:list (second t) (nth t 2)]
        xs (unique "items"), out (unique "kept"), i (unique "i"), x (unique "item")]
    {:c (str "({ " (c-type t) " " xs " = " c "; " (c-type out-type) " " out " = { 0 }; "
             "for (int " i " = 0; " i " < " (size {:c xs :t t}) "; " i "++) { "
             (c-type (second t)) " " x " = " xs ".v[" i "]; if (" (if keep? "!!" "!") "("
             (truth (apply-form f {:c x :t (second t) :place true} [] env))
             ")) " out ".v[" out ".count++] = " x "; } " out "; })")
     :t out-type}))

(defn- compile-mapv [indexed? [f coll & more] env]
  (when more (fail "mapv takes one vector"))
  (let [{:keys [c t]} (ex coll env nil)
        _ (need-items t "mapv")
        xs (unique "items"), out (unique "mapped"), i (unique "i"), x (unique "item")
        item {:c x :t (second t) :place true}
        value (if indexed?
                (let [sym (gensym "item")] (apply-form f {:c i :t "int" :place true} [sym] (assoc env sym item)))
                (apply-form f item [] env))
        out-type (assoc t 1 (:t value))]
    (when (#{"void" "nil"} (:t value)) (fail "mapv needs a function that returns a value"))
    {:c (str "({ " (c-type t) " " xs " = " c "; " (c-type out-type) " " out " = { 0 }; "
             "for (int " i " = 0; " i " < " (size {:c xs :t t}) "; " i "++) { "
             (c-type (second t)) " " x " = " xs ".v[" i "]; " out ".v[" i "] = " (:c value) "; } "
             (when (list-type? t) (str out ".count = " xs ".count; ")) out "; })")
     :t out-type}))

;; Clojure gives a sequence for many of these. Here all of them give a vector.

(defn- compile-any
  "some, every? and their opposites, as true or false."
  [op [f coll] env]
  (let [{:keys [c t]} (ex coll env nil)
        _ (need-items t op)
        xs (unique "items"), i (unique "i"), x (unique "item"), found (unique "found")
        every? (#{'every? 'not-every?} op)]
    {:c (str "({ " (c-type t) " " xs " = " c "; bool " found " = false; for (int " i " = 0; !" found " && " i " < "
             (size {:c xs :t t}) "; " i "++) { " (c-type (second t)) " " x " = " xs ".v[" i "]; " found " = "
             (if every? "!" "") "(" (truth (apply-form f {:c x :t (second t) :place true} [] env)) "); } "
             (if (#{'some 'not-every?} op) "" "!") found "; })")
     :t "bool"}))

(defn- compile-slice
  "The items between two indexes, which come from the C name of the size."
  [{:keys [c t]} what bounds]
  (need-items t what)
  (let [xs (unique "items"), out (unique "slice"), n (unique "n"), i (unique "i"), end (unique "end")
        out-type [:list (second t) (nth t 2)]
        [from to] (bounds n)]
    {:c (str "({ " (c-type t) " " xs " = " c "; " (c-type out-type) " " out " = { 0 }; const int " n " = "
             (size {:c xs :t t}) "; for (int " i " = " from ", " end " = " to "; " i " < " end "; " i "++) "
             out ".v[" out ".count++] = " xs ".v[" i "]; " out "; })")
     :t out-type}))

(defn- compile-reverse [{:keys [c t]}]
  (need-items t "reverse")
  (let [xs (unique "items"), out (unique "reversed"), i (unique "i"), n (size {:c xs :t t})]
    {:c (str "({ " (c-type t) " " xs " = " c ", " out " = " xs "; for (int " i " = 0; " i " < " n "; " i "++) "
             out ".v[" i "] = " xs ".v[" n " - 1 - " i "]; " out "; })")
     :t t}))

(defn- append
  "All items of `a` and then of `b`, as a vector of `out-type`."
  [a b [_ item max :as out-type]]
  (let [out (unique "all")
        part (fn [{:keys [c t]}]
               (let [xs (unique "items"), i (unique "i")]
                 (str "{ " (c-type t) " " xs " = " c "; for (int " i " = 0; " i " < " (size {:c xs :t t}) "; " i "++) if (cljpd_room("
                      out ".count, " max ")) " out ".v[" out ".count++] = "
                      (convert {:c (str xs ".v[" i "]") :t (second t)} item) "; } ")))]
    {:c (str "({ " (c-type out-type) " " out " = { 0 }; " (part a) (part b) out "; })") :t out-type}))

(defn- compile-concat [values]
  (reduce (fn [a b]
            (need-items (:t a) "concat")
            (need-items (:t b) "concat")
            (append a b [:list (or (unify (second (:t a)) (second (:t b))) (fail "the items of a vector must have one type"))
                         (+ (nth (:t a) 2) (nth (:t b) 2))]))
          values))

(defn- compile-into [[to from :as args] env]
  (when (not= 2 (count args)) (fail "into needs a vector and the items to add"))
  (let [b (ex from env nil)]
    (need-items (:t b) "into")
    (if (and (= [] to) (nil? (:of (meta to))))
      {:c (convert b (assoc (:t b) 0 :list)) :t (assoc (:t b) 0 :list)}
      (let [{t :t :as a} (ex to env nil)]
        (if (list-type? t) (append a b t) (compile-concat [a b]))))))

(defn- order
  "C that is below, equal to or above 0, like Clojure's compare."
  [a b]
  (let [t (unify (:t a) (:t b))]
    (cond
      (text? t) (str "strcmp(" (:c a) ", " (:c b) ")")
      (number? t) (let [x (unique "x"), y (unique "y")]
                    (str "({ " t " " x " = " (:c a) ", " y " = " (:c b) "; (" x " > " y ") - (" x " < " y "); })"))
      :else (fail "cannot order " (type-name (:t a)) " and " (type-name (:t b))))))

(defn- compile-sort
  "ponytail: an insertion sort, which keeps equal items in order. Fine for the short
  vectors of a game; use a merge sort when one holds more than a few hundred items."
  [key-fn by coll env]
  (let [{:keys [c t]} (ex coll env nil)
        _ (need-items t "sort")
        xs (unique "sorted"), i (unique "i"), j (unique "j"), x (unique "item")
        key-of (fn [c] (let [item {:c c :t (second t) :place true}] (if key-fn (apply-form key-fn item [] env) item)))
        a (key-of x), b (key-of (str xs ".v[" j " - 1]"))
        before (if (contains? '#{nil compare} by)
                 (str (order a b) " < 0")
                 (let [sym (gensym "other")
                       {:keys [c t] :as r} (apply-form by a [sym] (assoc env sym b))]
                   (if (= t "int") (str c " < 0") (truth r))))]
    {:c (str "({ " (c-type t) " " xs " = " c "; for (int " i " = 1; " i " < " (size {:c xs :t t}) "; " i "++) { "
             (c-type (second t)) " " x " = " xs ".v[" i "]; int " j " = " i "; while (" j " > 0 && (" before ")) { "
             xs ".v[" j "] = " xs ".v[" j " - 1]; " j "--; } " xs ".v[" j "] = " x "; } " xs "; })")
     :t t}))

(defn- need-map [t what]
  (when-not (and (vector? t) (= :map (first t))) (fail what " needs a map, got " (type-name t))))

(defn- compile-merge [values]
  (reduce (fn [a b]
            (need-map (:t a) "merge")
            (need-map (:t b) "merge")
            (let [x (unique "a"), y (unique "b"), fa (fields (:t a)), fb (fields (:t b))
                  ks (sort-by str (distinct (concat (keys fa) (keys fb))))
                  types (into {} (for [k ks] [k (if (and (fa k) (fb k))
                                                  (or (unify (fa k) (fb k)) (fail "merge changes the type of " k))
                                                  (or (fa k) (fb k)))]))
                  t [:map (vec (for [k ks] [k (types k)]))]]
              {:c (str "({ " (c-type (:t a)) " " x " = " (:c a) "; " (c-type (:t b)) " " y " = " (:c b) "; (void)" x "; ("
                       (c-type t) "){ "
                       (str/join ", " (for [k ks :let [from (if (fb k) y x)]]
                                        (str "." (field-c k) " = "
                                             (convert {:c (str from "." (field-c k)) :t (or (fb k) (fa k))} (types k)))))
                       " }; })")
               :t t}))
          values))

(defn- compile-select [{:keys [c t]} what keep?]
  (need-map t what)
  (let [m (unique "map"), kept (vec (filter (comp keep? first) (second t)))]
    (when (empty? kept) (fail what " leaves no keys"))
    {:c (str "({ " (c-type t) " " m " = " c "; (" (c-type [:map kept]) "){ "
             (str/join ", " (for [[k] kept] (str "." (field-c k) " = " m "." (field-c k)))) " }; })")
     :t [:map kept]}))

(defn- compile-logic
  "`and` and `or`. Text and pointers can be nil, so there they give one of the values."
  [op forms env]
  (let [values (doall (map #(ex % env nil) forms))
        nullable? #(or (pointer? %) (text? %) (= "nil" %))
        t (when (seq values) (reduce #(when %1 (unify %1 %2)) (map :t values)))]
    (cond
      (empty? values) (if (= op 'and) {:c "true" :t "bool"} {:c "NULL" :t "nil"})
      (and t (not= t "bool") (every? nullable? (map :t (butlast values))))
      {:c (reduce (fn [more v]
                    (let [x (unique "x")]
                      (str "({ " (c-type t) " " x " = " (convert v t) "; " x (if (= op 'or) " != " " == ") "NULL ? " x
                           " : " more "; })")))
                  (convert (last values) t) (reverse (butlast values)))
       :t t}
      :else {:c (str "(" (str/join (if (= op 'and) " && " " || ") (map truth values)) ")") :t "bool"})))

(defn- compile-join [[separator coll] env]
  (let [{:keys [c t]} (ex coll env nil)
        _ (need-items t "join")
        xs (unique "items"), i (unique "i"), out (unique "joined"), item (gensym "item")
        piece (printf [["%s" out] ["%s" (str "(" i " > 0 ? " (coerce separator "tmp" env) " : \"\")")]
                       (text-of item (assoc env item {:c (str xs ".v[" i "]") :t (second t) :place true}))])]
    {:c (str "({ " (c-type t) " " xs " = " c "; const char* " out " = \"\"; for (int " i " = 0; " i " < "
             (size {:c xs :t t}) "; " i "++) " out " = " (:c piece) "; " out "; })")
     :t "tmp"}))

(defn- rewrite
  "Functions that are a few others together, as those others."
  [op [a b c :as args] env]
  (let [v (gensym "v")]
    (case op
      reduce (if (contains? '#{+ *} a)
               (list 'reduce a (if (= a '+) 0 1) b)
               (list 'let [v b] (list 'reduce a (list 'nth v 0) (list 'rest v))))
      apply (let [f (first args), before (butlast (rest args)), xs (last args)]
              (cond
                (= f 'str) (list 'str (cons 'str before) (list 'clojure.string/join "" xs))
                (and (contains? '#{+ * min max} f) (empty? before)) (list 'reduce f xs)
                (contains? '#{+ * min max} f) (list 'reduce f (cons f before) xs)
                :else (let [t (arg-type xs env)]
                        (when-not (and (items? t) (= :vec (first t)))
                          (fail "apply with " f " needs a vector of a fixed size"))
                        (list 'let [v xs] (concat [f] before (map #(list 'nth v %) (range (nth t 2))))))))
      contains? (if (set? a)
                  (list 'let [v b] (cons 'or (cons false (map #(list '= v %) a))))
                  (let [t (arg-type a env)]
                    (cond
                      (items? t) (list 'let [v b] (list '< -1 v (list 'count a)))
                      (fields t) (contains? (fields t) b)
                      :else (fail "contains? needs a map, a set or a vector, got " (type-name t)))))
      repeat (do (when-not (nat-int? a) (fail "repeat needs a number that is written out"))
                 (list 'let [v b] (vec (repeat a v))))
      range (do (when-not (and (seq args) (every? int? args))
                  (fail "outside a loop, range needs numbers that are written out"))
                (with-meta (vec (apply range args)) {:of 0 :max (max 1 (count (apply range args)))}))
      rand-nth (list 'let [v a] (list 'nth v (list 'rand-int (list 'count v))))
      subs (list 'let [v a] (list 'text-part v b (or c (list 'count v)))))))

(defn- pairs [forms]
  (map (fn [[k v]] [[k] v]) (partition 2 forms)))

(defn- special
  "The parts of Clojure that are built in. nil when `op` is not one of them."
  [op args env want]
  (let [one #(ex (first args) env nil)
        is (fn [test] (let [{:keys [c t]} (one)]
                        (when-not (number? t) (fail op " needs a number, got " (type-name t)))
                        {:c (str "(" c " " test ")") :t "bool"}))]
    (case op
      do (body args env want)
      (let let*) (compile-let (first args) (rest args) env want)
      if (compile-if args env want)
      (and or) (compile-logic op args env)
      not {:c (str "!" (condition (first args) env)) :t "bool"}
      nil? (let [{:keys [c t] :as value} (one)]
             {:c (if (or (pointer? t) (text? t) (= "nil" t))
                   (str "(" (convert (if (text? t) (assoc value :t "void*") value) "void*") " == NULL)")
                   (str "((void)(" c "), false)"))
              :t "bool"})
      some? {:c (str "!" (:c (special 'nil? args env nil))) :t "bool"}
      identity (one)
      boolean {:c (condition (first args) env) :t "bool"}
      (bit-and bit-or bit-xor bit-shift-left bit-shift-right)
      {:c (str "(" (str/join ('{bit-and " & " bit-or " | " bit-xor " ^ " bit-shift-left " << " bit-shift-right " >> "} op)
                             (map #(coerce % "int" env) args)) ")")
       :t "int"}
      bit-not {:c (str "(~" (coerce (first args) "int" env) ")") :t "int"}
      compare {:c (order (one) (ex (second args) env nil)) :t "int"}
      rand (when (seq args) {:c (str "(cljpd_rand() * " (coerce (first args) "float" env) ")") :t "float"})
      (+ - * /) (arithmetic op args env)
      inc (arithmetic '+ [(first args) 1] env)
      dec (arithmetic '- [(first args) 1] env)
      quot {:c (str "(" (coerce (first args) "int" env) " / " (coerce (second args) "int" env) ")") :t "int"}
      rem {:c (str "(" (coerce (first args) "int" env) " % " (coerce (second args) "int" env) ")") :t "int"}
      mod (let [[a b] (doall (map #(ex % env nil) args)), t (unify (:t a) (:t b))]
            {:c (str (if (= t "float") "cljpd_modf(" "cljpd_mod(") (convert a t) ", " (convert b t) ")") :t t})
      (= < > <= >=) (compare-all op args env)
      == (compare-all '= args env)
      not= {:c (str "!" (:c (compare-all '= args env))) :t "bool"}
      zero? (is "== 0")
      pos? (is "> 0")
      neg? (is "< 0")
      even? {:c (str "(" (coerce (first args) "int" env) " % 2 == 0)") :t "bool"}
      odd? {:c (str "(" (coerce (first args) "int" env) " % 2 != 0)") :t "bool"}
      (min max) (extreme op args env)
      abs (extreme 'max [(first args) (list '- (first args))] env)
      int {:c (str "(int)(" (:c (one)) ")") :t "int"}
      (float double) {:c (coerce (first args) "float" env) :t "float"}
      name {:c (str "KW_NAMES[" (coerce (first args) "kw" env) "]") :t "str"}
      clojure.string/join (compile-join (if (next args) args (cons "" args)) env)
      str (printf (map #(text-of % env) args))
      format (let [values (doall (map #(ex % env nil) (rest args)))]
               {:c (str "pdui_arena_printf(cljpd_arena, " (c-string (first args))
                        (str/join (map #(str ", " (if (= "float" (:t %)) "(double)" "") (:c %)) values)) ")")
                :t "tmp"})
      println {:c (str "cljpd_log(" (:c (printf (map #(text-of % env) (interpose " " args)))) ")") :t "void"}
      deref (assoc (atom-of (first args)) :place true)
      reset! (let [{:keys [c t]} (atom-of (first args))]
               {:c (str "(" c " = " (coerce (second args) t env) ")") :t t})
      swap! (compile-swap args env)
      assoc (change (first args) (for [[ks v] (pairs (rest args))] [ks #(coerce v (:t %) env)]) env)
      assoc-in (let [[m ks v] args] (change m [[ks #(coerce v (:t %) env)]] env))
      update (let [[m k f & more] args]
               (change m [[[k] #(convert (apply-form f % more env) (:t %))]] env))
      update-in (let [[m ks f & more] args]
                  (change m [[ks #(convert (apply-form f % more env) (:t %))]] env))
      (get nth) (if (= 3 (count args))
                  (path-or (one) (second args) (last args) env)
                  (path (one) [(second args)] env))
      get-in (path (one) (second args) env)
      first (path (one) [0] env)
      count (let [{:keys [c t] :as value} (one)]
              (when-not (text? t) (need-items t "count"))
              {:c (if (text? t) (str "(int)cljpd_length(" c ")") (if (list-type? t) (str "(" c ").count") (size value))) :t "int"})
      empty? {:c (str "(" (:c (special 'count args env nil)) " == 0)") :t "bool"}
      conj (compile-conj args env)
      pop (compile-pop (one))
      (peek last) (compile-peek (one))
      (filterv filter) (compile-filterv true args env)
      remove (compile-filterv false args env)
      (mapv map) (compile-mapv false args env)
      map-indexed (compile-mapv true args env)
      (some every? not-any? not-every?) (compile-any op args env)
      second (path (one) [1] env)
      vec (one)
      rest (compile-slice (one) op (fn [n] ["1" n]))
      (take drop) (let [k (coerce (first args) "int" env)
                        k #(str "cljpd_between(" k ", 0, " % ")")]
                    (compile-slice (ex (second args) env nil) op
                                   (fn [n] (if (= op 'take) ["0" (k n)] [(k n) n]))))
      subvec (let [[_ from to] args]
               (compile-slice (one) op
                              (fn [n] [(str "cljpd_index(" (coerce from "int" env) ", " n " + 1)")
                                       (if to (str "cljpd_index(" (coerce to "int" env) ", " n " + 1)") n)])))
      reverse (compile-reverse (one))
      concat (compile-concat (doall (map #(ex % env nil) args)))
      into (compile-into args env)
      sort (compile-sort nil (when (next args) (first args)) (last args) env)
      sort-by (compile-sort (first args) (when (= 3 (count args)) (second args)) (last args) env)
      merge (compile-merge (doall (map #(ex % env nil) args)))
      dissoc (compile-select (one) op (complement (set (rest args))))
      select-keys (compile-select (one) op (set (second args)))
      (apply contains? repeat range rand-nth subs) (ex (rewrite op args env) env want)
      reduce (if (= 2 (count args)) (ex (rewrite op args env) env want) (compile-reduce args env))
      doseq {:c (str "({ " (loops (first args) env #(str (coerce (cons 'do (rest args)) "void" %) "; ")) "})") :t "void"}
      dotimes (let [[[i n] & forms] args] (special 'doseq (cons [i (list 'range n)] forms) env want))
      case (let [[value & clauses] args, sym (gensym "case")]
             (ex (list 'let [sym value]
                       (reduce (fn [else [test then]]
                                 (list 'if (if (seq? test) (cons 'or (map #(list '= sym %) test)) (list '= sym test))
                                       then else))
                               (if (odd? (count clauses))
                                 (last clauses)
                                 (fail "case needs a value for when nothing matches, as its last form"))
                               (reverse (partition 2 clauses))))
                 env want))
      for (fail "for works among the children of a widget. For a vector, use mapv")
      (fn fn*) (fail "a function can only be a callback, such as :on-press")
      loop (compile-loop (first args) (rest args) env want)
      recur (compile-recur args env)
      nil)))

(def ^:private clojure-macros
  '#{when when-not if-not cond -> ->> if-let when-let as-> cond-> cond->> some-> some->> if-some when-some doto while})

(def ^:private host-functions
  "The functions of Clojure's libraries that have one of ours, or one of C."
  (merge
   (into {} (for [[f c] '{upper-case text-upper, lower-case text-lower, trim text-trim, blank? text-blank
                          includes? text-includes, starts-with? text-starts, ends-with? text-ends}]
              [(symbol "clojure.string" (name f)) (str c)]))
   (into {} (for [[f c] '{sin sinf, cos cosf, tan tanf, asin asinf, acos acosf, atan atanf, sqrt sqrtf, exp expf
                          log logf, floor floorf, ceil ceilf, abs fabsf}]
              [(symbol "Math" (name f)) {:c (str c) :ret "float" :params [{:type "float" :name "x"}]}]))
   (into {} (for [[f c] '{pow powf, atan2 atan2f}]
              [(symbol "Math" (name f)) {:c (str c) :ret "float" :params [{:type "float" :name "x"} {:type "float" :name "y"}]}]))
   {'Math/round {:c "(int)lroundf" :ret "int" :params [{:type "float" :name "x"}]}}))

(def ^:private tail-forms "Where the last form can be a recur." (into '#{do let let* if case loop recur} clojure-macros))

(defn- plain [sym]
  (let [ns (get-in @*state* [:aliases (namespace sym)] (namespace sym))]
    (cond
      (= "clojure.core" ns) (symbol (name sym))
      ns (symbol ns (name sym))
      :else sym)))

(defn- compile-call* [op args env want]
  (cond
    (and (keyword? op) (next args)) (path-or (ex (first args) env nil) op (second args) env)
    (keyword? op) (path (ex (first args) env nil) [op] env)
    (set? op) (ex (list 'contains? op (first args)) env want)
    (not (symbol? op)) (fail "cannot call " (pr-str op))
    (env op) (fail op " is a local value, not a function")
    (get-in @*state* [:macros op]) (ex (apply (get-in @*state* [:macros op]) args) env want)
    (get-in @*state* [:functions op]) (call-user op args env)
    (clojure-macros op) (ex (macroexpand-1 (cons (symbol "clojure.core" (name op)) args)) env want)
    :else
    (or (special op args env want)
        (when-let [f (let [f (host-functions op (str/replace (str op) #"[?!]$" ""))]
                       (if (map? f) f (get-in *api* [:functions f])))]
          (call-c f args env))
        (fail "there is no function " op))))

(defn- compile-call [[head & args] env want]
  (let [op (if (symbol? head) (plain head) head)]
    (binding [*recur* (when (or (tail-forms op) (get-in @*state* [:macros op])) *recur*)]
      (compile-call* op args env want))))

(defn- ex
  "Compiles a form. `want` is the type its place needs, if known."
  [form env want]
  (binding [*at* (if (:row (meta form)) form *at*)]
    (cond
      (nil? form) {:c "NULL" :t "nil"}
      (boolean? form) {:c (str form) :t "bool"}
      (int? form) {:c (if (neg? form) (str "(" form ")") (str form)) :t "int"}
      (float? form) {:c (let [c (.toPlainString (bigdec form))]
                          (str "(" c (when-not (str/includes? c ".") ".0") "f)"))
                     :t "float"}
      (string? form) {:c (c-string form) :t "str"}
      (keyword? form) (if-let [constants (get-in *api* [:enums want])]
                        {:c (or (constants form)
                                (fail form " is not one of " (str/join " " (sort (keys constants)))))
                         :t want}
                        {:c (keyword-id form) :t "kw"})
      (= 'Math/PI form) {:c "3.14159265f" :t "float"}
      (symbol? form) (or (lookup form env)
                         (get-in @*state* [:constants (plain form)])
                         (when-let [{:keys [c t]} (get-in @*state* [:atoms form])]
                           (if (and want (= want (str t "*")))
                             {:c (str "&" c) :t want}
                             (fail form " is an atom: read it with @" form)))
                         (fail "there is no " form))
      (seq? form) (compile-call form env want)
      (and (map? form) (string? want) (fields want)) {:c (struct-literal form want env) :t want}
      (and (coll? form) (vector? want)) (typed-literal form want env)
      (coll? form) (literal form env false)
      :else (fail "cannot compile " (pr-str form)))))

;; ---------------------------------------------------------------------------
;; Programs
;; ---------------------------------------------------------------------------

(defn- define-pointer
  "(def ^LCDSprite player (atom nil))"
  [sym tag]
  (let [t (str tag "*"), global (global-name sym)]
    (when-not (sdk-pointer? t) (fail "an atom cannot hold a " tag))
    (swap! *state* update :globals conj (str "static " t " " global " = NULL;"))
    {:c global :t t}))

(defn- define-global [sym form tag const?]
  (if-let [struct (and (map? form) (some-> (or (:tag (meta form)) tag) str))]
    (let [c (global-name sym)]
      (when-not (fields struct) (fail struct " is not a C struct"))
      (swap! *state* update :globals conj
             (str "static " struct " " c " = " (str/replace-first (struct-literal form struct {}) #"^\(\w+\)" "") ";"))
      {:c c :t struct})
    (if (coll? form)
      (let [{:keys [c t]} (if (seq? form) (ex form {} nil) (literal form {} true))
            global (global-name sym)]
        (if (and const? (not (vector? t)))
          {:c c :t t}
          (do (swap! *state* update :globals conj
                     (str "static " (when const? "const ") (c-type t) " " global " = " c ";"))
              {:c global :t t :place true})))
      (let [{:keys [c t]} (ex form {} nil), global (global-name sym)]
        (if const?
          {:c c :t t}
          (do (swap! *state* update :globals conj (str "static " (c-type t) " " global " = " c ";"))
              {:c global :t t}))))))

(defn- define [[op sym & args :as form]]
  (binding [*at* form]
    (case (if (symbol? op) (plain op) op)
      ns (do (swap! *state* assoc :ns (munge-name sym))
             (doseq [[kind & libs] (filter seq? args) :when (= kind :require), lib libs]
               (let [[lib & {:keys [as]}] (if (symbol? lib) [lib] lib)]
                 (when (not= 'clojure.string lib)
                   (fail "cannot require " lib ": a program is one file, and may only require clojure.string"))
                 (when as (swap! *state* assoc-in [:aliases (str as)] (str lib))))))
      comment nil
      (def defonce)
      (let [value (last args)]
        (if (and (seq? value) (= 'atom (first value)))
          (let [tag (:tag (meta sym))
                a (if (and tag (nil? (second value)))
                    (define-pointer sym tag)
                    (define-global sym (second value) nil false))]
            (when (#{"nil" "tmp"} (:t a))
              (fail "an atom needs a first value with a type, or a type: (def ^LCDSprite player (atom nil))"))
            (swap! *state* assoc-in [:atoms sym] a))
          (let [c (define-global sym value nil true)]
            (swap! *state* assoc-in [:constants sym] c))))
      (defn defn-)
      (let [args (if (string? (first args)) (rest args) args)
            [params & forms] args]
        (when-not (vector? params) (fail "defn needs a vector of parameters"))
        (when (some #{'&} params) (fail "a function takes a fixed number of arguments; a macro can take any"))
        (swap! *state* assoc-in [:functions sym]
               {:params params :forms forms :form form
                :hint (some-> sym meta :tag str)}))
      defmacro
      (let [[params & forms] (if (string? (first args)) (rest args) args)]
        (swap! *state* assoc-in [:macros sym] (eval (list* `fn params forms))))
      (fail "a program is made of ns, def, defn and defmacro"))))

(defn- struct-code [t]
  (let [fields (if (= :map (first t))
                 (for [[k ft] (second t)] (str (c-type ft) " " (field-c k) "; "))
                 [(when (list-type? t) "int count; ") (str (c-type (second t)) " v[" (nth t 2) "]; ")])]
    (str (c-type t) " { " (str/join fields) "};")))

(defn compile-program
  "The C code of a program. Throws ex-info with :row, :col and :cljpd true."
  [source file api]
  (binding [*api* api
            *state* (atom {:counter 0 :ns "app" :file file :structs {} :struct-order []
                           :prototypes [] :code [] :globals []})]
    (let [forms (try
                  (edamame/parse-string-all source {:all true
                                                    :syntax-quote {:resolve-symbol identity}
                                                    :auto-resolve name})
                  (catch Exception e
                    (throw (ex-info (ex-message e) (assoc (ex-data e) :cljpd true)))))]
      (run! define forms)
      (when-not (get-in @*state* [:functions 'app])
        (throw (ex-info "the program needs (defn app [] ...), which returns a widget" {:cljpd true})))
      (binding [*at* (get-in @*state* [:functions 'app :form])]
        (let [app (instance 'app [])]
          (when-not (widget? (:ret app)) (fail "app must return a widget, got " (type-name (:ret app))))
          ;; Functions that nothing calls are checked too, where the types are known.
          (doseq [[sym f] (:functions @*state*) :when (empty? (:params f))]
            (instance sym []))
          (doseq [sym (remove (set (map first (keys (:instances @*state*)))) (keys (:functions @*state*)))]
            (binding [*out* *err*]
              (println (str file ": nothing calls " sym ", so it was not checked"))))
          (let [s @*state*
                section #(when (seq %) (str (str/join "\n" %) "\n\n"))]
            (str "// Made by cljpd from " file ". Changes here are lost.\n\n"
                 "#include \"cljpd_internal.h\"\n\n"
                 "#pragma GCC diagnostic ignored \"-Wunused-function\"\n"
                 "#pragma GCC diagnostic ignored \"-Wunused-variable\"\n"
                 "#pragma GCC diagnostic ignored \"-Wunused-value\"\n\n"
                 (section (when (seq (:keywords s))
                            [(str "enum { " (str/join ", " (map #(str "KW_" (munge-name %)) (sort (:keywords s)))) " };")
                             (str "static const char* const KW_NAMES[] = { "
                                  (str/join ", " (map #(c-string (name %)) (sort (:keywords s)))) " };")]))
                 (section (map struct-code (:struct-order s)))
                 (section (:globals s))
                 (section (:prototypes s))
                 (section (:code s))
                 "PduiWidget* (*const cljpd_app)(void) = " (:c app) ";\n")))))))
