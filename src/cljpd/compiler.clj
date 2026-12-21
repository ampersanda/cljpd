(ns cljpd.compiler
  "Turns Clojure syntax into C.

  An expression becomes {:c code :t type}. Types are C type names, except:
    \"str\"  text that lives forever       \"tmp\"  text that lives for one frame
    \"kw\"   a keyword                     \"nil\", \"void\"
    [:map [[field type] ...]]            [:vec type count]
  Maps and vectors are C structs, so they are copied like any other value."
  (:require [clojure.string :as str]
            [edamame.core :as edamame]))

(def ^:dynamic *api*)
(def ^:dynamic *state* "An atom with everything the program has defined so far.")
(def ^:dynamic *at* "The form being compiled, for error messages." nil)
(def ^:dynamic *captured* "In a callback, an atom of the outer locals it uses." nil)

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
            c (str "struct " (unique (if (= kind :map) "map" "vec")))]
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
    (vector? t) (str "a vector of " (nth t 2))
    :else (get {"str" "text" "tmp" "text" "kw" "a keyword" "PduiWidget*" "a widget" "void" "nothing"} t t)))

(defn- pointer? [t] (and (string? t) (str/ends-with? t "*")))
(defn- text? [t] (contains? #{"str" "tmp"} t))
(defn- text-param? [t] (= t "const char*"))
(defn- number? [t] (contains? #{"int" "float"} t))
(defn- widget? [t] (= t "PduiWidget*"))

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
    (= t want) c
    (= want "void") (str "(void)(" c ")")
    (and (= want "float") (= t "int")) (if (re-matches #"\(?-?\d+\)?" c) (str (str/replace c #"[()]" "") ".0f") (str "(float)(" c ")"))
    (and (= want "int") (= t "bool")) c
    (and (= want "int") (= t "float")) (fail "needs a whole number, got a float: use (int ...)")
    (and (text? want) (text? t))
    (fail "text made with str lives for one frame, so it cannot be stored. Store the parts instead")
    (and (text-param? want) (text? t)) c
    (and (= t "nil") (or (pointer? want) (text? want) (text-param? want))) "NULL"
    (and (= want "void*") (pointer? t)) c
    :else (fail "needs " (type-name want) ", got " (type-name t))))

(defn- coerce [form want env]
  (convert (ex form env want) want))

(defn- condition [form env]
  (let [{:keys [c t]} (ex form env nil)]
    (cond
      (= t "bool") c
      (= t "nil") "false"
      (= t "kw") "true"
      (or (pointer? t) (text? t)) (str "(" c " != NULL)")
      (number? t) (fail "a number is always true in Clojure: use (not= 0 ...) or (pos? ...)")
      :else (fail "needs true or false, got " (type-name t)))))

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
       (assoc env pattern {:c local :t t})])

    (and (map? pattern) (= [:keys] (keys pattern)))
    (let [whole (unique "map")]
      (reduce (fn [[code env] sym]
                (let [ft (or (get (fields t) (keyword sym)) (fail (type-name t) " has no :" sym))
                      [more env] (bind sym {:c (str whole "." (field-c sym)) :t ft} env)]
                  [(str code more) env]))
              [(str (c-type t) " " whole " = " c "; ") env] (:keys pattern)))

    :else (fail "cannot bind " pattern ": use a name or {:keys [...]}")))

(defn- lookup [sym env]
  (when-let [{:keys [c t outer] :as local} (env sym)]
    (when outer
      (swap! *captured* assoc sym local))
    {:c c :t t}))

(defn- body
  "Several forms, of which the last is the value."
  [forms env want]
  (let [values (map #(coerce % "void" env) (butlast forms))
        result (if (seq forms) (ex (last forms) env want) {:c "NULL" :t "nil"})]
    (if (empty? values)
      result
      (assoc result :c (str "({ " (str/join (map #(str % "; ") values)) (:c result) "; })")))))

(defn- compile-let [bindings forms env want]
  (when (odd? (count bindings)) (fail "let needs pairs of a name and a value"))
  (let [[code env] (reduce (fn [[code env] [pattern form]]
                             (let [[more env] (bind pattern (ex form env nil) env)]
                               [(str code more) env]))
                           ["" env] (partition 2 bindings))
        result (body forms env want)]
    (assoc result :c (str "({ " code (:c result) "; })"))))

;; ---------------------------------------------------------------------------
;; Loops
;; ---------------------------------------------------------------------------

(defn- loops
  "C loops for the bindings of a `for`. `inner` gives the code inside, from env."
  [bindings env inner]
  (if (empty? bindings)
    (inner env)
    (let [[pattern form & more] bindings]
      (cond
        (= pattern :when) (str "if (" (condition form env) ") { " (loops more env inner) "} ")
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
              _ (when-not (and (vector? t) (= :vec (first t)))
                  (fail "for needs a vector or (range n), got " (type-name t)))
              xs (unique "items"), i (unique "i")
              [code env] (bind pattern {:c (str xs ".v[" i "]") :t (second t)} env)]
          (str "{ " (c-type t) " " xs " = " c "; for (int " i " = 0; " i " < " (nth t 2) "; " i "++) { "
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
                  {:keys [c t] :as result} (body forms env hint)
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
                          (str/join (map #(str "(void)" % "; ") names)) code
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
        head (str "static " ret " " c "("
                  (str/join ", " (map #(str (:type %) " " (or (names %) (:name %))) params)) ")")]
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
  (let [{:keys [c t]} (ex form env nil)]
    (when-not (and (vector? t) (= :vec (first t))) (fail "needs a vector, got " (type-name t)))
    [(str c ".v") (str (nth t 2))]))

(defn- arg-type
  "The type of an argument, without keeping what compiling it generated."
  [form env]
  (let [before @*state*]
    (binding [*captured* (when *captured* (atom {}))]
      (let [t (:t (ex form env nil))]
        (reset! *state* before)
        t))))

(defn- call-c
  "Calls a C function. A map in front gives arguments by name, and the fields of
  a style struct. The other arguments follow in order; a widget goes to the next
  parameter that takes one."
  [{:keys [c ret params]} args env]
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
          (let [call (str c "(" (str/join ", " out) ")")]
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

            (and (str/ends-with? type "*") (= "count" (:name (first more))) (or given? (seq args)))
            (recur (rest more) args' (into out (vector-arg value env)) before capture)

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

;; ---------------------------------------------------------------------------
;; Values
;; ---------------------------------------------------------------------------

(defn- c-string [s]
  (str "\"" (-> s (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")
                (str/replace "\n" "\\n") (str/replace "\t" "\\t")) "\""))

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
          (when (or (#{"tmp" "nil" "void"} (:t v)) (pointer? (:t v)))
            (fail k " cannot hold " (if (= "tmp" (:t v)) "text made with str, which lives for one frame"
                                        (type-name (:t v))))))
        (wrap [:map (vec (for [[k v] values] [k (:t v)]))]
              (str "{ " (str/join ", " (for [[k v] values] (str "." (field-c k) " = " (:c v)))) " }")))
      (let [values (doall (map part form))
            t (when (seq values) (reduce #(when %1 (unify %1 %2)) (map :t values)))]
        (when (empty? form) (fail "a vector cannot be empty: its size is fixed"))
        (when-not t (fail "the items of a vector must have one type, got "
                          (str/join ", " (distinct (map (comp type-name :t) values)))))
        (wrap [:vec t (count values)] (str "{ { " (str/join ", " (map #(convert % t) values)) " } }"))))))

(defn- text-of [form env]
  (let [{:keys [c t]} (ex form env nil)]
    (cond
      (text? t) ["%s" (if (str/starts-with? c "\"") c (str "({ const char* s = " c "; s != NULL ? s : \"\"; })"))]
      (= t "int") ["%d" c]
      (= t "float") ["%g" (str "(double)(" c ")")]
      (= t "bool") ["%s" (str "(" c " ? \"true\" : \"false\")")]
      (= t "nil") ["" nil]
      :else (fail "str cannot show " (type-name t)))))

(defn- printf [parts]
  {:c (str "pdui_arena_printf(cljpd_arena, " (c-string (str/join (map first parts)))
           (str/join (keep #(some->> (second %) (str ", ")) parts)) ")")
   :t "tmp"})

(defn- path
  "The type and C code of a place inside a value, for a key, an index or both."
  [{:keys [c t]} ks env]
  (reduce (fn [{:keys [c t]} k]
            (if (and (vector? t) (= :vec (first t)))
              {:c (str c ".v[cljpd_index(" (coerce k "int" env) ", " (nth t 2) ")]") :t (second t)}
              (let [ft (or (get (fields t) k) (fail (type-name t) " has no " k))]
                {:c (str c "." (field-c k)) :t (if (text-param? ft) "tmp" ft)})))
          {:c c :t t} ks))

(defn- change
  "A copy of a map with changes: [[path value-fn] ...]."
  [value changes env]
  (let [copy (unique "copy")
        {:keys [t] :as value} (if (map? value) value (ex value env nil))
        old (unique "old")]
    {:c (str "({ " (c-type t) " " old " = " (:c value) ", " copy " = " old "; "
             (str/join (for [[ks f] changes]
                         (let [{from :c ft :t} (path {:c old :t t} ks env)
                               {to :c} (path {:c copy :t t} ks env)]
                           (str to " = " (f {:c from :t ft}) "; "))))
             copy "; })")
     :t t}))

(defn- apply-form
  "Calls a function form on a value that is already compiled."
  [f value args env]
  (let [sym (gensym "value")]
    (if (fn-form? f)
      (compile-let (vec (interleave (second f) (cons sym args))) (drop 2 f) (assoc env sym value) nil)
      (ex (if (keyword? f) (list f sym) (list* f sym args)) (assoc env sym value) nil))))

(defn- arithmetic [op forms env]
  (let [values (doall (map #(ex % env nil) forms))]
    (doseq [v values]
      (when-not (number? (:t v)) (fail op " needs numbers, got " (type-name (:t v)))))
    (let [t (if (or (= op '/) (some #(= "float" (:t %)) values)) "float" "int")]
      {:c (str "(" (when (= 1 (count values)) (if (= op '-) "-" (if (= op '/) "1.0f / " "")))
               (str/join (str " " op " ") (map #(convert % t) values)) ")")
       :t t})))

(defn- compare-all [op forms env]
  (let [values (doall (map #(ex % env nil) forms))
        locals (map (fn [_] (unique "x")) values)
        pair (fn [[a x] [b y]]
               (let [t (unify (:t a) (:t b))]
                 (cond
                   (and (= op '=) (text? t)) (str "cljpd_same_text(" x ", " y ")")
                   (or (number? t) (and (= op '=) (or (pointer? t) (#{"bool" "kw"} t))))
                   (str x " " (if (= op '=) "==" op) " " y)
                   :else (fail op " cannot compare " (type-name (:t a)) " and " (type-name (:t b))))))]
    (if (= 2 (count values))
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

(defn- compile-if [[test then else] env want]
  (let [c (condition test env)
        a (ex then env want), b (ex else env want)]
    (if (or (= want "void") (= "void" (:t a)) (= "void" (:t b)))
      {:c (str "({ if (" c ") { (void)(" (:c a) "); } else { (void)(" (:c b) "); } })") :t "void"}
      (let [t (or (unify (:t a) (:t b))
                  (fail "both sides of if must have one type, got "
                        (type-name (:t a)) " and " (type-name (:t b))))]
        {:c (str "(" c " ? " (convert a t) " : " (convert b t) ")") :t t}))))

(defn- atom-of [sym]
  (or (when (symbol? sym) (get-in @*state* [:atoms sym]))
      (fail sym " is not an atom")))

(defn- compile-swap [[target f & args] env]
  (let [a (atom-of target)
        {:keys [t] :as value} (apply-form f a args env)]
    {:c (str "(" (:c a) " = " (convert value (:t a)) ")") :t t}))

(defn- compile-reduce [[f init coll] env]
  (let [acc (unique "acc"), sym (gensym "acc"), item (gensym "item")
        start (ex init env nil)
        env (assoc env sym {:c acc :t (:t start)})
        step (fn [env] (str acc " = " (convert (apply-form f (env sym) [item] env) (:t start)) "; "))]
    {:c (str "({ " (c-type (:t start)) " " acc " = " (:c start) "; "
             (loops [item coll] env step) acc "; })")
     :t (:t start)}))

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
      and {:c (str "(" (str/join " && " (map #(condition % env) args)) ")") :t "bool"}
      or {:c (str "(" (str/join " || " (map #(condition % env) args)) ")") :t "bool"}
      not {:c (str "!" (condition (first args) env)) :t "bool"}
      nil? {:c (str "(" (convert (one) "void*") " == NULL)") :t "bool"}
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
      float {:c (coerce (first args) "float" env) :t "float"}
      str (printf (map #(text-of % env) args))
      format (let [values (doall (map #(ex % env nil) (rest args)))]
               {:c (str "pdui_arena_printf(cljpd_arena, " (c-string (first args))
                        (str/join (map #(str ", " (if (= "float" (:t %)) "(double)" "") (:c %)) values)) ")")
                :t "tmp"})
      println {:c (str "cljpd_log(" (:c (printf (map #(text-of % env) (interpose " " args)))) ")") :t "void"}
      deref (let [{:keys [c t]} (atom-of (first args))] {:c c :t t})
      reset! (let [{:keys [c t]} (atom-of (first args))]
               {:c (str "(" c " = " (coerce (second args) t env) ")") :t t})
      swap! (compile-swap args env)
      assoc (change (first args) (for [[ks v] (pairs (rest args))] [ks #(coerce v (:t %) env)]) env)
      assoc-in (let [[m ks v] args] (change m [[ks #(coerce v (:t %) env)]] env))
      update (let [[m k f & more] args]
               (change m [[[k] #(convert (apply-form f % more env) (:t %))]] env))
      update-in (let [[m ks f & more] args]
                  (change m [[ks #(convert (apply-form f % more env) (:t %))]] env))
      (get nth) (path (one) [(second args)] env)
      get-in (path (one) (second args) env)
      first (path (one) [0] env)
      count (let [{:keys [t]} (one)]
              (when-not (and (vector? t) (= :vec (first t))) (fail "count needs a vector, got " (type-name t)))
              {:c (str (nth t 2)) :t "int"})
      reduce (compile-reduce args env)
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
      (for map map-indexed) (fail op " works among the children of a widget, and in no other place")
      (fn fn*) (fail "a function can only be a callback, such as :on-press")
      (loop recur) (fail op " is not supported: use doseq, reduce or a function")
      nil)))

(def ^:private clojure-macros '#{when when-not if-not cond -> ->> if-let when-let as->})

(defn- plain [sym]
  (if (= "clojure.core" (namespace sym)) (symbol (name sym)) sym))

(defn- compile-call [[head & args :as form] env want]
  (let [op (if (symbol? head) (plain head) head)]
    (cond
      (keyword? op) (path (ex (first args) env nil) [op] env)
      (not (symbol? op)) (fail "cannot call " (pr-str op))
      (env op) (fail op " is a local value, not a function")
      (get-in @*state* [:macros op]) (ex (apply (get-in @*state* [:macros op]) args) env want)
      (get-in @*state* [:functions op]) (call-user op args env)
      (clojure-macros op) (ex (macroexpand-1 (cons (symbol "clojure.core" (name op)) args)) env want)
      :else
      (or (special op args env want)
          (when-let [f (get-in *api* [:functions (str/replace (str op) #"[?!]$" "")])]
            (call-c f args env))
          (fail "there is no function " op)))))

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
      (symbol? form) (or (lookup form env)
                         (get-in @*state* [:constants (plain form)])
                         (when-let [{:keys [c t]} (get-in @*state* [:atoms form])]
                           (if (and want (= want (str t "*")))
                             {:c (str "&" c) :t want}
                             (fail form " is an atom: read it with @" form)))
                         (fail "there is no " form))
      (seq? form) (compile-call form env want)
      (and (map? form) (string? want) (fields want)) {:c (struct-literal form want env) :t want}
      (coll? form) (literal form env false)
      :else (fail "cannot compile " (pr-str form)))))

;; ---------------------------------------------------------------------------
;; Programs
;; ---------------------------------------------------------------------------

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
              {:c global :t t})))
      (let [{:keys [c t]} (ex form {} nil), global (global-name sym)]
        (if const?
          {:c c :t t}
          (do (swap! *state* update :globals conj (str "static " (c-type t) " " global " = " c ";"))
              {:c global :t t}))))))

(defn- define [[op sym & args :as form]]
  (binding [*at* form]
    (case (if (symbol? op) (plain op) op)
      ns (swap! *state* assoc :ns (munge-name sym))
      comment nil
      (def defonce)
      (let [value (last args)]
        (if (and (seq? value) (= 'atom (first value)))
          (let [a (define-global sym (second value) nil false)]
            (when (#{"nil" "tmp"} (:t a)) (fail "an atom needs a first value with a type"))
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
                 [(str (c-type (second t)) " v[" (nth t 2) "]; ")])]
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
          (let [s @*state*
                section #(when (seq %) (str (str/join "\n" %) "\n\n"))]
            (str "// Made by cljpd from " file ". Changes here are lost.\n\n"
                 "#include \"cljpd_internal.h\"\n\n"
                 "#pragma GCC diagnostic ignored \"-Wunused-function\"\n"
                 "#pragma GCC diagnostic ignored \"-Wunused-variable\"\n"
                 "#pragma GCC diagnostic ignored \"-Wunused-value\"\n\n"
                 (section (when (seq (:keywords s))
                            [(str "enum { " (str/join ", " (map #(str "KW_" (munge-name %)) (sort (:keywords s)))) " };")]))
                 (section (map struct-code (:struct-order s)))
                 (section (:globals s))
                 (section (:prototypes s))
                 (section (:code s))
                 "PduiWidget* (*const cljpd_app)(void) = " (:c app) ";\n")))))))
