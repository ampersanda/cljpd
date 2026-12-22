(ns cljpd.interop
  "Calls C functions with Clojure arguments. cljpd.headers says what fills each parameter."
  (:require [cljpd.context :as ctx :refer [*api* *state* fail unique]]
            [cljpd.emit :as emit :refer [convert once place]]
            [cljpd.headers :as headers]
            [cljpd.expr :as expr :refer [coerce ex]]
            [cljpd.types :as t :refer [c-type]]
            [clojure.string :as str]))

(def widget "PduiWidget*")

;; ---------------------------------------------------------------------------
;; Functions that C calls
;; ---------------------------------------------------------------------------

(defn- forget
  "The locals of `env` in a later frame. Only functions without locals are left."
  [env]
  (into {} (for [[sym {:keys [t] :as local}] env]
             [sym (if (t/plain-fn? t)
                    local
                    {:gone (str "the Playdate calls this function in a later frame, when the local " sym
                                " is gone: use an atom")})])))

(defn- callback
  "A function as a C callback. The locals that it uses are copied into the arena, and
  reach it through userdata: {:c name :captured code}."
  [form type env]
  (let [{:keys [ret params later]} (get-in *api* [:callbacks type])
        params (map #(assoc % :c (unique (:name %))) params)
        named (fn [role] (:c (first (filter #(= role (:role %)) params))))
        c (unique "callback")
        self (ex form (if later (forget env) env) nil)
        _ (when-not (t/fn-type? (:t self)) (fail "needs a function, got " (t/type-name (:t self))))
        plain? (t/plain-fn? (:t self))
        _ (when (and later (not plain?))
            (fail "the Playdate calls this function in a later frame, when the values the function holds are gone: use an atom"))
        result (expr/call-from-c (if plain? self (place "(*env)" (:t self)))
                                 (for [{:keys [c type role]} params :when (not (headers/not-arguments role))]
                                   {:c c :t type})
                                 ret)
        head (str "static " (c-type ret) " " c "(" (str/join ", " (map #(str (:raw %) " " (:c %)) params)) ")")]
    (ctx/write! :prototypes (str head ";"))
    (ctx/write! :functions
                (str head " { "
                     (when-let [arena (named :arena)] (str "cljpd_arena = " arena "; "))
                     (when-not plain?
                       (str "const " (c-type (:t self)) "* env = " (named :userdata) "; if (env == NULL) return"
                            (when-not (= ret "void") (str " (" (c-type ret) "){ 0 }")) "; "))
                     (when-not (= ret "void") "return ") (convert result ret) "; }"))
    {:c c
     :captured (when-not plain?
                 (:c (once self "f" (fn [{:keys [c]}] {:c (str "cljpd_capture(&" c ", sizeof(" c "))") :t "void*"}))))}))

;; ---------------------------------------------------------------------------
;; Arguments
;; ---------------------------------------------------------------------------

(defn- argument
  "A form with its value where no type is asked for. The code of a widget is kept,
  so that a tree is compiled once and not once for each level above it."
  [form env]
  {:form form
   :seen (delay (let [before @*state*, value (ex form env nil)]
                  (when-not (= widget (:t value)) (reset! *state* before))
                  value))})

(defn- fits?
  "Whether an argument is for this parameter, or for a later one."
  [{:keys [role type]} {:keys [form seen]} env]
  (cond
    (or (keyword? form) (and (coll? form) (not (seq? form))) (and (symbol? form) (not (env form)))) true
    (= role :struct) (= type (:t @seen))
    (= widget (:t @seen)) (= type widget)
    :else true))

(defn- value [{:keys [form seen]} want env]
  (if (and (realized? seen) (= widget (:t @seen)))
    @seen
    (ex form env want)))

(defn- children
  "Widgets, and vectors of widgets, as an array and its size. nil is left out."
  [args env]
  (let [values (mapv #(value % widget env) args)]
    (if (empty? values)
      {:out ["NULL" 0]}
      (let [kids (unique "children"), n (unique "count")
            add #(str "cljpd_add(" kids ", &" n ", " (convert % widget) "); ")]
        {:before (str "PduiWidget* " kids "[" (reduce + (map #(if (t/items? (:t %)) (t/capacity (:t %)) 1) values)) "]; int " n " = 0; "
                      (str/join (for [v values]
                                  (if (t/items? (:t v))
                                    (str (:c (once v "items" (fn [xs] {:c (emit/each xs (fn [x _] (add x))) :t "void"}))) "; ")
                                    (add v)))))
         :out [kids n]}))))

(defn- items
  "A vector as a C array and its size. The array is in the arena, as C may keep it until
  the end of the frame."
  [form {:keys [c-item item per-count]} env]
  (let [{:keys [c t]} (ex form env nil)
        xs (place (unique "items") t), array (unique "array")]
    (cond
      (= t "nil") {:out ["NULL" 0]}
      (not (t/items? t)) (fail "needs a vector, got " (t/type-name t))
      :else
      {:before (str (emit/declare-c t (:c xs) c)
                    c-item "* " array " = pdui_arena_alloc(cljpd_arena, sizeof(" c-item ") * (size_t)" (emit/size xs) "); if (" array " != NULL) "
                    (emit/each xs (fn [x i] (str array "[" i "] = (" c-item ")" (convert x item) "; "))))
       :out [array (str "(" array " != NULL ? " (emit/size xs) " / " per-count " : 0)")]})))

(defn- fill
  "The C arguments for a parameter that takes `arg`: {:out [code ...] :before statements :captured code}."
  [{:keys [role type] :as param} arg env]
  (case role
    :items (items (:form arg) param env)
    :text-and-length (let [text (unique "text")]
                       {:before (emit/declare-c "tmp" text (coerce (:form arg) "tmp" env))
                        :out [text (str "cljpd_length(" text ")")]})
    :callback (if (nil? (:form arg))
                {:out ["NULL"]}
                (let [{:keys [c captured]} (callback (:form arg) type env)] {:out [c] :captured captured}))
    (let [given {:c (convert (value arg type env) type) :t type}]
      (if (emit/constant? given)
        {:out [(:c given)]}
        (let [local (unique "arg")] {:before (emit/declare-c type local (:c given)) :out [local]})))))

(defn- take-argument
  "[argument the-rest] for a parameter. The argument is nil where it is left out."
  [{:keys [key type role] :as param} options args env]
  (let [style (when (= role :struct) (select-keys options (keys (t/fields type))))]
    (cond
      (contains? options key) [(argument (options key) env) args]
      (seq style) [(argument style env) args]
      (and (seq args) (fits? param (first args) env)) [(first args) (rest args)]
      :else [nil args])))

(defn- check-options [options params]
  (let [settable (concat (map :key (remove #(or (headers/not-arguments (:role %)) (#{:children :answer} (:role %))) params))
                         (mapcat #(when (= :struct (:role %)) (keys (t/fields (:type %)))) params))]
    (doseq [k (keys options) :when (not (some #{k} settable))]
      (fail k " is not an option; there are " (str/join " " (sort (disj (set settable) :child)))))))

(defn- call
  "Calls a C function. A map in front gives arguments by name, and the fields of
  a style struct. The other arguments follow in order; a widget goes to the next
  parameter that takes one. Pointers for answers go into the place `answer`."
  [{:keys [c ret params]} args env answer]
  (let [options (when (and (map? (first args)) (every? keyword? (keys (first args))) (not= :struct (:role (first params))))
                  (first args))
        args (map #(argument % env) (if options (rest args) args))
        _ (check-options options params)
        options (expr/with-flags (or options {}) (set (map :key params)))]
    (loop [[{:keys [role key default] :as param} & more] params, args args, out [], before "", captured nil]
      (case role
        nil (let [call (str c "(" (str/join ", " out) ")")]
              (when (seq args) (fail "too many arguments: " (str/join " " (map (comp pr-str :form) args))))
              {:c (if (= "" before) call (emit/block before call)) :t ret})
        :arena (recur more args (conj out "cljpd_arena") before captured)
        :playdate (recur more args (conj out "cljpd_pd") before captured)
        :answer (recur more args (conj out (str "&" (:c (emit/field answer key)))) before captured)
        :userdata (recur more args (conj out (or captured "NULL")) before nil)
        :children (let [kids (children args env)]
                    (recur more nil (into out (:out kids)) (str before (:before kids)) captured))
        (let [[arg args] (take-argument param options args env)
              filled (if arg (fill param arg env) {:out [(or default (fail "needs " key))]})]
          (when (and captured (:captured filled)) (fail "only one function of this widget can use locals"))
          (recur more args (into out (:out filled)) (str before (:before filled)) (or (:captured filled) captured)))))))

(defn- call-c
  "A function that answers through pointers gives a map, such as {:x :y}."
  [{:keys [params] :as f} args env]
  (if-let [answers (seq (filter #(= :answer (:role %)) params))]
    (emit/build (t/map-type (for [{:keys [key type]} answers] [key (str/replace type "*" "")]))
                (fn [answer] (str (:c (call f args env answer)) "; ")))
    (call f args env nil)))

(defn c-functions
  "The names of C functions. As in Clojure, a name may end in ? or !."
  [api]
  (into {} (for [[name f] (:functions api), mark ["" "?" "!"]]
             [(symbol (str name mark)) {:call (fn [args env _] (call-c f args env))}])))
