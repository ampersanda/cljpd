(ns cljpd.compiler
  "Turns a program into C. cljpd.expr compiles its forms."
  (:require [cljpd.builtins.control :as control]
            [cljpd.builtins.json :as json]
            [cljpd.builtins.maps :as maps]
            [cljpd.builtins.numbers :as numbers]
            [cljpd.builtins.text :as text]
            [cljpd.builtins.vectors :as vectors]
            [cljpd.context :as ctx :refer [*api* *at* *state* fail]]
            [cljpd.emit :as emit]
            [cljpd.expr :as expr :refer [ex]]
            [cljpd.interop :as interop]
            [cljpd.types :as t]
            [clojure.string :as str]
            [edamame.core :as edamame]))

(defn- define-value!
  "A C global that gets its value when the game starts, in the order of the program."
  [sym form]
  (let [atom? (= 'atom (expr/built-in-op form {}))
        {:keys [c t] :as value} (let [hint (t/hint-type (:tag (meta sym)))
                                      {:keys [t] :as value} (ex (if atom? (second form) form) {} hint)]
                                  (cond
                                    hint {:c (emit/convert value hint) :t hint}
                                    (= "tmp" t) {:c (str "cljpd_keep(" (:c value) ")") :t "str"}
                                    :else value))
        global (ctx/global-name sym)]
    (when (#{"nil" "void"} t)
      (fail sym " needs a first value with a type, or a type: (def ^LCDSprite player (atom nil))"))
    (when (t/one-frame? t)
      (fail sym " cannot hold " (t/type-name t) " that lives for one frame"))
    (ctx/write! :globals (str "static " (t/c-type t) " " global ";"))
    (ctx/write! :init (str global " = " (:c value) ";"))
    (expr/define! sym {(if atom? :atom :value) (emit/place global t)})))

(defn- require! [libs]
  (doseq [lib libs, :let [[lib & {:keys [as]}] (if (symbol? lib) [lib] lib)]]
    (when (not= 'clojure.string lib)
      (fail "cannot require " lib ": a program is one file and may only require clojure.string"))
    (when as (swap! *state* assoc-in [:aliases (str as)] (str lib)))))

(defn- without-doc [args]
  (if (and (string? (first args)) (next args)) (rest args) args))

(defn- define!
  "Defines a function or macro. A value waits, as it may call any function of the
  program: gives what will define it."
  [[op sym & args :as form]]
  (binding [*at* form]
    (when (and ('#{def defonce defn defn- defmacro ns} op) (not (symbol? sym))) (fail op " needs a name"))
    (case (if (symbol? op) (expr/plain op) op)
      ns (do (swap! *state* assoc :ns (ctx/c-name sym))
             (doseq [[kind & libs] (filter seq? args) :when (= kind :require)] (require! libs)))
      (comment declare) nil
      (defn defn-) (expr/define-fn! sym (without-doc args) form)
      defmacro (expr/define! sym {:expand (eval (cons `fn (without-doc args)))})
      (def defonce) (fn [] (binding [*at* form] (define-value! sym (last args))))
      (fail "a program is made of ns, def, defn and defmacro"))))

(defn- compile-functions!
  "Compiles `app`, all that it calls, and the other functions whose types are known.
  Gives the C code that calls app."
  [file]
  (let [functions (filter (comp symbol? key) (:closures @*state*))
        _ (when-not (some #{'app} (keys functions)) (fail "the program needs (defn app [] ...), which returns a widget"))
        called (fn [sym] (some #(= sym (first %)) (keys (:instances @*state*))))
        {:keys [c t]} (ex '(app) {} nil)]
    (when-not (= interop/widget t)
      (binding [*at* (get-in @*state* [:closures 'app :form])]
        (fail "app must return a widget, got " (t/type-name t))))
    (doseq [[sym {:keys [arities]}] functions, {:keys [params]} arities
            :when (and (empty? params) (not (called sym)))]
      (ex (list sym) {} nil))
    (doseq [sym (remove called (keys functions))]
      (binding [*out* *err*]
        (println (str file ": nothing calls " sym ", so " sym " was not checked"))))
    c))

(defn- c-file [file app]
  (let [{:keys [struct-order globals prototypes functions init]} @*state*]
    (str/join "\n"
              (concat [(str "// Made by cljpd from " file ". Changes here are lost.\n")
                       "#include \"cljpd_internal.h\"\n"]
                      (for [warning ["unused-function" "unused-variable" "unused-parameter" "unused-value" "unused-but-set-variable" "unused-const-variable"
                                     "format-zero-length"]]
                        (str "#pragma GCC diagnostic ignored \"-W" warning "\""))
                      (ctx/keyword-table) struct-order globals prototypes functions
                      ["void cljpd_start(void) {"] init ["}"
                      (str "PduiWidget* cljpd_app(void) { return " app "; }\n")]))))

(defn- read-program [source]
  (try
    (edamame/parse-string-all source {:all true
                                      :syntax-quote {:resolve-symbol identity}
                                      :auto-resolve name})
    (catch Exception e
      (throw (ex-info (ex-message e) (assoc (ex-data e) :cljpd true))))))

(defn compile-program
  "The C code of a program. Throws ex-info with :row, :col and :cljpd true."
  [source file api]
  (binding [*api* api
            *state* (ctx/start file (merge (interop/c-functions api)
                                           control/forms numbers/forms text/forms vectors/forms maps/forms json/forms))]
    (try
      (run! #(%) (filterv fn? (mapv (fn [form] (ctx/explain-errors form #(define! form))) (read-program source))))
      (c-file file (compile-functions! file))
      (catch StackOverflowError _
        (fail "a function or macro calls itself without end, each time with another type")))))
