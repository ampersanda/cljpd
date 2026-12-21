(ns cljpd.context
  "What one compilation knows: the C functions, and what it has written so far."
  (:require [clojure.string :as str]))

(def ^:dynamic *api* "What cljpd.headers/read-api found.")
(def ^:dynamic *state* "An atom, made by `start`.")
(def ^:dynamic *at* "The form being compiled, for error messages." nil)

(defn start
  "`names` are the things that a program can use before it defines anything."
  [file names]
  (atom {:file file, :ns "app", :aliases {}, :counter 0
         :built-in names, :names {}        ; symbol -> see cljpd.expr
         :closures {}                      ; id -> {:id :name :form :arities :env}. The id is a
                                           ; symbol for a defn, and a C name for a fn.
         :instances {}                     ; [id arity-index types ret] -> {:c :ret}
         :c-names #{}, :keywords #{}
         :structs {}, :struct-order []     ; type -> C name
         :globals [], :prototypes [], :functions [], :init []}))

(defn fail [& message]
  (throw (ex-info (apply str message) (merge {:cljpd true} (meta *at*)))))

(defn op
  "What is being called, to start an error message."
  []
  (if (seq? *at*) (str (first *at*) " ") ""))

(defn explain-errors
  "Runs `f`, which compiles `form`. A form that Clojure's own functions fail on, such as
  (let x 1), is a mistake in the program too."
  [form f]
  (try (f)
       (catch Exception e
         (cond
           (:cljpd (ex-data e)) (throw e)
           (str/starts-with? (str (ex-message e)) "Wrong number of args")
           (fail (name (first form)) " does not take " (count (rest form)) " arguments")
           :else (fail "cannot compile " (pr-str form) ": " (ex-message e))))))

(defn write! [section line]
  (swap! *state* update section conj line))

(defn trial
  "Runs `f` for what it returns, without keeping the C code that it wrote."
  [f]
  (let [before @*state*]
    (try (f) (finally (reset! *state* before)))))

(def ^:private taken-in-c
  "Keywords and macros of C that a name in a program can be."
  #{"auto" "bool" "break" "case" "char" "const" "continue" "default" "do" "double" "else" "enum" "extern" "false"
    "float" "for" "goto" "if" "inline" "int" "linux" "long" "register" "restrict" "return" "short" "signed" "sizeof"
    "static" "struct" "switch" "true" "typedef" "typeof" "union" "unix" "unsigned" "void" "volatile" "while" "asm"})

(defn c-name
  "Different names stay different in C."
  [named]
  (let [c (-> (if (and (ident? named) (namespace named)) (str (namespace named) "/" (name named)) (name named))
              (str/replace #"[^a-zA-Z0-9-]" #(format "_%x" (int (first %))))
              (str/replace "-" "_"))]
    (if (or (taken-in-c c) (re-find #"^\d" c)) (str "_" c) c)))

(defn unique [prefix]
  (str (c-name prefix) "_" (:counter (swap! *state* update :counter inc))))

(defn global-name
  "The C name of something that a program defines."
  [sym]
  (let [plain (str (:ns @*state*) "__" (c-name sym))
        c (if (contains? (:c-names @*state*) plain) (unique plain) plain)]
    (write! :c-names c)
    c))

;; Keywords are the numbers of an enum. KW_NAMES has their names, in the same order.

(defn- keyword-constant [k] (str "KW_" (c-name k)))

(defn keyword-c [k]
  (write! :keywords k)
  (keyword-constant k))

(defn keyword-text [c] (str "KW_NAMES[" c "]"))

(def all-keywords "The names and their number, as C arguments." "KW_NAMES, KW_COUNT")

(defn c-string [s]
  (str "\"" (str/escape s {\\ "\\\\" \" "\\\"" \newline "\\n" \tab "\\t" \return "\\r"}) "\""))

(defn keyword-table []
  (let [ks (sort (:keywords @*state*))]
    [(str "enum { " (str/join (map #(str (keyword-constant %) ", ") ks)) "KW_COUNT };")
     (str "static const char* const KW_NAMES[] = { " (str/join (map #(str (c-string (name %)) ", ") ks)) "NULL };")]))
