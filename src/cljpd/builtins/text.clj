(ns cljpd.builtins.text
  "str, format and clojure.string. The text that they make lives for one frame."
  (:require [cljpd.context :as ctx :refer [fail]]
            [cljpd.emit :as emit :refer [convert]]
            [cljpd.expr :refer [ex expansion function special]]
            [cljpd.types :as t]
            [clojure.string :as str]))

(defn- printf [format codes]
  {:c (str "pdui_arena_printf(" (str/join ", " (list* "cljpd_arena" (ctx/c-string format) codes)) ")") :t "tmp"})

(defn- part
  "How printf shows a value: [format code], or [\"\"] for nil."
  [{:keys [c t]}]
  (case t
    ("str" "tmp") ["%s" (str "cljpd_shown(" c ")")]
    "int" ["%d" c]
    "float" ["%g" (str "(double)(" c ")")]
    "bool" ["%s" (str "(" c " ? \"true\" : \"false\")")]
    "kw" [":%s" (ctx/keyword-text c)]
    "nil" (if (= c "NULL") [""] ["%s" (str "((void)(" c "), \"\")")])
    (fail (ctx/op) "cannot show " (t/type-name t))))

(defn- show [values]
  (let [parts (map part values)]
    (printf (str/join (map first parts)) (keep second parts))))

(defn- compile-format [env _ format & args]
  (when-not (string? format) (fail "format needs its first text written out"))
  (let [wanted (remove #{"%"} (map second (re-seq #"%[-+ 0#]*\d*(?:\.\d+)?(.?)" format)))]
    (when (not= (count wanted) (count args))
      (fail "this format has " (count wanted) " values to fill in, got " (count args)))
    (emit/in-order
     (mapv #(ex % env nil) args)
     (fn [values]
       (printf format
               (doall (for [[letter value] (map vector wanted values)]
                        (case letter
                          "s" (:c (if (t/text? (:t value)) {:c (second (part value))} (show [value])))
                          ("d" "x" "X" "c") (convert value "int")
                          ("f" "e" "g") (str "(double)(" (convert value "float") ")")
                          (fail "format has no %" letter)))))))))

(defn- join
  ([coll] (join {:c "\"\"" :t "str"} coll))
  ([separator coll]
   (emit/all-once [separator coll]
                  (fn [[separator coll]]
                    (emit/need-items coll)
                    (let [out (emit/place (ctx/unique "joined") "tmp")]
                      {:c (emit/block (emit/declare-c "tmp" (:c out) "\"\"")
                                      (emit/each coll (fn [x i]
                                                        (let [between {:c (str "(" i " > 0 ? " (convert separator "tmp") " : \"\")") :t "tmp"}]
                                                          (str (:c out) " = " (:c (show [out between x])) "; "))))
                                      (:c out))
                       :t "tmp"})))))

(defn- subs-of
  ([text from] `(let [text# ~text] (clojure.core/text-part text# ~from (count text#))))
  ([text from to] `(clojure.core/text-part ~text ~from ~to)))

(defn- runtime-function [sym]
  (expansion (fn [& args] (cons (symbol "clojure.core" (name sym)) args))))

(def forms
  {'str (function (fn [& values] (show values)))
   'println (function (fn [& values]
                        {:c (str "cljpd_log(" (:c (show (interpose {:c "\" \"" :t "str"} values))) ")") :t "void"}))
   'format (special compile-format)
   'name (function (fn [k] {:c (ctx/keyword-text (convert k "kw")) :t "str"}))
   'subs (expansion subs-of)
   'clojure.string/join (function join)
   'clojure.string/upper-case (runtime-function 'text-upper)
   'clojure.string/lower-case (runtime-function 'text-lower)
   'clojure.string/trim (runtime-function 'text-trim)
   'clojure.string/blank? (runtime-function 'text-blank)
   'clojure.string/includes? (runtime-function 'text-includes)
   'clojure.string/starts-with? (runtime-function 'text-starts)
   'clojure.string/ends-with? (runtime-function 'text-ends)})
