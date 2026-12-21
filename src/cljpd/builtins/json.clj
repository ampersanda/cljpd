(ns cljpd.builtins.json
  "to-json and from-json, for save files and servers."
  (:require [cljpd.context :as ctx :refer [fail unique]]
            [cljpd.emit :as emit :refer [once]]
            [cljpd.expr :refer [function]]
            [cljpd.types :as t]
            [clojure.string :as str]))

(defn- key-c [k] (ctx/c-string (name k)))

(defn- write
  "Statements that write a place."
  [{:keys [c t] :as value}]
  (let [raw (fn [json] (str "cljpd_json_raw(" (ctx/c-string json) "); "))
        call (fn [f c] (str "cljpd_json_" f "(" c "); "))]
    (cond
      (t/items? t) (str (raw "[") (emit/each value (fn [x i] (str "if (" i " > 0) " (raw ",") (write x)))) (raw "]"))
      (t/fn-type? t) (fail "a function has no JSON")
      (t/fields t) (str (raw "{")
                        (str/join (raw ",") (for [k (keys (t/fields t))] (str (raw (str (key-c k) ":")) (write (emit/field value k)))))
                        (raw "}"))
      (t/text? t) (call "text" c)
      :else (case t
              "kw" (call "text" (ctx/keyword-text c))
              "int" (call "int" c)
              "float" (call "float" c)
              "bool" (call "raw" (str c " ? \"true\" : \"false\""))
              "nil" (raw "null")
              (fail (t/type-name t) " has no JSON")))))

(defn- to-json [value]
  (once value "value" (fn [value] {:c (str "cljpd_json_start(); " (write value) "cljpd_json_end()") :t "tmp"})))

(defn- read-json
  "The C code of a value like the place `other`, from C that points to JSON. What is not in
  the JSON, or has another type there, comes from `other`."
  [json {:keys [c t] :as other}]
  (let [call (fn [f & args] (str "cljpd_json_to_" f "(" (str/join ", " (concat [json] args [c])) ")"))]
    (cond
      (t/items? t)
      (let [out (emit/place (unique "out") t), item (unique "item"), i (unique "i"), before (unique "before"), none (unique "none")]
        (emit/block
         (emit/declare-c t (:c out) c)
         (when (t/list-type? t) (str "if (cljpd_json_is_array(" json ")) " (emit/size out) " = 0; "))
         "const char* " item " = cljpd_json_first(" json "); "
         "for (int " i " = 0; " item " != NULL && " i " < " (t/capacity t) "; " i "++) { "
         ;; An item that is new has nothing from before.
         "static const " (t/c-type (t/item t)) " " none "; const " (t/c-type (t/item t)) "* " before " = "
         i " < " (emit/size other) " ? &" (:c (emit/item-at other i)) " : &" none "; "
         (:c (emit/item-at out i)) " = " (read-json item (emit/place (str "(*" before ")") (t/item t))) "; "
         (when (t/list-type? t) (str (emit/size out) "++; "))
         item " = cljpd_json_next(" item "); } "
         (:c out)))

      (t/fn-type? t) (fail "a function has no JSON")
      (t/fields t) (emit/struct-c t (for [k (keys (t/fields t)) :let [value (unique "json")]]
                                      [k (emit/block "const char* " value " = cljpd_json_field(" json ", " (key-c k) "); "
                                                     (read-json value (emit/field other k)))]))
      :else (case t
              "int" (call "int")
              "float" (call "float")
              "bool" (call "bool")
              "kw" (call "keyword" ctx/all-keywords)
              "tmp" (call "text")
              ;; ponytail: this text is never freed. Fine for a save that is read at the start.
              "str" (str "cljpd_keep_new(" (call "text") ", " c ")")
              (fail (t/type-name t) " has no JSON")))))

(defn- from-json [text other]
  (emit/all-once [text other]
                 (fn [[text other]]
                   (let [json (unique "json")]
                     {:c (str "const char* " json " = cljpd_json_value(" (emit/convert text "tmp") "); " (read-json json other))
                      :t (:t other)}))))

(def forms {'to-json (function to-json), 'from-json (function from-json)})
