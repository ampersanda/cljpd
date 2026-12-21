(ns cljpd.types
  "The types of compiled code. A type is the name of a C type, or
    \"str\"  text that lives forever       \"tmp\"  text that lives for one frame
    \"kw\"   a keyword                     \"nil\", \"void\"
    [:map [[key type] ...]]              [:vec item size]
    [:list item max]                     a vector that grows, from ^{:max 20} [...]
    [:fn id [[local type] ...]]          a function, with the locals that it uses
  The ones in brackets are C structs, so they are copied like any other value."
  (:require [cljpd.context :as ctx :refer [*api* *state* fail]]
            [clojure.string :as str]))

(defn map-type "Equal keys and types make equal types, in any order." [fields]
  [:map (vec (sort-by (comp str first) fields))])
(defn vec-type [item size] [:vec item size])
(defn list-type [item max] [:list item max])
(defn fn-type [id captures] [:fn id (vec captures)])

(defn- kind [t] (when (vector? t) (first t)))
(defn map-type? [t] (= :map (kind t)))
(defn vec-type? [t] (= :vec (kind t)))
(defn list-type? [t] (= :list (kind t)))
(defn items? [t] (contains? #{:vec :list} (kind t)))
(defn fn-type? [t] (= :fn (kind t)))
(defn pointer? [t] (and (string? t) (str/ends-with? t "*")))
(defn text? [t] (contains? #{"str" "tmp"} t))
(defn number? [t] (contains? #{"int" "float"} t))
(defn nullable? [t] (or (pointer? t) (text? t) (= "nil" t)))

(defn item [t] (second t))
(defn capacity [t] (nth t 2))
(defn with-item [t item] (assoc t 1 item))
(defn growing [t] (list-type (item t) (capacity t)))
(defn fn-id [t] (second t))
(defn plain-fn? "A function that uses no locals, so its value has nothing in it." [t]
  (and (fn-type? t) (empty? (nth t 2))))

(defn fields
  "{key type} of a map, of a C struct, or of the locals in a function. nil for other types."
  [t]
  (case (kind t)
    :map (into {} (second t))
    :fn (into {} (nth t 2))
    nil (some->> (get-in *api* [:structs t]) (into {}))
    nil))

(defn sdk-pointer?
  "Sprites, bitmaps, files and so on live until the program frees them. Widgets live for one frame."
  [t] (contains? (:pointers *api*) t))

(defn one-frame?
  "Whether a value holds something that is gone after this frame."
  [t]
  (if (vector? t)
    (boolean (some one-frame? (if (items? t) [(item t)] (vals (fields t)))))
    (or (= "tmp" t) (and (pointer? t) (not (sdk-pointer? t))))))

(defn type-name [t]
  (case (kind t)
    :map (str "a map of " (str/join " " (keys (fields t))))
    :vec (str "a vector of " (capacity t))
    :list (str "a vector of up to " (capacity t))
    :fn "a function"
    (get {"str" "text" "tmp" "text" "kw" "a keyword" "PduiWidget*" "a widget" "void" "nothing"
          "int" "a whole number" "float" "a float" "bool" "true or false"} t t)))

(defn unify
  "The type that holds values of both types, or nil."
  [a b]
  (cond
    (= a b) a
    (and (number? a) (number? b)) "float"
    (and (text? a) (text? b)) "tmp"
    (and (= a "nil") (nullable? b)) b
    (and (= b "nil") (nullable? a)) a
    (and (map-type? a) (map-type? b) (= (set (keys (fields a))) (set (keys (fields b)))))
    (let [both (merge-with unify (fields a) (fields b))]
      (when (every? some? (vals both)) (map-type both)))
    (and (items? a) (items? b))
    (when-let [both (unify (item a) (item b))]
      (if (and (= (capacity a) (capacity b)) (every? vec-type? [a b]))
        (vec-type both (capacity a))
        (list-type both (max (capacity a) (capacity b)))))
    :else nil))

(defn unify-all [types]
  (when (seq types) (reduce #(when %1 (unify %1 %2)) types)))

(defn hint-type
  "The type that a hint such as ^float or ^LCDSprite names."
  [tag]
  (when tag
    (let [t (str tag)
          t (get {"String" "tmp" "Widget" "PduiWidget" "long" "int" "double" "float" "boolean" "bool"} t t)
          pointer (str t "*")]
      (cond
        (or (sdk-pointer? pointer) (= t "PduiWidget")) pointer
        (or (#{"int" "float" "bool" "tmp" "void"} t) (some #(get-in *api* [% t]) [:structs :enums])) t
        :else (fail "there is no type " tag)))))

;; ---------------------------------------------------------------------------
;; Types in C
;; ---------------------------------------------------------------------------

(declare c-type)

(defn- struct-name
  "Equal types share one struct. The structs inside it are written before it."
  [t]
  (or (get-in @*state* [:structs t])
      (let [members (if (items? t)
                      (str (when (list-type? t) "int count; ") (c-type (item t)) " v[" (capacity t) "]; ")
                      (str/join (for [[k ft] (fields t)] (str (c-type ft) " " (ctx/c-name k) "; "))))
            c (str "struct " (ctx/unique (kind t)))]
        (swap! *state* assoc-in [:structs t] c)
        (ctx/write! :struct-order (str c " { " members "};"))
        c)))

(defn c-type [t]
  (cond
    (vector? t) (struct-name t)
    (text? t) "const char*"
    (= t "kw") "int"
    (= t "nil") "void*"
    :else t))
