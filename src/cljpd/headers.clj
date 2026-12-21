(ns cljpd.headers
  "Reads the C functions, structs and enums that programs can use, so that a
  new widget in pdui.h needs no work here."
  (:require [clojure.string :as str]))

(def number-types
  #{"int" "unsigned int" "unsigned" "size_t" "uint8_t" "uint16_t" "uint32_t" "int16_t" "int32_t" "MIDINote"})

(defn normalize [type]
  (let [t (-> type (str/replace #"\s+" " ") (str/replace " *" "*") str/trim)]
    (cond
      (number-types t) "int"
      (str/starts-with? t "const char") t
      :else (str/replace t #"^const " ""))))

(defn- words
  "kDrawModeXOR and PDUI_AXIS_VERTICAL as [draw mode xor] and [pdui axis vertical]."
  [constant]
  (->> (if (str/starts-with? constant "k")
         (re-seq #"[A-Z]+(?![a-z])|[A-Z][a-z]+|\d+" constant)
         (str/split constant #"_"))
       (map str/lower-case)))

(defn- by-keyword
  "{:black \"kColorBlack\"}: the constants without the words they all start with."
  [constants]
  (let [names (map words constants)
        shared (->> (apply map = names) (take-while true?) count
                    (min (dec (apply min (map count names)))))]
    (zipmap (map #(keyword (str/join "-" (drop shared %))) names) constants)))

(defn- params [text]
  (if (#{"void" ""} (str/trim text))
    []
    (for [param (str/split text #",")
          :let [[_ type name] (or (re-matches #"(?s)\s*(.*[\s*])(\w+)\s*" param) [nil param "_"])]]
      {:type (normalize type) :raw (str/trim type) :name name})))

(defn- functions [text pattern]
  (into {} (for [[_ ret name args] (re-seq pattern text)
                 :when (not (re-find #"\.\.\.|\(" args))]
             [name {:c name :ret (normalize ret) :params (vec (params args))}])))

(defn- strip-comments [text]
  (-> text (str/replace #"(?s)/\*.*?\*/" "") (str/replace #"//.*" "")))

(defn- typedefs [text]
  {:structs
   (into {} (for [[_ body name] (re-seq #"(?s)typedef struct\s*\{([^}]*)\} (\w+);" text)]
              [name (vec (for [[_ type names] (re-seq #"([\w ]+?\**)\s*(\w+(?:,\s*\w+)*);" body)
                               field (str/split names #",\s*")]
                           [(keyword (str/replace field "_" "-")) (normalize type)]))]))
   :enums
   (into {} (for [[_ body name] (re-seq #"(?s)typedef enum\s*\{([^}]*)\}\s*(\w+);" text)
                  :let [constants (vec (re-seq #"\w+(?=\s*(?:=[^,]*)?(?:,|\s*$))" body))
                        constants (filter #(re-find #"^(k[A-Z]|[A-Z]+_)" %) constants)]
                  :when (seq constants)]
              [name (by-keyword constants)]))
   :callbacks
   (into {} (for [[_ ret name args] (re-seq #"(?s)typedef ([\w ]+\*?) ?\(\*(\w+)\)\((.*?)\);" text)]
              [name {:ret (normalize ret) :params (vec (params args))}]))})

(defn- sdk-callbacks
  "typedef void Name(...), which the SDK takes as Name*."
  [text]
  {:callbacks
   (into {} (for [[_ ret name args] (re-seq #"typedef ([\w ]+?\**)\s*(\w+)\(([^()]*)\);" text)]
              [(str name "*") {:ret (normalize ret) :params (vec (params args))}]))})

(def ^:private sdk-parts
  {"system" ["pd_api_sys.h" "playdate_sys"]
   "graphics" ["pd_api_gfx.h" "playdate_graphics"]
   "sprite" ["pd_api_sprite.h" "playdate_sprite"]
   "file" ["pd_api_file.h" "playdate_file"]
   "display" ["pd_api_display.h" "playdate_display"]
   "sound" ["pd_api_sound.h" "playdate_sound"]})

(defn- sdk-functions [sdk]
  (into {} (for [[part [file struct]] sdk-parts
                 :let [text (strip-comments (slurp (str sdk "/C_API/pd_api/" file)))
                       body (second (re-find (re-pattern (str "(?s)struct " struct "\\s*\\{(.*?)\\n\\};")) text))]
                 [name f] (functions body #"(?s)([\w ]+?\**)\s*\(\*(\w+)\)\((.*?)\);")]
             [(str "pd." part "/" name) (assoc f :c (str "cljpd_pd->" part "->" name))])))

(defn read-api
  "Everything callable: {:functions {name {:c :ret :params}} :structs :enums :callbacks}"
  [{:keys [pdui runtime sdk]}]
  (let [own (strip-comments (str (slurp (str pdui "/pdui.h")) (slurp (str runtime "/cljpd.h"))))
        parts (for [part ["gfx" "sys" "sprite" "file"]]
                (strip-comments (slurp (str sdk "/C_API/pd_api/pd_api_" part ".h"))))
        types (apply merge-with merge (concat (map sdk-callbacks parts) (map typedefs parts) [(typedefs own)]))
        alignments (map second (re-seq #"#define (PDUI_ALIGNMENT_\w+)" own))]
    (-> types
        (assoc :functions
               (merge (functions own #"(?m)^(?:static inline )?((?!typedef|return|#)[\w ]+?\**) ?(?:pdui|cljpd)_(\w+)\(([^;{]*?)\)(?=;|\s*\{)")
                      (sdk-functions sdk)))
        (update :functions
                (fn [fs]
                  (into {} (for [[name f] fs]
                             (if (str/includes? name "/")
                               [name f]
                               [(str/replace name "_" "-")
                                (assoc f :c (str (if (re-find (re-pattern (str "cljpd_" name "\\(")) own)
                                                   "cljpd_" "pdui_")
                                                 name))])))))
        (assoc-in [:enums "PduiAlignment"] (by-keyword alignments))
        (assoc-in [:enums "LCDColor"] (get-in types [:enums "LCDSolidColor"])))))
