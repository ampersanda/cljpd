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
   (into {} (for [[body name] (concat (map rest (re-seq #"(?s)typedef enum\s*\{([^}]*)\}\s*(\w+);" text))
                                      (for [[_ name body] (re-seq #"(?s)(enum \w+)\s*\{([^}]*)\};" text)] [body name]))
                  :let [constants (vec (re-seq #"\w+(?=\s*(?:=[^,]*)?(?:,|\s*$))" body))
                        constants (filter #(re-find #"^(k[A-Z]|[A-Z]+_)" %) constants)]
                  :when (seq constants)]
              [name (by-keyword constants)]))
   :callbacks
   (into {} (for [[_ ret name args] (re-seq #"(?s)typedef ([\w ]+\*?) ?\(\*(\w+)\)\((.*?)\);" text)]
              [name {:ret (normalize ret) :params (vec (params args))}]))})

(defn- sdk-callbacks
  "typedef void Name(...), which the SDK takes as Name* or Name."
  [text]
  {:callbacks
   (into {} (for [[_ ret name args] (re-seq #"typedef ([\w ]+?\**)\s*(\w+)\(([^()]*)\);" text)
                  type [name (str name "*")]]
              [type {:ret (normalize ret) :params (vec (params args))}]))})

(defn- struct-body [text struct]
  (second (re-find (re-pattern (str "(?s)struct " struct "\\s*\\{(.*?)\\n\\};")) text)))

(defn- sdk-functions
  "The functions of a part of the SDK and of the parts inside it: pd.sound/addChannel
  and pd.sound.synth/newSynth."
  [text struct path]
  (let [body (struct-body text struct)]
    (into (into {} (for [[name f] (functions body #"(?s)([\w ]+?\**)\s*\(\*(\w+)\)\((.*?)\);")
                         :when (seq path)]
                     [(str "pd." (str/join "." path) "/" name)
                      (assoc f :c (str "cljpd_pd->" (str/join "->" path) "->" name))]))
          (for [[_ inner name] (re-seq #"const struct (\w+)\s*\*\s*(\w+);" body)
                ;; Both need structs full of functions, which programs cannot make.
                :when (not (#{"json" "lua"} name))
                f (sdk-functions text inner (conj path name))]
            f))))

(defn- opaque-pointers
  "Things that the SDK makes and frees, such as LCDSprite*."
  [functions]
  (set (for [f (vals functions), t (cons (:ret f) (map :type (:params f)))
             :when (re-matches #"[A-Z]\w*\*" t)]
         t)))

(defn read-api
  "Everything callable: {:functions {name {:c :ret :params}} :structs :enums :callbacks :pointers}"
  [{:keys [pdui runtime sdk]}]
  (let [own (strip-comments (str (slurp (str pdui "/pdui.h")) (slurp (str runtime "/cljpd.h"))))
        text (strip-comments
              (str (slurp (str sdk "/C_API/pd_api.h"))
                   (str/join (for [part ["gfx" "sys" "sprite" "file" "display" "sound" "network" "scoreboards"]]
                               (slurp (str sdk "/C_API/pd_api/pd_api_" part ".h"))))))
        sdk-types (merge-with merge (typedefs text) (sdk-callbacks text))
        ;; :later means that the Playdate can call it after the frame is over.
        sdk-types (update sdk-types :callbacks update-vals #(assoc % :later true))
        types (merge-with merge sdk-types (typedefs own))
        in-sdk (sdk-functions text "PlaydateAPI" [])
        alignments (map second (re-seq #"#define (PDUI_ALIGNMENT_\w+)" own))]
    (-> types
        (assoc :functions
               (merge (functions own #"(?m)^(?:static inline )?((?!typedef|return|#)[\w ]+?\**) ?(?:pdui|cljpd)_(\w+)\(([^;{]*?)\)(?=;|\s*\{)")
                      in-sdk)
               :pointers (reduce disj (opaque-pointers in-sdk) (keys (:callbacks sdk-types))))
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
