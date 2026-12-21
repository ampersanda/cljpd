(ns cljpd.headers
  "Reads the C functions, structs and enums that programs can use, so that a
  new widget in pdui.h needs no work here. All that the headers say only by
  convention, such as a `count` after an array, is turned into data here."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))

(def number-types
  #{"int" "unsigned int" "unsigned" "size_t" "uint8_t" "uint16_t" "uint32_t" "int16_t" "int32_t" "MIDINote"})

(def parents
  "The SDK takes these in place of the first one, after a cast."
  {"SoundSource*" #{"FilePlayer*" "SamplePlayer*" "PDSynth*" "PDSynthInstrument*" "DelayLineTap*"}
   "PDSynthSignalValue*" #{"PDSynthSignal*" "PDSynthLFO*" "PDSynthEnvelope*" "ControlSignal*"}
   "PDSynthSignal*" #{"PDSynthLFO*" "PDSynthEnvelope*"}
   "SoundEffect*" #{"TwoPoleFilter*" "OnePoleFilter*" "BitCrusher*" "RingModulator*" "Overdrive*" "DelayLine*"}})

;; ---------------------------------------------------------------------------
;; Names and types
;; ---------------------------------------------------------------------------

(defn- normalize
  "One name for types that programs use alike. Text from C may be gone in the next frame."
  [type]
  (let [t (-> type (str/replace #"\s+" " ") (str/replace " *" "*") str/trim)]
    (cond
      (number-types t) "int"
      (= t "const char*") "tmp"
      (str/starts-with? t "const char") t
      :else (str/replace t #"^const " ""))))

(defn- option-name [c-name]
  (keyword (str/replace c-name "_" "-")))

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

;; ---------------------------------------------------------------------------
;; Parameters
;; ---------------------------------------------------------------------------

(defn- params [text]
  (if (#{"void" ""} (str/trim text))
    []
    (vec (for [param (str/split text #",")
               :let [[_ type name] (or (re-matches #"(?s)\s*(.*[\s*])(\w+)\s*" param) [nil param "_"])]]
           {:type (normalize type) :raw (str/trim type) :name name :key (option-name name)}))))

(defn- default
  "The C code for an argument that is left out, or nil when it is needed."
  [{:keys [type name]} {:keys [structs enums callbacks]}]
  (cond
    (structs type) (str "(" type "){ 0 }")
    (enums type) (str "(" type ")0")
    (or (callbacks type) (= type "tmp") (str/ends-with? type "*")) "NULL"
    (and (= type "float") (#{"width" "height" "left" "top" "right" "bottom"} name)) "PDUI_UNSET"
    (= name "flex") "1"
    (or (str/starts-with? name "has_")
        (#{"focused" "maintain_size" "tile" "loop" "x_offset"} name)) "0"))

(defn- array
  "The role of a pointer that the next parameter gives the size of."
  [{:keys [type name raw]} next]
  (when (and (= "int" (:type next)) (re-find #"\*$|^tmp$" type))
    (let [c-item (str/replace type #"( const)?\*$" "")]
      (cond
        (= type "PduiWidget* const*") {:role :children}
        (= name "xy") {:role :items :c-item c-item :item (normalize c-item) :per-count 2}
        (re-find #"(?i)count$" (:name next)) {:role :items :c-item c-item :item (normalize c-item) :per-count 1}
        (and (re-find #"^const" raw) (#{"void*" "tmp"} type)
             (#{"len" "length" "headerlen" "bodylen"} (:name next))) {:role :text-and-length}))))

(def not-arguments "The roles that programs know nothing of." #{:arena :playdate :userdata})

(defn- with-role
  "Tells what fills a parameter."
  [{:keys [type name role] :as p} {:keys [structs callbacks] :as types}]
  (assoc p
         :default (when-not role (default p types)) ; an array has no default
         :role (cond
                 role role
                 (= "PduiArena*" type) :arena
                 (= "PlaydateAPI*" type) :playdate
                 (= "userdata" name) :userdata
                 (structs type) :struct
                 (callbacks type) :callback
                 :else :value)))

(defn- join-arrays
  "An array and its size become one parameter."
  [params]
  (loop [[p & more] params, out []]
    (if-not p
      out
      (if-let [pair (array p (first more))]
        (recur (rest more) (conj out (merge p pair)))
        (recur more (conj out p))))))

(defn- with-answers
  "Some SDK functions answer through pointers at their end, such as
  getPosition(sprite, float* x, float* y). A pointer after a number is an array."
  [{:keys [ret params] :as f}]
  (let [answers (when (= ret "void") (take-while #(#{"int*" "float*"} (:type %)) (rseq params)))
        others (drop-last (count answers) params)]
    (if (or (empty? answers) (= "int" (:type (last others))))
      f
      (assoc f :params (vec (concat others (map #(assoc % :role :answer) (reverse answers))))))))

;; ---------------------------------------------------------------------------
;; Declarations
;; ---------------------------------------------------------------------------

(defn- strip-comments [text]
  (-> text (str/replace #"(?s)/\*.*?\*/" "") (str/replace #"//.*" "")))

(defn- function [c ret args]
  (when-not (re-find #"\.\.\.|\(" args)
    {:c c :ret (normalize ret) :params (params args)}))

(defn- own-functions [text]
  (into {} (for [[_ ret prefix name args]
                 (re-seq #"(?m)^(?:static inline )?((?!typedef|return|#)[\w ]+?\**) ?(pdui_|cljpd_)(\w+)\(([^;{]*?)\)(?=;|\s*\{)" text)
                 :let [f (function (str prefix name) ret args)]
                 :when f]
             [(str/replace name "_" "-") f])))

(defn- sdk-functions
  "The functions of a part of the SDK and of the parts inside it: pd.sound/addChannel
  and pd.sound.synth/newSynth."
  [text struct path]
  (let [body (second (re-find (re-pattern (str "(?s)struct " struct "\\s*\\{(.*?)\\n\\};")) text))]
    (into (into {} (for [[_ ret name args] (re-seq #"(?s)([\w ]+?\**)\s*\(\*(\w+)\)\((.*?)\);" body)
                         :let [f (function (str "cljpd_pd->" (str/join "->" path) "->" name) ret args)]
                         :when (and f (seq path))]
                     [(str "pd." (str/join "." path) "/" name) (with-answers f)]))
          (for [[_ inner name] (re-seq #"const struct (\w+)\s*\*\s*(\w+);" body)
                ;; Both need structs full of functions, which programs cannot make.
                :when (not (#{"json" "lua"} name))
                f (sdk-functions text inner (conj path name))]
            f))))

(defn- typedefs [text]
  {:structs
   (into {} (for [[_ body name] (re-seq #"(?s)typedef struct\s*\{([^}]*)\} (\w+);" text)]
              [name (vec (for [[_ type names] (re-seq #"([\w ]+?\**)\s*(\w+(?:,\s*\w+)*);" body)
                               field (str/split names #",\s*")]
                           [(option-name field) (normalize type)]))]))
   :enums
   (into {} (for [[body name] (concat (map rest (re-seq #"(?s)typedef enum\s*\{([^}]*)\}\s*(\w+);" text))
                                      (for [[_ name body] (re-seq #"(?s)(enum \w+)\s*\{([^}]*)\};" text)] [body name]))
                  :let [constants (filter #(re-find #"^(k[A-Z]|[A-Z]+_)" %)
                                          (re-seq #"\w+(?=\s*(?:=[^,]*)?(?:,|\s*$))" body))]
                  :when (seq constants)]
              [name (by-keyword constants)]))
   :callbacks
   (into {} (for [[_ ret name args] (re-seq #"(?s)typedef ([\w ]+\*?) ?\(\*(\w+)\)\((.*?)\);" text)]
              [name {:ret (normalize ret) :params (params args)}]))})

(defn- sdk-callbacks
  "typedef void Name(...), which the SDK takes as Name* or Name. The Playdate
  can call these after the frame is over."
  [text]
  (into {} (for [[_ ret name args] (re-seq #"typedef ([\w ]+?\**)\s*(\w+)\(([^()]*)\);" text)
                 type [name (str name "*")]]
             [type {:ret (normalize ret) :params (params args)}])))

(defn- opaque-pointers
  "Things that the SDK makes and frees, such as LCDSprite*."
  [functions]
  (set (for [{:keys [ret params]} (vals functions), t (cons ret (map :type params))
             :when (re-matches #"[A-Z]\w*\*" t)]
         t)))

(defn read-api
  "Everything callable: {:functions {name {:c :ret :params}} :structs :enums :callbacks :pointers :parents}"
  [{:keys [pdui runtime sdk]}]
  (let [own (strip-comments (str (slurp (str pdui "/pdui.h")) (slurp (str runtime "/cljpd.h"))))
        text (strip-comments (str/join (map (comp slurp str)
                                            (cons (str sdk "/C_API/pd_api.h")
                                                  (sort (fs/glob (str sdk "/C_API/pd_api") "*.h"))))))
        sdk-types (-> (typedefs text)
                      (update :callbacks merge (sdk-callbacks text))
                      (update :callbacks update-vals #(assoc % :later true)))
        in-sdk (sdk-functions text "PlaydateAPI" [])
        types (-> (merge-with merge sdk-types (typedefs own))
                  (assoc-in [:enums "PduiAlignment"]
                            (by-keyword (map second (re-seq #"#define (PDUI_ALIGNMENT_\w+)" own))))
                  (assoc-in [:enums "LCDColor"] (get-in sdk-types [:enums "LCDSolidColor"])))
        with-roles (fn [fs] (update-vals fs (fn [f] (update f :params (partial mapv #(with-role % types))))))]
    (assoc types
           :functions (with-roles (update-vals (merge (own-functions own) in-sdk) #(update % :params join-arrays)))
           :callbacks (with-roles (:callbacks types))
           :pointers (reduce disj (opaque-pointers in-sdk) (keys (:callbacks sdk-types)))
           :parents parents)))
