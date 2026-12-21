(ns cljpd.all-tests
  (:require [babashka.fs :as fs]
            [babashka.process :refer [shell]]
            [cljpd.compiler :as compiler]
            [cljpd.main :as main]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing run-tests]]))

(def api (delay (main/api)))

(defn- run-c
  "Compiles a program with a C main file, runs it and returns what it printed."
  [source main-c & args]
  (fs/with-temp-dir [dir {}]
    (let [program (str dir "/program.c"), exe (str dir "/run"), pdui (str main/root "/vendor/pdui/src")]
      (spit program (compiler/compile-program source "test.cljpd" @api))
      (apply shell "/usr/bin/cc" "-std=gnu11" "-g" "-Wall" "-Wextra" "-Wno-gnu-folding-constant" "-Werror"
             "-fsanitize=address,undefined"
             "-fno-sanitize-recover=undefined" "-DTARGET_EXTENSION=1" "-DTARGET_SIMULATOR=1"
             (str "-I" main/root "/runtime") (str "-I" pdui "/pdui") (str "-I" pdui "/pdui_test")
             (str "-I" (main/sdk) "/C_API") "-o" exe
             (concat [program main-c (str main/root "/runtime/cljpd.c")]
                     (map str (fs/glob pdui "{pdui,pdui_test}/*.c"))))
      (apply shell {:out :string :continue true} exe args))))

;; --- the same answers as Clojure ------------------------------------------------

(def definitions
  "(def names [\"ann\" \"bob\" \"cy\"])
   (def limit 7)
   (def points [{:x 1 :y 2.5} {:x 3 :y 4.0}])
   (def a (atom {:n 1 :f 0.5 :on false :tab :home :xs [1 2 3] :name \"z\" :in {:deep 4}}))
   (def n (atom 10))
   (defmacro twice [x] `(+ ~x ~x))
   (defmacro unless [test & body] `(if ~test nil (do ~@body)))
   (defn add [x y] (+ x y))
   (defn ^int fact [k] (if (< k 2) 1 (* k (fact (dec k)))))
   (defn shadow [x] (let [x (+ x 1) x (* x 2)] x))
   (defn sum-of [{:keys [x y]}] (+ x y))
   (defn sign [k] (cond (neg? k) \"minus\" (zero? k) \"zero\" :else \"plus\"))")

(def expressions
  '[(+ 1 2 3) (- 5) (- 10 2 3) (* 2 1.5) (/ 9.0 2) (quot -7 2) (rem -7 2) (mod -7 2) (mod 7 -2) (mod -7.5 2)
    (inc 4) (dec 4) (max 1 5 3) (min 2 0.5) (abs -3) (int 3.9) (int -3.9)
    (= 1 1 1) (= 1 1 2) (< 1 2 3) (< 1 3 2) (>= 3 3 2) (not= 1 2) (= "a" "a") (= "ab" (str "a" "b")) (= :a :b)
    (and true (< 1 2)) (or nil false) (not nil) (if nil 1 2) (when-not false "yes")
    (add 1 2) (add 1 2.5) (add 1.5 2.5) (fact 6) (shadow 3) (sum-of (nth points 1)) (sign -1) (sign 0) (sign 9)
    (twice 4) (unless false "ran") limit (count names) (nth names 2) (first names) (:y (first points))
    (-> 3 inc (* 2)) (->> 3 (- 10)) (let [{:keys [x]} (get points 0) z (+ x limit)] (* z z))
    (if-let [s "yes"] s "no") (case 2 1 "one" (2 3) "few" "many") (case 9 1 "one" "many")
    (reduce + 0 [1 2 3]) (reduce (fn [t p] (+ t (:y p))) 0.0 points) (reduce max 0 [3 9 4])
    (reduce (fn [t i] (+ t i)) 0 (range 1 10 3)) (reduce + 0 (range 5 0 -2))
    (do (swap! a update :n + 5) (:n @a)) (do (swap! a assoc :n 2 :f (+ 1.0 (:n @a))) (:f @a))
    (do (swap! a assoc-in [:xs 1] 20) (reduce + 0 (:xs @a))) (get-in @a [:xs 1]) (get-in @a [:in :deep])
    (do (swap! a update-in [:in :deep] inc) (:deep (:in @a))) (do (swap! a update :on not) (:on @a))
    (= (:tab @a) :home) (do (swap! a assoc :tab :away) (case (:tab @a) :home 1 :away 2 0))
    (do (swap! a (fn [m] (-> m (assoc :n 100) (update :n inc)))) (:n @a))
    (do (swap! n inc) (swap! n + 5) @n) (do (reset! n 3) @n) (do (swap! n #(* % %)) @n)
    (let [before @a] (swap! a assoc :n 0) (:n before))
    (do (doseq [i (range 3) :when (odd? i)] (swap! n + i)) @n) (do (dotimes [i 4] (swap! n + i)) @n)
    (do (doseq [x [1 2] y (range x)] (swap! n + (* 10 y))) @n)
    (str "a" 1 true nil "%d") (str) (format "%03d|%.1f|%s" 7 1.5 "x") (even? -2) (odd? -3) (nil? nil)
    (str "end")])

(deftest answers-match-clojure
  (let [expressions expressions
        main-c (str (fs/create-temp-file {:suffix ".c"}))
        _ (spit main-c "#include \"pdui_test.h\"
#include \"cljpd.h\"
#include <stdarg.h>
#include <stdio.h>
static void print(const char* format, ...) {
    va_list args;
    va_start(args, format);
    vprintf(format, args);
    va_end(args);
    putchar('\\n');
}
int main(void) {
    pdui_fake_reset();
    pdui_test_clear();
    pdui_fake.system.logToConsole = print;
    eventHandler(&pdui_fake.api, kEventInit, 0);
    cljpd_build(&pdui_test_arena, NULL);
}")
        source (str definitions
                    (pr-str (list* 'defn 'app [] (concat (map #(list 'println %) expressions)
                                                         ['(text "x")]))))
        got (str/split (:out (run-c source main-c)) #"\n" -1)
        space (create-ns 'cljpd.clojure-answers)
        wanted (binding [*ns* space]
                 (refer 'clojure.core)
                 (load-string definitions)
                 (mapv #(str (eval %)) expressions))
        number #(parse-double %)]
    (is (= (count expressions) (dec (count got))))
    (doseq [[form want got] (map vector expressions wanted got)]
      (is (if (and (number want) (number got))
            (< (abs (- (number want) (number got))) 0.001)
            (= want got))
          (str (pr-str form) " is " want " in Clojure, but " got " in C")))))

;; --- the example, played ----------------------------------------------------------

(deftest groceries-play-through
  (let [{:keys [out exit]} (run-c (slurp (str main/root "/examples/groceries/groceries.cljpd"))
                                  (str main/root "/test/groceries_test.c"))]
    (is (zero? exit) out)))

;; --- widgets and callbacks ----------------------------------------------------------

(defn- c-of [source]
  (compiler/compile-program source "test.cljpd" @api))

(deftest arguments-find-their-parameters
  (let [app #(c-of (str "(def s (atom ^PduiScrollSim {})) (defn app [] " % ")"))]
    (doseq [[source c] {"(sized-box {:width 5} (text \"a\"))" "pdui_sized_box(cljpd_arena, 5.0f, PDUI_UNSET,"
                        "(sized-box 5 6)" "pdui_sized_box(cljpd_arena, 5.0f, 6.0f, NULL)"
                        "(expanded (text \"a\"))" "pdui_expanded(cljpd_arena, 1, pdui_text("
                        "(decorated-box {:fill :white} nil)" ".fill = kColorWhite, .has_fill = 1"
                        "(text-styled \"a\" nil {:align :center})" "NULL, (PduiTextStyle){ .align = kAlignTextCenter })"
                        "(padding (edge-insets-all 3) (text \"a\"))" "pdui_padding(cljpd_arena, pdui_edge_insets_all(3.0f),"
                        "(column)" "pdui_column(cljpd_arena, (PduiFlexStyle){ 0 }, NULL, 0)"
                        "(canvas (fn [c] (canvas-circle c 1 2 (seconds))))" "1.0f, 2.0f, cljpd_seconds())"
                        "(list-view-builder {:item-extent 9 :item-count 5 :offset 0 :builder (fn [i] (text (str i)))})" "cljpd_arena = arena; return pdui_text("
                        "(tab-bar {:labels [\"a\" \"b\"] :active 0})" ".v, 2, 0, NULL, NULL)"
                        "(do (scroll-tick s 0.1 50) (text \"a\"))" "pdui_scroll_tick(&app_s, (0.1f), 50.0f)"
                        "(text (if (pd.system/isCrankDocked) \"a\" \"b\"))" nil}
            :when c]
      (testing source
        (is (str/includes? (app source) c))))))

(deftest mistakes-get-a-place-and-a-reason
  (doseq [[source message] {"(defn app [] (text 5))" "needs const char*, got int"
                            "(defn app [] (txt \"a\"))" "there is no function txt"
                            "(defn app [] (colum {} nil))" "there is no function colum"
                            "(defn app [] (column {:gap 4}))" ":gap is not an option"
                            "(defn app [] (align {:alignment :middle} nil))" ":middle is not one of"
                            "(defn app [] (if 0 (text \"a\") nil))" "a number is always true"
                            "(defn app [] (when true 5))" "both sides of if must have one type"
                            "(def a (atom {:t \"x\"})) (defn app [] (swap! a assoc :t (str 1)) nil)" "lives for one frame"
                            "(def a (atom {:n 1})) (defn app [] (swap! a assoc :n 1.5) nil)" "needs a whole number"
                            "(def a (atom {:n 1})) (defn app [] (swap! a assoc :m 1) nil)" "has no :m"
                            "(def a (atom 1)) (defn app [] (text (str a)))" "read it with @a"
                            "(defn f [x] (f x)) (defn app [] (text (str (f 1))))" "needs its type"
                            "(defn f [x] x) (defn app [] (f))" "takes 1 arguments, got 0"
                            "(def v []) (defn app [] nil)" "cannot be empty"
                            "(def v [1 \"a\"]) (defn app [] nil)" "must have one type"
                            "(defn app [] (case 1 2 nil))" "case needs a value"
                            "(defn app [] (padding-all (text \"a\")))" "needs :inset"
                            "(defn app [] 5)" "app must return a widget"
                            "(defn go [] 1)" "needs (defn app"
                            "(defn app [] (text \"a\")" "EOF"}
]
    (testing source
      (let [e (try (c-of source) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some-> e ex-message (str/includes? message)) (str "got: " (some-> e ex-message)))
        (is (:cljpd (ex-data e)))))))

(defn run [_]
  (let [{:keys [fail error]} (run-tests 'cljpd.all-tests)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
