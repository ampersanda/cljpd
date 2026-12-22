(ns cljpd.all-tests
  (:require [babashka.fs :as fs]
            [babashka.process :refer [shell]]
            [cljpd.compiler :as compiler]
            [cljpd.main :as main]
            [cheshire.core :as cheshire]
            [clojure.string :as str]
            [clojure.test :as t :refer [deftest is testing]]))

(def api (delay (main/api)))

(defn- cc [& args]
  (let [pdui (str main/root "/vendor/pdui/src")]
    (apply shell {:out :string :err :string :continue true} "/usr/bin/cc" "-std=gnu11" "-Wall" "-Wextra" "-Werror"
           "-DTARGET_EXTENSION=1" "-DTARGET_SIMULATOR=1"
           (concat (map #(str "-I" %) [(str main/root "/runtime") (str pdui "/pdui") (str pdui "/pdui_test") (str (main/sdk) "/C_API")])
                   args))))

(defn- run-c
  "Compiles a program with test/<main-c>, runs it and returns what it printed."
  [source main-c]
  (fs/with-temp-dir [dir {}]
    (let [program (str dir "/program.c"), exe (str dir "/run")
          _ (spit program (compiler/compile-program source "test.cljpd" @api))
          built (apply cc "-g" "-fsanitize=address,undefined" "-fno-sanitize-recover=undefined" "-o" exe
                       (concat (map str (fs/glob main/root "{vendor/pdui/src/pdui,vendor/pdui/src/pdui_test,runtime}/*.c"))
                               [program (str main/root "/test/" main-c) "-lm"]))]
      (is (zero? (:exit built)) (:err built))
      ;; from-json keeps its text until the game ends, which Linux would report as a leak.
      (shell {:out :string :continue true :extra-env {"ASAN_OPTIONS" "detect_leaks=0"}} exe))))

;; --- the same answers as Clojure ------------------------------------------------

(def definitions
  "(def names [\"ann\" \"bob\" \"cy\"])
   (def limit 7)
   (def points [{:x 1 :y 2.5} {:x 3 :y 4.0}])
   (def a (atom {:n 1 :f 0.5 :on false :tab :home :xs [1 2 3] :name \"z\" :in {:deep 4}}))
   (def n (atom 10))
   (def xs (atom ^{:max 5} [1 2 3]))
   (def g (atom {:dots ^{:max 4 :of {:x 0.0 :y 0.0}} [] :lives 3}))
   (def few ^{:max 3} [7 8])
   (defn total [v] (reduce + 0 v))
   (defmacro twice [x] `(+ ~x ~x))
   (defmacro unless [test & body] `(if ~test nil (do ~@body)))
   (defn add [x y] (+ x y))
   (defn ^int fact [k] (if (< k 2) 1 (* k (fact (dec k)))))
   (defn shadow [x] (let [x (+ x 1) x (* x 2)] x))
   (defn sum-of [{:keys [x y]}] (+ x y))
   (defn gcd [x y] (if (zero? y) x (recur y (mod x y))))
   (defn countdown [[x y]] (if (pos? x) (recur [(dec x) (+ y 2)]) y))
   (defn swapped [[x y]] [y x])
   (declare later)
   (defn sooner [x] (later x))
   (defn later [x] (* 2 x))
   (def starts-at (later 21))
   (def title (str \"n\" 1))
   (def add-two (partial + 2))
   (def down (fn ^int down [x] (if (pos? x) (down (dec x)) x)))
   (defn bump [] (swap! n + 5) @n)
   (defn labeled [sel i s] (str sel i s))
   (defn call-twice [f x] (f (f x)))
   (defn pass-on [f] (fn [x] (call-twice f x)))
   (defn adder [n] (fn [x] (+ x n)))
   (defn sum-all [& more] (reduce + 0 more))
   (defn join-all [sep & more] (if (seq more) (clojure.string/join sep more) \"none\"))
   (defn area \"doc\" ([r] (* r r)) ([w h] (* w h)) ([w h & more] (apply + w h more)))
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
    (count @xs) (do (swap! xs conj 4) (peek @xs)) (count @xs) (do (swap! xs conj 5) (total @xs))
    (do (swap! xs pop) (last @xs)) (count (pop (pop @xs))) (nth @xs 1) (get-in @g [:lives]) (empty? (:dots @g))
    (do (swap! xs assoc 0 100) (first @xs)) (count (filterv odd? @xs)) (total (filterv #(> % 2) @xs))
    (total (mapv #(* % %) @xs)) (total (mapv inc [1 2 3])) (peek (mapv (fn [x] (str "n" x)) @xs))
    (do (swap! g update :dots conj {:x 1 :y 2}) (swap! g update :dots conj {:x 3 :y 4.5}) (count (:dots @g)))
    (:y (peek (:dots @g))) (get-in @g [:dots 1 :x]) (do (swap! g assoc-in [:dots 0 :x] 9) (:x (first (:dots @g))))
    (do (swap! g update :dots (fn [ds] (filterv #(< (:x %) 5) (mapv #(update % :x + 1.0) ds)))) (count (:dots @g)))
    (:x (first (:dots @g))) (let [old @g] (swap! g assoc :dots []) (+ (* 10 (count (:dots old))) (count (:dots @g))))
    (do (swap! g assoc :dots [{:x 1 :y 1} {:x 2 :y 2}]) (reduce (fn [t {:keys [x y]}] (+ t x y)) 0.0 (:dots @g)))
    (total few) (total (conj few 9)) (count few) (total (conj (filterv even? [1 2 3 4]) 10 20))
    (do (doseq [x @xs] (swap! xs assoc 0 x)) (first @xs)) (let [v (conj @xs 6)] (- (count v) (count @xs)))
    (nth [1 2] 5 0) (nth [1 2] 1 0) (nth [1 2] -1 7) (get [1 2] 9 0.5) (get [1 2] 0 0.5) (get [1 2] -1 3)
    (get {:x 1} :y 5) (get {:x 1} :x 5) (:y {:x 1} "none") (:x (first points) 9) (get names 7 "nobody")
    (get few 2 -1) (get few 1 -1) (nth names 9 (str "no" 1)) (:x (nth points 9 {:x 8 :y 1}))
    (let [[x y] [1 2]] (- x y)) (let [[_ y] names] y) (let [[x [y z]] [[1 2] [3 4]]] (+ (first x) z y))
    (let [[x :as all] [5 6]] (+ x (count all))) (let [[{:keys [x]} {:keys [y]}] points] (+ x y))
    (let [[x y] few] (* x y)) (first (swapped [1 2])) (reduce (fn [t [x y]] (+ t (* x y))) 0 [[1 2] [3 4]])
    (do (doseq [[x y] [[1 2] [3 4]]] (swap! n + (* x y))) @n)
    (loop [i 0 t 0] (if (< i 5) (recur (inc i) (+ t i)) t)) (loop [x 1 y 2 i 0] (if (= i 3) (- x y) (recur y x (inc i))))
    (loop [i 0] (when (< i 3) (recur (inc i)))) (loop [i 9] (cond (> i 5) (recur (- i 2)) (odd? i) (str "odd" i) :else "even"))
    (loop [s "" i 0] (if (< i 3) (recur (str s i) (inc i)) s)) (loop [[x y] [0 1] i 0] (if (< i 10) (recur [y (+ x y)] (inc i)) x))
    (loop [i 0] (let [j (* i i)] (if (> j 50) j (do (swap! n inc) (recur (inc i)))))) @n
    (loop [i 0 t 0] (if (< i 3) (recur (inc i) (+ t (loop [j 0] (if (< j i) (recur (inc j)) j)))) t))
    (loop [i 3] (case i 0 "done" (recur (dec i)))) (gcd 48 18) (countdown [3 1])
    (reduce (fn [t x] (str t x)) "" [1 2 3]) (if (odd? @n) "odd" (str "even" 1))
    ;; collections
    (some odd? [2 4 5]) (every? odd? [1 3]) (every? odd? [1 2]) (not-any? odd? [1 2]) (not-every? odd? [1 2])
    (some #(= :b %) [:a :b]) (some? (some #{3} [1 2 3])) (contains? #{1 2} 2) (contains? #{:a} :b) (contains? {:a 1} :a)
    (contains? [5 6] 1) (contains? [5 6] 2) (contains? few 2) (second [4 5]) (apply str (rest [1 2 3])) (count (rest [1]))
    (apply str (take 2 [1 2 3])) (apply str (take 9 [1 2 3])) (count (take 0 [1 2])) (count (take -1 [1 2]))
    (apply str (drop 1 [1 2 3])) (count (drop 9 [1 2])) (apply str (subvec [1 2 3 4] 1 3)) (apply str (subvec [1 2 3] 2))
    (count (subvec [1 2] 2)) (apply str (reverse [1 2 3])) (apply str (reverse (filterv odd? [1 2 3])))
    (apply str (concat [1 2] [3] [4 5])) (apply str (into [1 2] [3 4])) (apply str (into [] (filter even? [1 2 4])))
    (apply str (into few [9])) (reduce + (concat [1 2] [0.5])) (apply str (vec (remove odd? [1 2 3 4])))
    (apply str (sort [3 1 2])) (apply str (sort > [3 1 2])) (apply str (sort ["b" "a" "ab"])) (apply str (sort (conj few 1)))
    (apply str (map :x (sort-by :y [{:x 1 :y 3} {:x 2 :y 1} {:x 3 :y 2} {:x 4 :y 1}])))
    (apply str (map :x (sort-by :y > [{:x 1 :y 3} {:x 2 :y 1} {:x 3 :y 2} {:x 4 :y 1}])))
    (apply str (sort-by - [3 1 2])) (apply str (sort (fn [a b] (< (mod a 3) (mod b 3))) [5 3 4])) (apply str (sort #(compare %2 %1) [1 3 2]))
    (apply str (sort-by count ["ccc" "a" "bb"])) (compare 1 2) (compare 2.5 1) (compare "a" "a")
    (apply + [1 2 3]) (apply + 10 [1 2]) (apply max [1 7 3]) (apply min 0 [1 7]) (apply add [3 4]) (apply str "a" 1 ["b" "c"])
    (reduce + [1 2 3]) (reduce * [2 3 4]) (reduce + [0.5 1.5]) (reduce + 0 [0.5 1.5]) (reduce max [3 9 4]) (reduce + (range 5))
    (reduce (fn [a b] (- a b)) [10 2 3]) (apply str (map-indexed (fn [i x] (* i x)) [5 6 7])) (apply str (range 3)) (count (range 0))
    (apply str (map inc (range 2 9 3))) (apply str (repeat 3 "x")) (total (vec (repeat 4 2)))
    (:x (merge {:x 1 :y 2} {:x 3})) (:z (merge {:x 1} {:z 3} {:z 4})) (:y (merge {:x 1 :y 2} {:x 3})) (:x (dissoc {:x 1 :y 2} :y))
    (contains? (dissoc {:x 1 :y 2} :y) :y) (:y (select-keys {:x 1 :y 2} [:y])) (do (swap! a merge {:n 77}) (:n @a))
    (= [1 2] [1 2]) (= [1 2] [1 3]) (= [1 2] [1 2 3]) (= few [7 8]) (= {:a 1 :b "x"} {:b "x" :a 1}) (= {:a 1} {:a 2}) (= {:a 1} {:b 1})
    (= {:a [{:b 2}]} {:a [{:b 2}]}) (= {:a [{:b 2}]} {:a [{:b 3}]}) (not= [1] [2]) (= [1] [1] [1]) (= (rest [1 2]) (take 1 [2 3]))
    (do (swap! g assoc :dots (take 1 [{:x 5.0 :y 1.0} {:x 6.0 :y 2.0}])) (count (:dots @g)))
    (do (swap! xs into [1]) (count @xs)) (do (reset! xs (sort @xs)) (= @xs (sort @xs)))
    ;; values
    (or (get names 9 nil) "nobody") (and "a" "b") (or nil "x") (and "a" nil "b") (or "a" "b") (and true "a" true)
    (cond-> 1 true inc false (* 10)) (cond->> 1 true (- 5)) (some-> "a" (str "b")) (if-some [x "a"] x "none") (some? nil) (nil? 5)
    (bit-and 6 3) (bit-or 6 3) (bit-xor 6 3) (bit-shift-left 1 4) (bit-shift-right 16 2) (bit-not 5) (identity 5) (boolean "a")
    (do (while (< @n 900) (swap! n + 100)) @n) (double 3) (str :a "b" :c-d) (name :a-b) (name (:tab @a))
    ;; text and numbers
    (count "hello") (empty? "") (subs "hello" 1 3) (subs "hello" 2) (subs "hello" 5) (clojure.string/upper-case "aBc1") (clojure.string/lower-case "ABC")
    (clojure.string/trim "  a b ") (clojure.string/blank? " ") (clojure.string/blank? "a") (clojure.string/includes? "hello" "ell")
    (clojure.string/starts-with? "hello" "he") (clojure.string/ends-with? "hello" "lo") (clojure.string/ends-with? "lo" "hello")
    (clojure.string/join ", " [1 2 3]) (clojure.string/join ["a" "b"]) (clojure.string/join "-" few) (clojure.string/join "," (filterv odd? [2]))
    (Math/sin 1.0) (Math/cos 1.0) (Math/sqrt 2.0) (Math/pow 2.0 0.5) (Math/atan2 1.0 2.0) (Math/floor 2.7) (Math/round 2.6) (Math/round -2.5) (Math/round 2.5) (* 2 Math/PI)
    (every? #(< -1 % 5) (mapv (fn [_] (rand-int 5)) (range 50))) (<= 0 (rand) 1) (contains? #{4 5} (rand-nth [4 5]))
    ;; functions as values
    (call-twice inc 1) (call-twice #(* % %) 3) (call-twice (adder 5) 1) (call-twice (partial * 2) 5) ((adder 2) 3) (add-two 1)
    (let [k 10 f (fn [x] (+ x k))] (f (f 1))) (let [k 1 f (fn [x] (+ x k)) g (fn [x] (f (* 2 (f x))))] (g 3)) (let [f max] (f 1 2.5))
    ((fn [x] (if (< x 100) (recur (* x 2)) x)) 3) (down 4) (let [f (fn ([] 0) ([x] x))] (+ (f) (f 5)))
    (apply str (map (adder 1) [1 2])) (apply str (mapv (comp inc inc) [1 2])) ((comp str inc) 1) (apply str (filter (complement odd?) [1 2 3 4]))
    ((constantly 7) 1 2) (reduce (let [k 2] (fn [t x] (+ t (* k x)))) 0 [1 2]) (apply str (sort-by (partial - 0) [1 3 2]))
    (sum-all) (sum-all 1) (sum-all 1 2.5) (join-all "-") (join-all "-" "a" "b") (join-all "" 1 2 3) (area 3) (area 3 4) (area 3 4 5 6) (apply area [2 3])
    ((fn [& more] (count more)) 1 2 3) (let [f (if (odd? 1) inc inc)] (f 1)) (do (swap! n (adder 1)) (= @n (do (reset! n 5) 5))) (reduce (partial max 4) [1 2])
    (sooner 4) starts-at title (let [{:keys [x] :as p} (first points)] (+ x (:y p)))
    ;; for as a vector
    (apply str (for [i (range 3) j [1 2] :when (odd? (+ i j))] (+ (* 10 i) j))) (count (for [x [1 2] y [3 4 5]] (* x y))) (let [k 4] (apply str (range k)))
    (apply str (map first (for [x [1 2]] [x (* x x)]))) (= [[1 2] [3 4]] (for [x [1 3]] [x (inc x)])) (let [k 3] (count (repeat k "x")))
    ;; types that differ inside
    (= {:a 1.0 :b 2} (if true {:a 1.0 :b 2} {:a 2.0 :b 3})) (:a (if false {:a 1 :b "x"} {:a 2.5 :b (str 1)})) (let [count 3] (subs "hello" count))
    ;; each side effect happens once, also where nil is the value
    (do (reset! n 2) (if true (do (swap! n inc) nil) "x") @n) (do (reset! n 2) (str (do (swap! n inc) nil)) @n) (do (reset! n 2) (if (do (swap! n inc) nil) 1 2) @n)
    (do (reset! n 2) (apply str (update [1 2 3] (dec (swap! n dec)) + 5))) @n (do (reset! n 0) (get-in (assoc-in [[1 2] [3 4]] [(swap! n inc) 0] (swap! n + 5)) [1 0]))
    ;; functions that pass on arguments of different types
    (apply str (map-indexed (partial labeled 1) ["a" "b"])) ((partial get [5 6]) 1 0.5) ((comp count labeled) 1 2 "x") ((complement =) 1 1.5)
    (cond (< 5 3) 1 :else 3) (:x (cond false {:x 1} :else {:x 2})) ((pass-on inc) 1) (call-twice (partial call-twice inc) 1)
    (do (reset! n 0) (apply str (map (comp (adder (swap! n inc)) inc) [0 0 0]))) (let [f (comp (adder @n) inc)] (reset! n 50) (f 0))
    (do (swap! a assoc :n 1) (swap! a assoc :f (do (swap! a update :n + 10) 2.5)) (:n @a)) (do (swap! a update :n + (:n (swap! a update :n inc))) (:n @a))
    (apply str (sort ["b" nil "a"])) (compare nil "a") (let [h 2 w 3] (count (for [y (range h) x (range w)] x)))
    ;; names that mean something in C
    (:default {:default 1 :int 2}) (let [int 3 x-y 1 x_y 2 f (fn [] (+ int x-y x_y))] (f)) (= :a-b :a_b) (str :1a)
    (format "%s|%s|%5.2f|%%" 5 :k 2.0) (count (into ^{:max 5} [] [1 2])) (loop [xs (into [] [1 2 3]) t 0] (if (seq xs) (recur (rest xs) (+ t (first xs))) t))
    ;; arguments run from left to right
    (do (reset! n 10) (+ @n (bump))) (do (reset! n 10) (str @n (swap! n inc) @n (bump))) (do (reset! n 0) (- (swap! n inc) (swap! n inc)))
    (do (reset! n 0) (apply str [(swap! n inc) @n (bump) @n])) (do (reset! n 0) (:a {:a @n :b (bump)})) (do (reset! n 0) (format "%d %d" @n (bump)))
    (do (reset! n 0) (labeled (swap! n inc) (swap! n inc) (str @n))) (do (reset! n 0) (join-all "-" @n (bump) @n)) (do (reset! n 0) ((fn [x y] (- x y)) @n (bump)))
    (do (reset! n 5) (and (= @n 6) (= 0 (bump)))) @n (do (reset! xs [1 2 3]) (nth @xs (do (swap! xs assoc 1 9) 1))) (do (reset! n 0) (compare @n (bump)))
    (str "end")])

(deftest answers-match-clojure
  (let [source (str definitions
                    (pr-str (list* 'defn 'app [] (concat (map #(list 'println %) expressions)
                                                         ['(text "x")]))))
        got (str/split (:out (run-c source "print_main.c")) #"\n" -1)
        space (create-ns 'cljpd.clojure-answers)
        wanted (binding [*ns* space]
                 (refer 'clojure.core)
                 (load-string definitions)
                 (mapv eval expressions))]
    (is (= (count expressions) (dec (count got))))
    (doseq [[form want got] (map vector expressions wanted got)]
      (is (if (number? want)
            (some-> (parse-double got) (- want) abs (< 0.001))
            (= (str want) got))
          (str (pr-str form) " is " want " in Clojure, but " got " in C")))))

;; --- the examples, played ---------------------------------------------------------

(defn- play [example]
  (let [{:keys [out exit]} (run-c (slurp (str main/root "/examples/" example "/" example ".cljpd"))
                                  (str example "_test.c"))]
    (is (zero? exit) out)))

(deftest groceries-play-through (play "groceries"))
(deftest sparks-play-through (play "sparks"))
(deftest catch-play-through (play "catch"))
(deftest tones-play-through (play "tones"))

;; --- widgets and the SDK ------------------------------------------------------------

(defn- c-of [source]
  (compiler/compile-program source "test.cljpd" @api))

(deftest arguments-find-their-parameters
  (let [cases '[(sized-box {:width 50} (text "a")) "50x10 a"
                (sized-box 50 60) "50x60"
                (padding (edge-insets-all 3) (text "b")) "14x16 b"
                (text-styled "c" nil {:align :center}) "400x10 c"
                (sized-box 100 45 (list-view-builder {:item-extent 9 :item-count 5 :offset 0 :builder (fn [i] (text (str i)))}))
                "100x45 0 1 2 3 4"
                (row {:main-axis-size :min} nil (text "d") (map text ["e" "f"]) (for [x ["g" "h"] :when (= x "h")] (text x))) "32x10 d e f h"
                (row {:main-axis-size :min} (map-indexed (fn [i x] (text (str x i))) ["i" "j"])) "32x10 i0 j1"
                (sized-box 90 20 (tab-bar {:labels ["k" "l"] :active 0})) "fill:other 90x20 k l"
                (sized-box 30 7 (decorated-box {:fill :white} nil)) "fill:white 30x7"
                (sized-box 40 20 (canvas (fn [c] (canvas-polygon c [0 0 9 0 9 9]) (canvas-point c 1 1)))) "polygon:3 40x20"
                (sized-box 60 20 (section-view {:item-extent 10} [1 1] 0 nil (fn [s i] (text (str s "." i))))) "60x20 0.0 1.0"]
        {:keys [out]} (run-c (pr-str (list 'defn 'app [] (list* 'column {:cross-axis-alignment :start} (take-nth 2 cases))))
                             "widgets_main.c")]
    (doseq [[[form want] got] (map vector (partition 2 cases) (str/split-lines out))]
      (is (= want got) (pr-str form)))))

(deftest mistakes-get-a-place-and-a-reason
  (doseq [[source message] {"(defn app [] (text 5))" "needs text, got a whole number"
                            "(defn app [] (txt \"a\"))" "there is no function txt"
                            "(defn app [] (colum {} nil))" "there is no function colum"
                            "(defn app [] (column {:gap 4}))" ":gap is not an option"
                            "(defn app [] (align {:alignment :middle} nil))" ":middle is not one of"
                            "(defn app [] (if 0 (text \"a\") nil))" "a number is always true"
                            "(defn app [] (when true 5))" "must return a widget, got nothing"
                            "(defn app [] (if true 5 \"x\"))" "both sides of if must have one type"
                            "(defn app [] (str (if true 5 nil)) nil)" "cannot show nothing"
                            "(ns a (:require [game.other :as o])) (defn app [] nil)" "cannot require game.other"
                            "(defn app [] (sort [{:x 1}]) nil)" "cannot order"
                            "(defn app [] (merge {:x 1} {:x \"a\"}) nil)" "changes the type of :x"
                            "(defn app [] (map 5 [1]) nil)" "needs a function"
                            "(defn app [] (pd.sprite/removeSprites [\"a\"]) nil)" "needs LCDSprite*, got text"
                            "(defn app [] (pd.sound/addEffect nil) nil)" "there is no function pd.sound/addEffect"
                            "(def a (atom {:t \"x\"})) (defn app [] (swap! a assoc :t (str 1)) nil)" "lives for one frame"
                            "(def a (atom {:n 1})) (defn app [] (swap! a assoc :n 1.5) nil)" "needs a whole number"
                            "(def a (atom {:n 1})) (defn app [] (swap! a assoc :m 1) nil)" "has no :m"
                            "(def a (atom 1)) (defn app [] (text (str a)))" "read the value with @a"
                            "(defn f [x] (f x)) (defn app [] (text (str (f 1))))" "needs a return type"
                            "(defn f [x] x) (defn app [] (f))" "takes 1 arguments, got 0"
                            "(def v []) (defn app [] nil)" "an empty vector needs"
                            "(def v ^{:max 1} [1 2]) (defn app [] nil)" "has 2 items, but :max is 1"
                            "(def a (atom [1])) (defn app [] (swap! a conj 2) nil)" "needs a vector that can grow"
                            "(def a (atom ^{:max 3} [1])) (defn app [] (swap! a conj \"x\") nil)" "needs a whole number, got text"
                            "(def a (atom ^{:max 3} [\"x\"])) (defn app [] (swap! a conj (str 1)) nil)" "lives for one frame"
                            "(def a (atom ^{:max 3} [{:x 1}])) (defn app [] (swap! a conj {:y 1}) nil)" "needs the keys :x, got :y"
                            "(def v [1 \"a\"]) (defn app [] nil)" "must have one type"
                            "(defn app [] (case 1 2 nil))" "case needs a value"
                            "(defn app [] (padding-all (text \"a\")))" "needs :inset"
                            "(defn app [] (+ 1 (loop [i 0] (+ 1 (recur 1)))) nil)" "recur must be the last"
                            "(defn app [] (loop [i 0] (when (< i 3) (recur 1)) 5) nil)" "recur must be the last"
                            "(defn app [] (loop [i 0] (doseq [x [1]] (recur 1))) nil)" "recur must be the last"
                            "(defn app [] (loop [i 0] (if true (recur) 1)) nil)" "recur needs 1 values, got 0"
                            "(defn app [] (loop [i 0] (recur 1)) nil)" "never ends"
                            "(defn app [] (loop [i 0] (if (< i 3) (recur 1.5) i)) nil)" "needs a whole number"
                            "(defn app [] (let [[a b c] [1 2]] a) nil)" "has 3 names, but the vector has 2"
                            "(defn app [] (let [[a & b] [1 2]] a) nil)" "only for the parameters"
                            "(defn app [] (nth [1 2] 5 \"x\") nil)" "must have the type of the items"
                            "(defn app [] (let [n 1] (pd.system/addMenuItem \"m\" (fn [] (println n)))) nil)" "in a later frame"
                            "(def ^PduiWidget w (atom nil)) (defn app [] nil)" "cannot hold a widget"
                            "(defn app [] (pd.system/addMenuItem \"m\" (partial println 5)) nil)" "in a later frame"
                            "(defn pick [k] (get {:x 1} k 9)) (defn app [] (pick :x) nil)" "must be written out"
                            "(defn app [] (let [k :x] (dissoc {:x 1 :y 2} k)) nil)" "must be written out"
                            "(defn app [] (format \"%d\" 1.5) nil)" "needs a whole number"
                            "(defn app [] (format \"%d\") nil)" "has 1 values to fill in, got 0"
                            "(defn app [] 3000000000)" "too large"
                            "(defn app [] (int \"5\") nil)" "needs numbers"
                            "(defn f [xs n] (if (= n 0) 0 (f (concat xs [n]) (dec n)))) (defn app [] (f [1] 3) nil)" "calls itself"
                            "(defmacro m [x] `(m ~x)) (defn app [] (m 1))" "without end"
                            "(defmacro tw [x] x) (defn app [] (tw 1 2))" "tw does not take 2"
                            "(defn app [] (nth 5 1) nil)" "needs a map or a vector"
                            "(defn app [] (let x 1) nil)" "let x 1"
                            "(defn app [] (if true 1 2 3) nil)" "if takes"
                            "(defn app [] (assoc {:n 1} :n) nil)" "pairs"
                            "(defn app [] (atom 1) nil)" "needs a name"
                            "(defn app [] (cond true) nil)" "even number of forms"
                            "5 (defn app [] nil)" "cannot compile 5"
                            "(def) (defn app [] nil)" "needs a name"
                            "(defn app [] 5)" "app must return a widget"
                            "(defn go [] 1)" "needs (defn app"
                            "(defn app [] (text \"a\")" "EOF"}
]
    (testing source
      (let [e (try (c-of source) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some-> e ex-message (str/includes? message)) (str "got: " (some-> e ex-message)))
        (is (:cljpd (ex-data e)))))))

(deftest sdk-calls-get-their-arguments
  (let [{:keys [out exit]}
        (run-c "(ns pdui)
                (def ^PDMenuItem item (atom nil))
                (def ^SDFile file (atom nil))
                (def modes [\"easy\" \"hard\"])
                (defn tapped [] (println \"tapped\"))
                (defn row [] (if (pressed? :a) 1 2))
                (defn bump [a b] (if (= a b) :bounce :overlap))
                (defn app []
                  (reset! item (pd.system/addMenuItem \"a\" tapped))
                  (pd.system/addCheckmarkMenuItem \"b\" 1 (fn [] (println \"hi\")))
                  (pd.system/addOptionsMenuItem \"c\" modes tapped)
                  (pd.system/addOptionsMenuItem \"d\" [\"x\" \"y\" \"z\"] tapped)
                  (pd.graphics/drawText (str \"n\" 1) :utf-8-encoding 4 5)
                  (let [s (pd.sprite/newSprite)]
                    (pd.sprite/setBounds s {:x 1 :y 2 :width 3 :height 4})
                    (pd.sprite/setCollisionResponseFunction s bump)
                    (pd.sprite/setUpdateFunction s (fn [me] (pd.sprite/moveBy me 1 0)))
                    (when (nil? (sprite-move s 1 2)) (println \"free\")))
                  (pd.graphics.tilemap/setTiles nil [7 8] 2)
                  (let [{:keys [outx outy]} (pd.system/getAccelerometer)] (println outx outy))
                  (println (parse-int \"42 apples\" 0) (parse-int \"x\" 7) (parse-int nil 8) (parse-float \"1.5\" 0))
                  (text \"x\"))"
               "sdk_main.c")]
    (is (zero? exit))
    (is (= ["item a" "tapped" "check b 1" "hi" "options c easy hard" "options d x y z" "draw n1 2 utf8 4 5"
            "bounds 1 2 3 4" "bounce" "move 1 0" "free" "tiles 7 8 row 2" "0.5 -1" "42 7 8 1.5"]
           (str/split-lines out)))))

(def cannot-call
  "SDK functions that need what a program cannot make: arrays to fill, or a va_list."
  #{"pd.sprite/setStencilPattern" "pd.system/vaFormatString"})

(deftest every-sdk-function-compiles
  (let [{:keys [functions enums structs callbacks pointers]} @api
        value (fn value [{:keys [type raw role item]}]
                (cond
                  (pointers type) (str "@p" (subs type 0 (dec (count type))))
                  (= type "int") "1"
                  (= type "float") "1.5"
                  (= type "bool") "true"
                  (= role :text-and-length) "\"a\""
                  (= role :items) (str "[" (value {:type item}) "]")
                  (= type "tmp") "\"a\""
                  (enums type) (str (first (sort (keys (enums type)))))
                  (structs type) "{}"
                  (or (callbacks type) (str/ends-with? type "*")) "nil"
                  :else (str "?" raw)))
        calls (for [[name {:keys [params]}] (sort functions)
                    :when (and (str/includes? name "/") (not (cannot-call name)))]
                (str "(" name " "
                     (str/join " " (map value (remove (comp #{:userdata :answer} :role) params)))
                     ")"))
        source (str (str/join (for [p pointers :let [n (subs p 0 (dec (count p)))]] (str "(def ^" n " p" n " (atom nil))\n")))
                    "(defn app [] " (str/join "\n" calls) " (text \"x\"))")]
    (is (< 380 (count calls)))
    (fs/with-temp-dir [dir {}]
      (spit (str dir "/p.c") (try (c-of source) (catch Exception e (throw (ex-info (str (ex-message e) ": " (nth (str/split-lines source) (dec (:row (ex-data e))))) {})))))
      (let [{:keys [exit err]} (cc "-fsyntax-only" (str dir "/p.c"))]
        (is (zero? exit) err)))))

(deftest json-goes-there-and-back
  (let [saved "{:n 7 :f 0.5 :on true :tab :home :name \"a \\\"b\\\" \\n é\" :in {:deep -4} :xs ^{:max 3} [1 2] :ps [{:x 1.5} {:x 2.5}] :none ^{:max 2 :of 0} []}"
        texts [(cheshire/generate-string {:in {:deep 1 :more [{:n 5} "]"]} :n 8.0 :f 3 :xs [4 5 6 7] :ps [{:x 9.5}] :tab "away" :on false :name "\u0001 \ud83c\udf4e/"} {:pretty true})
               "{\"name\": \"\\ud83c\\udf4e \\u00e9\\/\\t\", \"tab\": \"unknown\", \"n\": \"text\", \"xs\": 5, \"f\": 1e2}"]
        broken {"" {} "[]" {} "null" {} "{" {} "]" {} "{,}" {} "{\"n\"" {} "{\"n\":" {} "{\"n\": 99999999999}" {}
                "{\"n\": 1" {:n 1} "{\"xs\": [1, " {:xs [1]} "{\"name\": \"\\" {:name "\\"}
                "{\"name\": \"\\u12" {:name "12"} "{\"name\": \"\\u12zz\"}" {:name "12zz"}}
        texts (into texts (keys broken))
        {:keys [out exit]}
        (run-c (str "(def start " saved ") (def away :away) (def hits ^{:max 3} [{:hp 5}]) (def texts " (pr-str texts) ")
                     (defn app []
                       (println (to-json start))
                       (println (to-json (from-json (to-json start) start)))
                       (println (to-json (from-json nil start)))
                       (println (to-json \"x\") (to-json [1 2]) (from-json \" 5\" 0))
                       (println (to-json (from-json \"[{},{}]\" (pop (conj hits {:hp 7})))))
                       (doseq [t texts] (println (to-json (from-json t start))))
                       (text \"x\"))")
               "print_main.c")
        printed (str/split-lines out)
        lines (map #(cheshire/parse-string % true) printed)
        start (assoc (read-string saved) :tab "home")
        [read-back mixed & from-broken] (drop 5 lines)]
    (is (zero? exit))
    (is (= [start start start] (take 3 lines)))
    (is (= "\"x\" [1,2] 5" (nth printed 3)))
    (is (= [{:hp 5} {:hp 0}] (nth lines 4)))
    (is (= (count texts) (count (drop 5 lines))))
    (is (= {:n 8 :f 3.0 :on false :tab "away" :name "\u0001 \ud83c\udf4e/" :in {:deep 1} :xs [4 5 6] :ps [{:x 9.5} {:x 2.5}] :none []}
           (update read-back :f double)))
    (is (= (assoc start :name "\ud83c\udf4e \u00e9/\t" :f 100) mixed))
    (testing "text that is cut off or of another shape leaves the rest as it was"
      (doseq [[[text change] got] (map vector broken from-broken)]
        (is (= (merge start change) got) text)))))

(defn run
  "Runs the tests at the same time, as most of the work is in the C compiler."
  [_]
  (binding [t/*report-counters* (ref t/*initial-report-counters*)]
    (dorun (pmap #(t/test-vars [%]) (filter (comp :test meta) (vals (ns-interns 'cljpd.all-tests)))))
    (let [{:keys [test pass fail error]} @t/*report-counters*]
      (println test "tests," pass "passed," fail "failed," error "errors")
      (System/exit (if (zero? (+ fail error)) 0 1)))))
