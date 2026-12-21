# cljpd

Write Playdate games in Clojure syntax. cljpd compiles a program to C that calls
[pdui](https://pdui.ampersanda.dev), whose widgets carry Flutter names. This is
to pdui what ClojureDart is to Flutter, but much smaller, and still a prototype.

```clojure
(def counter (atom {:n 0}))

(defn app []
  (center
    (column {:spacing 8}
      (text (str "Count: " (:n @counter)))
      (button {:on-press #(swap! counter update :n inc)}
        (padding-all 4 (text "Add"))))))
```

`app` runs each frame and returns the widget to show. The d-pad moves the focus,
and A presses the focused button.

## Run

You need [Babashka](https://babashka.org), CMake and the
[Playdate SDK](https://play.date/dev/). Set `PLAYDATE_SDK_PATH` when the SDK is
not in `~/Developer/PlaydateSDK`.

```sh
git submodule update --init
bb sim groceries      # open examples/groceries in the Simulator
bb device groceries   # build for a Playdate
bb compile in.cljpd out.c
bb test
```

## Widgets

Each pdui function works without the `pdui_` prefix and with dashes:
`pdui_list_view` is `list-view`. cljpd reads `pdui.h`, so new widgets work at
once.

- A map in front gives arguments by name, and the fields of a style:
  `(column {:spacing 8 :cross-axis-alignment :center} ...)`.
- Children follow. `nil` is left out, and `for`, `map` and `map-indexed` add one
  child per item.
- Keywords stand for C constants: `:black`, `:center`, `:left`.
- A callback is a function name, `(fn [] ...)` or `#(...)`. A callback can use
  the locals around the widget.
- SDK functions are `(pd.system/getBatteryPercentage)`. The parts are
  `pd.system`, `pd.graphics`, `pd.sprite`, `pd.file`, `pd.display`, `pd.sound`,
  `pd.network` and `pd.scoreboards`, with the parts inside them, such as
  `pd.sound.synth` and `pd.network.http`.
- `(seconds)`, `(dt)`, `(crank)`, `(pressed? :a)` and `(held? :up)` come from
  the runtime. `(println ...)` writes to the console.

## Sprites, files and the menu

```clojure
(def ^LCDSprite player (atom nil))

(when (nil? @player) (reset! player (pd.sprite/newSprite)))
(let [{:keys [x y]} (pd.sprite/getPosition @player)] ...)
(sprite-move @player 20 30)       ; the first sprite it hit, or nil
(stack (sprites) (text "Score"))  ; draws the sprites, under the text

(write-text "best.txt" (str best))
(parse-int (read-text "best.txt") 0)
(pd.system/addMenuItem "restart" restart)
```

- An atom can hold a sprite, bitmap, file or menu item. Give the type with
  `^LCDSprite` before the name. Free what you no longer need, as in C.
- SDK functions that answer through pointers give a map, such as `{:x :y}`.
- Text needs no length: `(pd.graphics/drawText "hi" :ascii-encoding 0 0)`.
- The Playdate calls menu and sprite functions in a later frame, so they cannot
  use locals. Keep what they need in an atom.
- A function that gives the SDK a constant needs its type:
  `(defn ^SpriteCollisionResponseType bump [a b] :bounce)`.

`examples/catch` uses all of these.

## Sound

```clojure
(def ^PDSynth synth (atom nil))

(reset! synth (pd.sound.synth/newSynth))
(pd.sound.synth/setWaveform @synth :sine)
(pd.sound.synth/playNote @synth 440 0.5 0.2 0)  ; frequency, volume, seconds, when
```

`pd.sound.sampleplayer` and `pd.sound.fileplayer` play files. See `examples/tones`.

Not available: `pd.json`, `pd.lua`, and functions that take a function without a
name for its type in the SDK, such as `pd.file/listfiles`. Functions that fill a
buffer, such as `pd.file/read`, have nothing to fill: use `read-text`.

## State

Keep state in an `atom` with a map. Maps and vectors become C structs, so they
are values that you copy and change with `assoc`, `update`, `assoc-in` and
`update-in`, as in Clojure.

A vector that grows needs a maximum size. Clojure ignores these
hints, so the code stays valid Clojure:

```clojure
(def game (atom {:enemies ^{:max 20 :of {:x 0.0 :y 0.0}} []}))

(swap! game update :enemies conj {:x 5 :y 9})
(swap! game update :enemies (fn [es] (filterv #(< (:y %) 240) es)))
```

`:of` is an example of an item, for a vector that starts empty. Adding to a full
vector stops the game with a message, so check `count` first.

For the state of a widget, name the C struct:

```clojure
(def scroll (atom ^PduiScrollSim {}))
(scroll-tick scroll (dt) 200)
(:offset @scroll)
```

## What works

- **Definitions:** `def` `defn` `defmacro` `let`, with `{:keys [...]}` and `[a b]`
- **Choices:** `if` `when` `cond` `case` `if-let` `when-let` `if-some` `when-some`
  `and` `or` `not` `do` `->` `->>` `as->` `cond->` `cond->>` `some->` `some->>` `doto`
- **Loops:** `loop` `recur` `while` `doseq` `dotimes` `reduce` `for` `range`
- **Vectors:** `count` `nth` `get` `first` `second` `last` `peek` `rest` `take` `drop`
  `subvec` `conj` `pop` `into` `concat` `reverse` `sort` `sort-by` `map` `mapv`
  `map-indexed` `filter` `filterv` `remove` `some` `every?` `not-any?` `empty?`
  `contains?` `repeat` `rand-nth` `apply`
- **Maps:** `assoc` `assoc-in` `update` `update-in` `get-in` `merge` `dissoc` `select-keys`
- **Text:** `str` `format` `subs` `name` `count`, and from `clojure.string`: `join`
  `upper-case` `lower-case` `trim` `blank?` `includes?` `starts-with?` `ends-with?`
- **Numbers:** arithmetic, comparisons, `=` on anything, `compare`, `rand` `rand-int`,
  `bit-and` and the like, and `Math/sin` `cos` `tan` `atan2` `sqrt` `pow` `floor` `ceil`
  `round` `PI`

Functions need no type hints, except the return type of a function that calls
itself: `(defn ^int fact [n] ...)`.

## How this differs from Clojure

There is no garbage collector, so:

- Vectors have a fixed size, or a maximum with `^{:max 20}`. Their items have one
  type. Maps have fixed keys.
- Each `swap!` copies the whole map. Keep big vectors in atoms of their own.
- Text from `str` and `format` lives for one frame, so an atom cannot hold such
  text. Store the parts, and build the text in `app`.
- Functions are callbacks, not values. A function takes a fixed number of
  arguments.
- There is no lazy sequence or REPL. `map`, `filter`, `take` and `sort` give
  vectors, so `conj` adds at the end of what they return.
- Outside a loop, the numbers of `range` and `repeat` must be written out.
- A program is one file.

Some results differ too:

- `and` and `or` return one of their values for text and pointers, and true or
  false for anything else. So does `some`: true or false, not the value.
- `when` without a match has no value around a number or a map, as C has no nil
  for those.
- Text is counted in bytes, and only a-z change case.
- `(/ 1 2)` is `0.5`, because there are no ratios.
- A number as a condition is an error. In Clojure `0` is true, and in C false.
- An index outside a vector stops the game with a message, unless `nth` or `get`
  has a default.

The compiler reports these with the file, line and column. It cannot check a
function with parameters that nothing calls, and says so.

## Files

- `src/cljpd/compiler.clj`: Clojure forms to C.
- `src/cljpd/headers.clj`: reads the C functions, structs and constants.
- `runtime/`: the main loop, and helpers for the compiled code.
- `test/`: runs the same expressions in Clojure and in C and compares the
  answers, and plays the examples with
  [pdui_test](vendor/pdui/docs/testing.md).

## License

[MIT](LICENSE)
