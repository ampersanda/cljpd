(ns cljpd.build
  (:require [babashka.fs :as fs]
            [babashka.process :refer [shell]]
            [cljpd.main :as main]))

(defn- build [game target & options]
  (let [name (or game "groceries")
        example (str main/root "/examples/" name)
        dir (str main/root "/build/" name "-" target)]
    (fs/create-dirs dir)
    (fs/copy-tree (str example "/Source") (str dir "/Source") {:replace-existing true})
    (fs/copy (str main/root "/CMakeLists.txt") dir {:replace-existing true})
    (main/-main (str example "/" name ".cljpd") (str dir "/program.c"))
    (apply shell {:extra-env {"PLAYDATE_SDK_PATH" (main/sdk)}}
           "cmake" "-S" dir "-B" (str dir "/cmake") (str "-DGAME=" name) (str "-DCLJPD=" main/root) options)
    (shell "cmake" "--build" (str dir "/cmake"))
    (str (first (fs/glob dir "*.pdx")))))

(defn simulator [game]
  (shell "open" (build game "sim")))

(defn device [game]
  (println (build game "device" "-DCMAKE_BUILD_TYPE=Release"
                  (str "-DCMAKE_TOOLCHAIN_FILE=" (main/sdk) "/C_API/buildsupport/arm.cmake"))))
