(ns cljpd.main
  "cljpd <program.cljpd> <out.c>"
  (:require [babashka.fs :as fs]
            [cljpd.compiler :as compiler]
            [cljpd.headers :as headers]))

(def root (str (fs/parent (fs/parent (fs/parent (fs/absolutize *file*))))))

(defn sdk []
  (or (System/getenv "PLAYDATE_SDK_PATH")
      (str (fs/path (fs/home) "Developer" "PlaydateSDK"))))

(defn api []
  (headers/read-api {:pdui (str root "/vendor/pdui/src/pdui") :runtime (str root "/runtime") :sdk (sdk)}))

(defn -main [& [in out]]
  (when-not out
    (println "usage: cljpd <program.cljpd> <out.c>")
    (System/exit 2))
  (try
    (spit out (compiler/compile-program (slurp in) in (api)))
    (catch clojure.lang.ExceptionInfo e
      (let [{:keys [cljpd row col]} (ex-data e)]
        (when-not cljpd (throw e))
        (binding [*out* *err*]
          (println (str in (when row (str ":" row ":" col)) ": " (ex-message e))))
        (System/exit 1)))))
