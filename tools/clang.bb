#!/usr/bin/env bb
(require '[babashka.process :as p])

(defn flags [variable]
  (p/tokenize (or (System/getenv variable) "")))

(let [compile-only? (some #{"-c" "-S" "-E" "--version"} *command-line-args*)]
  (p/exec (concat ["clang"] *command-line-args* (flags "LDOC_CLANG_FLAGS")
                  (when-not compile-only? (flags "LDOC_LINK_FLAGS")))))
