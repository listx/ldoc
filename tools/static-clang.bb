#!/usr/bin/env bb
(require '[babashka.process :as p])

(let [library (str "-L" (System/getenv "STATIC_GLIBC") "/lib")
      compile-only? (some #{"-c" "-S" "-E" "--version"} *command-line-args*)
      extra (if compile-only? [] ["-static" "-s" library])]
  (p/exec (concat ["clang"] *command-line-args* extra)))
