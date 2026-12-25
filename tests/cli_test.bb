#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])
(load-file "tests/check.bb")

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(def workspace (str (fs/create-temp-dir {:prefix "ldoc-test"})))

(defn ldoc [& args]
  (p/sh (into ["timeout" "20" program] args) {:dir workspace}))

(let [{:keys [exit out err]} (ldoc)]
  (check "without a command, the exit status is 2" 2 exit)
  (check "without a command, it shows the usage" ["" true] [out (str/starts-with? err "usage: ldoc")]))

(let [version (fn [file] (second (re-find #"(?m)^version = \"(.*)\"" (slurp file))))]
  (check "the version is the same everywhere"
         [(str "ldoc " (version "package.toml") "\n") (version "package.toml")]
         [(:out (ldoc "--version")) (version "ldoc.toml")]))
(let [{:keys [exit out]} (ldoc "--help")]
  (check "--help isn't a mistake" [0 true] [exit (str/starts-with? out "usage: ldoc")]))

(def untidy "= Title\r\n\r\n\r\nSome text.  \r\n")

(def tidy #"= Title\n\.id [0-9A-Za-z]{22}\n\nSome text\.\n")

(defn write-file [name text]
  (spit (str workspace "/" name) text))

(defn read-file [name]
  (slurp (str workspace "/" name)))

(write-file "a.ldoc" untidy)
(fs/set-posix-file-permissions (str workspace "/a.ldoc") "rw-------")
(fs/create-sym-link (str workspace "/link.ldoc") "a.ldoc")

(check "fmt --check finds an untidy file"
       {:exit 1 :out "a.ldoc is not formatted\n"}
       (select-keys (ldoc "fmt" "--check" "a.ldoc") [:exit :out]))
(check "fmt --check changes nothing" untidy (read-file "a.ldoc"))
(check "fmt formats a file through a link"
       {:exit 0 :out "formatted link.ldoc\n"}
       (select-keys (ldoc "fmt" "link.ldoc") [:exit :out]))
(check "the file is tidy" true (some? (re-matches tidy (read-file "a.ldoc"))))
(check "the link is still a link" true (fs/sym-link? (str workspace "/link.ldoc")))
(check "the permissions are the same" "rw-------"
       (fs/posix->str (fs/posix-file-permissions (str workspace "/a.ldoc"))))
(check "formatting again does nothing"
       {:exit 0 :out ""}
       (select-keys (ldoc "fmt" "a.ldoc") [:exit :out]))

(write-file "bad.ldoc" (text "
    | = Title
    |
    |
    | <#b open
    "))
(let [{:keys [exit out err]} (ldoc "fmt" "bad.ldoc")]
  (check "a file with errors is left alone"
         [1 (text "
             | = Title
             |
             |
             | <#b open
             ")]
         [exit (read-file "bad.ldoc")])
  (check "fmt says why on the standard error stream"
         ["" true]
         [out (str/includes? err "bad.ldoc:4:1: error[unclosed-element]")]))
(check "a misspelled option stops the command" 2 (:exit (ldoc "fmt" "--chekc" "a.ldoc")))

(defn ldoc-on [input & args]
  (select-keys (p/sh (into ["timeout" "20" program] args) {:dir workspace :in input})
               [:exit :out :err]))

(let [{:keys [exit out err]} (ldoc-on untidy "fmt" "-")
      long-text (str out (str/join (repeat 20000 "\nSome more text.\n")))]
  (check "fmt - prints the formatted text, and nothing else"
         [0 true ""] [exit (some? (re-matches tidy out)) err])
  (check "fmt - prints text that is formatted already"
         {:exit 0 :out out :err ""} (ldoc-on out "fmt" "-"))
  (check "fmt - reads all of a long text"
         true (= {:exit 0 :out long-text :err ""} (ldoc-on long-text "fmt" "-")))
  (check "fmt --check - prints no text"
         [{:exit 1 :out "- is not formatted\n" :err ""} {:exit 0 :out "" :err ""}]
         [(ldoc-on untidy "fmt" "--check" "-") (ldoc-on out "fmt" "--check" "-")]))
(let [{:keys [exit out err]} (ldoc-on (text "
    | = Title
    |
    |
    | <#b open
    ") "fmt" "-")]
  (check "fmt - prints only errors for a text that has any"
         [1 "" true] [exit out (str/starts-with? err "-:4:1: error[unclosed-element]")]))

(let [files (map (comp str fs/absolutize) (fs/glob "experiments/grammar" "*.ldoc"))]
  (check "the rewritten documents are formatted"
         {:exit 0 :out ""}
         (select-keys (apply ldoc "fmt" "--check" files) [:exit :out])))

(def largest 134217727)

(defn write-zeros [name size]
  (with-open [f (java.io.RandomAccessFile. (str workspace "/" name) "rw")]
    (.setLength f size)))

(write-zeros "long.ldoc" (inc largest))
(doseq [command ["check" "fmt"]
        :let [{:keys [exit out err]} (ldoc command "long.ldoc")]]
  (check (str command " refuses a file that is too long")
         [1 true]
         [exit (str/includes? (str out err) "long.ldoc:1:1: error[too-long]")]))
(check "fmt leaves such a file alone" (inc largest) (fs/size (str workspace "/long.ldoc")))
(fs/delete (str workspace "/long.ldoc"))

(fs/delete-tree workspace)
(fs/create-dirs (str workspace "/doc/part"))
(fs/create-dirs (str workspace "/other"))

(defn document [digit body]
  (text "
    | = Title
    | .id 3fK9aLm2QxZ8vR1tB7nYc{digit}
    |
    | {body}" {:digit digit :body body}))

(def good (document 0 "Text.\n"))

(defn codes [dir & args]
  (map second (re-seq #"(?m)^(\S+: (?:error|warning)\[[^\]]+\])"
                      (:out (p/sh (into [program "check"] args) {:dir (str workspace "/" dir)})))))

(write-file "doc/part/good.ldoc" good)
(write-file "other/bad.ldoc" "text\n")

(check "check needs a project file, or files" 2 (:exit (ldoc "check")))

(write-file "ldoc.toml" "sources = [\"doc\"]\n")
(check "check without errors"
       {:exit 0 :out ""}
       (select-keys (ldoc "check") [:exit :out]))
(check "check finds the project from a directory inside of it" 0
       (:exit (p/sh [program "check"] {:dir (str workspace "/doc/part")})))

(write-file "doc/z.ldoc" (document 1 (text "
    | Text.
    |
    | <#b x
    ")))
(write-file "doc/b.ldoc" (document 2 (text "
    | Text.
    |
    | <#zz x #>
    |
    | .quote
    ")))
(write-file "doc/part/.hidden.ldoc" "text\n")
(let [{:keys [exit out]} (ldoc "check")]
  (check "check with errors" 1 exit)
  (check "every error is reported, in the order of the files"
         ["doc/b.ldoc:6:1: error[unknown-tag]" "doc/b.ldoc:8:1: error[unclosed-environment]"
          "doc/z.ldoc:6:1: error[unclosed-element]"]
         (re-seq #"(?m)^\S+: error\[[^\]]+\]" out)))
(write-file "doc/pic.svg" "")
(write-file "secret" "")
(fs/create-sym-link (str workspace "/doc/way-out") "/etc/passwd")
(write-file "doc/z.ldoc"
            (document 1 (text "
              | .figure pic.svg
              | .figure part
              | .figure none.svg
              |
              | <# file:../secret #> <# file:part #> <# file:way-out #> <# file:../../x #>
              ")))
(fs/delete (str workspace "/doc/b.ldoc"))
(check "files that a document mentions"
       ["doc/z.ldoc:5:9: error[unknown-file]" "doc/z.ldoc:6:9: error[unknown-file]"
        "doc/z.ldoc:8:41: error[bad-path]" "doc/z.ldoc:8:60: error[bad-path]"]
       (codes "."))
(write-file "doc/z.ldoc" (document 1 (text "
    | .code c name=x
    | .end code
    ")))
(check "a warning is shown, but it isn't a failure"
       [0 true]
       (let [{:keys [exit out]} (ldoc "check")]
         [exit (str/starts-with? out "doc/z.ldoc:4:2: warning[unused-chunk]")]))
(check "check --json prints one object for each problem" 1
       (count (re-seq #"(?m)^\{\"path\":.*\}$" (:out (ldoc "check" "--json")))))
(check "check of one file" 1 (:exit (ldoc "check" "other/bad.ldoc")))
(check "check of a file that isn't there"
       {:exit 1 :out "" :err "ldoc: can't read nothing.ldoc\n"}
       (select-keys (ldoc "check" "nothing.ldoc") [:exit :out :err]))
(doseq [command ["check" "dump" "fmt" "outline"]]
  (check (str command " of a directory") [1 "ldoc: can't read other\n"]
         ((juxt :exit :err) (ldoc command "other"))))

(write-file "doc/copy.ldoc" good)
(check "a problem with another document is reported in the file that was asked for"
       ["good.ldoc:1:1: error[duplicate-id]"] (codes "doc/part" "good.ldoc"))
(check "a file outside of the sources is compared with the project"
       ["../draft.ldoc:1:1: error[duplicate-id]"]
       (do (write-file "draft.ldoc" (document 1 "Text.\n")) (codes "doc" "../draft.ldoc")))
(fs/delete (str workspace "/doc/copy.ldoc"))

(let [{:keys [exit out err]} (ldoc "dump")]
  (check "dump prints one line for each document, in order"
         [0 ["doc/part/good.ldoc" "doc/z.ldoc"] ""]
         [exit (map second (re-seq #"(?m)^\{\"path\":\"([^\"]+)\"" out)) err])
  (check "dump of one file" (last (str/split-lines out)) (str/trim (:out (ldoc "dump" "doc/z.ldoc")))))

(fs/create-sym-link (str workspace "/linked") "doc")
(write-file "ldoc.toml" "sources = [\"linked\"]\n")
(check "a source that is a symbolic link is an error"
       {:exit 2 :out "" :err "ldoc: can't read linked\n"}
       (select-keys (ldoc "check") [:exit :out :err]))

(fs/delete-tree workspace)
(finish)
