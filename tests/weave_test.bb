#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.set :as set]
         '[clojure.string :as str])
(load-file "tests/check.bb")
(load-file "tests/site.bb")

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(def workspace (str (fs/create-temp-dir {:prefix "ldoc-weave"})))

(defn weave [& args]
  (p/sh (into ["timeout" "20" program "weave"] args) {:dir workspace}))

(defn write-file [name text]
  (fs/create-dirs (fs/parent (fs/path workspace name)))
  (spit (str workspace "/" name) text))

(def index-id "3fK9aLm2QxZ8vR1tB7nYc0")
(def guide-id "1aB2cD3eF4gH5iJ6kL7mN8")

(write-file "ldoc.toml" (text "
    | name = \"Example\"
    | site = \"out\"
    "))
(write-file "pic.svg" "<svg xmlns=\"http://www.w3.org/2000/svg\"/>")
(write-file "index.ldoc" (text "
    | = Start
    | .id {index-id}
    | .alias guide {guide-id}
    |
    | Read <# guide #>, or <# guide::one #> at once.
    |
    | .contents
    | doc/guide.ldoc
    | .end contents
    " {:index-id index-id :guide-id guide-id}))
(write-file "doc/guide.ldoc" (text "
    | = The <guide>
    | .id {guide-id}
    | .alias start {index-id}
    |
    | Back to <# start the start #>.
    |
    | .caption
    | A <#b small #> picture.
    | .end caption
    | .figure ../pic.svg name=pic
    |
    | .code sh name=one file=run.sh
    | <<two>> (ref:here)
    | .end code
    |
    | .code sh name=two
    | echo \"<\"
    | .end code
    |
    | See <# ::here #>, <# ::pic #> and a note.<#fn n #>
    |
    | .footnote n
    | The note.
    | .end footnote
    " {:guide-id guide-id :index-id index-id}))

(let [{:keys [exit out err]} (weave)]
  (check "weaving works" [0 ""] [exit err])
  (check "it writes these files" ["wrote out/doc/guide.html" "wrote out/index.html" "wrote out/pic.svg"]
         (remove #(re-find #"style-|script-" %) (sort (str/split-lines out)))))

(let [page (slurp (str workspace "/out/doc/guide.html"))
      has #(str/includes? page %)
      re-find? #(some? (re-find % page))]
  (check "the title is escaped" true (has "<title>The &lt;guide&gt; - Example</title>"))
  (check "a link to another page" true (has "href=\"../index.html\">the start</a>"))
  (check "the script" true (re-find? #"<script src=\"\.\./script-[0-9a-f]{12}\.js\" defer=\"defer\"></script>"))
  (check "a chunk" true (has "<div class=\"chunk\" id=\"b-one\">"))
  (check "a reference to a chunk" true
         (has "<a class=\"call\" id=\"lb-b-one~b-two\" href=\"#b-two\">&lt;&lt;two&gt;&gt;</a>"))
  (check "the way back" true (has "used in <a href=\"#lb-b-one~b-two\"><code>one</code></a>"))
  (check "a figure" true (has "<img src=\"../pic.svg\" alt=\"A small picture.\">"))
  (check "a link to the figure" true (has "href=\"#fig-1-pic\">Figure 1</a>"))
  (check "a line label" true (has "id=\"ll--here-\" href=\"#ll--here-\">1</a>"))
  (check "a footnote" true (has "<li id=\"footnote-n\">"))
  (check "a backlink" true (has "Links to this page")))

(check "the links of the site" [] (site-problems (str workspace "/out")))

(check "weaving again changes nothing" {:exit 0 :out "" :err ""}
       (select-keys (weave) [:exit :out :err]))

(let [page #(str workspace "/out/doc/" %)
      draft-id "7Hq2pXw9LmA4cE6tR0zK1s"
      guide (slurp (str workspace "/doc/guide.ldoc"))
      start (slurp (str workspace "/index.ldoc"))]
  (write-file "doc/plans.txt" "secret")
  (write-file "doc/draft.ldoc" (text "
      | = Not ready
      | .id {draft-id}
      | .draft
      | .alias start {index-id}
      |
      | See <# start #> and <# file:plans.txt #>.
      " {:draft-id draft-id :index-id index-id}))
  (write-file "doc/guide.ldoc" (str guide "\nSee <# " draft-id " the draft #>.\n"))
  (write-file "index.ldoc" (str/replace start "doc/guide.ldoc" (text "
      | doc/guide.ldoc
      | doc/draft.ldoc")))
  (check "a draft is on the site" [0 true true]
         [(:exit (weave)) (str/includes? (slurp (page "draft.html")) ">Draft</p>")
          (str/includes? (slurp (page "guide.html")) "href=\"draft.html\"")])
  (check "but not if it is published" [0 false false]
         [(:exit (weave "--publish")) (fs/exists? (page "draft.html")) (fs/exists? (page "plans.txt"))])
  (check "and nothing leads to it" ["" ""]
         (for [name ["guide.html" "../index.html"]]
           (str/join " " (re-seq #"draft\.html|Not ready" (slurp (page name))))))
  (check "but the text of the link is still there" true (str/includes? (slurp (page "guide.html")) "the draft</span>"))
  (fs/delete (str workspace "/doc/draft.ldoc"))
  (write-file "doc/guide.ldoc" guide)
  (write-file "index.ldoc" start)
  (check "without it, the site is as before" 0 (:exit (weave))))

(write-file "out/index.html" "mine")
(let [{:keys [exit out err]} (weave)]
  (check "a page that somebody changed is left alone" [1 "" "mine"]
         [exit out (slurp (str workspace "/out/index.html"))])
  (check "and the message says how to replace it" true (str/includes? err "\"ldoc weave --force\"")))
(check "weaving with --force" 0 (:exit (weave "--force")))

(write-file "doc/Guide.html" "")
(spit (str workspace "/index.ldoc") "\nAnd <# file:doc/Guide.html #>.\n" :append true)
(let [{:keys [exit err]} (weave)]
  (check "two files with the same path" [1 true] [exit (str/includes? err "can't have both")]))

(let [here (str (fs/create-temp-dir {:prefix "ldoc-weave"}))]
  (doseq [f (cons "ldoc.toml" (map str (fs/glob "." "**.ldoc")))
          :when (and (fs/regular-file? f) (not (str/starts-with? f "build/")))]
    (fs/create-dirs (fs/parent (fs/path here f)))
    (fs/copy f (fs/path here f)))
  (doseq [{:keys [exit out]} [(p/sh ["git" "ls-files"])]
          f (when (zero? exit) (str/split-lines out))
          :when (and (fs/regular-file? f) (not (fs/exists? (fs/path here f))))]
    (fs/create-dirs (fs/parent (fs/path here f)))
    (fs/copy f (fs/path here f)))
  (let [{:keys [exit err]} (p/sh ["timeout" "60" program "weave"] {:dir here})]
    (check "the documents of ldoc can be woven" [0 ""] [exit err]))
  (check "the links of ldoc's own site" []
         (site-problems (str (first (filter fs/exists? [(fs/path here "build/site") (fs/path here "site")])))))
  (fs/delete-tree here))

(fs/delete-tree workspace)
(finish)
