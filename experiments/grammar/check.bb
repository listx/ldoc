#!/usr/bin/env bb
;; Throwaway parser for the grammar in ldoc-grammar.ldoc. ldoc's real parser will
;; be written in Cinch, so this one only has to be right, not fast or pretty.
;;
;;   bb check.bb ldoc-grammar.ldoc  compare every example with its outline
;;   bb check.bb foo.ldoc ...       print the errors in ldoc files
;;   bb check.bb --outline foo.ldoc print the outline, for tests/documents_test.bb
;;
;; It exits with 1 if an example differs or a file has an error.
(require '[clojure.string :as str])
(def errs (atom []))
(defn err [ln msg] (swap! errs conj [ln msg]) nil)
(defn q [s] (str "\"" (-> s (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")) "\""))
(defn node [label & [kids]] (atom {:label label :kids (vec kids)}))
(defn add! [p k] (swap! p update :kids conj k) k)
;; ---- inline: returns vector of [:text s] or nodes
(defn push-text [out s] (if (= "" s) out (if (and (vector? (peek out)) (= :text (first (peek out)))) (conj (pop out) [:text (str (second (peek out)) s)]) (conj out [:text s]))))
(def punct (set "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"))
(declare inline*)
(defn finish [out] (mapv (fn [x] (if (vector? x) (node (str "text " (q (second x)))) x)) out))
(defn inline [s ln & [bar]] (first (inline* s ln bar)))
(defn element [tag content ln]
  (case tag
    "" (let [[_ t txt] (or (re-matches #"\{([^}]*)\}(?: (.*))?" content) (re-matches #"(\S+)(?: (.*))?" content))]
         (node (str "link " (q t)) (when txt (finish (inline txt ln)))))
    "b" (node "bold" (finish (inline content ln)))
    "i" (node "italic" (finish (inline content ln)))
    "code" (node (str "code " (q content)))
    "m" (node (str "math " (q content)))
    "eq" (node (str "equation " (q content)))
    "fn" (node (str "footnote-reference " (q content)))
    "param" (node (str "param " (q content)))
    nil))
(defn inline* [s ln bar] ; bar: stop at an unescaped |
  (loop [i 0 out []]
    (if (>= i (count s)) [out i]
      (let [c (nth s i) more (subs s i)]
        (cond
          (and bar (= c \|)) [out i]
          (= c \\) (let [n (get s (inc i))]
                     (if (punct n) (recur (+ i 2) (push-text out (str n)))
                         (do (err ln "backslash") (recur (inc i) (push-text out "\\")))))
          (= c \`) (let [e (str/index-of s "`" (inc i))]
                     (if e (recur (inc e) (conj out (node (str "code " (q (subs s (inc i) e))))))
                         (do (err ln "code span") (recur (count s) (push-text out more)))))
          (str/starts-with? more "<#")
          (let [[m signs tag] (re-find #"^<(#+)([a-z]*)(?= )" more)
                close (when m (str " " signs ">"))
                from (when m (+ i (count m)))
                e (when m (str/index-of s close from))]
            (cond (or (nil? m) (nil? e)) (do (err ln "not closed") (recur (count s) (push-text out more)))
                  (<= e from) (do (err ln "empty") (recur (+ e (count close)) out))
                  :else (let [end (+ e (count close)) el (element tag (subs s (inc from) e) ln)]
                          (if el (recur end (conj out el))
                              (do (err ln "unknown tag") (recur end (push-text out (subs s i end))))))))
          :else (recur (inc i) (push-text out (str c))))))))
(defn join-lines [ls] ; [[ln s]...]
  (finish (reduce (fn [out x] (if (vector? x) (push-text out (second x)) (conj out x))) []
    (mapcat (fn [k [ln s]] (concat (when (pos? k) [[:text " "]]) (inline s ln))) (range) ls))))
;; ---- directives
(def spec {"code" [true #{"name" "file" "mode" "collapsed" "hidden" "refs" "pad" "end"}] "math" [false #{"name" "end"}]
  "table" [false #{"name"}] "quote" [false #{}] "aside" [false #{}] "note" [false #{}] "tip" [false #{}] "important" [false #{}]
  "warning" [false #{}] "caution" [false #{}] "tabs" [false #{}] "tab" [false #{"label"}] "caption" [false #{}]
  "fragment" [false #{"name" "params"}] "footnote" [true #{}] "contents" [false #{}] "figure" [true #{"name" "width" "height"}]
  "use" [true nil] "print" [true #{"site"}]})
(def single #{"figure" "use" "print"})
(def meta-keys #{"date" "tags" "alias" "draft" "heading-depth" "list-depth" "pad"})
(def tok #"(?:[a-z][a-z-]*=)?\"(?:[^\"\\]|\\\"|\\\\)*\"|[^ \"]+")
(defn parse-dir [l ln]
  (let [[_ nm rst] (re-matches #"\.([a-z][a-z-]*)(?: (.*))?" l)
        [arg? ks] (spec nm)
        toks (re-seq tok (or rst ""))
        [arg sets] (if arg? [(first toks) (rest toks)] [nil toks])
        good (filterv (fn [t] (let [k (first (str/split t #"="))] (or (nil? ks) (ks k) (err ln (str "setting " k))))) sets)]
    {:name nm :known (some? (spec nm)) :arg arg :sets good :label (str/join " " (remove nil? (concat [nm arg] (when-not (= nm "use") good))))}))
(defn setting [d k] (some #(second (re-matches (re-pattern (str k "=(.*)")) %)) (:sets d)))
(defn raw-line [l refs?]
  (if-not refs? (str "raw " (q l))
    (loop [s l parts []]
      (if-let [[m pre r lab] (re-find #"^(.*?)(?:<<((?:(?!<<|>>).)+?)>>|\(ref:([^)]+)\))" s)]
        (recur (subs s (count m)) (cond-> parts (seq pre) (conj (q pre)) r (conj (str "ref " (q r))) lab (conj (str "label " (q lab)))))
        (str "raw " (str/join " " (cond-> parts (or (seq s) (empty? parts)) (conj (q s)))))))))
(defn row [l ln]
  (if (str/starts-with? l "|-") (node "separator")
    (loop [s (subs l 1) cells []]
      (if (str/blank? s) (node "row" cells)
        (let [[out i] (inline* s ln true)
              out (finish (let [o (vec out) t (fn [f x] (if (vector? x) [:text (f (second x))] x))
                                o (if (seq o) (update o 0 #(t str/triml %)) o) o (if (seq o) (update o (dec (count o)) #(t str/trimr %)) o)]
                            (remove #(= [:text ""] %) o)))]
          (when (>= i (count s)) (err ln "row not closed"))
          (recur (subs s (min (count s) (inc i))) (conj cells (node "cell" out))))))))
(defn indent [l] (count (re-find #"^ *" l)))
(defn parse [text]
  (reset! errs [])
  (let [root (node "") lines (vec (str/split text #"\n" -1)) n (count lines)
        env (atom [{:name nil :node root}]) lists (atom []) caption (atom nil) level (atom nil) last-head (atom nil)
        top #(:node (peek @env))
        flush-cap #(when-let [[_ ln] @caption] (err ln "caption") (reset! caption nil))
        attach (fn [nd nm] (when @caption (if (#{"code" "figure" "table"} nm) (do (add! nd (first @caption)) (reset! caption nil)) (flush-cap))) (add! (top) nd))
        close-one (fn [] (let [e (peek @env)] (swap! env pop)
                    (when (= "caption" (:name e)) (reset! caption [(node "caption" (mapcat #(:kids (deref %)) (:kids @(:node e)))) (:ln e)]))))
        cell-end (fn [i] (loop [j i] (if (and (< j n) (not (str/blank? (lines j))) (not (re-find #"^\.[a-z]" (lines j)))) (recur (inc j)) j)))]
    (loop [i 0]
      (when (< i n)
        (let [l (lines i) ln (inc i)]
          (cond
            (str/blank? l) (recur (inc i))
            (re-find #"^\.end(\s|$)" l)
            (let [nm (str/trim (subs l 4)) idx (last (keep-indexed (fn [k e] (when (= nm (:name e)) k)) @env))]
              (reset! lists [])
              (if-not (and idx (pos? idx)) (err ln "no open")
                (do (while (> (dec (count @env)) idx) (err (:ln (peek @env)) "not closed") (close-one)) (close-one)))
              (recur (inc i)))
            (re-find #"^\.[a-z]" l)
            (let [d (parse-dir l ln) nm (:name d)]
              (reset! lists [])
              (cond
                (and @last-head (= nm "id")) (recur (inc i))
                (and (= @last-head 1) (meta-keys nm))
                (do (let [v (second (str/split l #" " 2))
                          v (if (= nm "alias") (let [[a b] (str/split v #" ")] (str (q a) " " b)) (when v (q v)))]
                      (add! (peek (:kids @root)) (node (str "meta " nm (when v (str " " v))))))
                    (recur (inc i)))
                (not (:known d)) (do (err ln "unknown") (recur (inc i)))
                (= nm "use") (let [nd (node (:label d))]
                               (attach nd nm)
                               (doseq [t (:sets d)] (let [[k v] (str/split t #"=" 2)]
                                 (add! nd (node (str "argument " k) (finish (inline (str/replace v #"^\"|\"$" "") ln))))))
                               (recur (inc i)))
                (single nm) (do (attach (node (:label d)) nm) (recur (inc i)))
                (#{"code" "math"} nm)
                (let [closer (str ".end " (or (setting d "end") nm)) nd (node (:label d))
                      e (or (first (filter #(= closer (str/trimr (lines %))) (range (inc i) n))) (do (err ln "not closed") n))]
                  (attach nd nm)
                  (doseq [k (range (inc i) e)] (add! nd (node (raw-line (lines k) (and (= nm "code") (not= "off" (setting d "refs")))))))
                  (recur (inc e)))
                :else (let [nd (node (:label d))]
                        (when-not (= nm "caption") (attach nd nm))
                        (swap! env conj {:name nm :node nd :ln ln}) (recur (inc i)))))
            (= "table" (:name (peek @env))) (do (add! (top) (row l ln)) (recur (inc i)))
            (= "contents" (:name (peek @env))) (do (add! (top) (node (str "path " (q l)))) (recur (inc i)))
            :else
            (let [e (cell-end i) cell (map (fn [k] [(inc k) (lines k)]) (range i e)) prev @last-head]
              (flush-cap) (reset! last-head nil)
              (cond
                (re-find #"^=+ " l)
                (let [[_ m t] (re-find #"^(=+) (.*)" l) lv (count m)
                      idl (when (and (< e n) (= e (inc i))) (second (re-matches #"\.id ([0-9A-Za-z]{22})" (lines e))))
                      kids (finish (inline t ln)) plain (and (= 1 (count kids)) (str/starts-with? (:label @(first kids)) "text "))]
                  (reset! lists [])
                  (while (> (count @env) 1) (err (:ln (peek @env)) "not closed") (close-one))
                  (add! root (node (str "heading " lv (when plain (str " " (q t))) (when idl (str " id=" idl))) (when-not plain kids)))
                  (when-not idl (when (= e (inc i)) (err ln "no ID")))
                  (when (> e (inc i)) (err (+ ln 1) "one line"))
                  (when (and @level (> lv (inc @level))) (err ln "level"))
                  (reset! level lv) (reset! last-head lv))
                (str/starts-with? l ";") (do (reset! lists []) (add! (top) (node (str "comment " (q (str/triml (subs (str/join " " (map (comp str/triml second) cell)) 1)))))))
                :else
                (let [ind (indent l) [_ mk] (re-find #"^ +([-+])(?: |$)" l)
                      para (fn [col] (node "paragraph" (join-lines (map-indexed (fn [k [cl s]]
                              (when (and (pos? k) (not= (indent s) col)) (err cl "column"))
                              [cl (if (zero? k) (subs s (min (count s) col)) (str/triml s))]) cell))))
                      open @lists
                      lvl (when mk (cond (and (empty? open) (= ind 2)) 0
                                         :else (or (first (keep-indexed (fn [k x] (when (= ind (:col x)) k)) open))
                                                   (when (and (seq open) (= ind (+ 4 (:col (peek open))))) (count open)))))
                      cont (when-not mk (first (keep-indexed (fn [k x] (when (= ind (+ 2 (:col x))) k)) open)))]
                  (cond
                    lvl
                    (let [new? (= lvl (count open)) p (para (+ ind 2)) kids (:kids @p)
                          k (when (= mk "-") (first (keep-indexed (fn [k x] (when (re-find #"^text \".*? :: " (:label @x)) k)) kids)))
                          [_ t1 df] (when k (re-find #"^text \"(.*?) :: (.*)\"$" (:label @(kids k))))
                          parts (when k (cond-> (subvec kids 0 k) (seq t1) (conj (node (str "text \"" t1 "\"")))))
                          plain (fn plain [x] (if-let [[_ s] (re-find #"^(?:text|code|math) \"(.*)\"$" (:label @x))] s
                                                (do (when (and (re-find #"^link" (:label @x)) (empty? (:kids @x))) (err ln "a link in a term needs text"))
                                                    (str/join (map plain (:kids @x))))))
                          term (when k (str/join (map plain parts)))
                          markup (when (and k (not (and (= 1 (count parts)) (re-find #"^text" (:label @(first parts)))))) (node "markup" parts))]
                      (when (= [] (:kids @p)) (err ln "empty item"))
                      (when k (swap! p assoc :kids (vec (concat (when (seq df) [(node (str "text \"" df "\""))]) (subvec kids (inc k))))))
                      (reset! lists (vec (take (inc lvl) open)))
                      (when new?
                        (let [ls (node (cond term "glossary" (= mk "-") "list unordered" :else "list ordered"))]
                          (add! (if (zero? lvl) (top) (:item (open (dec lvl)))) ls)
                          (swap! lists conj {:col ind :list ls :mk mk})))
                      (let [{:keys [list]} (peek @lists) g (= "glossary" (:label @list)) it (node (if term (str "term \"" term "\"") "item") (remove nil? [markup (when (seq (:kids @p)) p)]))]
                        (when (not= mk (:mk (peek @lists))) (err ln "marker"))
                        (when (not= g (some? term)) (err ln "needs a term"))
                        (add! list it) (swap! lists #(conj (pop %) (assoc (peek %) :item it)))))
                    cont (do (reset! lists (vec (take (inc cont) open))) (add! (:item (peek @lists)) (para ind)))
                    :else (do (reset! lists []) (when (pos? ind) (err ln "indentation")) (add! (top) (para ind))))))
              (recur e))))))
    (while (> (count @env) 1) (err (:ln (peek @env)) "not closed") (close-one))
    (flush-cap)
    root))
(defn outline [nd d] (mapcat (fn [k] (cons (str (apply str (repeat (* 2 d) " ")) (:label @k)) (outline k (inc d)))) (:kids @nd)))

;; ---- command line
(defn check-examples [path]
 (let [src (slurp path)
      exs (for [chunk (rest (str/split src #"(?m)^\.code txt name=(?=ex:)"))
                :let [[opener text] (str/split chunk #"\n" 2)
                      end (or (second (re-find #" end=(\S+)" opener)) "code")]]
            [nil (re-find #"^\S+" opener) (subs text 0 (str/index-of text (str "\n.end " end "\n")))])
      bad (atom 0)]
  (doseq [[_ nm body] exs]
    (let [[in out] (str/split body #"\n--->\n")
          want (str/split-lines out)
          werr (sort (keep #(some-> (re-find #"^error (\d+):" %) second parse-long) want))
          want (remove #(re-find #"^error \d+:" %) want)
          got (try (doall (outline (parse in) 0)) (catch Exception e [(str "EXC " e)]))
          gerr (sort (map first @errs))]
      (when-not (and (= want got) (= werr gerr))
        (swap! bad inc)
        (println "==" nm) (println (str/join "\n" (for [[a b] (map vector (concat want (repeat nil)) (concat got (repeat nil))) :while (or a b) :when (not= a b)] (str "  want " a "\n  got  " b))))
        (println "  errors want" werr "got" @errs))))
  (println (count exs) "examples," @bad "differ")
  (zero? @bad)))
(defn check-file [path]
  (let [root (parse (str/replace (slurp path) #"\n$" ""))]
    (println path (count (outline root 0)) "outline lines," (count @errs) "errors")
    (doseq [[ln msg] @errs] (println (str "  " path ":" ln ": " msg)))
    (empty? @errs)))
(when (= "--outline" (first *command-line-args*))
  (run! println (outline (parse (str/replace (slurp (second *command-line-args*)) #"\n$" "")) 0))
  (doseq [[ln msg] @errs] (println (str "error " ln ": " msg)))
  (System/exit 0))
(let [ok (mapv #(if (str/ends-with? % "ldoc-grammar.ldoc") (check-examples %) (check-file %)) *command-line-args*)]
  (System/exit (if (every? true? ok) 0 1)))
