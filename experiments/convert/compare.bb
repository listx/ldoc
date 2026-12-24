#!/usr/bin/env bb
;; Compares converted documents with the Org files that they came from.
;;
;;   bb compare.bb ORG-DIR LDOC-DIR
;;
;; It reads the Org files on its own, and doesn't use Lilac's archive or any
;; code of convert.bb. The code blocks must be the same to the byte, apart from
;; how a reference names another document. The prose must have the same words in
;; the same order.
(require '[babashka.fs :as fs]
         '[clojure.string :as str])

(def org-dir (first *command-line-args*))
(def ldoc-dir (second *command-line-args*))

(def digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
(defn base62 [uuid]
  (loop [n (BigInteger. (str/replace uuid "-" "") 16) out ""]
    (if (= 22 (count out))
      out
      (let [[q r] (.divideAndRemainder n (BigInteger. "62"))]
        (recur q (str (nth digits (int r)) out))))))

;; Splits lines into blocks and prose. (open line) returns the test for the closing line.
(defn split-blocks [open lines]
  (loop [[line & more :as lines] lines, closes? nil, block [], blocks [], prose []]
    (cond (empty? lines) {:blocks blocks :prose prose}
          closes? (if (closes? line)
                    (recur more nil [] (conj blocks block) prose)
                    (recur more closes? (conj block line) blocks prose))
          :else (if-let [c (open line)]
                  (recur more c [] blocks prose)
                  (recur more nil [] blocks (conj prose line))))))

(defn words [s] (re-seq #"[\p{L}\p{N}]+" s))

;; Org

(defn org-open [line]
  (when-let [[_ kind] (re-find #"(?i)^#\+begin_(src|example)\b" line)]
    #(re-find (re-pattern (str "(?i)^#\\+end_" kind)) %)))

;; heading or document ID -> document ID
(def owner
  (into {} (for [f (fs/glob org-dir "**.org")
                 :let [lines (:prose (split-blocks org-open (str/split-lines (slurp (str f)))))
                       ids (keep #(second (re-find #"^:ID: +(\S+)" %)) lines)]
                 id ids]
             [id (first ids)])))

(defn org-code [doc block]
  (-> (str/join "\n" (map #(str/replace % #"^(\s*),(?=,*(\*|#\+))" "$1") block))
      ;; <<id:UUID::name>> names the document
      (str/replace #"<<id:([0-9a-f-]{36})::([^<>\n]+)>>"
                   (fn [[all id nm]] (cond (not (owner id)) all
                                               (= doc (owner id)) (str "<<" nm ">>")
                                               :else (str "<<" (base62 (owner id)) "::" nm ">>"))))))

;; Code in prose may show Org markup, so the replacements must skip it.
(defn outside-code [s regex f]
  (str/replace s (re-pattern (str "(?<![\\w])~(?:[^~\\\\]|\\\\.)+~|" regex))
               (fn [m] (let [m (if (string? m) [m] m)] (if (str/starts-with? (first m) "~") (first m) (f m))))))

(defn org-prose [lines]
  (-> (str/join "\n" (remove #(re-find #"(?i)^(:|#\+(name|header|print_\w+|type|width|height|lilac_\w+|begin_\w+|end_\w+)|# |#$|\\(begin|end)|\\[\[\]])|^ *\|-|^ *\\(\[|\]|begin|end)" %) lines))
      (str/replace #"(?mi)^#\+(caption|title):" "")
      (outside-code #"\[fn:" (constantly "["))
      (outside-code #"\[\[(?:[^\]]|\](?!\]|\[))+\]\[((?:[^\]]|\](?!\]))+)\]\]" second)
      (outside-code #"\[\[(?:id:[^\]]*?::|file:)?" (constantly "[["))
      (str/replace #"(?m)^( +)\d+\)" "$1")))

;; ldoc

(defn aliases [text]
  (into {} (map (comp vec rest) (re-seq #"(?m)^\.alias (\S+) (\S+)$" text))))

;; The converter puts a literal "<<x>>" into a small chunk. This puts it back.
(defn without-literals [text]
  (let [chunk #"(?m)^\.code txt name=\"(literal \d+)\" refs=off\n(.*)\n\.end code\n\n?"]
    (reduce (fn [t [_ name literal]] (str/replace t (str "<<" name ">>") literal))
            (str/replace text chunk "") (re-seq chunk text))))

(defn ldoc-open [line]
  (when (str/starts-with? line ".code ")
    (let [end (or (second (re-find #" end=(\S+)" line)) "code")]
      #(= (str/trimr %) (str ".end " end)))))

(defn ldoc-code [known block]
  (str/replace (str/join "\n" block) #"<<([^<>:\s]+)::([^<>\n]+)>>"
               (fn [[all a nm]] (if (known a) (str "<<" (known a) "::" nm ">>") all))))

(defn ldoc-prose [known lines]
  (-> (str/join "\n" (remove #(re-find #"^(\.(id|alias|table|print|math|end (?!contents)|caption|quote|note|warning|aside)|; |\|-)" %) lines))
      (str/replace #"(?ms)^\.contents$.*?^\.end contents$" "")
      (str/replace #"(?m)^\.figure (\S+).*" "$1")
      (str/replace #"(?m)^\.footnote" "")
      ;; a link shows its text, or its target's name
      (str/replace #"<#+ (?:\{([^}]*)\}|(\S+))((?: +(?!#+>)\S+)*?) +#+>"
                   (fn [[_ a b text]]
                     (cond (not (str/blank? text)) text
                           (known (or a b)) ""
                           :else (str/replace (or a b) #"^([^:\s]*::|file:)" ""))))
      (str/replace #"<#+(fn|i|b|code|eq) " " ")
      (str/replace #"\\(?=\p{Punct})" "")))

;; The places where two lists of words differ, with a few words from each.
(defn differences [a b]
  (loop [a a, b b, found []]
    (cond (and (empty? a) (empty? b)) found
          (= (first a) (first b)) (recur (next a) (next b) found)
          :else
          (let [near (fn [xs n] (take 5 (drop n xs)))
                [i j] (first (for [t (range 1 160) i (range 0 (inc t))
                                   :when (let [x (near a i)] (and (seq x) (= x (near b (- t i)))))]
                               [i (- t i)]))
                found (conj found [(take (or i 8) a) (take (or j 8) b)])]
            (if i (recur (drop i a) (drop j b) found) found)))))

(defn compare-doc [org]
  (let [path (str/replace (str (fs/relativize org-dir org)) #"\.org$" "")
        org-text (slurp (str org))
        ldoc-text (without-literals (slurp (str ldoc-dir "/" path ".ldoc")))
        doc (second (re-find #"(?m)^:ID: +(\S+)" org-text))
        known (aliases ldoc-text)
        o (split-blocks org-open (str/split-lines org-text))
        l (split-blocks ldoc-open (str/split-lines ldoc-text))
        index? (= "index" (str (fs/file-name path)))
        org-blocks (cond->> (map #(org-code doc %) (:blocks o)) index? rest)
        ;; #+header: :shebang is a first line in ldoc
        ldoc-blocks (map (fn [org b]
                           (let [added? (and (str/starts-with? (str (first b)) "#!") (not (str/starts-with? org "#!")))]
                             (ldoc-code known (if added? (rest b) b))))
                         (concat org-blocks (repeat "")) (:blocks l))
        ;; "@<<" is a literal "<<" in Lilac
        same? (fn [a b] (or (= a b) (= (str/replace a "@<<" "<<") b)))
        same (count (filter true? (map same? org-blocks ldoc-blocks)))
        ow (words (org-prose (:prose o)))
        lw (words (ldoc-prose known (:prose l)))]
    {:escaped (count (filter (fn [[a b]] (and (not= a b) (same? a b))) (map vector org-blocks ldoc-blocks)))
     :path path :blocks (count org-blocks) :same same
     :ok (= (count org-blocks) (count ldoc-blocks) same)
     :bad (remove (fn [[_ a b]] (same? a b)) (map vector (range) org-blocks ldoc-blocks))
     :words (count ow) :diffs (differences ow lw)}))

(let [archived? (fn [org] (fs/exists? (str ldoc-dir "/" (str/replace (str (fs/relativize org-dir org)) #"\.org$" "") ".ldoc")))
      results (pmap compare-doc (filter archived? (sort (map str (fs/glob org-dir "**.org")))))]
  (doseq [{:keys [path blocks same ok bad words diffs]} results]
    (println (format "%-55s %4d code blocks, %s; %6d words, %s" path blocks
                     (if ok "all the same" (str (- blocks same) " DIFFER")) words
                     (if (empty? diffs) "all the same" (str (count diffs) " places differ"))))
    (doseq [[i a b] (take 3 bad)]
      (let [[la lb] (first (remove (fn [[x y]] (= x y)) (map vector (concat (str/split-lines a) (repeat nil)) (str/split-lines b))))]
        (println "    block" i "org: " (pr-str la)) (println "    block" i "ldoc:" (pr-str lb))))
    (doseq [[a b] (take 40 diffs)]
      (println "    org: " (str/join " " (take 14 a)) "| ldoc:" (str/join " " (take 14 b)))))
  (println (count results) "documents," (reduce + (map :blocks results)) "code blocks," (reduce + (map :words results)) "words;"
           (count (filter :ok results)) "documents with the same code,"
           (reduce + (map :escaped results)) "blocks with a \"@<<\" that lost its \"@\"," (reduce + (map (comp count :diffs) results)) "places differ in the prose")
  (shutdown-agents)
  (System/exit (if (every? :ok results) 0 1)))
