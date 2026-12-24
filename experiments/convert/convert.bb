#!/usr/bin/env bb
;; Throwaway converter from Lilac to ldoc.
;;
;;   bb convert.bb lilac.larc OUT   write each document of the archive below OUT
;;
;; It prints everything that it had to change or leave out. Run "ldoc fmt" and
;; "ldoc check" in OUT afterwards, and compare.bb to see that nothing got lost.
(require '[babashka.fs :as fs]
         '[cheshire.core :as json]
         '[clojure.string :as str])

(def archive (json/parse-string (slurp (first *command-line-args*))))
(def out-dir (second *command-line-args*))

(def ^:dynamic *doc* nil)
(def notes (atom []))
(defn note [& words]
  (swap! notes conj (str (:path *doc*) ": " (str/join " " words))))

;; Documents and IDs

(defn alias-of [path]
  (let [parts (str/split path #"/")
        name (last parts)]
    (cond (not= name "index") name
          (next parts) (last (butlast parts))
          :else "index")))

(def docs
  (into {} (for [[object {:strs [orgDoc]}] (get archive "objects")
                 :let [path (str/replace object #"\.lobj$" "")
                       oid (get orgDoc "oid")]]
             [oid {:oid oid :path path :alias (alias-of path)
                   :title (get-in orgDoc ["meta" "title"]) :cells (get orgDoc "cells")}])))

;; heading ID -> document ID
(def heading-doc (into {} (get archive "oidAliases")))

(def digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
(defn base62 [uuid]
  (loop [n (BigInteger. (str/replace uuid "-" "") 16) out ""]
    (if (= 22 (count out))
      out
      (let [[q r] (.divideAndRemainder n (BigInteger. "62"))]
        (recur q (str (nth digits (int r)) out))))))

;; The same heading gets the same new ID in every run.
(defn made-up-id [& parts]
  (base62 (str (java.util.UUID/nameUUIDFromBytes (.getBytes (str/join "\n" parts) "UTF-8")))))

(def used-aliases (atom #{}))
(defn doc-prefix [oid]
  (when (not= oid (:oid *doc*))
    (swap! used-aliases conj oid)
    (:alias (docs oid))))

;; "id:UUID::name", with the name in parentheses if it is a line label
(defn split-target [target]
  (let [[_ oid nm] (re-find #"^id:([^:]+)(?:::(.*))?$" target)]
    [oid (some-> nm (str/replace #"^\((.*)\)$" "$1"))]))

(defn target-of [{:strs [tag contents]}]
  (case tag
    "LinkTargetURI" contents
    "LinkTargetFilePath" (str "file:" (str/replace contents #"^file:" ""))
    (let [[oid nm] (split-target contents)]
      (cond nm (str (doc-prefix (get heading-doc oid oid)) "::" nm)
            (and (docs oid) (not= oid (:oid *doc*))) (doc-prefix oid)
            :else (base62 oid)))))

;; Inline markup. Prose becomes a list of pieces: [:text s] or [:element s].

(defn element [tag content]
  (let [signs (first (for [n (rest (range))
                           :let [signs (apply str (repeat n "#"))]
                           :when (not (str/includes? (str " " content " ") (str " " signs ">")))]
                       signs))]
    (str "<" signs tag " " content " " signs ">")))

(defn code [s] (if (str/includes? s "`") (element "code" s) (str "`" s "`")))

(defn escape [s]
  (-> s (str/replace "\\" "\\\\") (str/replace "`" "\\`") (str/replace "<#" "\\<#")))

(defn flat [pieces]
  (str/join (map (fn [[kind s]] (if (= kind :text) (escape s) s)) pieces)))

;; Emphasis can't start or end with a space, so the spaces move outside.
(defn emphasis [tag pieces]
  (let [[_ before s after] (re-find #"(?s)^(\s*)(.*?)(\s*)$" (flat pieces))]
    [[:text before] [:element (element tag s)] [:text after]]))

(declare pieces-of)

;; The name of a glossary term is its text, so a link in it must have one.
(def ^:dynamic *in-term* false)

(defn cite [n]
  (let [{:strs [cites]} (get-in *doc* [:citations n])
        s (str "[cite:" (str/join ";" (for [{:strs [id locator]} cites]
                                        (str "@" id (when locator (str " " (str/join " " locator)))))) "]")]
    (note "a citation became code:" s)
    [:element (code s)]))

(defn named-quote? [{:strs [tag contents]}]
  (when-let [[oid nm] (and (string? contents) (str/starts-with? contents "id:") (split-target contents))]
    (some #(and (= "CBlock" (get % "tag"))
                (= ["quote" nm] (map (get-in % ["contents" "meta"]) ["__block_type" "name"])))
          (when nm (:cells (docs (get heading-doc oid oid)))))))

(defn link [{:strs [target name]}]
  (cond
    (= "LinkTargetFootnote" (get target "tag"))
    [:element (element "fn" (get target "contents"))]

    ;; quotes have no names in ldoc
    (named-quote? target)
    (let [text (str/join (map #(get % "body") name))]
      (note "a link to a quote became text:" text)
      [:text text])

    :else
    (let [to (target-of target)
          text (str/join (map #(get % "body") name))
          braced (if (re-find #"[ {}]" to) (str "{" to "}") to)
          repeats? (or (and (not *in-term*) (= text to))
                       (str/blank? text) (= text (get target "contents"))
                       (and (str/includes? to "::") (= text (str/replace to #"^.*?::" ""))))]
      [:element (element "" (if repeats? braced
                                (str braced " " (flat (pieces-of (map (fn [t] {"tag" "PTokenStyledText" "contents" t}) name))))))])))

(def bold 1) (def italic 2) (def underline 4) (def verbatim 24)
(defn style-of [{:strs [tag contents]}] (if (= tag "PTokenStyledText") (get contents "style") 0))
(defn has? [token bit] (pos? (bit-and bit (style-of token))))

(defn piece [{:strs [tag contents] :as token}]
  (case tag
    "PTokenStyledText" (if (has? token verbatim)
                         [:element (code (get contents "body"))]
                         [:text (get contents "body")])
    "PTokenLink" (link (first contents))
    "PTokenMathFragment" [:element (element "eq" (str/trim (get contents "body")))]
    "PTokenCitation" (cite contents)))

(defn without [bit tokens] (map #(update-in % ["contents" "style"] bit-and-not bit) tokens))

(defn pieces-of [tokens]
  (mapcat (fn [group]
            (cond (has? (first group) bold) (emphasis "b" (pieces-of (without bold group)))
                  (has? (first group) italic) (emphasis "i" (pieces-of (without italic group)))
                  (has? (first group) underline)
                  (do (note "underlined text became italic:" (pr-str (get-in (first group) ["contents" "body"])))
                      (emphasis "i" (pieces-of (without underline group))))
                  :else (map piece group)))
          (partition-by (fn [t] (cond (has? t bold) :b (has? t italic) :i (has? t underline) :u :else :plain)) tokens)))

(defn prose [x] (pieces-of (get x "unProse")))

;; Prose gets one sentence per line.

(def abbreviation #"(?:e\.g|i\.e|etc|vs|Fig|cf)\.$")
(def mark "\u0001")

(defn sentences [pieces]
  (let [pieces (vec (remove (fn [[k s]] (and (= k :text) (= s ""))) pieces))
        ;; captions come word by word
        pieces (mapcat (fn [g] (if (= :text (ffirst g)) [[:text (str/join (map second g))]] g))
                       (partition-by first pieces))
        n (count pieces)
        marked (map-indexed
                (fn [i [kind s]]
                  (if (= kind :element)
                    s
                    (let [s (str/replace (escape s) #"([.?!:]?[.?!][)\"]*) +(?=[A-Z(\"0-9])" (str "$1" mark))]
                      (if (and (< (inc i) n) (re-find #"[.?!][)\"]* +$" s)
                               (not (re-find abbreviation (str/trimr s))))
                        (str (str/trimr s) mark)
                        s))))
                pieces)]
    (->> (str/split (str/join marked) (re-pattern mark))
         (reduce (fn [acc s] (if (and (seq acc) (re-find abbreviation (peek acc)))
                               (conj (pop acc) (str (peek acc) " " s))
                               (conj acc s))) [])
         (map str/trim)
         (remove str/blank?)
         vec)))

;; A line of prose must not look like anything else.
(defn guard [line]
  (if (re-find #"^(\.[a-z]|;|=+ |\||[-+] )" line) (str "\\" line) line))

(defn spaces [n] (apply str (repeat n " ")))
(defn prose-lines [pieces] (map guard (sentences pieces)))

;; Blocks

(defn quoted [s]
  (if (re-find #"[ \"=]" s)
    (str "\"" (-> s (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")) "\"")
    s))

(defn directive [name & words] (str "." (str/join " " (cons name (remove nil? words)))))
(defn setting [k v] (when v (str k "=" (quoted v))))

(defn caption-lines [caption]
  (let [ls (prose-lines (prose caption))]
    (when (seq ls) (concat [".caption"] ls [".end caption"]))))

(def literal #"<<[^<>\s](?:[^<>\n]*[^<>\s])?>>|\(ref:[^)\n]+\)")

;; A chunk with references can't hold a literal "<<x>>". So that text goes into a small chunk of
;; its own, which has refs=off.
(def literals (atom []))

(defn literal-reference [text]
  (when-not (some #{text} @literals) (swap! literals conj text))
  (str "<<literal " (inc (.indexOf @literals text)) ">>"))

(defn literal-chunks [before]
  (mapcat (fn [n text] ["" (str ".code txt name=\"literal " (inc n) "\" refs=off") text ".end code"])
          (iterate inc before) (drop before @literals)))

(defn body-text [tokens refs?]
  (str/join (for [{:strs [tag contents]} tokens]
              (case tag
                "BTokenString" contents
                ;; ldoc adds the blank line between two references on its own
                "BTokenPadding" ""
                "BTokenLinkTarget"
                (let [[oid nm] (split-target (get contents "contents"))]
                  (if (= "LinkTargetLineLabel" (get contents "tag"))
                    (str "(ref:" nm ")")
                    (do (when-not refs? (note "a reference in a block without references:" nm))
                        (str "<<" (doc-prefix (get heading-doc oid oid)) (when (not= (get heading-doc oid oid) (:oid *doc*)) "::") nm ">>"))))))))

;; the names of all blocks that some other block uses, as [document name]
(def used
  (set (for [{:keys [cells]} (vals docs) {:strs [tag contents]} cells
             :when (= tag "CBlock")
             {:strs [tag contents]} (get contents "body")
             :when (and (= tag "BTokenLinkTarget") (= "LinkTargetOid" (get contents "tag")))
             :let [[oid nm] (split-target (get contents "contents"))]]
         [(get heading-doc oid oid) nm])))

(defn code-block [{:strs [body meta]} lang]
  (let [strings (str/join "\n" (keep #(when (= "BTokenString" (get % "tag")) (get % "contents")) body))
        tokens? (some #(= "BTokenLinkTarget" (get % "tag")) body)
        off? (boolean (and (not tokens?) (or (= "off" (get meta "noweb")) (= "off" (get meta "line-label"))
                                             (re-find literal strings))))
        ;; ldoc has one switch, and refs=off is only needed if the text holds something to switch off
        off? (and off? (some? (re-find #"<<|\(ref:" strings)))
        before (count @literals)
        body (if tokens?
               (map (fn [t] (if (= "BTokenString" (get t "tag")) (update t "contents" str/replace #"<<[^<>\s](?:[^<>\n]*[^<>\s])?>>" literal-reference) t)) body)
               body)
        text (body-text body true)
        ;; Lilac drops an empty line at the end of a file, and ldoc doesn't
        text (if (get meta "tangle") (str/replace text #"\n\z" "") text)
        shebang (get meta "shebang")
        ;; Lilac adds the shebang to the file only, and not where another block uses this one
        apart? (and shebang (used [(:oid *doc*) (get meta "name")]))
        text (if (and shebang (not apart?)) (str shebang "\n" text) text)
        ends (first (remove (fn [e] (some #(= (str/trimr %) (str ".end " (or e "code"))) (str/split-lines text)))
                            [nil "SAMPLE" "OUTER"]))]
    (when (and tokens? (re-find #"\(ref:[^)\n]+\)" strings)) (note "text that looks like a label:" (get meta "name")))
    (when (< before (count @literals)) (note "a literal reference went into a chunk of its own:" (str/join " " (drop before @literals))))
    (when (= "tangle" (get meta "line-label")) (note "\":line-label tangle\" is lost:" (get meta "name")))
    (concat [(directive "code" lang (setting "name" (get meta "name")) (when-not apart? (setting "file" (get meta "tangle")))
                        (when (and shebang (not apart?)) "mode=755") (when (get meta "collapsed") "collapsed")
                        (when (get meta "hidden") "hidden") (when off? "refs=off") (setting "end" ends))
             text (str ".end " (or ends "code"))]
            (when apart?
              ["" (directive "code" lang (setting "file" (get meta "tangle")) "mode=755 collapsed")
               shebang (str "<<" (get meta "name") ">>") ".end code"])
            (literal-chunks before))))

(defn index-paths [{:strs [body]}]
  (concat [".contents"]
          (for [line (str/split-lines (body-text body false)) :when (seq line)]
            (if (str/ends-with? line ".org") (str/replace line #"\.org$" ".ldoc") (str line "/")))
          [".end contents"]))

(defn quote-block [{:strs [body]}]
  ;; A quote is plain text in the archive, so it keeps its lines, and Org markup in it stays as it is.
  (concat [".quote"] (map #(if (re-find #"^\s" %) (str/trim %) (guard (escape %))) (str/split-lines (body-text body false))) [".end quote"]))

(defn block [{:strs [meta] :as b}]
  (case (get meta "__block_type")
    "quote" (quote-block b)
    "example" (code-block b "txt")
    (if (and (= "index" (get meta "name")) (str/ends-with? (:path *doc*) "index"))
      (index-paths b)
      (code-block b (get meta "__src_language" "txt")))))

(defn table [{:strs [caption grid meta]}]
  (let [rows (sort-by key (group-by ffirst grid))
        ;; the archive marks a separator with a text that no document can hold
        separator? (fn [cells] (some #(= "horizontal-line\u0000" (get-in % [1 "unProse" 0 "contents" "body"])) cells))
        ;; an alignment cell, such as <c>, is another special text
        alignment (fn [p] (second (re-find #"^text-align-(.)\u0000$" (get-in p ["unProse" 0 "contents" "body"] ""))))
        cell (fn [[_ p]] (let [s (if-let [a (alignment p)] (str "<" a ">") (str/replace (str/join " " (sentences (prose p))) #"\s*\n\s*" " "))] (str/replace s #"(?<!\\)\|(?=[^`]*(?:`[^`]*`[^`]*)*$)" "\\\\|")))]
    (concat (caption-lines caption)
            [(directive "table" (setting "name" (get meta "name")))]
            (for [[_ cells] rows] (if (separator? cells) "|-" (str "| " (str/join " | " (map cell (sort-by (comp second first) cells))) " |")))
            [".end table"])))

(defn figure [{:strs [caption link meta]}]
  (concat (caption-lines caption)
          [(directive "figure" (quoted (get-in link ["target" "contents"])) (setting "name" (get meta "name"))
                      (setting "width" (get meta "width")) (setting "height" (get meta "height")))]))

(defn math [{:strs [body meta]}]
  (let [nm (or (get meta "name")
               (when-let [n (get meta "__equation_number")]
                 (note "a numbered equation had no name, so it got one: eq:" n)
                 (str "eq:" n)))]
    [(directive "math" (setting "name" nm)) body ".end math"]))

(def asides #{"note" "tip" "important" "warning" "caution"})

;; Cells. State: the open lists, outermost first; each is {:marker "-" or "+"}.
;; :pending is the start of an item that waits for its first paragraph.
;; :later holds what must wait for the end of the list, and :rich the open callouts.

(defn in-list [lists pending lines]
  (let [column (* 4 (count lists))]
    (map-indexed (fn [i l] (str (if (and pending (zero? i)) (str (spaces (- column 2)) pending " ") (spaces column)) l)) lines)))

(defn convert [cells]
  (loop [[{:strs [tag contents]} & more :as cells] cells, lists [], pending nil, later [], rich (), out []]
    (if (empty? cells)
      (concat out (mapcat #(concat % [""]) later))
      (let [add (fn [& ls] (concat out (apply concat ls) [""]))]
        (case tag
          "CListItem"
          (let [[lists pending out]
                (reduce (fn [[lists pending out] m]
                          (let [empty-item (fn [out] (if pending
                                                       (do (note "an empty list item got the text \"(empty)\"")
                                                           (concat out (in-list lists pending ["(empty)"]) [""]))
                                                       out))]
                            (case (if (map? m) (get m "tag") m)
                              ("LUnorderedStart" "LGlossaryGroupStart") [(conj lists "-") nil (empty-item out)]
                              "LOrderedStart" [(conj lists "+") nil (empty-item out)]
                              ("LItemStart" "LGlossaryItemStart") [lists (peek lists) out]
                              ("LItemEnd" "LGlossaryItemEnd") [lists nil (empty-item out)]
                              ("LUnorderedEnd" "LOrderedEnd" "LGlossaryGroupEnd") [(pop lists) nil out])))
                        [lists pending (doall out)] contents)]
            (if (and (empty? lists) (seq later))
              (recur more lists pending [] rich (doall (concat out (mapcat #(concat % [""]) later))))
              (recur more lists pending later rich (doall out))))

          "CParagraph"
          (let [ls (if (seq lists)
                     ;; "::" in an item that isn't a glossary item needs a backslash
                     (map #(str/replace % #"(?<=^| )::(?= |$)" "\\\\::") (prose-lines (prose contents)))
                     (prose-lines (prose contents)))]
            (recur more lists nil later rich (doall (add (in-list lists pending ls)))))

          "CGlossaryTerm"
          (let [term (str/trim (binding [*in-term* true] (flat (doall (prose (get contents "term"))))))
                [d & ds] (sentences (prose (get contents "definition")))]
            (recur more lists nil later rich (doall (add (in-list lists pending (cons (str term " :: " d) (map guard ds)))))))

          "CHeading"
          (let [{:strs [body level meta section]} contents
                title (str/join " " (sentences (prose body)))]
            (when-not (get meta "ID") (swap! notes conj :new-id))
            (recur more lists pending later rich
                   (doall (add [(str (apply str (repeat (inc level) "=")) " " title)
                                (str ".id " (if-let [id (get meta "ID")] (base62 id) (made-up-id (:oid *doc*) (pr-str section) title)))]))))

          "CRichBlock"
          (let [{:strs [marker meta]} contents
                kind (get meta "__rich_block_type")
                kind (if (or (nil? kind) (asides kind)) kind (do (note "a block of the kind" (pr-str kind) "became an aside") "aside"))]
            (if (= marker "RBStart")
              (recur more lists pending later (cons kind rich) (doall (concat out [(str "." kind)])))
              (recur more lists pending later (rest rich) (doall (concat (reverse (drop-while str/blank? (reverse out))) [(str ".end " (first rich)) ""])))))

          (let [ls (case tag
                     "CBlock" (block contents)
                     "CTable" (table contents)
                     "CFigure" (figure contents)
                     "CMathFragment" (if (seq lists) nil (math contents))
                     "CFootnote" (concat [(directive "footnote" (quoted (get contents "name")))] (prose-lines (prose (get contents "body"))) [".end footnote"])
                     "CCommand" (case (get contents "tag")
                                  "PrintGlossary" [(directive "print" "glossary" (when (get contents "contents") "site"))]
                                  "PrintBibliography" (do (note "the bibliography is left out") nil)))]
            (cond (and (seq lists) (= tag "CMathFragment"))
                  (do (note "an equation in a list became inline")
                      (recur more lists nil later rich (doall (add (in-list lists pending [(element "eq" (str/trim (get contents "body")))])))))
                  (seq lists)
                  (do (note "moved out of a list, below it:" tag)
                      (recur more lists pending (concat later [ls]) rich out))
                  (nil? ls) (recur more lists pending later rich out)
                  :else (recur more lists pending later rich (doall (add ls))))))))))

(defn document [doc]
  (binding [*doc* doc]
    (reset! used-aliases #{})
    (reset! literals [])
    (let [body (doall (convert (:cells doc)))
          aliases (sort (for [oid @used-aliases] (str ".alias " (:alias (docs oid)) " " (base62 oid))))]
      (str/replace (str/join "\n" (concat [(str "= " (escape (:title doc))) (str ".id " (base62 (:oid doc)))] aliases [""] body))
                   #"\n+$" "\n"))))

(let [clashes (filter (fn [[_ n]] (< 1 n)) (frequencies (map :alias (vals docs))))]
  (when (seq clashes) (println "aliases that stand for two documents:" (keys clashes))))
(doseq [doc (sort-by :path (vals docs))
        :let [doc (assoc doc :citations (get-in archive ["objects" (str (:path doc) ".lobj") "orgDoc" "citations"]))
              file (str out-dir "/" (:path doc) ".ldoc")]]
  (fs/create-dirs (fs/parent file))
  (spit file (document doc)))
(spit (str out-dir "/ldoc.toml") "")
(doseq [[n times] (frequencies (remove #{:new-id} @notes))] (println (if (= 1 times) n (str n " (" times " times)"))))
(println (count docs) "documents," (count (filter #{:new-id} @notes)) "headings got an ID")
