(require '[babashka.fs :as fs]
         '[clojure.string :as str])

(defn decode [s]
  (-> (java.net.URLDecoder/decode (str/replace s "+" "%2B") "UTF-8")
      (str/replace "&#34;" "\"") (str/replace "&quot;" "\"") (str/replace "&#39;" "'")
      (str/replace "&lt;" "<") (str/replace "&gt;" ">") (str/replace "&amp;" "&")))

(defn tags-of [html]
  (for [[_ close name attributes] (re-seq #"<(/?)([a-zA-Z][a-zA-Z0-9]*)((?:\s+[a-z-]+(?:=\"[^\"]*\")?)*)\s*>" html)]
    {:name name
     :close (= close "/")
     :attributes (into {} (for [[_ k v] (re-seq #"([a-z-]+)=\"([^\"]*)\"" attributes)] [k (decode v)]))}))

(defn page-facts [file]
  (let [html (slurp (str file))
        tags (tags-of html)
        opened (remove :close tags)]
    {:tags tags
     :stray (count (re-seq #"<(?![/!a-zA-Z])" html))
     :ids (keep #(get-in % [:attributes "id"]) opened)
     :links (mapcat #(vals (select-keys (:attributes %) ["href" "src"])) opened)}))

(def empty-tags #{"meta" "link" "img" "br" "hr"})

(defn nesting-problems [tags]
  (loop [[t & more] tags open []]
    (cond
      (nil? t) (when (seq open) [(str "not closed: " (str/join " " open))])
      (empty-tags (:name t)) (recur more open)
      (not (:close t)) (if (and (= "p" (peek open)) (#{"p" "div" "ul" "ol" "dl" "pre" "table" "figure"} (:name t)))
                         [(str "a " (:name t) " inside of a p")]
                         (recur more (conj open (:name t))))
      (= (:name t) (peek open)) (recur more (pop open))
      :else [(str "</" (:name t) "> closes " (or (peek open) "nothing"))])))

(defn site-problems [dir]
  (let [pages (into {} (for [f (fs/glob dir "**.html")] [(str (fs/relativize dir f)) (page-facts f)]))
        ids (update-vals pages (comp set :ids))]
    (vec
     (for [[page {:keys [tags links stray] page-ids :ids}] (sort-by key pages)
           problem
           (concat
            (nesting-problems tags)
            (when (pos? stray) ["a < that isn't escaped"])
            (for [[id n] (frequencies page-ids) :when (> n 1)] (str "the id " id " is there " n " times"))
            (for [link (distinct links)
                  :when (not (re-find #"^[a-z]+:" link))
                  :let [[path anchor] (str/split link #"#" 2)
                        target (if (str/blank? path) page
                                   (str (fs/normalize (fs/path (or (fs/parent page) "") path))))]
                  :when (not (and (fs/regular-file? (fs/path dir target))
                                  (or (nil? anchor) (contains? (get ids target #{}) anchor))))]
              (str "a link to " link " leads nowhere")))]
       (str page ": " problem)))))
