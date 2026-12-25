#!/usr/bin/env bb
;; Usage: bb bench/report.bb RESULTS HTML
(require '[babashka.fs :as fs]
         '[cheshire.core :as json]
         '[clojure.string :as str]
         '[hiccup2.core :as h])

(def results (json/parse-string (slurp (first *command-line-args*)) true))
(def all-threads (:threads results))
(def versions ["Cinch" "Rust"])

(defn row [project version threads step]
  (first (filter #(= [version threads step] [(:version %) (:threads %) [(:state %) (:command %)]])
                 (:rows project))))

(defn ms [project version threads step]
  (get-in (row project version threads step) [:passes :total]))

(defn ratio
  "How many times as fast Rust is."
  [project threads step]
  (/ (ms project "Cinch" threads step) (ms project "Rust" threads step)))

(defn show [x] (cond (nil? x) "" (string? x) x (integer? x) (format "%,d" x) (< x 10) (format "%.1f" (double x)) :else (format "%,.0f" (double x))))
(defn times [x] (str (format "%.1f" (double x)) "\u00d7"))
(defn median [xs] (nth (sort xs) (quot (count xs) 2)))

(defn table [heads rows]
  [:div.wide
   [:table
    [:thead [:tr (for [text heads] [:th text])]]
    [:tbody (for [[title & cells] rows] [:tr [:th title] (for [cell cells] [:td (show cell)])])]]])

(def legend
  [:p.legend [:span [:i.cinch] "Cinch"] [:span [:i.rust] "Rust"]])

(defn bars
  "One bar for each pair of a name and a ratio, starting from zero."
  [pairs]
  (let [most (apply max (map second pairs))]
    [:div.bars
     (for [[title x] pairs]
       [:div.bar {:title (str title ": Rust is " (times x) " as fast")}
        [:span.name title]
        [:span.track [:i.rust {:style (format "width:%.1f%%" (* 88 (/ x (double most))))}] [:b (times x)]]])]))

(defn lines
  "A line for each version. `scale` turns a value into a number between 0 and 1."
  [{:keys [title xs ticks y-of scale tick-text value-text]}]
  (let [left 56 top 14 width 560 height 250
        x-at (fn [i] (+ left 20 (* i (/ (- width 40) (max 1 (dec (count xs)))))))
        y-at (fn [v] (+ top (* height (- 1 (scale v)))))
        [low high] (sort-by #(y-of % (last xs)) versions)
        apart (max 0 (- 16 (- (y-at (y-of low (last xs))) (y-at (y-of high (last xs))))))
        shift {low (/ apart 2) high (- (/ apart 2))}]
    [:svg {:viewBox (str "0 0 " (+ left width 70) " " (+ top height 34)) :role "img" :aria-label title}
     (for [t ticks]
       [:g [:line.grid {:x1 left :x2 (+ left width) :y1 (y-at t) :y2 (y-at t)}]
        [:text.tick {:x (- left 8) :y (+ 4 (y-at t)) :text-anchor "end"} (tick-text t)]])
     (for [[i x] (map-indexed vector xs)]
       [:text.tick {:x (x-at i) :y (+ top height 22) :text-anchor "middle"} (show x)])
     (for [version versions
           :let [points (map-indexed (fn [i x] [(x-at i) (y-at (y-of version x)) x]) xs)
                 [end-x end-y] (last points)]]
       [:g {:class (str/lower-case version)}
        [:polyline {:points (str/join " " (map (fn [[x y]] (str (double x) "," (double y))) points))}]
        (for [[x y value] points]
          [:g [:circle {:cx x :cy y :r 4.5}]
           [:circle.target {:cx x :cy y :r 16}
            [:title (str version ", " (show value) ": " (value-text (y-of version value)))]]])
        [:text.end {:x (+ end-x 12) :y (+ 4 end-y (shift version))} version]])]))

(defn section [title text & content]
  (into [:section [:h2 title] [:p text]] content))

(defn comparison
  "A table with both versions for some steps of some projects."
  [first-head projects threads steps]
  (table (into [first-head] (mapcat (fn [[state command]] [(str command (when (= state "first") ", first build") ", Cinch") "Rust" "Ratio"]) steps))
    (for [project projects]
      (into [(:project project)]
        (mapcat (fn [step] [(ms project "Cinch" threads step) (ms project "Rust" threads step)
                            (times (ratio project threads step))])
                steps)))))

(defn summary []
  (let [projects (mapcat val (:parts results))
        ratios (fn [threads] (for [project projects command ["tangle" "weave"]
                                   :when (row project "Rust" threads ["again" command])]
                               (ratio project threads ["again" command])))
        tile (fn [threads label]
               (let [found (ratios threads)]
                 [:div.tile [:span label] [:strong (times (median found))]
                  [:span "from " (times (apply min found)) " to " (times (apply max found))]]))]
    [:div.tiles
     (tile 1 "Speed of Rust compared to Cinch, one thread")
     (tile all-threads (str "Speed of Rust compared to Cinch, " all-threads " threads"))
     [:div.tile [:span "Size of the program"]
      [:strong (format "%.1f MB" (/ (get-in results [:programs :Rust]) 1e6))]
      [:span (format "Cinch: %.1f MB" (/ (get-in results [:programs :Cinch]) 1e6))]]]))

(defn slower
  "A sentence about the projects for which Rust is slower."
  []
  (let [found (distinct (for [project (mapcat val (:parts results)) threads [1 all-threads] command ["check" "tangle" "weave"]
                              :when (and (row project "Rust" threads ["again" command]) (< (ratio project threads ["again" command]) 0.95))]
                          (str (:project project) (when (parse-long (:project project)) " documents") " (" threads (if (= threads 1) " thread" " threads") ")")))]
    [:p (if (seq found)
          (str "Cinch is faster for these projects: " (str/join ", " found) ".")
          "Rust isn't slower for any project.")]))

(defn sizes [projects]
  (let [step ["again" "weave"]
        by-name (into {} (map (juxt :documents identity) projects))
        y-of (fn [version n] (ms (by-name n) version all-threads step))
        log (fn [x] (Math/log10 x))
        most (log (apply max (map #(y-of "Cinch" %) (keys by-name))))
        ticks (take-while #(<= (log %) (+ 0.3 most)) [1 10 100 1000 10000])]
    (section "How the time grows with the project"
      (str "The time in milliseconds for weaving a project that is up to date, with " all-threads
           " threads, by the number of documents. Each line of the grid is ten times the one below.")
      legend
      (lines {:title "Time for weaving, by number of documents" :xs (sort (keys by-name)) :ticks ticks
              :y-of y-of :scale #(/ (max 0 (log %)) (+ 0.1 most)) :tick-text show
              :value-text #(str (show %) " ms")})
      [:h3 "Up to date, " all-threads " threads"]
      (comparison "Documents" projects all-threads [["again" "check"] ["again" "tangle"] step])
      [:h3 "Up to date, one thread"]
      (comparison "Documents" projects 1 [["again" "check"] ["again" "tangle"] step])
      [:h3 "The first build, " all-threads " threads"]
      (comparison "Documents" projects all-threads [["first" "tangle"] ["first" "weave"]]))))

(defn kinds [projects]
  (section "Which content makes the difference"
    (str "How many times as fast Rust is at weaving projects with only one kind of content, with one thread."
         " A longer bar means that Cinch is further behind.")
    (bars (sort-by (comp - second) (map (juxt :project #(ratio % 1 ["again" "weave"])) projects)))
    [:h3 "One thread"]
    (comparison "Kind" projects 1 [["again" "check"] ["again" "tangle"] ["again" "weave"]])
    [:h3 all-threads " threads"]
    (comparison "Kind" projects all-threads [["again" "check"] ["again" "tangle"] ["again" "weave"]])))

(defn threads [[project]]
  (let [step ["again" "weave"]
        counts (sort (distinct (map :threads (:rows project))))
        gain (fn [version n] (/ (ms project version 1 step) (ms project version n step)))
        most (Math/ceil (apply max (for [v versions n counts] (gain v n))))]
    (section "What more threads bring"
      (str "How many times as fast each version weaves 1000 documents, compared to itself with one thread.")
      legend
      (lines {:title "Gain from threads" :xs counts :ticks (range 0 (inc most)) :y-of gain
              :scale #(/ % most) :tick-text #(str (long %) "\u00d7") :value-text times})
      (comparison "Threads"
        (for [n counts]
          {:project (str n) :rows (map #(assoc % :threads 0) (filter #(= n (:threads %)) (:rows project)))})
        0 [["again" "tangle"] step]))))

(defn passes [project]
  (let [names [:find :read :parse :index :graph :plans :check :files (keyword "linked files") :site :pages :write :total]
        cell (fn [step version threads pass] (get-in (row project version threads step) [:passes pass]))
        rows (fn [step passes]
               (for [pass passes]
                 (into [(name pass)]
                   (mapcat (fn [n] (let [c (cell step "Cinch" n pass) r (cell step "Rust" n pass)]
                                     [c r (if (< 0 r) (times (/ c r)) "")]))
                           [1 all-threads]))))]
    (section "Where the time goes"
      "The passes for 1000 documents that are up to date, in milliseconds."
      (table ["Pass" "Cinch, 1 thread" "Rust" "Ratio" (str "Cinch, " all-threads " threads") "Rust" "Ratio"]
        (concat (rows ["again" "weave"] names)
                (map #(assoc % 0 "tangle (only in ldoc tangle)") (rows ["again" "tangle"] [:tangle])))))))

(defn memory [projects]
  (when (get-in (first projects) [:memory :Rust])
    (section "Memory"
      (str "The most memory that each version needs for weaving, in MB, with " all-threads " threads.")
      (table ["Documents" "Size of the documents" "Cinch" "Rust"]
        (for [{:keys [project bytes memory]} projects]
          [project (format "%.2f" (/ bytes 1e6)) (:Cinch memory) (:Rust memory)])))))

(defn method []
  (section "How we measured"
    (str (:processor results) ", " all-threads " threads. " (:date results) ", commit " (:commit results) ".")
    [:p "Every number is the median of three to five runs. The two versions take turns. "
     "The time goes from starting the program until it ends. "
     "For every project, we checked that both versions make the same files."]))

(let [parts (:parts results)
      style (slurp (str (fs/path (fs/parent *file*) "report.css")))
      page [:html {:lang "en"}
            [:head [:meta {:charset "utf-8"}]
             [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
             [:title "ldoc in Cinch and in Rust"]
             [:style (h/raw style)]]
            [:body
             [:h1 "ldoc in Cinch and in Rust"]
             (summary)
             (slower)
             (some-> (:sizes parts) sizes)
             (some-> (:kinds parts) kinds)
             (some-> (:threads parts) threads)
             (some-> (:threads parts) first passes)
             (some-> (:sizes parts) memory)
             (method)]]]
  (spit (second *command-line-args*) (str "<!DOCTYPE html>\n" (h/html page)))
  (println "The report is in" (second *command-line-args*)))
