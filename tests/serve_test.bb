#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.http-client :as http]
         '[babashka.process :as p]
         '[cheshire.core :as json]
         '[clojure.string :as str])

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))
(def workspace (str (fs/create-temp-dir {:prefix "ldoc-serve"})))
(def failures (atom 0))

(defn check [what want got]
  (when-not (= want got)
    (swap! failures inc)
    (println "FAILED:" what "\nwanted:" (pr-str want) "\ngot:   " (pr-str got))))

(defn write-file [name text]
  (fs/create-dirs (fs/parent (fs/path workspace name)))
  (spit (str workspace "/" name) text))

(defn start-page [text]
  (write-file "index.ldoc" (str "= Start\n.id 3fK9aLm2QxZ8vR1tB7nYc0\n\n" text "\n\n.contents\nguide/index.ldoc\n.end contents\n")))

(write-file "ldoc.toml" "name = \"Example\"\n")
(write-file "data.txt" "<b>")
(write-file "secret.txt" "secret")
(write-file "guide/index.ldoc" "= Guide\n.id 1aB2cD3eF4gH5iJ6kL7mN8\n\nSee <# file:../data.txt #>.\n")
(start-page "First.")

(def server (p/process [program "serve" "--port" "0"] {:dir workspace :err :inherit}))

(def address
  (let [out (java.io.BufferedReader. (java.io.InputStreamReader. (:out server)))]
    (some #(second (re-find #"The site is at (http://\S+)/" %)) (line-seq out))))

(defn fetch [path & [options]]
  (http/get (str address path) (merge {:throw false :timeout 10000 :client (http/client {:follow-redirects :never})} options)))

(defn ask [page after]
  (json/parse-string (:body (fetch "/.ldoc/changes" {:query-params {"page" page "after" (str after)}})) true))

(defn wait-for
  "Asks like a page, until the server has seen something new."
  [page after]
  (loop [left 50]
    (let [answer (ask page after)]
      (if (or (< after (:number answer)) (zero? left)) answer
        (do (Thread/sleep 100) (recur (dec left)))))))

(defn number-in [body] (parse-long (second (re-find #"let seen = (\d+);" body))))

(try
  (let [{:keys [status body headers]} (fetch "/")]
    (check "the start page" [200 "text/html; charset=utf-8" true true]
      [status (get headers "content-type") (str/includes? body "First.") (some? (number-in body))])
    (check "the pages on the disk have no script" false
      (str/includes? (slurp (str workspace "/site/index.html")) "<script")))
  (check "a directory" [302 "/guide/"]
    (let [r (fetch "/guide")] [(:status r) (get-in r [:headers "location"])]))
  (check "a linked file is plain text" [200 "text/plain; charset=utf-8" "<b>"]
    (let [r (fetch "/data.txt")] [(:status r) (get-in r [:headers "content-type"]) (:body r)]))
  (check "files outside of the site" [404 404]
    (map #(:status (fetch %)) ["/secret.txt" "/%2e%2e/secret.txt"]))

  (let [n (number-in (:body (fetch "/")))]
    (check "nothing has changed" {:number n :reload false :problem ""} (ask "/" n))

    (start-page "Second.")
    (let [answer (wait-for "/" n) m (:number answer)]
      (check "the page has changed" [true ""] [(:reload answer) (:problem answer)])
      (check "the new page" true (str/includes? (:body (fetch "/")) "Second."))
      (check "the other page is the same" false (:reload (ask "/guide/" n)))

      (start-page "<# nowhere #>")
      (let [answer (wait-for "/" m) k (:number answer)]
        (check "an error" [false true]
          [(:reload answer) (str/includes? (:problem answer) "index.ldoc:4:4: error[unknown-alias]")])
        (check "the last good page is still there" true (str/includes? (:body (fetch "/")) "Second."))

        (start-page "Second.")
        (check "the error is gone" [false ""] ((juxt :reload :problem) (wait-for "/" k))))))

  (let [n (:number (ask "/" 0))]
    (write-file "data.txt" "new")
    (wait-for "/" n)
    (check "a linked file has changed" "new" (:body (fetch "/data.txt"))))

  (let [port (parse-long (last (str/split address #":")))]
    (with-open [_ (java.net.Socket. "127.0.0.1" (int port))]
      (check "a browser that says nothing doesn't block the others" 200 (:status (fetch "/"))))
    (with-open [s (java.net.Socket. "127.0.0.1" (int port))]
      (.write (.getOutputStream s) (.getBytes "GET / HTTP/1.1\r\nHost: evil.example\r\n\r\n"))
      (check "another name for this computer" true (str/starts-with? (slurp (.getInputStream s)) "HTTP/1.1 403"))))
  (finally
    (p/destroy-tree server)
    (fs/delete-tree workspace)))

(println (if (zero? @failures) "all checks passed" (str @failures " checks failed")))
(System/exit (if (zero? @failures) 0 1))
