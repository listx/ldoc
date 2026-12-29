;;; ldoc-mode-tests.el --- Tests for ldoc-mode  -*- lexical-binding: t; -*-

(require 'ert)
(require 'ldoc-mode)

(defun ldoc-tests-lines (&rest lines)
  "Return LINES as one text."
  (mapconcat (lambda (line) (concat line "\n")) lines))

(defun ldoc-tests-seen ()
  "Return the lines of this buffer as they are on the screen."
  (font-lock-ensure)
  (let ((position (point-min)) (parts nil))
    (while (< position (point-max))
      (let ((next (next-char-property-change position (point-max)))
            (display (get-char-property position 'display)))
        (unless (invisible-p position)
          (push (if (stringp display) display (buffer-substring-no-properties position next)) parts))
        (setq position next)))
    (split-string (apply #'concat (nreverse parts)) "\n" t)))

(defmacro ldoc-tests-with-project (&rest body)
  "Run BODY in the document one.ldoc of a small project."
  (declare (indent 0))
  `(let ((directory (file-name-as-directory (make-temp-file "ldoc" t))))
     (unwind-protect
         (progn
           (with-temp-file (concat directory "ldoc.toml"))
           (with-temp-file (concat directory "one.ldoc") (insert ldoc-tests-one))
           (with-temp-file (concat directory "two.ldoc") (insert ldoc-tests-two))
           (find-file (concat directory "one.ldoc"))
           ,@body)
       (dolist (buffer (buffer-list))
         (when (string-prefix-p directory (or (buffer-file-name buffer) ""))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory directory t))))

(defconst ldoc-tests-one
  "= One
.id 1111111111111111111111
.alias two 2222222222222222222222

It has <#b bold <##i and italic ##> text #>, `code` and <# 3333333333333333333333 #>.

== First
.id 1111111111111111111112

See <# two::f:greet the greeting #>, <# ::main #> or <# 9999999999999999999999 #>.

.code sh name=main
<<two::f:greet>>
== not a heading
.end code

=== Inside
.id 1111111111111111111113

  - An item.

== Second
.id 1111111111111111111114
")

(defconst ldoc-tests-two
  "= Two
.id 2222222222222222222222

== The `other` one
.id 3333333333333333333333

.code sh name=f:greet
echo '<<f:greet>>' # (ref:hello)
.end code
")

(ert-deftest ldoc-headings ()
  (ldoc-tests-with-project
    (should (equal (mapcar #'car (ldoc--imenu)) '("One" "1 First" "1.1 Inside" "2 Second")))))

(ert-deftest ldoc-markup ()
  (ldoc-tests-with-project
    (let ((ldoc-heading-bullet "#") (ldoc-item-bullet "*"))
      (let ((lines (ldoc-tests-seen)))
        (dolist (line '("# One"
                        "It has bold and italic text, code and The other one."
                        "See the greeting, main or 9999999999999999999999."
                        "# 1.1 Inside"
                        "  * An item."))
          (should (member line lines)))))
    (goto-char (point-min))
    (search-forward "9999")
    (should (memq 'ldoc-broken-link (ensure-list (get-text-property (point) 'face))))))

(ert-deftest ldoc-escape ()
  (with-temp-buffer
    (insert "Write \\<#b or C:\\\\temp, but `\\n`.\n")
    (ldoc-mode)
    (should (equal (ldoc-tests-seen) '("Write <#b or C:\\temp, but \\n.")))))

(ert-deftest ldoc-term ()
  (with-temp-buffer
    (insert (ldoc-tests-lines "  - an `a :: b` term :: What it means." "" "  - No \\:: term."))
    (ldoc-mode)
    (font-lock-ensure)
    (cl-flet ((bold-p (text)
                (goto-char (point-min))
                (search-forward text)
                (memq 'bold (ensure-list (get-text-property (match-beginning 0) 'face)))))
      (should (bold-p "an"))
      (should (bold-p "term ::"))
      (should-not (bold-p "What"))
      (should-not (bold-p "No")))))

(ert-deftest ldoc-directive ()
  (with-temp-buffer
    (insert (ldoc-tests-lines ".code sh name=\"a file=b\" file=x.sh mode=755" "ls" ".end code"
                              ".table name=tbl:x" ".end table" ".figure a.svg name=fig:a" ".unknown name=x"
                              ".code"))
    (ldoc-mode)
    (let ((ldoc-open-corner "/") (ldoc-close-corner "\\"))
      (should (equal (ldoc-tests-seen)
                     '("/ sh  \"a file=b\"  x.sh mode=755" "ls" "\\" "/ table  tbl:x" "\\"
                       "figure a.svg  fig:a" ".unknown name=x" ".code")))
      (goto-char (point-min))
      (search-forward ".end table")
      (ldoc--after-command)
      (let ((lines (ldoc-tests-seen)))
        (should (member ".end table" lines))
        (should (member "figure a.svg  fig:a" lines))))))

(defconst ldoc-tests-table
  (ldoc-tests-lines ".table"
                    "| Name | Meaning |"
                    "|-"
                    "| `x|y` |    a \\| b |"
                    "||<#b bold #>      |"
                    "| long | See <# 3333333333333333333333 the parser #>. |"
                    "| not closed, and very long indeed"
                    ".end table"))

(ert-deftest ldoc-table ()
  (with-temp-buffer
    (insert ldoc-tests-table)
    (ldoc-mode)
    (should (equal (butlast (cdr (ldoc-tests-seen)))
                   '("| Name | Meaning         |"
                     "|------|-----------------|"
                     "| x|y  | a | b           |"
                     "|      |bold             |"
                     "| long | See the parser. |"
                     "| not closed, and very long indeed")))
    (should (equal (buffer-substring-no-properties (point-min) (point-max)) ldoc-tests-table))))

(ert-deftest ldoc-table-editing ()
  (with-temp-buffer
    (insert ldoc-tests-table)
    (ldoc-mode)
    (ldoc-tests-seen)
    (goto-char (point-min))
    (search-forward "Name")
    (insert " of it")
    (should (member "| long       | See the parser. |" (ldoc-tests-seen)))
    (search-forward "the par")
    (ldoc--after-command)
    (let ((lines (ldoc-tests-seen)))
      (should (member "| Name of it | Meaning         |" lines))
      (should (member "| long       | See <# 3333333333333333333333 the parser #>. |" lines)))))

(ert-deftest ldoc-table-source ()
  (with-temp-buffer
    (insert ldoc-tests-table)
    (ldoc-mode)
    (ldoc-toggle-markup)
    (should (equal (string-join (ldoc-tests-seen) "\n") (string-trim-right ldoc-tests-table))))
  (with-temp-buffer
    (insert (ldoc-tests-lines ".code txt end=X" ".table" "| a | b |" "| long | c |" ".end table" ".end X"))
    (ldoc-mode)
    (should (member "| a | b |" (ldoc-tests-seen)))))

(ert-deftest ldoc-new-heading ()
  (ldoc-tests-with-project
    (let ((ldoc-heading-bullet "#"))
      (ldoc-tests-seen)
      (ldoc--after-command)
      (goto-char (point-min))
      (search-forward "== First")
      (beginning-of-line)
      (insert "== New\n\n")
      (ldoc--after-command)
      (let ((lines (ldoc-tests-seen)))
        (dolist (line '("# 1 New" "# 2 First" "# 2.1 Inside" "# 3 Second"))
          (should (member line lines)))))))

(ert-deftest ldoc-shown-marks ()
  (ldoc-tests-with-project
    (cl-flet ((seen-p (text)
                (ldoc--after-command)
                (seq-some (lambda (line) (string-search text line)) (ldoc-tests-seen))))
      (ldoc-tests-seen)
      (goto-char (point-min))
      (search-forward "It ")
      (insert "really ")
      (search-forward "`co")
      (should (seen-p "text, `code` and The"))
      (insert "mmon co")
      (should (seen-p "text, `common code` and The"))
      (goto-char (point-min))
      (should (seen-p "text, common code and The")))))

(ert-deftest ldoc-search ()
  (ldoc-tests-with-project
    (ldoc-tests-seen)
    (goto-char (point-min))
    (isearch-mode t)
    (isearch-yank-string "two::f:greet")
    (ldoc--after-command)
    (should isearch-success)
    (should (member "See <# two::f:greet the greeting #>, main or 9999999999999999999999."
                    (ldoc-tests-seen)))
    (isearch-exit)))

(ert-deftest ldoc-folding ()
  (ldoc-tests-with-project
    (let ((ldoc-heading-bullet "#") (this-command 'ldoc-cycle-buffer) (last-command nil))
      (ldoc-cycle-buffer)
      (should (equal (ldoc-tests-seen) '("# One" "# 1 First" "# 2 Second")))
      (setq last-command 'ldoc-cycle-buffer)
      (ldoc-cycle-buffer)
      (should (equal (ldoc-tests-seen) '("# One" "# 1 First" "# 1.1 Inside" "# 2 Second")))
      (ldoc-cycle-buffer)
      (should (member "== not a heading" (ldoc-tests-seen)))
      (goto-char (point-min))
      (search-forward "== First")
      (ldoc-cycle)
      (should-not (member "== not a heading" (ldoc-tests-seen)))
      (should (member "# 2 Second" (ldoc-tests-seen))))))

(ert-deftest ldoc-follow ()
  (pcase-dolist (`(,link ,file ,line)
                 '(("<# 33333" "two.ldoc" "== The `other` one")
                   ("<# two::f:greet" "two.ldoc" ".code sh name=f:greet")
                   ("<# ::main" "one.ldoc" ".code sh name=main")
                   ("<<two::f:greet" "two.ldoc" ".code sh name=f:greet")
                   ("two 2222" "two.ldoc" "= Two")
                   (" or <# 9999" "one.ldoc" ".code sh name=main")))
    (ldoc-tests-with-project
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward link)
      (goto-char (match-beginning 0))
      (let ((start (point)))
        (ldoc-follow-link)
        (should (equal (buffer-name) file))
        (should (equal (buffer-substring-no-properties (point) (line-end-position)) line))
        (xref-go-back)
        (should (equal (list (buffer-name) (point)) (list "one.ldoc" start))))))
  (ldoc-tests-with-project
    (font-lock-ensure)
    (search-forward "<# 9999")
    (should-error (ldoc-follow-link) :type 'user-error)))

(ert-deftest ldoc-source-at-point ()
  (ldoc-tests-with-project
    (font-lock-ensure)
    (cl-flet ((source-at (text)
                (goto-char (point-min))
                (search-forward text)
                (goto-char (match-beginning 0))
                (run-hook-with-args-until-success 'eldoc-documentation-functions #'ignore)))
      (should (equal (source-at "greeting") "<# two::f:greet the greeting #>"))
      (should (equal (source-at "33333") "<# 3333333333333333333333 #>"))
      (should-not (source-at "It has"))
      (should (equal (source-at "sh name") ".code sh name=main"))
      (ldoc--after-command)
      (should-not (source-at "sh name")))))

(ert-deftest ldoc-renamed ()
  (ldoc-tests-with-project
    (should (equal (ldoc--title "3333333333333333333333") "The other one"))
    (with-temp-file (concat directory "three.ldoc")
      (insert (ldoc-tests-lines "= Three" ".id 9999999999999999999999")))
    (ldoc--refresh (ldoc--root))
    (should (equal (ldoc--title "9999999999999999999999") "Three"))
    (delete-file (concat directory "three.ldoc"))
    (ldoc--refresh (ldoc--root))
    (should-not (ldoc--title "9999999999999999999999"))))

(ert-deftest ldoc-refs-off ()
  (with-temp-buffer
    (insert (ldoc-tests-lines ".code sh" "<<name>>" ".end code" ".code sh refs=off" "<<name>>" ".end code"))
    (ldoc-mode)
    (goto-char (point-min))
    (search-forward "<<")
    (should (equal (ldoc--target-at (point)) "::name"))
    (search-forward "<<")
    (should-not (ldoc--target-at (point)))))

(ert-deftest ldoc-format ()
  (ldoc-tests-with-project
    (let ((ldoc-program (getenv "LDOC")))
      (goto-char (point-max))
      (insert "\n== Third\n")
      (ldoc-format)
      (goto-char (point-min))
      (should (re-search-forward (concat "^== Third\n\\.id " ldoc--id-regexp "$") nil t))
      (insert "\nThis is <#b not closed.\n")
      (should-error (ldoc-format) :type 'user-error))))
