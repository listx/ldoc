;;; ldoc-mode.el --- Major mode for ldoc documents  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))

;;; Code:

(require 'cl-lib)
(require 'outline)
(require 'seq)
(require 'subr-x)
(require 'xref)

(defgroup ldoc nil "Writing ldoc documents." :group 'text)

(defcustom ldoc-program "ldoc" "The ldoc program." :type 'string)

(defcustom ldoc-number-headings t "Whether to show the number of each heading." :type 'boolean)

(defcustom ldoc-hide-markup t "Whether to hide the marks around bold text, links and so on." :type 'boolean)

(defcustom ldoc-heading-bullet "\N{BLACK SQUARE}" "What to show for the `=' signs of a heading." :type 'string)

(defcustom ldoc-item-bullet "\N{BLACK CIRCLE}" "What to show for the `-' of a list item." :type 'string)

(defcustom ldoc-open-corner "\N{BOX DRAWINGS LIGHT ARC DOWN AND RIGHT}"
  "What to show at the start of a chunk, a table and so on." :type 'string)

(defcustom ldoc-close-corner "\N{BOX DRAWINGS LIGHT ARC UP AND RIGHT}"
  "What to show at the end of a chunk, a table and so on." :type 'string)

(defcustom ldoc-language-modes
  '(("c" . c-mode) ("clojure" . clojure-mode) ("elisp" . emacs-lisp-mode) ("js" . js-mode)
    ("json" . js-json-mode) ("makefile" . makefile-gmake-mode) ("make" . makefile-gmake-mode)
    ("sh" . sh-mode) ("bash" . sh-mode) ("toml" . conf-toml-mode) ("html" . html-mode))
  "The major modes for the languages of chunks.
Any other language LANG uses `LANG-mode', if there is one."
  :type '(alist :key-type string :value-type function))

(defface ldoc-title '((t :inherit outline-1 :height 1.2)) "The title of a document.")

(defface ldoc-id '((t :inherit shadow)) "IDs and metadata.")

(defface ldoc-directive '((t :inherit font-lock-preprocessor-face)) "Lines with a directive.")

(defface ldoc-name '((t :inherit font-lock-function-name-face)) "Names of chunks, tables and so on.")

(defface ldoc-block '((((background dark)) :background "#222222" :extend t)
                      (t :background "#f3f3f3" :extend t))
  "The body of a chunk.")

(defface ldoc-code '((t :inherit font-lock-constant-face)) "Code within a line.")

(defface ldoc-math '((t :inherit font-lock-string-face)) "Math within a line.")

(defface ldoc-table '((t :inherit fixed-pitch)) "The rows of a table.")

(defface ldoc-broken-link '((t :inherit (warning link))) "A link to an ID that nothing has.")

(cl-defstruct ldoc-block start body end language refs)

(cl-defstruct ldoc-heading start level number title id)

(defconst ldoc--heading-regexp "^\\(=+\\) \\(.*\\)$")

(defconst ldoc--reference-regexp "<<\\([^ >\n]\\(?:.*?[^ \n]\\)??\\)>>")

(defconst ldoc--id-regexp "[0-9A-Za-z]\\{22\\}")

(defvar-local ldoc--shape nil "The result of `ldoc--shape' and the tick that it belongs to.")

(defun ldoc--shape ()
  "Return the blocks and headings of this buffer, from memory if nothing changed."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql tick (car ldoc--shape))
      (setq ldoc--shape (cons tick (ldoc--scan))))
    (cdr ldoc--shape)))

(defun ldoc--scan ()
  "Return the verbatim blocks and the headings of this buffer, as two vectors."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search nil) (counts (make-vector 32 0)) blocks headings)
        (while (re-search-forward "^\\(?:\\(=+\\) \\(.*\\)\\|\\.\\(code\\|math\\)\\(?: .*\\)?\\)$" nil t)
          (if (match-beginning 1)
              (push (ldoc--scan-heading counts) headings)
            (push (ldoc--scan-block) blocks)))
        (cons (vconcat (nreverse blocks)) (vconcat (nreverse headings)))))))

(defun ldoc--scan-heading (counts)
  "Return the heading that was just matched, and count it in COUNTS."
  (let* ((start (match-beginning 0))
         (level (min 31 (- (match-end 1) (match-beginning 1))))
         (title (match-string-no-properties 2)))
    (cl-incf (aref counts level))
    (cl-loop for deeper from (1+ level) below 32 do (aset counts deeper 0))
    (make-ldoc-heading
     :start start :level level :title title
     :number (mapconcat (lambda (n) (number-to-string (aref counts n))) (number-sequence 2 level) ".")
     :id (save-excursion
           (forward-line 1)
           (and (looking-at (concat "\\.id \\(" ldoc--id-regexp "\\)[ \t]*$"))
                (match-string-no-properties 1))))))

(defun ldoc--scan-block ()
  "Return the verbatim block that was just matched, and move behind it."
  (let* ((start (match-beginning 0))
         (body (min (point-max) (1+ (match-end 0))))
         (kind (match-string-no-properties 3))
         (line (match-string-no-properties 0))
         (language (and (equal kind "code") (cadr (split-string line " " t))))
         (refs (and language (not (equal (ldoc--setting "refs" line) "off"))))
         (end (or (ldoc--setting "end" line) kind)))
    (if (re-search-forward (concat "^\\.end " (regexp-quote end) "[ \t]*$") nil t)
        (make-ldoc-block :start start :body body :end (match-beginning 0)
                         :language language :refs refs)
      (goto-char (point-max))
      (make-ldoc-block :start start :body body :end (point-max) :language language :refs refs))))

(defun ldoc--setting (key line)
  "Return the value of the setting KEY in the directive LINE."
  (and (string-match (concat " " key "=\\(?:\"\\(\\(?:[^\"\\]\\|\\\\.\\)*\\)\"\\|\\([^ \"]+\\)\\)") line)
       (or (match-string 2 line)
           (replace-regexp-in-string "\\\\\\(.\\)" "\\1" (match-string 1 line)))))

(defun ldoc--last-before (vector key position)
  "Return the last element of VECTOR whose KEY is at most POSITION."
  (let ((low 0) (high (length vector)))
    (while (< low high)
      (let ((middle (/ (+ low high) 2)))
        (if (<= (funcall key (aref vector middle)) position)
            (setq low (1+ middle))
          (setq high middle))))
    (and (> low 0) (aref vector (1- low)))))

(defun ldoc--block-at (position)
  "Return the verbatim block whose body holds POSITION."
  (let ((block (ldoc--last-before (car (ldoc--shape)) #'ldoc-block-body position)))
    (and block (< position (ldoc-block-end block)) block)))

(defun ldoc--heading-at (position)
  "Return the heading that starts at POSITION."
  (let ((heading (ldoc--last-before (cdr (ldoc--shape)) #'ldoc-heading-start position)))
    (and heading (= position (ldoc-heading-start heading)) heading)))

(defun ldoc--refs-at-p (position)
  "Return whether chunk references mean something at POSITION."
  (let ((block (ldoc--block-at position)))
    (and block (ldoc-block-refs block))))

(defun ldoc--outline-search (&optional bound move backward looking-at)
  "Find a heading for `outline-search-function', but not one inside of code."
  (if looking-at
      (and (ldoc--heading-at (point)) (looking-at ldoc--heading-regexp))
    (let (found)
      (while (and (not found)
                  (if backward
                      (re-search-backward ldoc--heading-regexp bound (if move 'move t))
                    (re-search-forward ldoc--heading-regexp bound (if move 'move t))))
        (setq found (save-match-data (ldoc--heading-at (match-beginning 0)))))
      (and found t))))

(defun ldoc--outline-level ()
  "Return the level of the heading that was just matched."
  (- (match-end 1) (match-beginning 1)))

(defun ldoc--at-heading-p ()
  "Return whether point is on the line of a heading."
  (ldoc--heading-at (line-beginning-position)))

(defun ldoc-cycle ()
  "Fold the section at point, show its headings, or show all of it."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (outline-cycle)))

(defvar-local ldoc--folded nil "How much of the buffer `ldoc-cycle-buffer' showed last.")

(defun ldoc-cycle-buffer ()
  "Show only the top sections, then all the headings, then everything."
  (interactive)
  (setq ldoc--folded (pcase (and (eq last-command this-command) ldoc--folded)
                       ('nil 'top) ('top 'headings) (_ nil)))
  (pcase ldoc--folded
    ('top (outline-hide-sublevels 2) (message "Top sections"))
    ('headings (outline-show-all)
               (outline-hide-region-body (point-min) (point-max))
               (message "All headings"))
    (_ (outline-show-all) (message "Everything"))))

(defun ldoc--reveal ()
  "Unfold the sections around point."
  (when (outline-invisible-p)
    (save-excursion
      (ignore-errors
        (outline-back-to-heading t)
        (outline-show-entry)
        (while (outline-invisible-p)
          (outline-up-heading 1 t)
          (outline-show-entry)
          (outline-show-children))))
    (when (outline-invisible-p) (outline-show-all))))

(cl-defstruct ldoc-file stamp ids)

(defvar ldoc--projects (make-hash-table :test #'equal)
  "The `ldoc-file' of each path, in a table for each project's directory.")

(defvar ldoc--targets (make-hash-table :test #'equal)
  "The (PATH . TITLE) of each ID, in a table for each project's directory.")

(defvar-local ldoc--root nil "The directory of this document's project.")

(defun ldoc--root ()
  "Return the directory of the project that this document belongs to."
  (or ldoc--root
      (setq ldoc--root (expand-file-name (or (locate-dominating-file default-directory "ldoc.toml")
                                             default-directory)))))

(defun ldoc--documents (root)
  "Return the paths of all documents under ROOT."
  (if (file-exists-p (expand-file-name "ldoc.toml" root))
      (directory-files-recursively
       root "\\`[^.].*\\.ldoc\\'" nil
       (lambda (directory) (not (string-prefix-p "." (file-name-nondirectory directory)))))
    (directory-files root t "\\`[^.].*\\.ldoc\\'")))

(defun ldoc--ids-in-buffer ()
  "Return a list of (ID . TITLE) for the headings of this buffer."
  (seq-keep (lambda (heading)
              (and (ldoc-heading-id heading)
                   (cons (ldoc-heading-id heading) (ldoc--plain (ldoc-heading-title heading)))))
            (cdr (ldoc--scan))))

(defun ldoc--plain (text)
  "Return TEXT without the marks of its markup."
  (let ((element "<\\(#+\\)\\([a-z]*\\) \\(.*?\\) \\1>") (last nil))
    (while (not (equal text last))
      (setq last text
            text (replace-regexp-in-string element "\\3" text t)))
    (replace-regexp-in-string "\\\\\\([[:punct:]]\\)" "\\1" (string-replace "`" "" text))))

(defun ldoc--refresh (root)
  "Read the documents under ROOT that changed since the last time."
  (let ((old (gethash root ldoc--projects)) (changed nil)
        (new (make-hash-table :test #'equal)))
    (dolist (path (ldoc--documents root))
      (let* ((stamp (file-attribute-modification-time (file-attributes path)))
             (file (and old (gethash path old))))
        (unless (and file (equal stamp (ldoc-file-stamp file)))
          (setq changed t
                file (make-ldoc-file :stamp stamp
                                     :ids (with-temp-buffer
                                            (ignore-errors (insert-file-contents path))
                                            (ldoc--ids-in-buffer)))))
        (puthash path file new)))
    (when (or changed (null old) (/= (hash-table-count old) (hash-table-count new)))
      (puthash root new ldoc--projects)
      (let ((targets (make-hash-table :test #'equal)))
        (maphash (lambda (path file)
                   (dolist (id (ldoc-file-ids file))
                     (puthash (car id) (cons path (cdr id)) targets)))
                 new)
        (puthash root targets ldoc--targets)))))

(defun ldoc--find-id (id &optional refresh)
  "Return (PATH . TITLE) for ID.  With REFRESH, look for changed documents first."
  (let ((root (ldoc--root)))
    (when (or refresh (not (gethash root ldoc--targets)))
      (ldoc--refresh root))
    (gethash id (gethash root ldoc--targets))))

(defun ldoc--own-heading (id)
  "Return the heading of this buffer that has the ID."
  (seq-find (lambda (heading) (equal id (ldoc-heading-id heading))) (cdr (ldoc--shape))))

(defun ldoc--alias (name)
  "Return the ID that the alias NAME stands for in this document."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search nil)
            (limit (if (> (length (cdr (ldoc--shape))) 1)
                       (ldoc-heading-start (aref (cdr (ldoc--shape)) 1))
                     (point-max))))
        (and (re-search-forward (concat "^\\.alias " (regexp-quote name) " \\(" ldoc--id-regexp "\\)") limit t)
             (match-string-no-properties 1))))))

(defun ldoc--title (target)
  "Return the text to show for a link to TARGET that has none of its own.
Return nil if there is no such document or heading."
  (cond
   ((string-match "\\`\\(?:https?\\|mailto\\|file\\|commit\\):[^:]" target) target)
   ((string-match "\\`\\(.*?\\)::\\(.*\\)\\'" target) (match-string 2 target))
   (t (let ((id (or (ldoc--alias target) target)))
        (if-let* ((heading (ldoc--own-heading id)))
            (ldoc--plain (ldoc-heading-title heading))
          (cdr (ldoc--find-id id)))))))

(defun ldoc--target-at (position)
  "Return the target of the link or the chunk reference at POSITION."
  (or (get-text-property position 'ldoc-target)
      (and (ldoc--refs-at-p position)
           (save-excursion
             (goto-char position)
             (let ((end (line-end-position)) found)
               (beginning-of-line)
               (while (and (not found) (re-search-forward ldoc--reference-regexp end t))
                 (when (<= (match-beginning 0) position (1- (match-end 0)))
                   (setq found (match-string-no-properties 1))))
               (and found (if (string-search "::" found) found (concat "::" found))))))
      (save-excursion
        (goto-char position)
        (beginning-of-line)
        (and (looking-at (concat "\\.alias [^ \n]+ \\(" ldoc--id-regexp "\\)"))
             (not (ldoc--block-at position))
             (match-string-no-properties 1)))))

(defun ldoc--name-regexp (name)
  "Return a regexp for the places that can define NAME."
  (let ((name (regexp-quote name)))
    (concat "^\\.[a-z]+ .*\\bname=\\(?:" name "\\|\"" name "\"\\)\\(?: \\|$\\)"
            "\\|^\\.footnote " name "[ \t]*$"
            "\\|^ *- " name " ::\\(?: \\|$\\)"
            "\\|(ref:" name ")")))

(defun ldoc--goto-name (name)
  "Move to the definition of NAME in this buffer.
Return whether there is one."
  (let ((case-fold-search nil) (start (point)))
    (goto-char (point-min))
    (let (found)
      (while (and (not found) (re-search-forward (ldoc--name-regexp name) nil t))
        (setq found (if (eq (char-before) ?\))
                        (ldoc--refs-at-p (match-beginning 0))
                      (not (ldoc--block-at (match-beginning 0))))))
      (if found (beginning-of-line) (goto-char start))
      found)))

(defun ldoc--locate (target)
  "Return a marker for TARGET, which is an ID, an alias, or either with a name."
  (pcase-let* ((`(,document ,name)
                (if (string-match "\\`\\(.*?\\)::\\(.*\\)\\'" target)
                    (list (match-string 1 target) (match-string 2 target))
                  (list target nil)))
               (id (and (not (string-empty-p document)) (or (ldoc--alias document) document)))
               (buffer (cond ((or (null id) (ldoc--own-heading id)) (current-buffer))
                             ((ldoc--find-id id t) (find-file-noselect (car (ldoc--find-id id))))
                             (t (user-error "Nothing has the ID or alias \"%s\"" document)))))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (cond (name (unless (ldoc--goto-name name)
                        (user-error "There is nothing with the name \"%s\" in %s" name (buffer-name))))
                ((ldoc--own-heading id) (goto-char (ldoc-heading-start (ldoc--own-heading id))))
                (t (user-error "Nothing has the ID \"%s\"" id)))
          (point-marker))))))

(defun ldoc-follow-link (&optional event)
  "Follow the link at point, or at the mouse EVENT.
If there is none, follow the nearest one before point in the same line.
`xref-go-back' goes back."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event) (mouse-set-point event))
  (let ((target (or (cl-loop for position downfrom (point) to (line-beginning-position)
                             thereis (ldoc--target-at position))
                    (user-error "There is no link here"))))
    (cond
     ((string-match "\\`\\(?:https?\\|mailto\\):[^:]" target) (browse-url target))
     ((string-match "\\`file:\\([^:].*\\)" target) (find-file (match-string 1 target)))
     ((string-match "\\`commit:\\([^:].*\\)" target) (ldoc--show-commit (match-string 1 target)))
     (t (let ((place (ldoc--locate target)))
          (xref-push-marker-stack)
          (ldoc--show place))))))

(defun ldoc--show (place)
  "Go to the marker PLACE, and unfold what is around it."
  (switch-to-buffer (marker-buffer place))
  (unless (<= (point-min) place (point-max)) (widen))
  (goto-char place)
  (ldoc--reveal))

(declare-function magit-show-commit "magit-diff")
(defun ldoc--show-commit (commit)
  "Show COMMIT with Magit."
  (if (fboundp 'magit-show-commit)
      (magit-show-commit commit)
    (user-error "Showing the commit %s needs Magit" commit)))

(defun ldoc--source-at-point (&rest _)
  "Return the source of the link or the directive at point, for ElDoc."
  (cond
   ((get-text-property (point) 'ldoc-target)
    (buffer-substring-no-properties
     (previous-single-property-change (1+ (point)) 'ldoc-target nil (point-min))
     (next-single-property-change (point) 'ldoc-target nil (point-max))))
   ((and (eq (char-after (line-beginning-position)) ?.)
         (get-text-property (point) 'ldoc-element)
         (not (ldoc--marks-shown-p (point))))
    (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))

(defun ldoc--xref-backend () "Let `xref-find-definitions' follow links." 'ldoc)

(cl-defmethod xref-backend-identifier-at-point ((_ (eql 'ldoc)))
  (ldoc--target-at (point)))

(cl-defmethod xref-backend-identifier-completion-table ((_ (eql 'ldoc)))
  nil)

(cl-defmethod xref-backend-definitions ((_ (eql 'ldoc)) target)
  (let ((place (ldoc--locate target)))
    (list (xref-make target (xref-make-buffer-location (marker-buffer place) (marker-position place))))))

(defun ldoc--choose-heading ()
  "Ask for a heading of the project, and return its ID."
  (let ((root (ldoc--root)) (choices (make-hash-table :test #'equal)))
    (ldoc--refresh root)
    (maphash (lambda (id place)
               (puthash (format "%s  (%s)" (cdr place) (file-relative-name (car place) root)) id choices))
             (gethash root ldoc--targets))
    (gethash (completing-read "Heading: " choices nil t) choices)))

(defun ldoc-insert-link ()
  "Choose a heading of the project by its title, and insert a link to it."
  (interactive)
  (insert "<# " (ldoc--choose-heading) " #>"))

(defun ldoc-goto-heading ()
  "Choose a heading of the project by its title, and go there."
  (interactive)
  (let ((place (ldoc--locate (ldoc--choose-heading))))
    (xref-push-marker-stack)
    (ldoc--show place)))

(defconst ldoc--keywords
  '((ldoc--fontify-blocks) (ldoc--fontify-lines) (ldoc--fontify-inline) (ldoc--fontify-headings)
    (ldoc--fontify-tables))
  "The functions that color a document, in this order.")

(defvar-local ldoc--shown nil "The markers around the element whose marks are shown.")

(defvar font-lock-beg)

(defvar font-lock-end)

(defun ldoc--extend-region ()
  "Let a block, a table or a comment always be colored as a whole."
  (let ((start font-lock-beg) (end font-lock-end))
    (dolist (position (list font-lock-beg (max (point-min) (1- font-lock-end))))
      (when-let* ((block (ldoc--block-at position)))
        (setq font-lock-beg (min font-lock-beg (ldoc-block-start block))
              font-lock-end (max font-lock-end (ldoc-block-end block))))
      (when-let* ((table (ldoc--table-at position)))
        (setq font-lock-beg (min font-lock-beg (car table))
              font-lock-end (max font-lock-end (cdr table)))))
    (save-excursion
      (goto-char font-lock-beg)
      (unless (ldoc--block-at (point))
        (while (and (not (bobp)) (save-excursion (forward-line -1) (looking-at-p ".")))
          (forward-line -1))
        (when (looking-at-p ";") (setq font-lock-beg (point)))))
    (not (and (= start font-lock-beg) (= end font-lock-end)))))

(defun ldoc--prose-p (position)
  "Return whether markup means something at POSITION."
  (not (or (ldoc--block-at position)
           (save-excursion (goto-char position) (beginning-of-line) (looking-at-p "[.;]")))))

(defun ldoc--put (start end &rest properties)
  "Add PROPERTIES to the text from START to END.
A `face' is added to the faces that the text has already."
  (when-let* ((face (plist-get properties 'face)))
    (add-face-text-property start end face)
    (setq properties (cl-loop for (key value) on properties by #'cddr
                              unless (eq key 'face) append (list key value))))
  (add-text-properties start end properties))

(defun ldoc--hide (start end &optional instead)
  "Hide the marks from START to END, or show the text INSTEAD of them."
  (put-text-property start end 'ldoc-seen (or instead ""))
  (unless (ldoc--marks-shown-p start)
    (if instead
        (put-text-property start end 'display instead)
      (put-text-property start end 'invisible 'ldoc-markup))))

(defun ldoc--marks-shown-p (position)
  "Return whether the marks at POSITION are meant to be seen."
  (or (not ldoc-hide-markup)
      (and ldoc--shown (<= (car ldoc--shown) position) (< position (cdr ldoc--shown)))))

(defun ldoc--mark-element (start end)
  "Remember that the text from START to END is one element."
  (unless (get-text-property start 'ldoc-element)
    (put-text-property start end 'ldoc-element (list t))))

(defun ldoc--element-at (position)
  "Return the start and the end of the element at POSITION, or nil."
  (and (get-text-property position 'ldoc-element)
       (cons (previous-single-property-change (1+ position) 'ldoc-element nil (point-min))
             (next-single-property-change position 'ldoc-element nil (point-max)))))

(defun ldoc--fontify-blocks (limit)
  "Color the bodies of the verbatim blocks from point to LIMIT."
  (let ((position (point)) block)
    (while (< position limit)
      (setq block (ldoc--block-at position))
      (if (null block)
          (setq position (or (cl-loop for next across (car (ldoc--shape))
                                      when (> (ldoc-block-body next) position)
                                      return (ldoc-block-body next))
                             limit))
        (ldoc--fontify-block block)
        (setq position (max (1+ position) (ldoc-block-end block))))))
  nil)

(defun ldoc--fontify-block (block)
  "Color the body of BLOCK as its language does it, and the references in it."
  (let ((start (ldoc-block-body block)) (end (ldoc-block-end block)))
    (when-let* ((mode (ldoc--language-mode (ldoc-block-language block))))
      (ldoc--copy-colors mode start end))
    (add-face-text-property start end 'ldoc-block t)
    (goto-char start)
    (when (ldoc-block-refs block)
      (while (re-search-forward (concat ldoc--reference-regexp "\\|(ref:[^)\n]+)") end t)
        (put-text-property (match-beginning 0) (match-end 0) 'face
                           (list (if (match-beginning 1) 'link 'ldoc-name) 'ldoc-block))))))

(defun ldoc--language-mode (language)
  "Return the major mode for LANGUAGE, or nil."
  (when language
    (let ((mode (or (cdr (assoc language ldoc-language-modes)) (intern (concat language "-mode")))))
      (and (fboundp mode) mode))))

(defun ldoc--copy-colors (mode start end)
  "Give the text from START to END the colors that it has in MODE."
  (let ((text (buffer-substring-no-properties start end)) (target (current-buffer)))
    (with-current-buffer (get-buffer-create (format " *ldoc %s*" mode))
      (let ((inhibit-modification-hooks nil) (inhibit-message t))
        (erase-buffer)
        (insert text)
        (unless (eq major-mode mode)
          (ignore-errors (delay-mode-hooks (funcall mode))))
        (ignore-errors (font-lock-ensure)))
      (let ((position (point-min)))
        (while (< position (point-max))
          (let ((next (next-single-property-change position 'face nil (point-max)))
                (face (get-text-property position 'face)))
            (when face
              (put-text-property (+ start position -1) (+ start next -1) 'face face target))
            (setq position next)))))))

(defun ldoc--fontify-lines (limit)
  "Color the directives, comments, list items and tables from point to LIMIT."
  (while (< (point) limit)
    (unless (ldoc--block-at (point))
      (cond
       ((looking-at "\\.\\(?:id\\|date\\|tags\\|alias\\|draft\\|heading-depth\\|list-depth\\|pad\\)\\_>.*")
        (ldoc--put (match-beginning 0) (match-end 0) 'face 'ldoc-id))
       ((looking-at "\\.[a-z].*")
        (ldoc--fontify-directive (match-beginning 0) (match-end 0)))
       ((looking-at ";.*\\(?:\n.+\\)*")
        (ldoc--put (match-beginning 0) (match-end 0) 'face 'font-lock-comment-face)
        (goto-char (match-end 0)))
       ((looking-at " +\\([-+]\\) ")
        (ldoc--put (match-beginning 1) (match-end 1) 'face 'font-lock-builtin-face)
        (when (eq (char-after (match-beginning 1)) ?-)
          (put-text-property (match-beginning 1) (match-end 1) 'display ldoc-item-bullet)))
       ((looking-at "|.*")
        (add-face-text-property (match-beginning 0) (match-end 0) 'ldoc-table t))))
    (forward-line 1))
  nil)

(defconst ldoc--environments
  '("math" "table" "quote" "aside" "note" "tip" "important" "warning" "caution"
    "tabs" "tab" "caption" "fragment" "footnote" "contents")
  "The directives that open an environment, other than `.code'.")

(defun ldoc--fontify-directive (start end)
  "Color the directive from START to END, and hide its syntax."
  (looking-at "\\.\\([a-z]+\\)")
  (let* ((kind (match-string-no-properties 1))
         (words (match-end 0))
         (block (ldoc--last-before (car (ldoc--shape)) #'ldoc-block-start start))
         (opens (or (member kind ldoc--environments) (and (equal kind "code") (< words end))))
         (known (and (or opens (member kind '("end" "figure" "use" "print")))
                     (< end (point-max)))))
    (ldoc--put start end 'face 'ldoc-directive)
    (when known
      (ldoc--mark-element start (1+ end))
      (cond ((equal kind "end") (ldoc--hide start end ldoc-close-corner))
            ((equal kind "code") (ldoc--hide start (1+ words) (concat ldoc-open-corner " ")))
            (opens (ldoc--hide start (1+ start) (concat ldoc-open-corner " ")))
            (t (ldoc--hide start (1+ start)))))
    (goto-char words)
    (while (re-search-forward " \\(?:\\([a-z]+\\)=\\)?\\(\"\\(?:[^\"\\\n]\\|\\\\.\\)*\"\\|[^ \n]+\\)" end t)
      (let ((key (match-string-no-properties 1)))
        (when (equal key "name")
          (put-text-property (match-beginning 2) (match-end 2) 'face 'ldoc-name))
        (when (and known (member key '("name" "file")))
          (ldoc--hide (match-beginning 0) (match-beginning 2) "  "))))
    (when (and block (memq start (list (ldoc-block-start block) (ldoc-block-end block))))
      (add-face-text-property start (min (point-max) (1+ end)) 'ldoc-block t))))

(defun ldoc--fontify-inline (limit)
  "Color the markup within lines from point to LIMIT."
  (while (< (point) limit)
    (when (ldoc--prose-p (point))
      (let ((end (min limit (line-end-position))))
        (save-excursion (ldoc--fontify-line end))
        (ldoc--fontify-term end)))
    (forward-line 1))
  nil)

(defun ldoc--fontify-line (end)
  "Color the markup from point to END, which is in the same line."
  (let ((case-fold-search nil))
    (while (re-search-forward "\\\\[[:punct:]]\\|`\\([^`\n]*\\)`\\|<\\(#+\\)\\([a-z]*\\) " end t)
      (cond
       ((match-beginning 1)
        (ldoc--put (match-beginning 0) (match-end 0) 'face 'ldoc-code)
        (ldoc--mark-element (match-beginning 0) (match-end 0))
        (ldoc--hide (match-beginning 0) (match-beginning 1))
        (ldoc--hide (match-end 1) (match-end 0)))
       ((match-beginning 2)
        (ldoc--fontify-element (match-beginning 0) (match-end 0) end
                               (match-string-no-properties 2) (match-string-no-properties 3)))
       (t
        (ldoc--mark-element (match-beginning 0) (match-end 0))
        (ldoc--hide (match-beginning 0) (1+ (match-beginning 0))))))))

(defun ldoc--fontify-term (end)
  "Color the term up to END, if the line at point is an item of a glossary."
  (when (looking-at " +- ")
    (let ((start (match-end 0)) (found nil))
      (goto-char start)
      (while (and (not found) (re-search-forward " \\(::\\)\\(?: \\|$\\)" end t))
        (unless (get-text-property (match-beginning 1) 'ldoc-element)
          (setq found t)
          (ldoc--put start (match-beginning 0) 'face 'bold)
          (ldoc--put (match-beginning 1) (match-end 1) 'face 'ldoc-id))))))

(defun ldoc--fontify-element (start content end signs tag)
  "Color the element from START, whose CONTENT has to close before END.
SIGNS and TAG are what it starts with."
  (goto-char content)
  (when (search-forward (concat " " signs ">") end t)
    (let* ((close (match-beginning 0)) (after (match-end 0))
           (face (pcase tag ("b" 'bold) ("i" 'italic) ("code" 'ldoc-code) ((or "m" "eq") 'ldoc-math)
                        ("" nil) (_ 'ldoc-name))))
      (ldoc--mark-element start after)
      (cond
       ((equal tag "") (ldoc--fontify-link start content close after))
       (t (ldoc--put content close 'face face)
          (ldoc--hide start content)
          (ldoc--hide close after)
          (when (member tag '("b" "i"))
            (goto-char content)
            (ldoc--fontify-line close))))
      (goto-char after))))

(defvar ldoc-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-2] #'ldoc-follow-link)
    (define-key map [follow-link] 'mouse-face)
    map)
  "What the mouse does on a link.")

(defun ldoc--fontify-link (start content close after)
  "Color the link from START to AFTER, with its CONTENT up to CLOSE."
  (goto-char content)
  (when (looking-at "{\\([^}\n]*\\)}\\|[^ \n]+")
    (let* ((target (or (match-string-no-properties 1) (match-string-no-properties 0)))
           (target-end (min close (match-end 0)))
           (own-text (< target-end close))
           (title (ldoc--title target)))
      (ldoc--put start after 'face (if title 'link 'ldoc-broken-link)
                 'ldoc-target target 'mouse-face 'highlight 'keymap ldoc-link-map
                 'help-echo (if title (format "%s\n%s" title target) (format "Not found: %s" target)))
      (ldoc--hide start content)
      (ldoc--hide close after)
      (cond
       (own-text (ldoc--hide content (1+ target-end))
                 (goto-char (1+ target-end))
                 (ldoc--fontify-line close))
       (title (ldoc--hide content close title))))))

(defun ldoc--fontify-headings (limit)
  "Color the headings from point to LIMIT, and show their numbers."
  (while (re-search-forward ldoc--heading-regexp limit t)
    (when-let* ((heading (ldoc--heading-at (match-beginning 0)))
                (level (ldoc-heading-level heading)))
      (add-face-text-property (match-beginning 0) (match-end 0)
                              (if (= level 1) 'ldoc-title
                                (intern (format "outline-%d" (1+ (mod (- level 2) 8)))))
                              t)
      (put-text-property (match-beginning 0) (match-beginning 2) 'display (ldoc--heading-prefix heading))))
  nil)

(defun ldoc--heading-prefix (heading)
  "Return what to show for the signs in front of the title of HEADING."
  (concat ldoc-heading-bullet " "
          (and ldoc-number-headings (> (ldoc-heading-level heading) 1)
               (concat (ldoc-heading-number heading) " "))))

(defun ldoc--table-at (position)
  "Return the start and the end of the rows of the table at POSITION, or nil."
  (save-excursion
    (goto-char position)
    (beginning-of-line)
    (when (and (eq (char-after) ?|) (not (ldoc--block-at (point))))
      (while (and (zerop (forward-line -1)) (eq (char-after) ?|)))
      (when (looking-at-p "\\.table\\(?: \\|$\\)")
        (forward-line 1)
        (let ((start (point)))
          (while (eq (char-after) ?|) (forward-line 1))
          (cons start (point)))))))

(defun ldoc--fontify-tables (limit)
  "Line up the cells of the tables from point to LIMIT."
  (while (and ldoc-hide-markup (re-search-forward "^|" limit t))
    (if-let* ((table (ldoc--table-at (match-beginning 0))))
        (progn (ldoc--align-table (car table) (cdr table))
               (goto-char (cdr table)))
      (forward-line 1)))
  nil)

(defun ldoc--align-table (start end)
  "Line up the cells of the table whose rows are from START to END."
  (let (rows widths)
    (goto-char start)
    (while (< (point) end)
      (unless (looking-at-p "|-")
        (when-let* ((cells (ldoc--cells)))
          (push cells rows)
          (setq widths (cl-loop for (_ from to _) in cells
                                for rest = widths then (cdr rest)
                                collect (max (ldoc--width from to) (or (car rest) 0)) into most
                                finally return (append most (cdr rest))))))
      (forward-line 1))
    (dolist (cells rows) (ldoc--align-row cells widths))
    (goto-char start)
    (while (and widths (re-search-forward "^|-.*" end t))
      (ldoc--put (match-beginning 0) (match-end 0) 'face 'ldoc-id
                 'display (concat "|" (mapconcat (lambda (width) (make-string (+ width 2) ?-)) widths "|")
                                  "|")))))

(defun ldoc--cells ()
  "Return the cells of the row at point, as lists (START FROM TO END).
The text is from FROM to TO, and the bars are in front of START and at END.
Return nil if there is no bar at the end of the row."
  (save-excursion
    (let ((line-end (line-end-position)) (start (1+ (point))) cells)
      (goto-char start)
      (while (search-forward "|" line-end t)
        (unless (get-text-property (1- (point)) 'ldoc-element)
          (let* ((end (1- (point)))
                 (to (save-excursion (goto-char end) (skip-chars-backward " \t" start) (point)))
                 (from (save-excursion (goto-char start) (skip-chars-forward " \t" to) (point))))
            (push (list start from to end) cells)
            (setq start (point)))))
      (and (string-blank-p (buffer-substring-no-properties start line-end))
           (nreverse cells)))))

(defun ldoc--width (start end &optional now)
  "Return the width of the text from START to END with its marks hidden.
With NOW, count those marks that are shown at the moment."
  (let ((width 0))
    (while (< start end)
      (let ((next (next-single-property-change start 'ldoc-seen nil end))
            (seen (get-text-property start 'ldoc-seen)))
        (cl-incf width (string-width (if (and seen (not (and now (ldoc--marks-shown-p start))))
                                         seen
                                       (buffer-substring-no-properties start next))))
        (setq start next)))
    width))

(defun ldoc--align-row (cells widths)
  "Fill up the CELLS of a row on the screen to the WIDTHS of the columns."
  (ldoc--put (1- (caar cells)) (caar cells) 'face 'ldoc-id)
  (cl-loop
   for (start from to end) in cells
   for width in widths
   for before = (max 0 (- from start 1))
   for missing = (- (+ width 2) (- (ldoc--width start end t) before))
   for after = (min (max 0 (- missing)) (max 0 (- end to 1)))
   do
   (put-text-property start (+ start before) 'display "")
   (put-text-property (- end after) end 'display "")
   (ldoc--put end (1+ end) 'face 'ldoc-id)
   (when (> missing 0)
     (put-text-property end (1+ end) 'display (concat (make-string missing ?\s) "|")))))

(defvar-local ldoc--outline nil "The levels and the blocks that the buffer was last colored with.")

(defun ldoc--after-command ()
  "Update the numbers of the headings, and show the marks around point."
  (unless (eql (buffer-chars-modified-tick) (car ldoc--shape))
    (ldoc--update-numbers))
  (ldoc--update-shown))

(defun ldoc--update-numbers ()
  "Color the buffer again if a heading or a block came or went."
  (let ((outline (cons (mapcar #'ldoc-heading-level (cdr (ldoc--shape)))
                       (mapcar #'ldoc-block-language (car (ldoc--shape))))))
    (unless (equal outline ldoc--outline)
      (when ldoc--outline (font-lock-flush))
      (setq ldoc--outline outline))))

(defun ldoc--editing-p ()
  "Return whether the user is typing, as far as we can tell."
  (or (not (bound-and-true-p evil-local-mode))
      (memq (bound-and-true-p evil-state) '(insert replace emacs))))

(defun ldoc--update-shown ()
  "Show the marks of the element at point, and hide those of the last one."
  (let ((wanted (and ldoc-hide-markup (or isearch-mode (ldoc--editing-p))))
        (position (if isearch-mode (min (point) (or isearch-other-end (point))) (point))))
    (unless (and wanted ldoc--shown
                 (<= (car ldoc--shown) position) (< position (cdr ldoc--shown)))
      (when ldoc--shown
        (ldoc--color-again (car ldoc--shown) (cdr ldoc--shown))
        (set-marker (car ldoc--shown) nil)
        (set-marker (cdr ldoc--shown) nil)
        (setq ldoc--shown nil))
      (when-let* ((element (and wanted (ldoc--element-at position))))
        (setq ldoc--shown (cons (copy-marker (car element)) (copy-marker (cdr element))))
        (ldoc--color-again (car element) (cdr element))))))

(defun ldoc--color-again (start end)
  "Color the text from START to END again, before it's drawn."
  (font-lock-flush start end)
  (font-lock-ensure start end))

(defun ldoc--search-filter (start end)
  "Return whether Isearch may stop at the text from START to END."
  (let ((buffer-invisibility-spec (remq 'ldoc-markup buffer-invisibility-spec)))
    (isearch-filter-visible start end)))

(defun ldoc-toggle-markup ()
  "Hide or show the marks around bold text, links and so on."
  (interactive)
  (setq-local ldoc-hide-markup (not ldoc-hide-markup))
  (font-lock-flush))

(defun ldoc-format ()
  "Format this document with \"ldoc fmt\", which also gives new headings an ID."
  (interactive)
  (let ((source (current-buffer)) (errors (make-temp-file "ldoc")))
    (unwind-protect
        (with-temp-buffer
          (let ((output (current-buffer)))
            (if (eql 0 (with-current-buffer source
                         (save-restriction
                           (widen)
                           (call-process-region nil nil ldoc-program nil (list output errors) nil "fmt" "-"))))
                (with-current-buffer source
                  (save-restriction (widen) (replace-region-contents (point-min) (point-max) output)))
              (erase-buffer)
              (insert-file-contents errors)
              (user-error "%s" (string-trim (buffer-string))))))
      (delete-file errors))))

(defun ldoc--imenu ()
  "Return the headings for Imenu."
  (mapcar (lambda (heading)
            (cons (string-trim (concat (ldoc-heading-number heading) " "
                                       (ldoc--plain (ldoc-heading-title heading))))
                  (ldoc-heading-start heading)))
          (cdr (ldoc--shape))))

(defun ldoc--when (test command)
  "Return a key binding for COMMAND that only exists where TEST returns non-nil."
  `(menu-item "" ,command :filter ,(lambda (command) (and (funcall test) command))))

(defun ldoc--at-link-p () "Return whether point is on a link." (ldoc--target-at (point)))

(defvar-keymap ldoc-mode-map
  :doc "The keys of `ldoc-mode'."
  "TAB" (ldoc--when #'ldoc--at-heading-p #'ldoc-cycle)
  "<tab>" (ldoc--when #'ldoc--at-heading-p #'ldoc-cycle)
  "<backtab>" #'ldoc-cycle-buffer
  "C-c C-o" #'ldoc-follow-link
  "C-c C-l" #'ldoc-insert-link
  "C-c C-j" #'ldoc-goto-heading
  "C-c C-f" #'ldoc-format
  "C-c C-v" #'ldoc-toggle-markup)

(declare-function evil-define-key* "ext:evil-core")
(with-eval-after-load 'evil
  (evil-define-key* '(normal visual motion) ldoc-mode-map
    (kbd "TAB") (ldoc--when #'ldoc--at-heading-p #'ldoc-cycle)
    [tab] (ldoc--when #'ldoc--at-heading-p #'ldoc-cycle)
    [backtab] #'ldoc-cycle-buffer
    (kbd "RET") (ldoc--when #'ldoc--at-link-p #'ldoc-follow-link)
    [return] (ldoc--when #'ldoc--at-link-p #'ldoc-follow-link)))

(defun ldoc--after-save ()
  "Learn the IDs and titles that were just saved."
  (ldoc--refresh (ldoc--root)))

(defvar ldoc-mode-syntax-table
  (let ((table (make-syntax-table text-mode-syntax-table)))
    (modify-syntax-entry ?\" "." table)
    (modify-syntax-entry ?= "." table)
    table)
  "The syntax table of `ldoc-mode'.")

;;;###autoload
(define-derived-mode ldoc-mode text-mode "ldoc"
  "Major mode for ldoc documents.

\\{ldoc-mode-map}"
  (setq-local indent-tabs-mode nil
              comment-start "; "
              comment-start-skip "^;+ *"
              outline-regexp "=+ "
              outline-search-function #'ldoc--outline-search
              outline-level #'ldoc--outline-level
              imenu-create-index-function #'ldoc--imenu
              isearch-filter-predicate #'ldoc--search-filter
              font-lock-defaults '(ldoc--keywords t)
              font-lock-multiline nil
              font-lock-extra-managed-props
              '(display invisible keymap mouse-face help-echo ldoc-target ldoc-element ldoc-seen))
  (add-to-invisibility-spec 'ldoc-markup)
  (add-hook 'font-lock-extend-region-functions #'ldoc--extend-region t t)
  (add-hook 'post-command-hook #'ldoc--after-command nil t)
  (add-hook 'after-save-hook #'ldoc--after-save nil t)
  (add-hook 'xref-backend-functions #'ldoc--xref-backend nil t)
  (add-hook 'eldoc-documentation-functions #'ldoc--source-at-point nil t)
  (outline-minor-mode 1))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.ldoc\\'" . ldoc-mode))

(provide 'ldoc-mode)
;;; ldoc-mode.el ends here
