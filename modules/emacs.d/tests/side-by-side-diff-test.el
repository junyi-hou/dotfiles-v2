;;; side-by-side-diff-test.el --- tests for side-by-side-diff.el  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'side-by-side-diff)

;;; Fixture helpers

(defvar ssdf-test--fixtures-dir
  (expand-file-name "fixtures" (file-name-directory (or load-file-name buffer-file-name)))
  "Directory containing captured delta output fixtures.")

(defun ssdf-test--load-fixture (name)
  "Read and return the Elisp-`prin1'-encoded string from fixture NAME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name ssdf-test--fixtures-dir))
    (read (current-buffer))))

(defmacro ssdf-test--with-delta-fixture (name &rest body)
  "Execute BODY with `ssdf--run-delta' mocked to return the fixture named NAME.
Prints the ANSI-stripped fixture content so test output shows what is being tested."
  (declare (indent 1))
  `(let ((fixture (ssdf-test--load-fixture ,name)))
     (message "\n=== fixture: %s ===\n%s\n===================" ,name
              (ansi-color-filter-apply fixture))
     (cl-letf (((symbol-function 'ssdf--run-delta) (lambda (_) fixture)))
       ,@body)))

(defmacro ssdf-test--with-delta-output (output &rest body)
  "Like `ssdf-test--with-delta-fixture' but with literal delta OUTPUT."
  (declare (indent 1))
  `(let ((fixture ,output))
     (message "\n=== delta output ===\n%s\n==================="
              (ansi-color-filter-apply fixture))
     (cl-letf (((symbol-function 'ssdf--run-delta) (lambda (_) fixture)))
       ,@body)))

(defun ssdf-test--strip-props (hunks)
  "Return HUNKS with text properties stripped from line content."
  (mapcar (lambda (h)
            (ssdf--hunk-create
             :file       (ssdf--hunk-file h)
             :header     (ssdf--hunk-header h)
             :old-start  (ssdf--hunk-old-start h)
             :new-start  (ssdf--hunk-new-start h)
             :lines      (mapcar (lambda (l)
                                   (cons (car l) (substring-no-properties (cdr l))))
                                 (ssdf--hunk-lines h))))
          hunks))

;;; ssdf--align

(ert-deftest ssdf--align--empty ()
  (let ((result (ssdf--align nil)))
    (should (null (car result)))
    (should (null (cdr result)))))

(ert-deftest ssdf--align--context-line ()
  (let ((result (ssdf--align '((context . "foo")))))
    (should (equal (car result) '((context . "foo"))))
    (should (equal (cdr result) '((context . "foo"))))))

(ert-deftest ssdf--align--removed-only ()
  (let ((result (ssdf--align '((removed . "old")))))
    (should (equal (car result) '((removed . "old"))))
    (should (equal (cdr result) '((padding . ""))))))

(ert-deftest ssdf--align--added-only ()
  (let ((result (ssdf--align '((added . "new")))))
    (should (equal (car result) '((padding . ""))))
    (should (equal (cdr result) '((added . "new"))))))

(ert-deftest ssdf--align--removed-added-pair ()
  (let ((result (ssdf--align '((removed . "old") (added . "new")))))
    (should (equal (car result) '((removed . "old"))))
    (should (equal (cdr result) '((added . "new"))))))

(ert-deftest ssdf--align--more-removed-than-added ()
  (let ((result (ssdf--align '((removed . "a") (removed . "b") (added . "x")))))
    (should (equal (car result) '((removed . "a") (removed . "b"))))
    (should (equal (cdr result) '((added . "x") (padding . ""))))))

(ert-deftest ssdf--align--more-added-than-removed ()
  (let ((result (ssdf--align '((removed . "a") (added . "x") (added . "y")))))
    (should (equal (car result) '((removed . "a") (padding . ""))))
    (should (equal (cdr result) '((added . "x") (added . "y"))))))

(ert-deftest ssdf--align--context-surrounds-change ()
  (let ((result (ssdf--align '((context . "pre")
                               (removed . "old") (added . "new")
                               (context . "post")))))
    (should (equal (car result) '((context . "pre") (removed . "old") (context . "post"))))
    (should (equal (cdr result) '((context . "pre") (added . "new") (context . "post"))))))

(ert-deftest ssdf--align--multiple-context-runs ()
  (let ((result (ssdf--align '((context . "c1") (context . "c2")
                               (removed . "r") (added . "a")
                               (context . "c3")))))
    (should (equal (car result) '((context . "c1") (context . "c2") (removed . "r") (context . "c3"))))
    (should (equal (cdr result) '((context . "c1") (context . "c2") (added . "a") (context . "c3"))))))

;;; ssdf--propertize-hunk-header

(ert-deftest ssdf--propertize-hunk-header--contains-ranges ()
  (let ((result (ssdf--propertize-hunk-header "@@ -1,5 +2,8 @@ myfunc")))
    (should (stringp result))
    (should (string-match-p "-1,5" result))
    (should (string-match-p "+2,8" result))
    (should (string-match-p "myfunc" result))))

(ert-deftest ssdf--propertize-hunk-header--no-func-context ()
  (let ((result (ssdf--propertize-hunk-header "@@ -1,3 +1,3 @@")))
    (should (stringp result))
    (should (string-match-p "-1,3" result))
    (should (string-match-p "+1,3" result))))

(ert-deftest ssdf--propertize-hunk-header--malformed-falls-through ()
  (let ((result (ssdf--propertize-hunk-header "not a hunk header")))
    (should (stringp result))
    (should (string-match-p "not a hunk header" result))))

(ert-deftest ssdf--propertize-hunk-header--ends-with-newline ()
  (let ((result (ssdf--propertize-hunk-header "@@ -1 +1 @@")))
    (should (string-suffix-p "\n" result))))

;;; Navigation

(defmacro ssdf-test--with-buffer (content &rest body)
  "Run BODY in a temp buffer pre-filled with CONTENT, point at start."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,content)
     (goto-char (point-min))
     ,@body))

(ert-deftest ssdf-next-hunk--moves-to-next-hunk ()
  (ssdf-test--with-buffer
   "@@ -1,3 +1,3 @@\n context\n-old\n+new\n@@ -10,2 +10,2 @@\n more\n"
   (ssdf-next-hunk)
   (should (looking-at "@@ -10,2"))))

(ert-deftest ssdf-next-hunk--no-next-hunk-does-not-move ()
  (ssdf-test--with-buffer
   "@@ -1,3 +1,3 @@\n context\n"
   (let ((pos (point)))
     (ssdf-next-hunk)
     (should (= (point) pos)))))

(ert-deftest ssdf-prev-hunk--moves-to-previous-hunk ()
  (ssdf-test--with-buffer
   "@@ -1,3 +1,3 @@\n ctx\n@@ -10,2 +10,2 @@\n more\n"
   (goto-char (point-max))
   (ssdf-prev-hunk)
   (should (looking-at "@@ -10,2"))
   (ssdf-prev-hunk)
   (should (looking-at "@@ -1,3"))))

(ert-deftest ssdf-next-file--moves-to-next-file ()
  (ssdf-test--with-buffer
   "=== a.el ===\n@@ -1 +1 @@\n foo\n=== b.el ===\n@@ -2 +2 @@\n bar\n"
   (ssdf-next-file)
   (should (looking-at "=== b.el ==="))))

(ert-deftest ssdf-next-file--no-next-file-does-not-move ()
  (ssdf-test--with-buffer
   "=== a.el ===\n@@ -1 +1 @@\n foo\n"
   (let ((pos (point)))
     (ssdf-next-file)
     (should (= (point) pos)))))

(ert-deftest ssdf-prev-file--moves-to-previous-file ()
  (ssdf-test--with-buffer
   "=== a.el ===\n@@ -1 +1 @@\n foo\n=== b.el ===\n@@ -2 +2 @@\n bar\n"
   (goto-char (point-max))
   (ssdf-prev-file)
   (should (looking-at "=== b.el ==="))))

;;; ssdf--hunk-bounds

(ert-deftest ssdf--hunk-bounds--at-hunk-header ()
  (with-temp-buffer
    (insert "@@ -1,3 +1,3 @@\n context\n-old\n+new\n")
    (goto-char (point-min))
    (let ((bounds (ssdf--hunk-bounds)))
      (should bounds)
      (should (= (car bounds) (point-min))))))

(ert-deftest ssdf--hunk-bounds--inside-hunk ()
  (with-temp-buffer
    (insert "@@ -1,3 +1,3 @@\n context\n-old\n+new\n@@ -10 +10 @@\n")
    (goto-char (point-min))
    (forward-line 2)
    (let ((bounds (ssdf--hunk-bounds)))
      (should bounds)
      (should (< (car bounds) (cdr bounds))))))

(ert-deftest ssdf--hunk-bounds--two-hunks-selects-correct-one ()
  (with-temp-buffer
    (insert "@@ -1 +1 @@\n line\n@@ -10 +10 @@\n other\n")
    (goto-char (point-min))
    (re-search-forward "^@@ -10")
    (beginning-of-line)
    (let* ((bounds (ssdf--hunk-bounds))
           (header-text (buffer-substring (car bounds)
                                          (min (+ (car bounds) 9) (point-max)))))
      (should bounds)
      (should (string-prefix-p "@@ -10" header-text)))))

(ert-deftest ssdf--hunk-bounds--no-hunk-returns-nil ()
  (with-temp-buffer
    (insert "just plain text\nno hunks here\n")
    (goto-char (point-min))
    (should (null (ssdf--hunk-bounds)))))

;;; ssdf--parse-delta-line

;; Synthetic inputs: no ANSI escapes, just the │ (U+2502) gutter separator
;; that delta always emits between line numbers and diff content.

(ert-deftest ssdf--parse-delta-line--context ()
  (should (equal (ssdf--parse-delta-line "  1   1 │ (defun foo ())")
                 '(context . "(defun foo ())"))))

(ert-deftest ssdf--parse-delta-line--removed ()
  (should (equal (ssdf--parse-delta-line "  2      │-  old line")
                 '(removed . "  old line"))))

(ert-deftest ssdf--parse-delta-line--added ()
  (should (equal (ssdf--parse-delta-line "     2   │+  new line")
                 '(added . "  new line"))))

(ert-deftest ssdf--parse-delta-line--no-gutter-returns-nil ()
  (should (null (ssdf--parse-delta-line "no pipe separator here"))))

(ert-deftest ssdf--parse-delta-line--empty-content ()
  (should (equal (ssdf--parse-delta-line "  5   5 │ ")
                 '(context . ""))))

;;; ssdf--parse-delta (mocked fixtures — no delta binary required)

(ert-deftest ssdf--parse-delta--single-hunk ()
  "Golden: one removed/added pair in foo.el with two context lines."
  (ssdf-test--with-delta-fixture "delta-single-hunk.el"
    (let ((hunks (ssdf-test--strip-props (ssdf--parse-delta ""))))
      (should (= 1 (length hunks)))
      (let ((h (car hunks)))
        (should (equal (ssdf--hunk-file h) "foo.el"))
        (should (equal (ssdf--hunk-header h) "@@ -1,4 +1,4 @@"))
        (should (= (ssdf--hunk-old-start h) 1))
        (should (= (ssdf--hunk-new-start h) 1))
        (should (equal (ssdf--hunk-lines h)
                       '((context . "(defun foo ()")
                         (removed . "  (message \"hello\")")
                         (added   . "  (message \"world\")")
                         (context . "  nil)"))))))))

(ert-deftest ssdf--parse-delta--two-hunks-same-file ()
  "Golden: two hunks in a.el — first adds lines, second removes one."
  (ssdf-test--with-delta-fixture "delta-two-hunks.el"
    (let ((hunks (ssdf-test--strip-props (ssdf--parse-delta ""))))
      (should (= 2 (length hunks)))
      (let ((h1 (nth 0 hunks))
            (h2 (nth 1 hunks)))
        (should (equal (ssdf--hunk-file h1) "a.el"))
        (should (equal (ssdf--hunk-header h1) "@@ -1,3 +1,4 @@"))
        (should (= (ssdf--hunk-old-start h1) 1))
        (should (= (ssdf--hunk-new-start h1) 1))
        (should (equal (ssdf--hunk-lines h1)
                       '((context . "(setq x 1)")
                         (added   . "(setq y 2)")
                         (added   . "(setq z 3)")
                         (context . "(setq w 4)"))))
        (should (equal (ssdf--hunk-file h2) "a.el"))
        (should (equal (ssdf--hunk-header h2) "@@ -10,3 +11,2 @@"))
        (should (= (ssdf--hunk-old-start h2) 10))
        (should (= (ssdf--hunk-new-start h2) 11))
        (should (equal (ssdf--hunk-lines h2)
                       '((context . "(foo)")
                         (removed . "(bar)")
                         (context . "(baz)"))))))))

(ert-deftest ssdf--parse-delta--two-files ()
  "Golden: one hunk per file — x.py and y.py each have one substitution."
  (ssdf-test--with-delta-fixture "delta-two-files.el"
    (let ((hunks (ssdf-test--strip-props (ssdf--parse-delta ""))))
      (should (= 2 (length hunks)))
      (let ((h1 (nth 0 hunks))
            (h2 (nth 1 hunks)))
        (should (equal (ssdf--hunk-file h1) "x.py"))
        (should (equal (ssdf--hunk-header h1) "@@ -1,5 +1,5 @@"))
        (should (= (ssdf--hunk-old-start h1) 1))
        (should (= (ssdf--hunk-new-start h1) 1))
        (should (equal (ssdf--hunk-lines h1)
                       '((context . "def foo():")
                         (removed . "    return 1")
                         (added   . "    return 42"))))
        (should (equal (ssdf--hunk-file h2) "y.py"))
        (should (equal (ssdf--hunk-header h2) "@@ -1,3 +1,3 @@"))
        (should (= (ssdf--hunk-old-start h2) 1))
        (should (= (ssdf--hunk-new-start h2) 1))
        (should (equal (ssdf--hunk-lines h2)
                       '((context . "def bar():")
                         (removed . "    pass")
                         (added   . "    return True"))))))))

;;; ssdf--parse-delta (integration — real delta binary)

(ert-deftest ssdf--parse-delta--integration-single-hunk ()
  "Integration: drive real delta; results must match the mocked golden."
  (skip-unless (executable-find ssdf-delta-program))
  (let* ((diff (concat "diff --git a/foo.el b/foo.el\n"
                       "index 111..222 100644\n"
                       "--- a/foo.el\n"
                       "+++ b/foo.el\n"
                       "@@ -1,4 +1,4 @@\n"
                       " (defun foo ()\n"
                       "-  (message \"hello\")\n"
                       "+  (message \"world\")\n"
                       "   nil)\n"))
         (hunks (ssdf-test--strip-props (ssdf--parse-delta diff))))
    (should (= 1 (length hunks)))
    (let ((h (car hunks)))
      (should (equal (ssdf--hunk-file h) "foo.el"))
      (should (equal (ssdf--hunk-header h) "@@ -1,4 +1,4 @@"))
      (should (equal (ssdf--hunk-lines h)
                     '((context . "(defun foo ()")
                       (removed . "  (message \"hello\")")
                       (added   . "  (message \"world\")")
                       (context . "  nil)")))))))

(ert-deftest ssdf--parse-delta--integration-two-files ()
  "Integration: two-file diff splits into two hunks with correct file attribution."
  (skip-unless (executable-find ssdf-delta-program))
  (let* ((diff (concat "diff --git a/x.py b/x.py\n"
                       "index aaa..bbb 100644\n"
                       "--- a/x.py\n"
                       "+++ b/x.py\n"
                       "@@ -1,5 +1,5 @@\n"
                       " def foo():\n"
                       "-    return 1\n"
                       "+    return 42\n"
                       "diff --git a/y.py b/y.py\n"
                       "index ccc..ddd 100644\n"
                       "--- a/y.py\n"
                       "+++ b/y.py\n"
                       "@@ -1,3 +1,3 @@\n"
                       " def bar():\n"
                       "-    pass\n"
                       "+    return True\n"))
         (hunks (ssdf-test--strip-props (ssdf--parse-delta diff))))
    (should (= 2 (length hunks)))
    (should (equal (ssdf--hunk-file (nth 0 hunks)) "x.py"))
    (should (equal (ssdf--hunk-file (nth 1 hunks)) "y.py"))))

;;; ssdf--row-patch-lines / ssdf--row-line-offset

(defun ssdf-test--make-annotated-line (type content)
  "Return CONTENT with `'ssdf-type' TYPE applied as a text property over the line."
  (let ((line (concat content "\n")))
    (put-text-property 0 (length line) 'ssdf-type type line)
    line))

(defun ssdf-test--setup-aligned-pair (left-lines right-lines)
  "Return (LEFT . RIGHT) buffers filled and annotated with pair content."
  (let ((left  (get-buffer-create "*ssdf-row-left*"))
        (right (get-buffer-create "*ssdf-row-right*")))
    (dolist (buf (list left right))
      (with-current-buffer buf
        (let ((inhibit-read-only t)) (erase-buffer))))
    (with-current-buffer left
      (dolist (line left-lines)
        (insert (ssdf-test--make-annotated-line (car line) (cdr line)))))
    (with-current-buffer right
      (dolist (line right-lines)
        (insert (ssdf-test--make-annotated-line (car line) (cdr line)))))
    (cons left right)))

(defmacro ssdf-test--with-rows (left right &rest body)
  "Execute BODY with LEFT and RIGHT buffers pre-filled and torn down."
  (declare (indent 2))
  `(let ((pair (ssdf-test--setup-aligned-pair ,left ,right)))
     (unwind-protect
         (let ((left (car pair))
               (right (cdr pair)))
           ,@body)
       (mapc #'kill-buffer (list (car pair) (cdr pair))))))

(ert-deftest ssdf--row-patch-lines--context ()
  "A context row emits a single prefixed context line."
  (ssdf-test--with-rows
   (list (cons 'context "foo"))
   (list (cons 'context "foo"))
   (should (equal (ssdf--row-patch-lines left right 1)
                  (list " foo")))))

(ert-deftest ssdf--row-patch-lines--removed-added-pair ()
  "A removed/added pair emits both `-old' and `+new' lines."
  (ssdf-test--with-rows
   (list (cons 'removed "old"))
   (list (cons 'added   "new"))
   (should (equal (ssdf--row-patch-lines left right 1)
                  (list "-old" "+new")))))

(ert-deftest ssdf--row-patch-lines--removed-only ()
  "A removed-only row (peer padding) emits just `-old'."
  (ssdf-test--with-rows
   (list (cons 'removed "old"))
   (list (cons 'padding ""))
   (should (equal (ssdf--row-patch-lines left right 1)
                  (list "-old")))))

(ert-deftest ssdf--row-patch-lines--added-only ()
  "An added-only row (peer padding) emits just `+new'."
  (ssdf-test--with-rows
   (list (cons 'padding ""))
   (list (cons 'added "new"))
   (should (equal (ssdf--row-patch-lines left right 1)
                  (list "+new")))))

(ert-deftest ssdf--row-line-offset--context ()
  (ssdf-test--with-rows
   (list (cons 'context "x"))
   (list (cons 'context "x"))
   (should (equal (ssdf--row-line-offset left right 1) (cons 1 1)))))

(ert-deftest ssdf--row-line-offset--removed-added-pair ()
  (ssdf-test--with-rows
   (list (cons 'removed "x"))
   (list (cons 'added "y"))
   (should (equal (ssdf--row-line-offset left right 1) (cons 1 1)))))

(ert-deftest ssdf--row-line-offset--removed-only ()
  (ssdf-test--with-rows
   (list (cons 'removed "x"))
   (list (cons 'padding ""))
   (should (equal (ssdf--row-line-offset left right 1) (cons 1 0)))))

(ert-deftest ssdf--row-line-offset--added-only ()
  (ssdf-test--with-rows
   (list (cons 'padding ""))
   (list (cons 'added "y"))
   (should (equal (ssdf--row-line-offset left right 1) (cons 0 1)))))

(provide 'side-by-side-diff-test)
;;; side-by-side-diff-test.el ends here

;;; ssdf--hunk-row-range

(ert-deftest ssdf--hunk-row-range--single-hunk ()
  "Range covers all content rows of the only hunk."
  (with-temp-buffer
    (insert "@@ -1,3 +1,3 @@\n ctx\n-old\n+new\n")
    (goto-char (point-min))
    (let ((range (ssdf--hunk-row-range (point))))
      (should (equal range (cons 2 4))))))

(ert-deftest ssdf--hunk-row-range--stops-at-next-hunk ()
  "Range ends just before the next `@@' header."
  (with-temp-buffer
    (insert "@@ -1 +1 @@\n a\n@@ -10 +10 @@\n b\n")
    (goto-char (point-min))
    (let ((range (ssdf--hunk-row-range (point))))
      (should (equal range (cons 2 2))))))

(ert-deftest ssdf--hunk-row-range--stops-at-file-heading ()
  "Range ends just before a following `=== file ===' heading."
  (with-temp-buffer
    (insert "@@ -1 +1 @@\n a\n=== next.el ===\n@@ -2 +2 @@\n b\n")
    (goto-char (point-min))
    (let ((range (ssdf--hunk-row-range (point))))
      (should (equal range (cons 2 2))))))

;;; ssdf--hunk-index-in-file / ssdf--goto-file-hunk

(ert-deftest ssdf--hunk-index-in-file--single-hunk ()
  (with-temp-buffer
    (insert "=== a.el ===\n@@ -1 +1 @@\n x\n")
    (goto-char (point-min))
    (re-search-forward "^@@ ")
    (should (= (ssdf--hunk-index-in-file (match-beginning 0)) 1))))

(ert-deftest ssdf--hunk-index-in-file--second-of-three ()
  (with-temp-buffer
    (insert "=== a.el ===\n@@ -1 +1 @@\n x\n@@ -10 +10 @@\n y\n@@ -20 +20 @@\n z\n")
    (goto-char (point-min))
    (re-search-forward "^@@ -10")
    (should (= (ssdf--hunk-index-in-file (match-beginning 0)) 2))))

(ert-deftest ssdf--hunk-index-in-file--resets-per-file ()
  "Index counts hunks within the current file, not across the whole buffer."
  (with-temp-buffer
    (insert "=== a.el ===\n@@ -1 +1 @@\n x\n=== b.el ===\n@@ -2 +2 @@\n y\n")
    (goto-char (point-min))
    (re-search-forward "^@@ -2")
    (should (= (ssdf--hunk-index-in-file (match-beginning 0)) 1))))

(ert-deftest ssdf--goto-file-hunk--lands-on-hunk ()
  (with-temp-buffer
    (insert "=== a.el ===\n@@ -1 +1 @@\n x\n@@ -10 +10 @@\n y\n@@ -20 +20 @@\n z\n")
    (goto-char (point-min))
    (ssdf--goto-file-hunk "a.el" 2)
    (should (looking-at "@@ -10"))))

(ert-deftest ssdf--goto-file-hunk--index-too-high-lands-on-next ()
  "If the requested index no longer exists (staged hunk gone), land on the next."
  (with-temp-buffer
    (insert "=== a.el ===\n@@ -1 +1 @@\n x\n@@ -20 +20 @@\n z\n")
    (goto-char (point-min))
    (ssdf--goto-file-hunk "a.el" 2)
    (should (looking-at "@@ -20"))))

(ert-deftest ssdf-visual-line-mode-map--remaps-visual-char ()
  "The minor mode keymap remaps `evil-visual-char' to `evil-visual-line'."
  (should (eq (lookup-key ssdf-visual-line-mode-map [remap evil-visual-char])
              #'evil-visual-line)))

;;; ssdf--mirror-selection

(ert-deftest ssdf--mirror-selection--active-marks-peer ()
  "An active region in one buffer places a `region' overlay on the peer."
  (let ((a (get-buffer-create "*ssdf-mirror-a*"))
        (b (get-buffer-create "*ssdf-mirror-b*")))
    (unwind-protect
        (progn
          (dolist (buf (list a b))
            (with-current-buffer buf
              (insert "l1\nl2\nl3\nl4\nl5\n")
              (setq ssdf--peer (if (eq buf a) b a))))
          (with-current-buffer a
            (push-mark (save-excursion
                         (goto-char (point-min))
                         (forward-line 1)
                         (point)))
            (setq mark-active t)
            (goto-char (save-excursion
                         (goto-char (point-min))
                         (forward-line 3)
                         (end-of-line)
                         (point)))
            (ssdf--mirror-selection))
          (with-current-buffer b
            (should ssdf--mirror-overlay)
            (should (eq (overlay-get ssdf--mirror-overlay 'face) 'region))
            (should (= (line-number-at-pos (overlay-start ssdf--mirror-overlay)) 2))
            (should (= (line-number-at-pos (overlay-end   ssdf--mirror-overlay)) 5))))
      (mapc #'kill-buffer (list a b)))))

(ert-deftest ssdf--mirror-selection--inactive-clears-peer ()
  "When the current buffer has no active region, the peer overlay is removed."
  (let ((a (get-buffer-create "*ssdf-mirror-c*"))
        (b (get-buffer-create "*ssdf-mirror-d*")))
    (unwind-protect
        (progn
          (dolist (buf (list a b))
            (with-current-buffer buf
              (insert "l1\nl2\nl3\n")
              (setq ssdf--peer (if (eq buf a) b a))))
          (with-current-buffer b
            (setq ssdf--mirror-overlay (make-overlay 1 5))
            (overlay-put ssdf--mirror-overlay 'face 'region))
          (with-current-buffer a
            (setq mark-active nil)
            (ssdf--mirror-selection))
          (with-current-buffer b
            (should-not ssdf--mirror-overlay)))
      (mapc #'kill-buffer (list a b)))))

;;; ssdf--parse-delta -- new/deleted file names

(ert-deftest ssdf--parse-delta--new-and-deleted-file-names ()
  "Delta prints \"added: F\" / \"removed: F\" for new/deleted files; the real
file name must be extracted, not taken verbatim."
  (ssdf-test--with-delta-output
   "added: new.txt\n@@ -0,0 +1,2 @@\n  1 │+line1\n  2 │+line2\n"
   (let ((h (car (ssdf--parse-delta ""))))
     (should (equal (ssdf--hunk-file h) "new.txt"))
     (should (= (ssdf--hunk-old-start h) 0))
     (should (= (ssdf--hunk-new-start h) 1))))
  (ssdf-test--with-delta-output
   "removed: del.txt\n@@ -1 +0,0 @@\n  1 │-orig\n"
   (let ((h (car (ssdf--parse-delta ""))))
     (should (equal (ssdf--hunk-file h) "del.txt"))
     (should (= (ssdf--hunk-old-start h) 1))
     (should (= (ssdf--hunk-new-start h) 0)))))

;;; ssdf-stage (integration with a temp git repo)

(defun ssdf-test--make-repo (files)
  "Create a temp git repo committing FILES (alist of REL-NAME . CONTENT); return dir."
  (let ((repo (make-temp-file "ssdf-stage-" t)))
    (let ((default-directory repo))
      (ssdf--git "init" ".")
      (ssdf--git "config" "user.email" "ssdf@test")
      (ssdf--git "config" "user.name" "ssdf-test")
      (pcase-dolist (`(,name . ,content) files)
        (with-temp-file (expand-file-name name repo) (insert content)))
      (ssdf--git "add" ".")
      (ssdf--git "commit" "-m" "init"))
    repo))

;; The (DELTA . DIFF) pairs consumed here live in tests/fixtures/git-*.el
;; alongside the other captured fixtures.

(defun ssdf-test--stage-fixture (fixture)
  "Display the (DELTA . DIFF) git FIXTURE, then stage its hunk."
  (ssdf-test--act-fixture fixture
    (ssdf-stage)))

(ert-deftest ssdf-stage--new-file-hunk ()
  "Staging a new-file hunk (old-start 0) puts the content in the index."
  (let ((repo (ssdf-test--make-repo '(("other.txt" . "x\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (with-temp-file (expand-file-name "new.txt" repo)
            (insert "line1\nline2\n"))
          (ssdf--git "add" "-N" "new.txt")
          (ssdf-test--stage-fixture "git-new-file.el")
          (should (equal (ssdf--git "show" ":new.txt") "line1\nline2\n")))
      (ssdf-quit)
      (delete-directory repo t))))

(ert-deftest ssdf-stage--deleted-file-hunk ()
  "Staging a deleted-file hunk (new-start 0) removes the path from the index,
not an empty blob in its place."
  (let ((repo (ssdf-test--make-repo '(("del.txt" . "orig\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (delete-file (expand-file-name "del.txt" repo))
          (ssdf-test--stage-fixture "git-deleted-file.el")
          (should (equal (ssdf--git "ls-files" "--" "del.txt") "")))
      (ssdf-quit)
      (delete-directory repo t))))

;;; ssdf-discard (integration with a temp git repo)

(defun ssdf-test--file-content (repo name)
  "Return the contents of NAME within REPO."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name repo))
    (buffer-string)))

(defun ssdf-test--goto-first-hunk ()
  "Move point in the left ssdf buffer to the first `@@' header."
  (with-current-buffer (get-buffer ssdf--left-name)
    (goto-char (point-min))
    (re-search-forward "^@@ ")
    (goto-char (line-beginning-position))))

(defmacro ssdf-test--act-fixture (fixture &rest body)
  "Display the (DELTA . DIFF) git FIXTURE with point on its hunk.
BODY runs in the left ssdf buffer before the action, so tests can
position a region first."
  (declare (indent 1))
  `(let ((pair (ssdf-test--load-fixture ,fixture)))
     (message "\n=== fixture: %s ===\n%s\n==================="
              ,fixture
              (ansi-color-filter-apply (car pair)))
     (cl-letf (((symbol-function 'ssdf--run-delta) (lambda (_) (car pair))))
       (ssdf-display-diff (cdr pair) :source-fn (lambda (_) (cdr pair)))
       (ssdf-test--goto-first-hunk)
       (with-current-buffer (get-buffer ssdf--left-name)
         ,@body))))

(ert-deftest ssdf-sync--mouse-wheel-over-inactive-pane ()
  (let ((hunk (ssdf--hunk-create
               :file "first" :header "@@ -1,100 +1,100 @@"
               :old-start 1 :new-start 1
               :lines (make-list 100 '(context . "line"))))
        (mouse-wheel-follow-mouse t)
        (mouse-wheel-scroll-amount '(3))
        (mouse-wheel-inhibit-click-time nil))
    (cl-letf (((symbol-function 'ssdf--parse-delta) #'identity))
      (unwind-protect
          (progn
            (ssdf-display-diff (list hunk))
            (let* ((left (selected-window))
                   (right (get-buffer-window ssdf--right-name))
                   (start (window-start right))
                   (this-command 'mwheel-scroll)
                   (last-command-event (list 'wheel-down (list right 1 '(0 . 0) 0))))
              (mwheel-scroll last-command-event)
              (should (> (window-start right) start))
              (run-hooks 'post-command-hook)
              (should (eq (selected-window) left))
              (should (= (window-start left) (window-start right)))))
        (ssdf-quit)))))

(ert-deftest ssdf-adjust-context--restores-right-pane-point ()
  (let* ((wide (ssdf--hunk-create
                :file "first" :header "@@ -10,4 +20,3 @@"
                :old-start 10 :new-start 20
                :lines '((context . "before") (removed . "old")
                         (removed . "extra") (added . "new") (context . "after"))))
         (narrow (ssdf--hunk-create
                  :file "first" :header "@@ -11,2 +21 @@"
                  :old-start 11 :new-start 21
                  :lines '((removed . "old") (removed . "extra") (added . "new"))))
         (next (ssdf--hunk-create
                :file "second" :header "@@ -1 +1 @@"
                :old-start 1 :new-start 1
                :lines '((removed . "old") (added . "new"))))
         (source (lambda (context)
                   (pcase context
                     (6 (list wide next))
                     (3 (list narrow next))
                     (0 (list next))))))
    (cl-letf (((symbol-function 'ssdf--parse-delta) #'identity))
      (unwind-protect
          (progn
            (ssdf-display-diff (funcall source 3) :context 3 :source-fn source)
            (select-window (get-buffer-window ssdf--right-name))
            (ssdf-next-hunk)
            (forward-line 2)
            (ssdf-increase-context 1)
            (should (equal (buffer-name) ssdf--right-name))
            (should (eq (get-text-property (point) 'ssdf-type) 'padding))
            (should (= (get-text-property (point) 'ssdf-old-line) 12))
            (forward-line 1)
            (move-to-column 2)
            (ssdf-decrease-context 1)
            (should (= (get-text-property (point) 'ssdf-new-line) 21))
            (should (= (current-column) 2))
            (ssdf-decrease-context 1)
            (should (looking-at "=== second ==="))
            (should (= (line-number-at-pos)
                       (with-current-buffer ssdf--left-name (line-number-at-pos)))))
        (ssdf-quit)))))

(ert-deftest ssdf-discard--unstaged-hunk ()
  "Discarding an unstaged hunk reverts the working tree; index and HEAD stay untouched."
  (let ((repo (ssdf-test--make-repo '(("mod.txt" . "first\nold\nlast\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (with-temp-file (expand-file-name "mod.txt" repo)
            (insert "first\nnew\nlast\n"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
            (ssdf-test--act-fixture "git-mod.el"
              (ssdf-discard)))
          (should (equal (ssdf-test--file-content repo "mod.txt") "first\nold\nlast\n"))
          (should (equal (ssdf--git "diff") ""))
          (should (equal (ssdf--git "diff" "--staged") "")))
      (ssdf-quit)
      (delete-directory repo t))))

(ert-deftest ssdf-discard--staged-hunk ()
  "Discarding a staged hunk removes it from both the index and the working tree."
  (let ((repo (ssdf-test--make-repo '(("mod.txt" . "first\nold\nlast\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (with-temp-file (expand-file-name "mod.txt" repo)
            (insert "first\nnew\nlast\n"))
          (ssdf--git "add" "mod.txt")
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
            (ssdf-test--act-fixture "git-mod.el"
              (ssdf-discard)))
          (should (equal (ssdf--git "diff" "--staged") ""))
          (should
           (equal (ssdf-test--file-content repo "mod.txt") "first\nold\nlast\n")))
      (ssdf-quit)
      (delete-directory repo t))))

(ert-deftest ssdf-discard--region-restricted ()
  "With an active region, only the selected rows are discarded, not the whole hunk."
  (let ((repo (ssdf-test--make-repo '(("mod.txt" . "first\nold1\nold2\nlast\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (with-temp-file (expand-file-name "mod.txt" repo)
            (insert "first\nnew1\nnew2\nlast\n"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
            (ssdf-test--act-fixture "git-two-pair.el"
              ;; Select only the second change row (old2/new2).
              (forward-line 3)
              (push-mark (line-beginning-position) t t)
              (end-of-line)
              (ssdf-discard)))
          (should
           (equal
            (ssdf-test--file-content repo "mod.txt") "first\nnew1\nold2\nlast\n")))
      (ssdf-quit)
      (delete-directory repo t))))

;;; ssdf-stage / ssdf-unstage — region-restricted (not the entire hunk)

(ert-deftest ssdf-stage--region-restricted ()
  "With an active region, only the selected rows are staged, not the whole hunk."
  (let ((repo (ssdf-test--make-repo '(("mod.txt" . "first\nold1\nold2\nlast\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (with-temp-file (expand-file-name "mod.txt" repo)
            (insert "first\nnew1\nnew2\nlast\n"))
          (ssdf-test--act-fixture "git-two-pair.el"
            ;; Select only the second change row (old2/new2).
            (forward-line 3)
            (push-mark (line-beginning-position) t t)
            (end-of-line)
            (ssdf-stage))
          (should (equal (ssdf--git "show" ":mod.txt") "first\nold1\nnew2\nlast\n"))
          (should
           (equal
            (ssdf-test--file-content repo "mod.txt") "first\nnew1\nnew2\nlast\n")))
      (ssdf-quit)
      (delete-directory repo t))))

(ert-deftest ssdf-unstage--whole-hunk ()
  "Unstaging a staged hunk resets the index to HEAD; the working tree keeps the change."
  (let ((repo (ssdf-test--make-repo '(("mod.txt" . "first\nold\nlast\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (with-temp-file (expand-file-name "mod.txt" repo)
            (insert "first\nnew\nlast\n"))
          (ssdf--git "add" "mod.txt")
          (ssdf-test--act-fixture "git-mod.el"
            (ssdf-unstage))
          (should (equal (ssdf--git "diff" "--staged") ""))
          (should
           (equal (ssdf-test--file-content repo "mod.txt") "first\nnew\nlast\n")))
      (ssdf-quit)
      (delete-directory repo t))))

(ert-deftest ssdf-unstage--region-restricted ()
  "With an active region, only the selected rows are unstaged from the index."
  (let ((repo (ssdf-test--make-repo '(("mod.txt" . "first\nold1\nold2\nlast\n")))))
    (unwind-protect
        (let ((default-directory repo))
          (with-temp-file (expand-file-name "mod.txt" repo)
            (insert "first\nnew1\nnew2\nlast\n"))
          (ssdf--git "add" "mod.txt")
          (ssdf-test--act-fixture "git-two-pair.el"
            ;; Select only the second change row (old2/new2).
            (forward-line 3)
            (push-mark (line-beginning-position) t t)
            (end-of-line)
            (ssdf-unstage))
          (should (equal (ssdf--git "show" ":mod.txt") "first\nnew1\nold2\nlast\n"))
          (should
           (equal
            (ssdf-test--file-content repo "mod.txt") "first\nnew1\nnew2\nlast\n")))
      (ssdf-quit)
      (delete-directory repo t))))

;;; ssdf-from-magit — `(recent status)' lineage

(defmacro ssdf-test--from-magit-recent (value line point-offset &rest body)
  "Run `ssdf-from-magit' on a `recent' section holding VALUE, with the
cursor at POINT-OFFSET on a buffer LINE.  `ssdf--git' records its args in
`git-args' and `ssdf-display-diff' is mocked out, so BODY can assert on the
git invocation without a repo, delta, or windows."
  (declare (indent 3))
  `(let (git-args)
     (with-temp-buffer
       (insert ,line "\n")
       (goto-char (+ (point-min) ,point-offset))
       (let ((major-mode 'magit-status-mode)
             (section (magit-section :type 'recent)))
         (oset section value ,value)
         (cl-letf (((symbol-function 'magit-current-section) (lambda () section))
                   ((symbol-function 'ssdf--git)
                    (lambda (&rest args)
                      (push args git-args)
                      "diff"))
                   ((symbol-function 'ssdf-display-diff) (lambda (&rest _) t)))
           (ssdf-from-magit)))
       ,@body)))

(ert-deftest ssdf-mode--enforces-truncated-lines ()
  "`visual-line-mode -1' kills the buffer-local `truncate-lines' set earlier
in the mode body, so the disable must run BEFORE the `setq-local'.  Without
truncation, long lines wrap and the two panels visually desync."
  (with-temp-buffer
    (ssdf-mode)
    (should truncate-lines)
    (should (local-variable-p 'truncate-lines))))

(ert-deftest ssdf-from-magit--recent-section--range-string-value ()
  "Stock magit stores the range string as the recent section value; on the
heading line (no hash) diff that range as-is."
  (ssdf-test--from-magit-recent "HEAD~2..HEAD" "Recent commits" 0
    (should (equal (car git-args) '("diff" "-U3" "HEAD~2..HEAD")))))

(ert-deftest ssdf-from-magit--recent-section--count-value ()
  "`magit-fast' stores the commit count as the value; on the heading line
(no hash) derive the range from it."
  (ssdf-test--from-magit-recent 5 "Recent commits" 0
    (should (equal (car git-args) '("diff" "-U3" "HEAD~5..HEAD")))))

(ert-deftest ssdf-from-magit--recent-section--nil-value ()
  "A nil value (repo younger than the count) falls back to the count."
  (let ((magit-log-section-commit-count 10))
    (ssdf-test--from-magit-recent nil "Recent commits" 0
      (should (equal (car git-args) '("diff" "-U3" "HEAD~10..HEAD"))))))

(ert-deftest ssdf-from-magit--recent-section--hash-on-line-shows-commit ()
  "`magit-fast' writes commits as plain text; parse the hash at the start of
the cursor's line and `git show' that commit instead."
  (ssdf-test--from-magit-recent 5 "abc1234 (HEAD -> main) fix: the thing" 0
    (should (equal (car git-args) '("show" "-U3" "--format=" "abc1234")))))

(ert-deftest ssdf-from-magit--recent-section--cursor-mid-line-still-parses-hash ()
  "The hash is parsed from the line, not from point, so mid-line cursors work."
  (ssdf-test--from-magit-recent "HEAD~2..HEAD"
      "abcdef12345678901234567890123456789012 some subject"
      20
    (should
     (equal
      (car git-args)
      '("show" "-U3" "--format=" "abcdef12345678901234567890123456789012")))))

(provide 'side-by-side-diff-test)
;;; side-by-side-diff-test.el ends here
