;;; ox-gemini-tests.el --- Tests for ox-gemini  -*- lexical-binding: t; -*-
 
;;; Commentary:
;;
;; Every fixture in fixtures/ is exported and compared with the file of
;; the same name in expected/.  A few checks hold for all fixtures at
;; once, and a few more cover broken ids, the title and compilation.
;;
;; Run from this directory:
;;   emacs -Q --batch -L .. -l ox-gemini-tests.el -f ert-run-tests-batch-and-exit
;; Add -L for your Org checkout, or -f package-initialize first, when
;; Org 9.7 or later is not the one Emacs ships with.
;;
;; After a change that should alter the output, read the new output,
;; then run `ox-gemini-test-update-expected' and review its diff.
 
;;; Code:
 
(require 'ert)
(require 'org-id)
(require 'ox-gemini)
 
(defconst ox-gemini-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of the tests, with fixtures/ and expected/ inside.")
 
(defconst ox-gemini-test--fixtures
  '("headings" "inline" "blocks" "lists" "links" "footnotes")
  "Fixtures whose output is compared with a file in expected/.")
 
(defun ox-gemini-test--file (kind name extension)
  "Return the file NAME.EXTENSION in the KIND directory of the tests."
  (expand-file-name (format "%s/%s.%s" kind name extension)
                    ox-gemini-test--dir))
 
(defun ox-gemini-test--export (name &optional ext-plist)
  "Return fixture NAME exported to Gemtext.
EXT-PLIST overrides export options.  The fixture is exported from a
temporary directory that also holds other.org, which has the id
ID-OTHER, so the output does not depend on where the tests live.  As
when publishing, the buffer's directory is that of the file: Org
resolves the path of an id relative to it."
  (let* ((directory (make-temp-file "ox-gemini-" t))
         (file (expand-file-name (concat name ".org") directory))
         (other (expand-file-name "other.org" directory))
         (org-id-locations (make-hash-table :test #'equal))
         (default-directory (file-name-as-directory directory))
         (org-id-locations-file (expand-file-name ".org-id-locations" directory))
         (org-id-extra-files nil)
         (org-id-track-globally t))
    (unwind-protect
        (progn
          (copy-file (ox-gemini-test--file "fixtures" name "org") file)
          (with-temp-file other
            (insert ":PROPERTIES:\n:ID: ID-OTHER\n:END:\n#+title: Other\n"))
          (puthash "ID-OTHER" other org-id-locations)
          (with-temp-buffer
            (insert-file-contents file)
            (setq buffer-file-name file)
            (set-buffer-modified-p nil)
            (org-mode)
            (org-export-as 'gemini nil nil nil ext-plist)))
      (delete-directory directory t))))
 
(defun ox-gemini-test--expected (name)
  "Return the expected output of fixture NAME."
  (with-temp-buffer
    (insert-file-contents (ox-gemini-test--file "expected" name "gmi"))
    (buffer-string)))
 
(defun ox-gemini-test--difference (actual expected)
  "Describe the first line where ACTUAL differs from EXPECTED, or return nil."
  (let ((a (split-string actual "\n"))
        (e (split-string expected "\n"))
        (line 1))
    (while (and a e (equal (car a) (car e)))
      (setq a (cdr a) e (cdr e) line (1+ line)))
    (when (or a e)
      (format "line %d\n  expected: %S\n  actual:   %S" line (car e) (car a)))))
 
(defun ox-gemini-test--lines-outside-fences (text)
  "Return the lines of TEXT outside preformatted blocks.
An opening fence is kept, as a marker, so that blank lines on both
sides of a block are not taken for neighbours."
  (let (fenced lines)
    (dolist (line (split-string text "\n"))
      (cond ((string-prefix-p "```" line)
             (unless fenced (push "```" lines))
             (setq fenced (not fenced)))
            ((not fenced) (push line lines))))
    (nreverse lines)))
 
(defun ox-gemini-test-update-expected ()
  "Write the current output of every fixture to its file in expected/.
Review the result with a diff before keeping it."
  (interactive)
  (dolist (name ox-gemini-test--fixtures)
    (with-temp-file (ox-gemini-test--file "expected" name "gmi")
      (insert (ox-gemini-test--export name)))))
 
(defmacro ox-gemini-test--define-fixture-tests ()
  "Define one test for each of `ox-gemini-test--fixtures'."
  `(progn
     ,@(mapcar
        (lambda (name)
          `(ert-deftest ,(intern (format "ox-gemini-fixture-%s" name)) ()
             (let ((difference (ox-gemini-test--difference
                                (ox-gemini-test--export ,name)
                                (ox-gemini-test--expected ,name))))
               (when difference (ert-fail difference)))))
        ox-gemini-test--fixtures)))
 
(ox-gemini-test--define-fixture-tests)
 
;;; Checks that hold for every fixture
 
(ert-deftest ox-gemini-one-blank-line-at-most ()
  (dolist (name ox-gemini-test--fixtures)
    (let ((previous-blank nil))
      (dolist (line (ox-gemini-test--lines-outside-fences
                     (ox-gemini-test--export name)))
        (when (and previous-blank (string-empty-p line))
          (ert-fail (format "%s: two blank lines in a row" name)))
        (setq previous-blank (string-empty-p line))))))
 
(ert-deftest ox-gemini-no-trailing-space ()
  (dolist (name ox-gemini-test--fixtures)
    (dolist (line (ox-gemini-test--lines-outside-fences
                   (ox-gemini-test--export name)))
      (when (string-match-p "[ \t]\\'" line)
        (ert-fail (format "%s: trailing white space in %S" name line))))))
 
(ert-deftest ox-gemini-link-lines-are-well-formed ()
  (dolist (name ox-gemini-test--fixtures)
    (dolist (line (ox-gemini-test--lines-outside-fences
                   (ox-gemini-test--export name)))
      (when (and (string-prefix-p "=>" line)
                 (not (string-match-p "\\`=> [^ \t]+\t[^\t]+\\'" line)))
        (ert-fail (format "%s: malformed link line %S" name line))))))
 
;;; Individual behaviours
 
(ert-deftest ox-gemini-broken-id ()
  (let ((case-fold-search nil)
        (marked (ox-gemini-test--export "broken" '(:with-broken-links mark)))
        (ignored (ox-gemini-test--export "broken" '(:with-broken-links t))))
    (should (string-match-p (regexp-quote "[BROKEN LINK: no-such-id]") marked))
    (should-not (string-match-p "BROKEN" ignored))
    ;; The list item that held only the link is left as an empty bullet.
    (should (string-match-p "^\\* *$" ignored)))
  (should-error (ox-gemini-test--export "broken" '(:with-broken-links nil))
                :type 'user-error))
 
;; What `org-publish' sets: file links into the base directory are made
;; relative to the exported file, the others are left as they are.
(ert-deftest ox-gemini-file-links-and-base-directory ()
  (let* ((directory (make-temp-file "ox-gemini-base-" t))
         (file (expand-file-name "note.org" directory))
         (inside (expand-file-name "inside.org" directory)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (format "- [[file:%s][Inside]]\n- [[file:/etc/hosts][Outside]]\n"
                            inside)))
          (with-temp-buffer
            (insert-file-contents file)
            (setq buffer-file-name file)
            (set-buffer-modified-p nil)
            (org-mode)
            (let ((with-base (org-export-as 'gemini nil nil t
                                            (list :base-directory directory)))
                  (without-base (org-export-as 'gemini nil nil t)))
              (should (string-match-p "^=> inside\\.gmi\t" with-base))
              (should (string-match-p "^=> /etc/hosts\t" with-base))
              (should (string-match-p
                       (concat "^=> " (regexp-quote directory) "/inside\\.gmi\t")
                       without-base)))))
      (delete-directory directory t))))
 
;; Org 9.7 counts one blank line too many after a fixed-width block, so
;; the blank line at its end is not compared.
(ert-deftest ox-gemini-fixed-width ()
  (should (equal (string-trim-right (ox-gemini-test--export "fixed"))
                 "# Fixed\n\n```\nfixed width\n  indented\n```")))
 
(ert-deftest ox-gemini-title-can-be-left-out ()
  (should (string-prefix-p "# Headings\n"
                           (ox-gemini-test--export "headings")))
  (should-not (string-match-p
               "\\`# Headings"
               (ox-gemini-test--export "headings" '(:with-title nil)))))
 
(ert-deftest ox-gemini-byte-compiles-without-warnings ()
  (let* ((source (locate-library "ox-gemini.el" t))
         (directory (make-temp-file "ox-gemini-compile-" t))
         (copy (expand-file-name "ox-gemini.el" directory))
         (byte-compile-error-on-warn t))
    (should source)
    (unwind-protect
        (progn (copy-file source copy)
               (should (byte-compile-file copy)))
      (delete-directory directory t))))
 
(provide 'ox-gemini-tests)
;;; ox-gemini-tests.el ends here
