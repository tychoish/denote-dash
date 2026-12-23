;;; test-denote-dash.el --- ERT tests for denote-dash.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests for the pure functions in denote-dash.el: filter expression evaluator,
;; sequence hierarchy utilities, fold visibility logic, and column validation.

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'denote-dash)
(require 'denote-review)

(defvar orgx-capture-default-agent-plans-file nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--char-digit-p

(ert-deftest denote-dash-test/char-digit-p-digits ()
  "Digit characters 0-9 return non-nil."
  (should (denote-dash--char-digit-p ?0))
  (should (denote-dash--char-digit-p ?5))
  (should (denote-dash--char-digit-p ?9)))

(ert-deftest denote-dash-test/char-digit-p-letters ()
  "Letter characters return nil."
  (should-not (denote-dash--char-digit-p ?a))
  (should-not (denote-dash--char-digit-p ?z))
  (should-not (denote-dash--char-digit-p ?A)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--sequence-depth

(ert-deftest denote-dash-test/sequence-depth-root ()
  "Root-level sequence IDs have depth 0."
  (should (= 0 (denote-dash--sequence-depth "1")))
  (should (= 0 (denote-dash--sequence-depth "2")))
  (should (= 0 (denote-dash--sequence-depth "10"))))

(ert-deftest denote-dash-test/sequence-depth-children ()
  "First-level children have depth 1."
  (should (= 1 (denote-dash--sequence-depth "1a")))
  (should (= 1 (denote-dash--sequence-depth "1b")))
  (should (= 1 (denote-dash--sequence-depth "2a"))))

(ert-deftest denote-dash-test/sequence-depth-grandchildren ()
  "Second-level children have depth 2."
  (should (= 2 (denote-dash--sequence-depth "1a1")))
  (should (= 2 (denote-dash--sequence-depth "1b2"))))

(ert-deftest denote-dash-test/sequence-depth-deeper ()
  "Third-level has depth 3."
  (should (= 3 (denote-dash--sequence-depth "1a1a")))
  (should (= 3 (denote-dash--sequence-depth "1a1b"))))

(ert-deftest denote-dash-test/sequence-depth-nil ()
  "Nil and empty string return depth 0."
  (should (= 0 (denote-dash--sequence-depth nil)))
  (should (= 0 (denote-dash--sequence-depth ""))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--sequence-descendant-p

(ert-deftest denote-dash-test/descendant-p-direct-child ()
  "Direct children are recognized as descendants."
  (should (denote-dash--sequence-descendant-p "1" "1a"))
  (should (denote-dash--sequence-descendant-p "1a" "1a1"))
  (should (denote-dash--sequence-descendant-p "1a1" "1a1a")))

(ert-deftest denote-dash-test/descendant-p-grandchild ()
  "Grandchildren are recognized as descendants."
  (should (denote-dash--sequence-descendant-p "1" "1a1"))
  (should (denote-dash--sequence-descendant-p "1" "1a1a")))

(ert-deftest denote-dash-test/descendant-p-same-level-sibling ()
  "Same-level siblings are not descendants (same prefix, same char type)."
  (should-not (denote-dash--sequence-descendant-p "1" "10"))
  (should-not (denote-dash--sequence-descendant-p "1" "11"))
  (should-not (denote-dash--sequence-descendant-p "1a" "1ab")))

(ert-deftest denote-dash-test/descendant-p-equal-ids ()
  "An ID is not its own descendant."
  (should-not (denote-dash--sequence-descendant-p "1" "1"))
  (should-not (denote-dash--sequence-descendant-p "1a" "1a")))

(ert-deftest denote-dash-test/descendant-p-unrelated ()
  "Unrelated IDs return nil."
  (should-not (denote-dash--sequence-descendant-p "2" "1a"))
  (should-not (denote-dash--sequence-descendant-p "1b" "1a1")))

(ert-deftest denote-dash-test/descendant-p-nil ()
  "Nil arguments return nil."
  (should-not (denote-dash--sequence-descendant-p nil "1a"))
  (should-not (denote-dash--sequence-descendant-p "1" nil))
  (should-not (denote-dash--sequence-descendant-p nil nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--direct-child-p

(ert-deftest denote-dash-test/direct-child-p-yes ()
  "Immediate children are recognized."
  (should (denote-dash--direct-child-p "1" "1a"))
  (should (denote-dash--direct-child-p "1a" "1a1"))
  (should (denote-dash--direct-child-p "1a1" "1a1a")))

(ert-deftest denote-dash-test/direct-child-p-grandchild ()
  "Grandchildren are not direct children."
  (should-not (denote-dash--direct-child-p "1" "1a1"))
  (should-not (denote-dash--direct-child-p "1" "1a1a")))

(ert-deftest denote-dash-test/direct-child-p-unrelated ()
  "Unrelated IDs return nil."
  (should-not (denote-dash--direct-child-p "2" "1a"))
  (should-not (denote-dash--direct-child-p "1b" "1a1")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--sequence-in-narrow-p

(ert-deftest denote-dash-test/in-narrow-p-exact-match ()
  "A sequence equal to a narrowed entry is in the narrow set."
  (should (denote-dash--sequence-in-narrow-p "1a" '("1a"))))

(ert-deftest denote-dash-test/in-narrow-p-descendant-match ()
  "A descendant of a narrowed sequence is in the narrow set."
  (should (denote-dash--sequence-in-narrow-p "1a1" '("1a"))))

(ert-deftest denote-dash-test/in-narrow-p-unrelated ()
  "An unrelated sequence is not in the narrow set."
  (should-not (denote-dash--sequence-in-narrow-p "2" '("1a"))))

(ert-deftest denote-dash-test/in-narrow-p-multiple-narrowed ()
  "Matching any one of several narrowed sequences is sufficient."
  (should (denote-dash--sequence-in-narrow-p "2b" '("1a" "2"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--file-visible-p with sequence narrowing

(ert-deftest denote-dash-test/file-visible-narrowed-shows-descendant ()
  "With a narrow set active, descendants of a narrowed sequence are visible."
  (let ((denote-dash--current-filter nil)
        (denote-dash--narrowed-sequences '("1a"))
        (denote-dash--active-directory nil)
        (denote-dash--show-non-sequence t)
        (denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (should (denote-dash--file-visible-p
             "/tmp/20240101T120000==1a1--child.org" '("1a" "1a1")))))

(ert-deftest denote-dash-test/file-visible-narrowed-hides-unrelated ()
  "With a narrow set active, unrelated sequences are hidden."
  (let ((denote-dash--current-filter nil)
        (denote-dash--narrowed-sequences '("1a"))
        (denote-dash--active-directory nil)
        (denote-dash--show-non-sequence t)
        (denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (should-not (denote-dash--file-visible-p
                 "/tmp/20240101T120000==2--other.org" '("1a" "2")))))

(ert-deftest denote-dash-test/file-visible-nil-narrow-shows-everything ()
  "A nil narrow set imposes no restriction."
  (let ((denote-dash--current-filter nil)
        (denote-dash--narrowed-sequences nil)
        (denote-dash--active-directory nil)
        (denote-dash--show-non-sequence t)
        (denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (should (denote-dash--file-visible-p
             "/tmp/20240101T120000==2--other.org" '("1a" "2")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--matches-p

(ert-deftest denote-dash-test/matches-p-nil-filter ()
  "nil filter matches everything."
  (should (denote-dash--matches-p '() nil))
  (should (denote-dash--matches-p '("foo" "bar") nil)))

(ert-deftest denote-dash-test/matches-p-string-hit ()
  "String filter matches when keyword is present."
  (should (denote-dash--matches-p '("project" "journal") "project"))
  (should (denote-dash--matches-p '("project") "project")))

(ert-deftest denote-dash-test/matches-p-string-miss ()
  "String filter does not match when keyword is absent."
  (should-not (denote-dash--matches-p '("journal") "project"))
  (should-not (denote-dash--matches-p '() "project")))

(ert-deftest denote-dash-test/matches-p-and ()
  "(and ...) requires all keywords."
  (should (denote-dash--matches-p '("project" "reference") '(and "project" "reference")))
  (should-not (denote-dash--matches-p '("project") '(and "project" "reference"))))

(ert-deftest denote-dash-test/matches-p-or ()
  "(or ...) requires at least one keyword."
  (should (denote-dash--matches-p '("journal") '(or "project" "journal")))
  (should (denote-dash--matches-p '("project") '(or "project" "journal")))
  (should-not (denote-dash--matches-p '("idea") '(or "project" "journal"))))

(ert-deftest denote-dash-test/matches-p-not ()
  "(not ...) inverts the match."
  (should (denote-dash--matches-p '("journal") '(not "project")))
  (should-not (denote-dash--matches-p '("project") '(not "project"))))

(ert-deftest denote-dash-test/matches-p-nested ()
  "Nested expressions compose correctly."
  (let ((kws '("project" "idea")))
    (should (denote-dash--matches-p kws '(and "project" (not "archive"))))
    (should-not (denote-dash--matches-p kws '(and "project" (not "idea"))))))

(ert-deftest denote-dash-test/matches-p-or-and-not ()
  "Mixed (or (and ...) ...) forms evaluate correctly."
  (should (denote-dash--matches-p '("project") '(or (and "project" "reference") "project")))
  (should-not (denote-dash--matches-p '("idea") '(or (and "project" "reference") "project"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--valid-filter-p

(ert-deftest denote-dash-test/valid-filter-nil ()
  "nil is a valid filter."
  (should (denote-dash--valid-filter-p nil)))

(ert-deftest denote-dash-test/valid-filter-string ()
  "Strings are valid filters."
  (should (denote-dash--valid-filter-p "project")))

(ert-deftest denote-dash-test/valid-filter-compound ()
  "Compound forms are valid when their sub-expressions are valid."
  (should (denote-dash--valid-filter-p '(and "a" "b")))
  (should (denote-dash--valid-filter-p '(or "a" (not "b"))))
  (should (denote-dash--valid-filter-p '(not "a"))))

(ert-deftest denote-dash-test/valid-filter-invalid ()
  "Unknown form heads return nil."
  (should-not (denote-dash--valid-filter-p '(xor "a" "b")))
  (should-not (denote-dash--valid-filter-p 42))
  (should-not (denote-dash--valid-filter-p '(and "a" 99))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--fold-visible-p

(ert-deftest denote-dash-test/fold-visible-nil-seq ()
  "Non-sequence notes (nil seq-id) are always visible."
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (should (denote-dash--fold-visible-p nil '("1" "1a")))))

(ert-deftest denote-dash-test/fold-visible-no-ancestors ()
  "Root with no ancestors is always visible."
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (should (denote-dash--fold-visible-p "1" '("1" "1a" "1a1")))))

(ert-deftest denote-dash-test/fold-visible-folded-ancestor-hides ()
  "A folded ancestor hides its descendants."
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (setf (map-elt denote-dash--fold-state "1") 'folded)
    (should-not (denote-dash--fold-visible-p "1a" '("1" "1a" "1a1")))
    (should-not (denote-dash--fold-visible-p "1a1" '("1" "1a" "1a1")))))

(ert-deftest denote-dash-test/fold-visible-children-shows-direct-child ()
  "A `children' ancestor shows its direct children but hides deeper descendants."
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (setf (map-elt denote-dash--fold-state "1") 'children)
    (should     (denote-dash--fold-visible-p "1a"  '("1" "1a" "1a1")))
    (should-not (denote-dash--fold-visible-p "1a1" '("1" "1a" "1a1")))))

(ert-deftest denote-dash-test/fold-visible-subtree-shows-all ()
  "A `subtree' ancestor (default) shows all descendants."
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth nil))
    (setf (map-elt denote-dash--fold-state "1") 'subtree)
    (should (denote-dash--fold-visible-p "1a"  '("1" "1a" "1a1")))
    (should (denote-dash--fold-visible-p "1a1" '("1" "1a" "1a1")))))

(ert-deftest denote-dash-test/fold-visible-global-depth-zero ()
  "Global depth 0 shows only root-level (depth-0) sequences."
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth 0))
    (should     (denote-dash--fold-visible-p "1"   '("1" "1a" "1a1")))
    (should-not (denote-dash--fold-visible-p "1a"  '("1" "1a" "1a1")))
    (should-not (denote-dash--fold-visible-p "1a1" '("1" "1a" "1a1")))))

(ert-deftest denote-dash-test/fold-visible-global-depth-one ()
  "Global depth 1 shows roots and first-level children."
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (denote-dash--global-cycle-depth 1))
    (should     (denote-dash--fold-visible-p "1"   '("1" "1a" "1a1")))
    (should     (denote-dash--fold-visible-p "1a"  '("1" "1a" "1a1")))
    (should-not (denote-dash--fold-visible-p "1a1" '("1" "1a" "1a1")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash-close-all-notes (buffer-based)
;;
;; NOTE: this command closes ALL open Denote note buffers in the session,
;; so these tests are only safe in a fresh (batch) Emacs, never a live one
;; with real notes open.

(require 'cl-lib)

(defun denote-dash-test--visit-note (dir id title &optional write)
  "Open a buffer visiting a Denote-named note in DIR and return it.
ID is the timestamp identifier, TITLE the note title.  When WRITE is
non-nil the file is created on disk first; otherwise the buffer visits a
path that does not yet exist."
  (let ((file (expand-file-name
               (format "%s--%s.org" id (downcase (replace-regexp-in-string " " "-" title)))
               dir)))
    (when write
      (with-temp-file file
        (insert "#+title:      " title "\n#+identifier: " id "\n\nBody.\n")))
    (find-file-noselect file)))

(ert-deftest denote-dash-test/close-all-notes-none-open ()
  "With no Denote note buffers open, the command reports and does nothing."
  (should (equal "No open Denote note buffers" (denote-dash-close-all-notes))))

(ert-deftest denote-dash-test/close-all-notes-kills-unmodified ()
  "Unmodified note buffers are closed without prompting."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((buf (denote-dash-test--visit-note dir "20240101T120000" "Note" t)))
          (should (buffer-live-p buf))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (error "should not prompt for unmodified buffer")))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (error "should not prompt for unmodified buffer"))))
            (denote-dash-close-all-notes))
          (should-not (buffer-live-p buf)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/close-all-notes-saves-modified-existing ()
  "A modified buffer whose file exists prompts to save, then is closed."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((buf (denote-dash-test--visit-note dir "20240101T120000" "Note" t)))
          (with-current-buffer buf
            (goto-char (point-max))
            (insert "extra\n"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (denote-dash-close-all-notes))
          (should-not (buffer-live-p buf))
          (with-temp-buffer
            (insert-file-contents (expand-file-name "20240101T120000--note.org" dir))
            (should (search-forward "extra" nil t))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/close-all-notes-missing-file-discard ()
  "A modified buffer whose file is gone is not recreated when the user declines."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((buf (denote-dash-test--visit-note dir "20240101T120000" "Gone" nil))
               (file (buffer-file-name buf)))
          (with-current-buffer buf (insert "unsaved\n"))
          (should-not (file-exists-p file))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
            (denote-dash-close-all-notes))
          (should-not (buffer-live-p buf))
          (should-not (file-exists-p file)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/close-all-notes-missing-file-save-recreates ()
  "Declining is discard; accepting the prompt recreates the missing file."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((buf (denote-dash-test--visit-note dir "20240101T120000" "Gone" nil))
               (file (buffer-file-name buf)))
          (with-current-buffer buf (insert "recreated\n"))
          (should-not (file-exists-p file))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (denote-dash-close-all-notes))
          (should-not (buffer-live-p buf))
          (should (file-exists-p file)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/close-all-notes-ignores-non-denote ()
  "Buffers not visiting a Denote note are left untouched."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((plain (find-file-noselect (expand-file-name "plain.txt" dir))))
          (unwind-protect
              (progn
                (denote-dash-close-all-notes)
                (should (buffer-live-p plain)))
            (with-current-buffer plain (set-buffer-modified-p nil))
            (kill-buffer plain)))
      (delete-directory dir t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--hierarchy-sync-directory

(ert-deftest denote-dash-test/hierarchy-sync-directory-fallback ()
  "With no file property at point, default-directory becomes the first Denote dir."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((denote-directory (list dir)))
          (with-temp-buffer
            (insert "no property here\n")
            (goto-char (point-min))
            (denote-dash--hierarchy-sync-directory)
            (should (equal (car (denote-directories)) default-directory))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/hierarchy-sync-directory-file-at-point ()
  "With a file property at point, default-directory is that file's directory."
  (with-temp-buffer
    (insert (propertize "1a  Title\n"
                        'denote-sequence-hierarchy-file
                        "/some/where/20240101T120000==1a--title.org"))
    (goto-char (point-min))
    (denote-dash--hierarchy-sync-directory)
    (should (equal "/some/where/" default-directory))))

(ert-deftest denote-dash-test/dash-mode-sync-directory ()
  "In `denote-dash-mode', default-directory follows the row at point."
  (with-temp-buffer
    (denote-dash-mode)
    (let ((inhibit-read-only t))
      (insert (propertize "row\n" 'tabulated-list-id "/some/where/20240101T120000--x.org"))
      (goto-char (point-min))
      (denote-dash--hierarchy-sync-directory)
      (should (equal "/some/where/" default-directory))))
  (should (memq #'denote-dash--hierarchy-setup-directory denote-dash-mode-hook)))

(ert-deftest denote-dash-test/hierarchy-mode-hook-registered ()
  "The directory-setup function is on `denote-sequence-hierarchy-mode-hook'."
  (should (memq #'denote-dash--hierarchy-setup-directory
                denote-sequence-hierarchy-mode-hook)))

(ert-deftest denote-dash-test/hierarchy-same-window-hook-registered ()
  "The same-window function is on `denote-sequence-hierarchy-mode-hook'."
  (should (memq #'denote-dash--hierarchy-use-same-window
                denote-sequence-hierarchy-mode-hook)))

(ert-deftest denote-dash-test/hierarchy-use-same-window-sets-local-var ()
  "Running the hook function makes note selection use `find-file'."
  (with-temp-buffer
    (let ((denote-open-link-function #'find-file-other-window))
      (denote-dash--hierarchy-use-same-window)
      (should (eq denote-open-link-function #'find-file))
      (should (local-variable-p 'denote-open-link-function)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash--review-pending-p

(defun denote-dash-test--make-org-note-with-reviewdate (dir id reviewdate)
  "Create a minimal org Denote note in DIR and return its path.
ID is the timestamp string.  REVIEWDATE, when non-nil, is an ISO 8601
date string (\"YYYY-MM-DD\") written as the note's reviewdate frontmatter."
  (let ((file (expand-file-name (concat id "--test.org") dir)))
    (with-temp-file file
      (insert "#+title:      Test\n")
      (insert "#+identifier: " id "\n")
      (when reviewdate (insert "#+reviewdate: [" reviewdate "]\n"))
      (insert "\nBody.\n"))
    file))

(ert-deftest denote-dash-test/review-pending-no-reviewdate ()
  "A note with no reviewdate at all is always pending."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((file (denote-dash-test--make-org-note-with-reviewdate
                     dir "20240101T120000" nil)))
          (should (denote-dash--review-pending-p file)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/review-pending-recent-reviewdate ()
  "A note reviewed today is not pending."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((file (denote-dash-test--make-org-note-with-reviewdate
                     dir "20240101T120000" (format-time-string "%F"))))
          (should-not (denote-dash--review-pending-p file)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/review-pending-stale-reviewdate ()
  "A note reviewed long before the interval is pending again."
  (let ((dir (make-temp-file "denote-dash-test-" t))
        (denote-dash-review-interval-days 90))
    (unwind-protect
        (let ((file (denote-dash-test--make-org-note-with-reviewdate
                     dir "20240101T120000" "2000-01-01")))
          (should (denote-dash--review-pending-p file)))
      (delete-directory dir t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Review indicator functions

(ert-deftest denote-dash-test/review-indicator-icon ()
  "The icon indicator shows a filled circle when pending, blank otherwise."
  (should (equal "●" (denote-dash-review-indicator-icon t)))
  (should (equal " " (denote-dash-review-indicator-icon nil))))

(ert-deftest denote-dash-test/review-indicator-text ()
  "The text indicator shows \"due\" when pending, blank otherwise."
  (should (equal "due" (denote-dash-review-indicator-text t)))
  (should (equal "" (denote-dash-review-indicator-text nil))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tag specs evaluator (+tag, -tag, left-to-right)

(ert-deftest denote-dash-test/matches-tags-p-plus-first ()
  "First spec +tag starts with none included, adds matches."
  (should (denote-dash--matches-tags-p '("project" "elisp") '("+project")))
  (should-not (denote-dash--matches-tags-p '("journal") '("+project"))))

(ert-deftest denote-dash-test/matches-tags-p-minus-first ()
  "First spec -tag starts with all included, removes matches."
  (should-not (denote-dash--matches-tags-p '("draft" "journal") '("-draft")))
  (should (denote-dash--matches-tags-p '("journal") '("-draft"))))

(ert-deftest denote-dash-test/matches-tags-p-left-to-right-order ()
  "Left-to-right evaluation overrides prior state."
  ;; -draft excludes, then +project re-includes if note has project
  (should (denote-dash--matches-tags-p '("draft" "project") '("-draft" "+project")))
  ;; +project includes, then -draft excludes if note has draft
  (should-not (denote-dash--matches-tags-p '("draft" "project") '("+project" "-draft"))))

(ert-deftest denote-dash-test/valid-filter-tags-form ()
  "(tags ...) is a valid filter expression."
  (should (denote-dash--valid-filter-p '(tags "+project" "-draft"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Reviewdate column

(ert-deftest denote-dash-test/reviewdate-column-setup ()
  "The reviewdate column is valid in column order and setup."
  (should (memq 'reviewdate denote-dash-column-order))
  (let ((denote-dash--visible-columns '(sequence title reviewdate)))
    (denote-dash--setup-columns)
    (should (assoc "Reviewdate" (append tabulated-list-format nil)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-review timeframe filtering

(ert-deftest denote-dash-test/denote-review-timeframe-status ()
  "Timeframe status correctly categorizes reviewdate strings relative to today."
  (let ((today-str (format-time-string "%Y-%m-%d")))
    (should (eq 'today (denote-dash--review-timeframe-status today-str)))
    (should (eq 'past (denote-dash--review-timeframe-status "2020-01-01")))))

(ert-deftest denote-dash-test/denote-review-target-file-context ()
  "Target file resolution in review-set-date uses denote-dash--file-at-point."
  (let ((dir (make-temp-file "denote-test" t)))
    (unwind-protect
        (let ((file (denote-dash-test--make-org-note-with-reviewdate dir "20260101T000000" "2020-01-01")))
          (denote-dash-global-mode 1)
          (with-temp-buffer
            (denote-dash-mode)
            (setq tabulated-list-entries `((,file [" " "20260101T000000" "Title" "kw" "id"])))
            (tabulated-list-print t)
            (goto-char (point-min))
            ;; Invoking set-date in denote-dash buffer should set review date on note at point
            (denote-review-set-date)
            (with-current-buffer (find-file-noselect file)
              (goto-char (point-min))
              (should (re-search-forward (format-time-string "%Y-%m-%d") nil t)))))
      (denote-dash-global-mode -1)
      (delete-directory dir t))))

(ert-deftest denote-dash-test/denote-review-display-list-default-filter ()
  "denote-review-display-list without args filters into due notes (past, today, < 1 week)."
  (let ((dir (make-temp-file "denote-test" t)))
    (unwind-protect
        (let* ((today-str (format-time-string "%Y-%m-%d"))
               (file1 (denote-dash-test--make-org-note-with-reviewdate dir "20260101T000000" "2020-01-01"))
               (file2 (denote-dash-test--make-org-note-with-reviewdate dir "20260101T000001" today-str))
               (denote-directory dir))
          (denote-dash-global-mode 1)
          (denote-review-display-list)
          (with-current-buffer "*denote-review-results*"
            (should (= 2 (length (funcall tabulated-list-entries))))))
      (denote-dash-global-mode -1)
      (delete-directory dir t))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Transient key-collision regressions
;;
;; A transient's key strings must be unique and no single-char binding may
;; shadow a multi-char one, else the shadowed suffix is silently unreachable.

(denote-dash--setup-transients)

(ert-deftest denote-dash-test/dispatch-transient-no-key-collisions ()
  "`denote-dash-dispatch' has no duplicate keys.
Prefix-shadowing is checked separately, scoped to the narrow/retag keys
this test suite added: the dispatch has one pre-existing, intentional
prefix overlap between the bare \"c\" (Columns, visible only in
`denote-dash-mode') and \"cd\"/\"cm\" (Convert, visible only in
`markdown-mode') — safe because the two groups are gated by mutually
exclusive major modes and can never be simultaneously reachable."
  (let ((keys (transient-test/collect-keys 'denote-dash-dispatch)))
    (should keys)
    (should-not (transient-test/duplicate-keys keys))))

(ert-deftest denote-dash-test/dispatch-transient-new-keys-no-collisions ()
  "The narrow (`w*'), filter (`fk', `f-'), and retag (`ak') keys have no conflicts."
  (let* ((keys (transient-test/collect-keys 'denote-dash-dispatch))
         (new-keys '("ws" "wt" "ww" "fk" "f-" "ak"))
         (conflicts (transient-test/key-prefix-conflicts keys)))
    (should keys)
    (should-not (member "wk" keys))
    (dolist (nk new-keys)
      (should (= 1 (seq-count (lambda (k) (equal k nk)) keys))))
    (should-not (seq-filter (lambda (c) (or (member (nth 0 c) new-keys)
                                            (member (nth 1 c) new-keys)))
                            conflicts))))

(ert-deftest denote-dash-test/column-transient-no-key-collisions ()
  "`denote-dash-column-transient' has no duplicate keys or key/prefix shadowing."
  (let ((keys (transient-test/collect-keys 'denote-dash-column-transient)))
    (should keys)
    (should-not (transient-test/duplicate-keys keys))
    (should-not (transient-test/key-prefix-conflicts keys))))

(ert-deftest denote-dash-test/setup-transients-multiple-calls-safe ()
  "Calling `denote-dash--setup-transients' repeatedly (with and without force) is safe."
  ;; Initial call
  (should (progn (denote-dash--setup-transients) t))
  (should denote-dash--transients-initialized)
  ;; Repeated calls without force (noop / idempotent)
  (should (progn (denote-dash--setup-transients) t))
  (should (progn (denote-dash--setup-transients) t))
  ;; Force re-runs
  (should (progn (denote-dash--setup-transients t) t))
  (should (progn (denote-dash--setup-transients t) t))
  ;; Check that prefix and layout properties remain intact
  (should (get 'denote-dash-dispatch 'transient--prefix))
  (should (get 'denote-dash-dispatch 'transient--layout))
  (should (get 'denote-dash-column-transient 'transient--prefix))
  (should (get 'denote-dash-column-transient 'transient--layout))
  (should (get 'denote-dash-sort-transient 'transient--prefix))
  (should (get 'denote-dash-sort-transient 'transient--layout)))

(ert-deftest denote-dash-test/setup-transients-no-key-collisions-after-force-reinit ()
  "Prefix layouts remain free of duplicate keys after repeated forced re-initialization."
  (dotimes (_ 3)
    (denote-dash--setup-transients t))
  (let ((dispatch-keys (transient-test/collect-keys 'denote-dash-dispatch))
        (col-keys (transient-test/collect-keys 'denote-dash-column-transient)))
    (should dispatch-keys)
    (should-not (transient-test/duplicate-keys dispatch-keys))
    (should col-keys)
    (should-not (transient-test/duplicate-keys col-keys))
    (should-not (transient-test/key-prefix-conflicts col-keys))))

(ert-deftest denote-dash-test/setup-transients-stubs-ensure-init ()
  "Interactive command wrappers for transients invoke setup when uninitialized."
  (let ((denote-dash--transients-initialized nil))
    (denote-dash--setup-transients)
    (should denote-dash--transients-initialized)
    (should (commandp 'denote-dash-dispatch))
    (should (commandp 'denote-dash-column-transient))
    (should (commandp 'denote-dash-sort-transient))
    (should (commandp 'denote-dash-toggle-front-matter-titles))))

(ert-deftest denote-dash-test/setup-transients-suffix-toggle-front-matter ()
  "The toggle-front-matter suffix works and toggles state correctly after setup."
  (denote-dash--setup-transients t)
  (with-temp-buffer
    (denote-dash-mode)
    (let ((denote-dash-title-source 'filename))
      (call-interactively #'denote-dash-toggle-front-matter-titles)
      (should (eq denote-dash-title-source 'front-matter))
      (call-interactively #'denote-dash-toggle-front-matter-titles)
      (should (eq denote-dash-title-source 'filename)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Saved views (Bookmarks)

(ert-deftest denote-dash-test/bookmark-save-and-jump-roundtrip ()
  "Save captures all slots and jump restores every slot."
  (let ((denote-dash-saved-views nil))
    (with-temp-buffer
      (denote-dash-mode)
      (setq-local denote-dash--current-filter '("tag:project"))
      (setq-local denote-dash--narrowed-sequences '("7a"))
      (setq-local denote-dash--active-directory "/tmp/silo")
      (setq-local denote-dash--grep-filter "TODO")
      (setq-local denote-dash--show-non-sequence nil)
      (setq-local denote-dash--visible-columns '(sequence title keywords))
      (setq tabulated-list-sort-key '("Title" . nil))

      (denote-dash-bookmark-save "my-view")
      (should (= 1 (length denote-dash-saved-views)))

      ;; Reset buffer local state
      (setq-local denote-dash--current-filter nil)
      (setq-local denote-dash--narrowed-sequences nil)
      (setq-local denote-dash--active-directory nil)
      (setq-local denote-dash--grep-filter nil)
      (setq-local denote-dash--show-non-sequence t)
      (setq-local denote-dash--visible-columns '(title))
      (setq tabulated-list-sort-key nil)

      (denote-dash-bookmark-jump "my-view")

      (should (equal '("tag:project") denote-dash--current-filter))
      (should (equal '("7a") denote-dash--narrowed-sequences))
      (should (equal "/tmp/silo" denote-dash--active-directory))
      (should (equal "TODO" denote-dash--grep-filter))
      (should-not denote-dash--show-non-sequence)
      (should (equal '(sequence title keywords) denote-dash--visible-columns))
      (should (equal '("Title" . nil) tabulated-list-sort-key)))))

(ert-deftest denote-dash-test/bookmark-save-overwrite-confirmation ()
  "Overwriting an existing bookmark prompts for confirmation."
  (let ((denote-dash-saved-views nil))
    (with-temp-buffer
      (denote-dash-mode)
      (setq-local denote-dash--current-filter '("first"))
      (denote-dash-bookmark-save "view1")

      (setq-local denote-dash--current-filter '("second"))
      ;; Confirm overwrite
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (denote-dash-bookmark-save "view1"))
      (should (= 1 (length denote-dash-saved-views)))
      (should (equal '("second") (denote-dash-view-filter (car denote-dash-saved-views))))

      ;; Reject overwrite
      (setq-local denote-dash--current-filter '("third"))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
        (should-error (denote-dash-bookmark-save "view1") :type 'user-error))
      (should (equal '("second") (denote-dash-view-filter (car denote-dash-saved-views)))))))

(ert-deftest denote-dash-test/bookmark-delete ()
  "Delete removes only the named entry from `denote-dash-saved-views'."
  (let ((denote-dash-saved-views nil))
    (with-temp-buffer
      (denote-dash-mode)
      (denote-dash-bookmark-save "v1")
      (denote-dash-bookmark-save "v2")
      (should (= 2 (length denote-dash-saved-views)))

      (denote-dash-bookmark-delete "v1")
      (should (= 1 (length denote-dash-saved-views)))
      (should (equal "v2" (denote-dash-view-name (car denote-dash-saved-views)))))))

(ert-deftest denote-dash-test/bookmark-rename ()
  "Rename updates the name slot without touching other slots."
  (let ((denote-dash-saved-views nil))
    (with-temp-buffer
      (denote-dash-mode)
      (setq-local denote-dash--current-filter '("test"))
      (denote-dash-bookmark-save "v1")

      (denote-dash-bookmark-rename "v1" "v1-renamed")
      (should (equal "v1-renamed" (denote-dash-view-name (car denote-dash-saved-views))))
      (should (equal '("test") (denote-dash-view-filter (car denote-dash-saved-views)))))))

(ert-deftest denote-dash-test/bookmark-jump-degrades-removed-column ()
  "Jump against a view referencing a since-removed column degrades gracefully."
  (let ((denote-dash-saved-views nil))
    (with-temp-buffer
      (denote-dash-mode)
      (setq-local denote-dash--visible-columns '(sequence title non-existent-column keywords))
      (denote-dash-bookmark-save "bad-col-view")

      (denote-dash-bookmark-jump "bad-col-view")
      (should-not (member 'non-existent-column denote-dash--visible-columns))
      (should (equal '(sequence title keywords) denote-dash--visible-columns)))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Grep and non-sequence visibility tests

(ert-deftest denote-dash-test/file-grep-matches-p ()
  "File grep helper matches text content in file ignoring case."
  (let ((tmp (make-temp-file "denote-test-grep" nil ".org" "Intro to denote-dash\nDashboard logic\n")))
    (unwind-protect
        (progn
          (should (denote-dash--file-grep-matches-p tmp "Intro"))
          (should (denote-dash--file-grep-matches-p tmp "dashboard"))
          (should-not (denote-dash--file-grep-matches-p tmp "non-existent-keyword")))
      (delete-file tmp))))

(ert-deftest denote-dash-test/file-visible-p-grep-filter ()
  "File visibility honors `denote-dash--grep-filter'."
  (let ((tmp-match (make-temp-file "denote-grep-match" nil ".org" "Target string here"))
        (tmp-miss  (make-temp-file "denote-grep-miss" nil ".org" "Different content here")))
    (unwind-protect
        (let ((denote-dash--current-filter nil)
              (denote-dash--narrowed-sequences nil)
              (denote-dash--active-directory nil)
              (denote-dash--show-non-sequence t)
              (denote-dash--fold-state (make-hash-table :test 'equal)))
          (let ((denote-dash--grep-filter "Target"))
            (should (denote-dash--file-visible-p tmp-match nil))
            (should-not (denote-dash--file-visible-p tmp-miss nil))))
      (delete-file tmp-match)
      (delete-file tmp-miss))))

(ert-deftest denote-dash-test/file-visible-p-show-non-sequence ()
  "Show-non-sequence toggle controls visibility of files without sequence ID."
  (let ((seq-file "/tmp/20240101T120000==1--test__tag.org")
        (non-seq-file "/tmp/20240101T120000--test__tag.org")
        (denote-dash--current-filter nil)
        (denote-dash--narrowed-sequences nil)
        (denote-dash--active-directory nil)
        (denote-dash--grep-filter nil)
        (denote-dash--fold-state (make-hash-table :test 'equal)))
    (let ((denote-dash--show-non-sequence nil))
      (should (denote-dash--file-visible-p seq-file '("1")))
      (should-not (denote-dash--file-visible-p non-seq-file '("1"))))
    (let ((denote-dash--show-non-sequence t))
      (should (denote-dash--file-visible-p seq-file '("1")))
      (should (denote-dash--file-visible-p non-seq-file '("1"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Format ID and datetree helper tests

(ert-deftest denote-dash-test/format-id ()
  "Formatting timestamp IDs inserts hyphen and colon delimiters."
  (should (equal "2024-03-15 12:30:00" (denote-dash--format-id "20240315T123000")))
  (should (equal "" (denote-dash--format-id nil)))
  (should (equal "short" (denote-dash--format-id "short"))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Buffer renaming, link formatting, and global mode / keymap tests

(ert-deftest denote-dash-test/rename-buffer-with-sequence ()
  "Buffer visiting a sequence note is renamed to `[d:SEQ] TITLE`."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000==1a--hello-world.org" dir))
               buf)
          (with-temp-file file
            (insert "#+title: Hello World\n#+identifier: 20240101T120000\n#+signature: 1a\n"))
          (setq buf (find-file-noselect file))
          (with-current-buffer buf
            (denote-dash-rename-buffer)
            (should (equal (buffer-name) "[d:1a] Hello World")))
          (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/rename-buffer-without-sequence ()
  "Buffer visiting a note without a sequence is renamed to `TITLE`."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000--plain-note.org" dir))
               buf)
          (with-temp-file file
            (insert "#+title: Plain Note\n#+identifier: 20240101T120000\n"))
          (setq buf (find-file-noselect file))
          (with-current-buffer buf
            (denote-dash-rename-buffer)
            (should (equal (buffer-name) "Plain Note")))
          (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/rename-buffer-fallback-to-filename ()
  "Buffer visiting a note without front-matter title falls back to filename title."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000--fallback-note.org" dir))
               buf)
          (with-temp-file file
            (insert "#+identifier: 20240101T120000\n"))
          (setq buf (find-file-noselect file))
          (with-current-buffer buf
            (denote-dash-rename-buffer)
            (should (equal (buffer-name) "fallback-note")))
          (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/rename-buffer-renames-argument-not-current ()
  "An explicit BUFFER is renamed even when another buffer is current."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000==1a--hello-world.org" dir))
               (other (generate-new-buffer "other"))
               buf)
          (with-temp-file file
            (insert "#+title: Hello World\n#+identifier: 20240101T120000\n#+signature: 1a\n"))
          (setq buf (find-file-noselect file))
          (with-current-buffer other
            (denote-dash-rename-buffer buf)
            (should (equal (buffer-name) "other")))
          (should (equal (buffer-name buf) "[d:1a] Hello World"))
          (kill-buffer other)
          (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/rename-existing-buffers-renames-open-notes ()
  "Notes opened before the mode was enabled are renamed; others are untouched."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000==1a--hello-world.org" dir))
               (plain (expand-file-name "notes.txt" dir))
               (denote-rename-buffer-function #'denote-dash-rename-buffer)
               note-buf plain-buf)
          (with-temp-file file
            (insert "#+title: Hello World\n#+identifier: 20240101T120000\n#+signature: 1a\n"))
          (with-temp-file plain (insert "not a note\n"))
          (setq note-buf (find-file-noselect file)
                plain-buf (find-file-noselect plain))
          (should (equal (buffer-name note-buf) "20240101T120000==1a--hello-world.org"))
          (denote-dash-rename-existing-buffers)
          (should (equal (buffer-name note-buf) "[d:1a] Hello World"))
          (should (equal (buffer-name plain-buf) "notes.txt"))
          (kill-buffer note-buf)
          (kill-buffer plain-buf))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/rename-existing-buffers-sets-callback-context ()
  "Configured renamers run in each file's buffer."
  (let* ((directory (make-temp-file "denote-dash-test-" t))
         (file (expand-file-name "20240101T120000--note.org" directory))
         (denote-rename-buffer-function
          (lambda (buffer)
            (when (equal (buffer-file-name buffer) file)
              (should (eq (current-buffer) buffer)))))
         note-buffer)
    (unwind-protect
        (progn
          (with-temp-file file (insert "#+title: Note\n"))
          (setq note-buffer (find-file-noselect file))
          (with-temp-buffer
            (denote-dash-rename-existing-buffers)))
      (when (buffer-live-p note-buffer) (kill-buffer note-buffer))
      (delete-directory directory t))))

(ert-deftest denote-dash-test/global-mode-renames-open-notes ()
  "Enabling `denote-dash-global-mode' renames already-open Denote buffers."
  (let ((dir (make-temp-file "denote-dash-test-" t))
        (denote-dash-global-mode nil))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000==1a--hello-world.org" dir))
               buf)
          (with-temp-file file
            (insert "#+title: Hello World\n#+identifier: 20240101T120000\n#+signature: 1a\n"))
          (setq buf (find-file-noselect file))
          (unwind-protect
              (progn
                (denote-dash-global-mode 1)
                (should (equal (buffer-name buf) "[d:1a] Hello World")))
            (denote-dash-global-mode -1)
            (kill-buffer buf)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/note-label-prefix ()
  "Note label in completion formats sequence as `[d:SEQ] TITLE` with lowercase d."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((seq-file (expand-file-name "20240101T120000==1a--seq-note.org" dir))
              (plain-file (expand-file-name "20240101T130000--plain-note.org" dir)))
          (with-temp-file seq-file
            (insert "#+title: Seq Note\n#+identifier: 20240101T120000\n#+signature: 1a\n"))
          (with-temp-file plain-file
            (insert "#+title: Plain Note\n#+identifier: 20240101T130000\n"))
          (should (equal (denote-dash--note-label seq-file) "[d:1a] Seq Note"))
          (should (equal (denote-dash--note-label plain-file) "Plain Note")))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/link-description-format ()
  "Formats link description as `<title> [<sig>]` or `<title>`."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((seq-file (expand-file-name "20240101T120000==1a--seq-note.org" dir))
              (plain-file (expand-file-name "20240101T130000--plain-note.org" dir)))
          (with-temp-file seq-file
            (insert "#+title: Seq Note\n#+identifier: 20240101T120000\n#+signature: 1a\n"))
          (with-temp-file plain-file
            (insert "#+title: Plain Note\n#+identifier: 20240101T130000\n"))
          ;; With signature: a trailing zero-width space keeps the closing
          ;; bracket of the signature from ending the Org link early.
          (should (equal "Seq Note [1a]\u200b" (denote-dash-link-description-format seq-file)))
          ;; Without signature
          (should (equal "Plain Note" (denote-dash-link-description-format plain-file)))
          ;; Active region override
          (cl-letf (((symbol-function 'denote--get-active-region-content) (lambda () "custom anchor")))
            (should (equal "custom anchor" (denote-dash-link-description-format seq-file)))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/link-description-survives-org-link-parsing ()
  "A link built from the description keeps the full `TITLE [SIG]' text."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((seq-file (expand-file-name "20240101T120000==1a--seq-note.org" dir)))
          (with-temp-file seq-file
            (insert "#+title: Seq Note\n#+identifier: 20240101T120000\n#+signature: 1a\n"))
          (let ((link (format "[[denote:20240101T120000][%s]]"
                              (denote-dash-link-description-format seq-file))))
            (with-temp-buffer
              (org-mode)
              (insert link)
              (goto-char (point-min))
              (let ((element (org-element-context)))
                (should (eq 'link (org-element-type element)))
                (should (equal "denote:20240101T120000"
                               (org-element-property :raw-link element)))
                (should (equal "Seq Note [1a]\u200b"
                               (buffer-substring-no-properties
                                (org-element-property :contents-begin element)
                                (org-element-property :contents-end element))))))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/global-mode-toggles-prefix ()
  "Enabling denote-dash-global-mode binds prefix; disabling removes it."
  (let ((denote-dash-global-mode nil)
        (denote-dash-global-prefix "C-c d"))
    (denote-dash-global-mode 1)
    (should (equal (keymap-lookup denote-dash-global-mode-map "C-c d")
                   denote-dash-global-map))
    (denote-dash-global-mode -1)
    (should-not (keymap-lookup denote-dash-global-mode-map "C-c d"))))

(ert-deftest denote-dash-test/global-map-submaps ()
  "Master prefix map binds expected commands and submaps."
  (should (equal (keymap-lookup denote-dash-global-map ",") #'denote-dash))
  (should (equal (keymap-lookup denote-dash-global-map ".") #'denote-dash-dispatch))
  (should (equal (keymap-lookup denote-dash-global-map "n") #'denote))
  (should (equal (keymap-lookup denote-dash-global-map "m") #'denote-open-or-create))
  (should (equal (keymap-lookup denote-dash-global-map "b") #'denote-dash-backlinks))
  (should (equal (keymap-lookup denote-dash-global-map "r") #'denote-dash-rename-file))
  (should (keymap-lookup denote-dash-global-map "f"))
  (should (keymap-lookup denote-dash-global-map "s"))
  (should (keymap-lookup denote-dash-global-map "o"))
  (should (keymap-lookup denote-dash-global-map "e"))
  (should (keymap-lookup denote-dash-global-map "c"))
  (should (keymap-lookup denote-dash-global-map "h")))

(ert-deftest denote-dash-test/setup-consult-idempotent ()
  "Calling `denote-dash--setup-consult' repeatedly is safe and enables modes."
  (should (progn (denote-dash--setup-consult) t))
  (should denote-dash--consult-initialized)
  (should (progn (denote-dash--setup-consult) t))
  (should (progn (denote-dash--setup-consult t) t))
  (when (fboundp 'consult-denote-mode)
    (should consult-denote-mode))
  (when (fboundp 'consult-notes-denote-mode)
    (should consult-notes-denote-mode)))

(ert-deftest denote-dash-test/global-mode-timer-lifecycle ()
  "Enabling `denote-dash-global-mode' manages consult idle timer; disabling cleans up."
  (let ((denote-dash-global-mode nil)
        (denote-dash-consult-delay 10.0))
    (denote-dash-global-mode 1)
    (should denote-dash--consult-timer)
    (denote-dash-global-mode -1)
    (should-not denote-dash--consult-timer)))

(ert-deftest denote-dash-test/global-mode-after-load-hook ()
  "Enabling `denote-dash-global-mode' manages after-load hook; disabling cleans up."
  (let ((denote-dash-global-mode nil)
        (after-load-functions nil))
    (denote-dash-global-mode 1)
    (should (memq #'denote-dash-global--on-consult-loaded after-load-functions))
    (denote-dash-global-mode -1)
    (should-not (memq #'denote-dash-global--on-consult-loaded after-load-functions))))

(ert-deftest denote-dash-test/global-mode-on-consult-loaded ()
  "Calling `denote-dash-global--on-consult-loaded' calls setup-consult when mode is active."
  (let ((denote-dash-global-mode t)
        (called nil))
    (cl-letf (((symbol-function 'denote-dash--setup-consult)
               (lambda (&rest _) (setq called t))))
      (denote-dash-global--on-consult-loaded "/path/to/consult-denote.el")
      (should called)
      (setq called nil)
      (denote-dash-global--on-consult-loaded "/path/to/consult-notes.el")
      (should called)
      (setq called nil)
      (denote-dash-global--on-consult-loaded "/path/to/other.el")
      (should-not called)
      (let ((denote-dash-global-mode nil))
        (denote-dash-global--on-consult-loaded "/path/to/consult-denote.el")
        (should-not called)))))

(ert-deftest denote-dash-test/consult-stubs-are-commands ()
  "Consult wrapper functions are interactive commands."
  (should (commandp 'denote-dash-find-file))
  (should (commandp 'denote-dash-grep))
  (should (commandp 'denote-dash-consult-notes))
  (should (commandp 'denote-dash-consult-notes-search)))

(ert-deftest denote-dash-test/backlinks-delegation ()
  "denote-dash-backlinks resolves target file and calls denote-backlinks."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000--note.org" dir))
               captured-file)
          (with-temp-file file
            (insert "#+title: Note\n#+identifier: 20240101T120000\n"))
          (cl-letf (((symbol-function 'denote-backlinks) (lambda (&rest _) (setq captured-file buffer-file-name))))
            (denote-dash-backlinks file)
            (should (equal captured-file file))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/rename-file-using-front-matter-no-confirm ()
  "denote-dash-rename-file-using-front-matter suppresses confirmations."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T120000--note.org" dir))
               captured-confirmations)
          (with-temp-file file
            (insert "#+title: Note\n#+identifier: 20240101T120000\n"))
          (cl-letf (((symbol-function 'denote-rename-file-using-front-matter)
                     (lambda (_f) (setq captured-confirmations denote-rename-confirmations))))
            (denote-dash-rename-file-using-front-matter file)
            (should (null captured-confirmations))))
      (delete-directory dir t))))


(ert-deftest denote-dash-test/rename-all-files-using-front-matter-yielding-async ()
  "denote-dash-rename-all-files-using-front-matter processes files via yielding iterator."
  (let* ((files (list "/fake/dir/20260101T000000--one__tag.org"
                      "/fake/dir/20260101T000001--two__tag.org"
                      "/fake/dir/20260101T000002--three__tag.org"))
         (renamed-files nil)
         (done-stats nil))
    (cl-letf (((symbol-function 'denote-rename-file-using-front-matter)
               (lambda (f) (push f renamed-files))))
      (denote-dash-rename-all-files-using-front-matter
       :files files
       :concurrency 1
       :delay 0.0
       :confirm nil
       :on-done (lambda (stats) (setq done-stats stats)))
      ;; Wait for async timers to complete
      (let ((timeout 5.0)
            (start (float-time)))
        (while (and (null done-stats)
                    (< (- (float-time) start) timeout))
          (sit-for 0.02)))
      (should (equal done-stats '(:renamed 3 :errors 0 :total 3)))
      (should (equal (length renamed-files) 3))
      (should-not denote-dash--rename-all-handle))))

(ert-deftest denote-dash-test/rename-all-files-using-front-matter-error-handling ()
  "Errors on individual files do not halt batch rename."
  (let* ((files (list "/fake/dir/ok1.org"
                      "/fake/dir/fail.org"
                      "/fake/dir/ok2.org"))
         (processed nil)
         (done-stats nil))
    (cl-letf (((symbol-function 'denote-rename-file-using-front-matter)
               (lambda (f)
                 (push f processed)
                 (when (string-match-p "fail" f)
                   (error "Disk read error")))))
      (denote-dash-rename-all-files-using-front-matter
       :files files
       :concurrency 1
       :delay 0.0
       :confirm nil
       :on-done (lambda (stats) (setq done-stats stats)))
      (let ((timeout 5.0)
            (start (float-time)))
        (while (and (null done-stats)
                    (< (- (float-time) start) timeout))
          (sit-for 0.02)))
      (should (equal done-stats '(:renamed 2 :errors 1 :total 3)))
      (should (equal (length processed) 3))
      (should-not denote-dash--rename-all-handle))))

(ert-deftest denote-dash-test/rename-all-files-using-front-matter-cancellation ()
  "denote-dash-rename-all-cancel halts an in-flight batch job."
  (let* ((files (list "/fake/dir/1.org" "/fake/dir/2.org" "/fake/dir/3.org" "/fake/dir/4.org"))
         (handle (denote-dash-rename-all-files-using-front-matter
                  :files files
                  :concurrency 1
                  :delay 1.0
                  :confirm nil)))
    (should (denote-dash-rename-all-running-p))
    (denote-dash-rename-all-cancel)
    (should-not (denote-dash-rename-all-running-p))
    (should-not denote-dash--rename-all-handle)))

(ert-deftest denote-dash-test/rename-all-files-using-front-matter-sprite-fleet ()
  "When requested and available, dispatches via sprite-fleet-each."
  (let* ((files (list "/fake/dir/1.org" "/fake/dir/2.org"))
         (dispatched nil)
         (orig-require (symbol-function 'require))
         (orig-fboundp (symbol-function 'fboundp)))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feat &optional path noerror)
                     (if (eq feat 'sprite-fleet) t (funcall orig-require feat path noerror))))
                  ((symbol-function 'fboundp)
                   (lambda (sym)
                     (if (eq sym 'sprite-fleet-each) t (funcall orig-fboundp sym))))
                  ((symbol-function 'sprite-fleet-each)
                   (lambda (_fn target-files &rest _rest)
                     (setq dispatched target-files)
                     :mock-fleet-handle)))
          (denote-dash-rename-all-files-using-front-matter
           :files files
           :use-sprite-fleet t
           :confirm nil)
          (should (equal dispatched files)))
      (setq denote-dash--rename-all-handle nil))))

(ert-deftest denote-dash-test/global-mode-managed-settings ()
  "Enabling `denote-dash-global-mode' applies managed settings; disabling reverts them."
  (let ((denote-dash-global-mode nil)
        (orig-rename (when (boundp 'denote-rename-buffer-function) denote-rename-buffer-function))
        (orig-desc (when (boundp 'denote-link-description-format) denote-link-description-format))
        (orig-save (when (boundp 'denote-save-buffers) denote-save-buffers)))
    (unwind-protect
        (progn
          (setq denote-rename-buffer-function #'ignore)
          (setq denote-link-description-format #'ignore)
          (setq denote-save-buffers nil)
          (denote-dash-global-mode 1)
          (should (eq denote-rename-buffer-function #'denote-dash-rename-buffer))
          (should (eq denote-link-description-format #'denote-dash-link-description-format))
          (should (eq denote-save-buffers t))
          (denote-dash-global-mode -1)
          (should (eq denote-rename-buffer-function #'ignore))
          (should (eq denote-link-description-format #'ignore))
          (should (eq denote-save-buffers nil)))
      (denote-dash-global-mode -1)
      (setq denote-rename-buffer-function orig-rename)
      (setq denote-link-description-format orig-desc)
      (setq denote-save-buffers orig-save))))

(ert-deftest denote-dash-test/global-mode-hierarchy-keymap ()
  "Enabling `denote-dash-global-mode' sets hierarchy keys; disabling removes them."
  (let ((denote-dash-global-mode nil))
    (unwind-protect
        (progn
          (denote-dash-global-mode 1)
          (should (eq (keymap-lookup denote-sequence-hierarchy-mode-map "/") #'denote-dash-hierarchy-filter))
          (should (eq (keymap-lookup denote-sequence-hierarchy-mode-map "-") #'denote-dash-hierarchy-clear-filter))
          (should (eq (keymap-lookup denote-sequence-hierarchy-mode-map "t") #'denote-dash-hierarchy-toggle-show-tags))
          (should (eq (keymap-lookup denote-sequence-hierarchy-mode-map "a") #'denote-dash-hierarchy-actions-menu))
          (denote-dash-global-mode -1)
          (should-not (keymap-lookup denote-sequence-hierarchy-mode-map "/"))
          (should-not (keymap-lookup denote-sequence-hierarchy-mode-map "-"))
          (should-not (keymap-lookup denote-sequence-hierarchy-mode-map "t"))
          (should-not (keymap-lookup denote-sequence-hierarchy-mode-map "a")))
      (denote-dash-global-mode -1))))

(ert-deftest denote-dash-test/global-mode-advice-lifecycle ()
  "Enabling `denote-dash-global-mode' adds advice; disabling removes it."
  (let ((denote-dash-global-mode nil))
    (unwind-protect
        (progn
          (denote-dash-global-mode 1)
          (should (advice-member-p #'denote-dash--advice-link-ol-get-heading-org-only 'denote-link-ol-get-heading))
          (with-temp-buffer
            ;; In non-org buffer, returns nil
            (should-not (denote-dash--advice-link-ol-get-heading-org-only (lambda () "Heading"))))
          (with-temp-buffer
            (org-mode)
            ;; In org-mode buffer, delegates to inner function
            (should (equal "Heading" (denote-dash--advice-link-ol-get-heading-org-only (lambda () "Heading")))))
          (denote-dash-global-mode -1)
          (should-not (advice-member-p #'denote-dash--advice-link-ol-get-heading-org-only 'denote-link-ol-get-heading)))
      (denote-dash-global-mode -1))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash-capture-open-items

(ert-deftest denote-dash-test/capture-open-items-passes-listed-files ()
  "The command hands the files listed in the buffer to orgx."
  (let (received)
    (cl-letf (((symbol-function 'orgx-denote-capture-open-items)
               (lambda (files) (setq received files))))
      (with-temp-buffer
        (setq-local tabulated-list-entries '(("/a.org" . [""]) ("/b.org" . [""])))
        (denote-dash-capture-open-items)
        (should (equal '("/a.org" "/b.org") received))
        (setq-local tabulated-list-entries (lambda () '(("/c.org" . [""]))))
        (denote-dash-capture-open-items)
        (should (equal '("/c.org") received))))))

(ert-deftest denote-dash-test/capture-open-items-requires-orgx ()
  "Without orgx the command signals a user-error instead of silently doing nothing."
  (cl-letf (((symbol-function 'orgx-denote-capture-open-items) nil))
    (should-error (denote-dash-capture-open-items) :type 'user-error)))

(ert-deftest denote-dash-test/capture-open-items-empty-view ()
  "An empty view is an error, not a fallback to every note."
  (cl-letf (((symbol-function 'orgx-denote-capture-open-items) #'ignore))
    (with-temp-buffer
      (setq-local tabulated-list-entries nil)
      (should-error (denote-dash-capture-open-items) :type 'user-error))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; denote-dash-create-agenda-items (workflow for notes with TODOs)

(ert-deftest denote-dash-test/agenda-todo-status ()
  "Detects open TODO status keywords in org notes."
  (let* ((dir (make-temp-file "denote-dash-test" t))
         (f-todo (expand-file-name "20261114T100000--note-a.org" dir))
         (f-prog (expand-file-name "20261114T110000--note-b.org" dir))
         (f-clean (expand-file-name "20261114T120000--note-c.org" dir)))
    (unwind-protect
        (progn
          (with-temp-file f-todo
            (insert "#+title: Note A\n\n* Overview\n** TODO First task\n"))
          (with-temp-file f-prog
            (insert "#+title: Note B\n\n* INPROGRESS In flight\n"))
          (with-temp-file f-clean
            (insert "#+title: Note C\n\n* DONE All done\n* Notes\nJust text\n"))
          (should (equal "TODO" (denote-dash--note-todo-status f-todo)))
          (should (equal "INPROGRESS" (denote-dash--note-todo-status f-prog)))
          (should-not (denote-dash--note-todo-status f-clean)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/agenda-target-follows-plan-mapping ()
  "Standing links follow Orgx's plan mapping unless explicitly overridden."
  (let ((org-directory "/tmp/notes")
        (orgx-capture-default-agent-plans-file "custom-plans.org")
        (denote-dash-agenda-target-file nil))
    (should (equal (denote-dash--resolve-agenda-target-file)
                   "/tmp/notes/custom-plans.org"))
    (let ((denote-dash-agenda-target-file "/tmp/override.org"))
      (should (equal (denote-dash--resolve-agenda-target-file)
                     "/tmp/override.org")))))

(ert-deftest denote-dash-test/agenda-has-link-validation ()
  "Validates whether an agenda file already links to a denote note ID."
  (let* ((dir (make-temp-file "denote-dash-test" t))
         (agenda-f (expand-file-name "agentic.org" dir)))
    (unwind-protect
        (progn
          (with-temp-file agenda-f
            (insert "* Tasks\n** TODO [[denote:20261114T065209][Existing Design [7a6f]​]]\n"))
          (should (denote-dash--agenda-has-link-p "20261114T065209" (list agenda-f)))
          (should-not (denote-dash--agenda-has-link-p "20261114T999999" (list agenda-f))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/agenda-target-follows-template-override ()
  "The resolved capture role takes precedence over its default filename."
  (let ((org-directory "/tmp/notes")
        (orgx-capture-default-agent-plans-file "default.org")
        (denote-dash-agenda-target-file nil))
    (cl-letf (((symbol-function 'orgx-capture-plan-file)
               (lambda () "/tmp/template-override.org")))
      (should (equal (denote-dash--resolve-agenda-target-file)
                     "/tmp/template-override.org")))))

(ert-deftest denote-dash-test/format-agenda-item ()
  "Headings consist only of status and the denote orglink."
  (should (equal "* TODO [[denote:20261114T065209][Design Note]]"
                 (denote-dash--format-agenda-item "TODO" "20261114T065209" "Design Note" 1)))
  (should (equal "** INPROGRESS [[denote:20261114T070644][Diff Analysis]]"
                 (denote-dash--format-agenda-item "INPROGRESS" "20261114T070644" "Diff [Analysis]" 2))))

(ert-deftest denote-dash-test/create-agenda-items-batch ()
  "Filters out existing links and creates agenda items for unlinked notes with TODOs."
  (let* ((dir (make-temp-file "denote-dash-test" t))
         (note-exist (expand-file-name "20261114T010000--exist.org" dir))
         (note-new (expand-file-name "20261114T020000--new-task.org" dir))
         (note-no-todo (expand-file-name "20261114T030000--plain.org" dir))
         (agenda-file (expand-file-name "agentic.org" dir)))
    (unwind-protect
        (progn
          (with-temp-file note-exist
            (insert "#+title: Existing Task\n* TODO Work on this\n"))
          (with-temp-file note-new
            (insert "#+title: Brand New Note\n* TODO Implement feature\n"))
          (with-temp-file note-no-todo
            (insert "#+title: No Todo Note\n* Just text\n"))
          (with-temp-file agenda-file
            (insert "* Tasks\n** TODO [[denote:20261114T010000][Existing Task]]\n"))
          (let* ((agenda-files (list agenda-file))
                 (candidates (denote-dash--agenda-todo-candidates
                              (list note-exist note-new note-no-todo)
                              agenda-files)))
            (should (= 1 (length candidates)))
            (should (equal "20261114T020000" (plist-get (car candidates) :id)))
            (should (equal "Brand New Note" (plist-get (car candidates) :title)))
            ;; Run insertion
            (let ((count (denote-dash--insert-agenda-items candidates agenda-file)))
              (should (= 1 count))
              (with-temp-buffer
                (insert-file-contents agenda-file)
                (should (string-match-p
                         "\\*\\* TODO \\[\\[denote:20261114T020000\\]\\[Brand New Note\\]\\]"
                         (buffer-string)))))))
      (delete-directory dir t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Series views: prefix matching, naming, open-series, marks, transient

(defun denote-dash-test--make-seq-note (dir id sig title)
  "Write a minimal org note in DIR with signature SIG and return its path."
  (let ((file (expand-file-name
               (format "%s==%s--%s.org" id sig (downcase (replace-regexp-in-string " " "-" title)))
               dir)))
    (with-temp-file file
      (insert "#+title:      " title "\n#+identifier: " id "\n#+signature: " sig "\n\nBody.\n"))
    file))

(ert-deftest denote-dash-test/prefix-p-ignores-user-scheme ()
  "Alphanumeric notes match their prefix even with a numeric scheme."
  (let ((denote-sequence-scheme 'numeric))
    (should (denote-dash--advice-sequence-prefix-p '("7" "a" "11") "7a11"))
    (should (denote-dash--advice-sequence-prefix-p '("7" "a" "11") "7a11a2"))
    (should (denote-dash--advice-sequence-prefix-p '("7") "7a11"))
    (should-not (denote-dash--advice-sequence-prefix-p '("7" "a" "11") "7a1"))
    (should-not (denote-dash--advice-sequence-prefix-p '("7" "a" "11") "8a11"))))

(ert-deftest denote-dash-test/hierarchy-prefix-finds-notes-with-mismatched-scheme ()
  "Regression: a prefix view on 7a11 found nothing under a numeric scheme."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((denote-sequence-scheme 'numeric)
              (denote-directory (list dir)))
          (denote-dash-test--make-seq-note dir "20240101T100000" "7a11" "Root")
          (denote-dash-test--make-seq-note dir "20240101T100100" "7a11a2" "Child")
          (denote-dash-test--make-seq-note dir "20240101T100200" "7a12" "Other")
          (advice-add 'denote-sequence--sequence-prefix-p :override #'denote-dash--advice-sequence-prefix-p)
          (unwind-protect
              (should (= 2 (length (denote-sequence-get-all-files-with-prefix "7a11"))))
            (advice-remove 'denote-sequence--sequence-prefix-p #'denote-dash--advice-sequence-prefix-p)))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/hierarchy-buffer-name-uses-series-title ()
  "The hierarchy buffer is named for the series it shows."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let ((denote-directory (list dir)))
          (denote-dash-test--make-seq-note dir "20240101T100000" "7a11" "Root Note")
          (should (equal "*denote-hierarchy: 7a11 Root Note*"
                         (denote-dash--hierarchy-buffer-name "7a11" nil)))
          (should (equal "*denote-hierarchy: 7a11 Root Note (depth 2)*"
                         (denote-dash--hierarchy-buffer-name "7a11" 2)))
          (should (equal "*denote-hierarchy: all*" (denote-dash--hierarchy-buffer-name nil nil)))
          (should (equal "*denote-hierarchy: all*" (denote-dash--hierarchy-buffer-name "" nil)))
          (should (equal "*denote-hierarchy: 9z*" (denote-dash--hierarchy-buffer-name "9z" nil))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/open-series-narrows-and-names-buffer ()
  "`denote-dash-open-series' narrows to the series in a series-named buffer."
  (let ((dir (make-temp-file "denote-dash-test-" t))
        (denote-dash-title-source 'filename))
    (unwind-protect
        (let ((denote-directory (list dir)))
          (denote-dash-test--make-seq-note dir "20240101T100000" "1" "Alpha")
          (denote-dash-test--make-seq-note dir "20240101T100100" "1a" "Alpha child")
          (denote-dash-test--make-seq-note dir "20240101T100200" "2" "Beta")
          (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b))))
            (denote-dash-open-series "1"))
          (unwind-protect
              (with-current-buffer "*denote-dash: 1 Alpha*"
                (should (derived-mode-p 'denote-dash-mode))
                (should (equal '("1") denote-dash--narrowed-sequences))
                (should (= 2 (length tabulated-list-entries)))
                (denote-dash-widen)
                (should (string-search "~+seq:1" (buffer-name)))
                (dashux-reset-to-base)
                (should (equal '("1") denote-dash--narrowed-sequences)))
            (when-let* ((buffer (get-buffer "*denote-dash: 1 Alpha*")))
              (kill-buffer buffer))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/open-series-rejects-non-sequence ()
  "A string that is not a sequence id is a user error."
  (should-error (denote-dash-open-series "not a sequence") :type 'user-error))

(ert-deftest denote-dash-test/toggle-mark-tracks-files ()
  "Marking toggles the row's file in `denote-dash--marked-files'."
  (with-temp-buffer
    (denote-dash-mode)
    (setq tabulated-list-entries '(("/tmp/a.org" ["a"]) ("/tmp/b.org" ["b"])))
    (setq tabulated-list-sort-key nil)
    (setq tabulated-list-format [("T" 5 nil)])
    (tabulated-list-init-header)
    (tabulated-list-print)
    (goto-char (point-min))
    (denote-dash-toggle-mark)
    (should (equal '("/tmp/a.org") denote-dash--marked-files))
    (goto-char (point-min))
    (denote-dash-toggle-mark)
    (should-not denote-dash--marked-files)))

(ert-deftest denote-dash-test/marked-files-falls-back-to-row-at-point ()
  "With nothing marked, the row at point is the nest target."
  (let ((file (make-temp-file "denote-dash-test-" nil ".org")))
    (unwind-protect
        (with-temp-buffer
          (denote-dash-mode)
          (setq tabulated-list-entries (list (list file ["a"])))
          (setq tabulated-list-sort-key nil)
          (setq tabulated-list-format [("T" 5 nil)])
          (tabulated-list-init-header)
          (tabulated-list-print)
          (goto-char (point-min))
          (should (equal (list file) (denote-dash--marked-files))))
      (delete-file file))))

(ert-deftest denote-dash-test/create-nest-passes-marked-files-to-tree ()
  "Nesting forwards marked files and the title to `denote-tree-create-nest'."
  (let (received)
    (with-temp-buffer
      (denote-dash-mode)
      (setq tabulated-list-entries nil)
      (let ((f (make-temp-file "denote-dash-test-" nil ".org")))
        (unwind-protect
            (progn
              (setq denote-dash--marked-files (list f))
              (cl-letf (((symbol-function 'denote-tree-create-nest)
                         (lambda (files title &rest _) (setq received (list files title))))
                        ((symbol-function 'denote-dash-refresh) #'ignore))
                (denote-dash-create-nest "Bundle"))
              (should (equal (list (list f) "Bundle") received))
              (should-not denote-dash--marked-files))
          (delete-file f))))))

(ert-deftest denote-dash-test/hierarchy-dispatch-keys-unique ()
  "The hierarchy transient has no duplicate or shadowing keys."
  (let ((keys (transient-test/collect-keys 'denote-dash-hierarchy-dispatch)))
    (should keys)
    (should-not (transient-test/duplicate-keys keys))
    (should-not (transient-test/key-prefix-conflicts keys))))

(ert-deftest denote-dash-test/hierarchy-dispatch-bound-in-hierarchy-map ()
  "Enabling hierarchy keys binds ? to the hierarchy transient."
  (let ((denote-sequence-hierarchy-mode-map (make-sparse-keymap)))
    (denote-dash-global--enable-hierarchy-keys)
    (should (eq #'denote-dash-hierarchy-dispatch
                (keymap-lookup denote-sequence-hierarchy-mode-map "?")))))

(ert-deftest denote-dash-test/hierarchy-filter-reads-keywords-as-list ()
  "Regression: tag filtering errored because the keywords were one string."
  (let ((dir (make-temp-file "denote-dash-test-" t)))
    (unwind-protect
        (let* ((file (expand-file-name "20240101T100000==1--alpha__agent_plan.org" dir))
               (denote-dash-hierarchy--excluded-tags nil)
               (denote-dash-hierarchy--tag-filter nil))
          (with-temp-file file (insert "#+title: Alpha\n"))
          (let ((denote-dash-hierarchy--excluded-tags (list "agent")))
            (should-not (denote-dash--hierarchy-file-matches-filter-p file)))
          (let ((denote-dash-hierarchy--excluded-tags (list "other")))
            (should (denote-dash--hierarchy-file-matches-filter-p file)))
          (let ((denote-dash-hierarchy--tag-filter "plan"))
            (should (denote-dash--hierarchy-file-matches-filter-p file)))
          (let ((denote-dash-hierarchy--tag-filter "missing"))
            (should-not (denote-dash--hierarchy-file-matches-filter-p file))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/no-key-shadows-basic-editing ()
  "Dash and hierarchy keys avoid C-f and C-l, which stay cursor/recenter."
  (should-not (keymap-lookup denote-dash-mode-map "C-f"))
  (should-not (keymap-lookup denote-dash-mode-map "C-l"))
  (should (eq #'denote-dash-clear-filter (keymap-lookup denote-dash-mode-map "-"))))

(ert-deftest denote-dash-test/hierarchy-marks-toggle-and-collect ()
  "Hierarchy lines can be marked; marks feed nesting and survive redraw."
  (with-temp-buffer
    (let ((file (make-temp-file "denote-dash-test-" nil ".org")))
      (unwind-protect
          (progn
            (insert (propertize "1 Alpha\n" 'denote-sequence-hierarchy-file file
                                'denote-sequence-hierarchy-level 1))
            (insert (propertize "2 Beta\n" 'denote-sequence-hierarchy-file "/nonexistent.org"
                                'denote-sequence-hierarchy-level 1))
            (denote-sequence-hierarchy-mode)
            (let ((inhibit-read-only t))
              (goto-char (point-min))
              (denote-dash-toggle-mark)
              (should (equal (list file) denote-dash--marked-files))
              (should (seq-some (lambda (ov) (overlay-get ov 'denote-dash-mark))
                                (overlays-in (point-min) (point-max))))
              (should (equal (list file) (denote-dash--marked-files)))
              (goto-char (point-min))
              (denote-dash-toggle-mark)
              (should-not denote-dash--marked-files)
              (should-not (seq-some (lambda (ov) (overlay-get ov 'denote-dash-mark))
                                    (overlays-in (point-min) (point-max)))))
            (should (eq #'denote-dash--marked-files denote-tree-marked-files-function)))
        (delete-file file)))))

(ert-deftest denote-dash-test/series-command-bound-in-sequence-map ()
  "The sequence map reaches `denote-tree-create-series' on b when denote-tree loads."
  (when (fboundp 'denote-tree-create-series)
    (denote-dash--update-sequence-map)
    (should (eq #'denote-tree-create-series (keymap-lookup denote-dash-sequence-map "b")))))(ert-deftest denote-dash-test/sequence-column-grows-to-fit-entries ()
  "Long signatures remain visible even with a smaller configured width."
  (let ((denote-dash--visible-columns '(title sequence))
        (denote-dash--column-widths '((sequence . 3)))
        (tabulated-list-entries '(("file" ["Title" "1a2b3c4d5e"]))))
    (should (= 10 (denote-dash--column-width 'sequence)))))

(ert-deftest denote-dash-test/default-columns-put-keywords-after-id ()
  "The default layout leaves keywords at the right edge."
  (should (< (seq-position denote-dash-initial-columns 'id)
             (seq-position denote-dash-initial-columns 'keywords))))

(ert-deftest denote-dash-test/clone-view-independent ()
  "Cloning copies state without saving a bookmark or renaming the source."
  (let ((denote-dash-saved-views nil)
        (source (generate-new-buffer " *dash-clone-source*"))
        clone)
    (unwind-protect
        (with-current-buffer source
          (denote-dash-mode)
          (dashux-mode -1)
          (setq-local denote-dash--current-filter '(and "alpha" "beta"))
          (setq-local denote-dash--narrowed-sequences '("1a"))
          (cl-letf (((symbol-function 'denote-dash-refresh) #'ignore)
                    ((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq clone buffer))))
            (denote-dash-clone-view "test clone"))
          (should-not denote-dash-saved-views)
          (with-current-buffer clone
            (should (equal denote-dash--current-filter '(and "alpha" "beta")))
            (setcar denote-dash--narrowed-sequences "other")
            (denote-dash--sync-buffer-name)
            (should (equal (buffer-name) "*denote-dash: test clone*")))
          (should (equal denote-dash--narrowed-sequences '("1a"))))
      (when (buffer-live-p clone) (kill-buffer clone))
      (when (buffer-live-p source) (kill-buffer source)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Active TODO filter, columns, and dedicated view

(ert-deftest denote-dash-test/todo-filter-restricts-entries ()
  "`denote-dash--todo-filter' restricts visible entries to notes with active TODOs."
  (let ((dir (make-temp-file "denote-dash-todo-filter-" t))
        (denote-dash-title-source 'filename))
    (unwind-protect
        (let ((denote-directory (list dir))
              (f-todo (expand-file-name "20261120T100000--open-task.org" dir))
              (f-prog (expand-file-name "20261120T110000--in-flight.org" dir))
              (f-done (expand-file-name "20261120T120000--finished.org" dir)))
          (with-temp-file f-todo
            (insert "#+title: Open Task\n* TODO Do thing\n"))
          (with-temp-file f-prog
            (insert "#+title: In Flight\n* INPROGRESS Working\n"))
          (with-temp-file f-done
            (insert "#+title: Finished\n* DONE Complete\n"))
          (with-temp-buffer
            (denote-dash-mode)
            (setq-local denote-dash--current-filter nil)
            (denote-dash-refresh)
            (should (= 3 (length tabulated-list-entries)))
            (denote-dash-toggle-todo-filter)
            (should denote-dash--todo-filter)
            (let ((files (mapcar #'car tabulated-list-entries)))
              (should (= 2 (length files)))
              (should (member f-todo files))
              (should (member f-prog files))
              (should-not (member f-done files)))
            (setq-local denote-dash--todo-filter '("INPROGRESS"))
            (denote-dash-refresh)
            (should (equal (list f-prog) (mapcar #'car tabulated-list-entries)))
            (denote-dash-toggle-todo-filter)
            (should-not denote-dash--todo-filter)
            (should (= 3 (length tabulated-list-entries)))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/todo-files-opens-view-by-filename ()
  "`denote-dash-todo-files' opens `*denote-dash: active TODOs*' with filename column."
  (let ((dir (make-temp-file "denote-dash-todo-view-" t))
        (denote-dash-title-source 'filename)
        buf)
    (unwind-protect
        (let ((denote-directory (list dir))
              (f-b (expand-file-name "20261120T100000--beta.org" dir))
              (f-a (expand-file-name "20261119T100000--alpha.org" dir))
              (f-done (expand-file-name "20261118T100000--done.org" dir)))
          (with-temp-file f-b
            (insert "#+title: Beta\n* TODO Beta item\n"))
          (with-temp-file f-a
            (insert "#+title: Alpha\n* INPROGRESS Alpha item\n"))
          (with-temp-file f-done
            (insert "#+title: Done\n* DONE Done item\n"))
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (b &rest _) (setq buf b) (set-buffer b))))
            (denote-dash-todo-files))
          (should (buffer-live-p buf))
          (with-current-buffer buf
            (should (equal (buffer-name) "*denote-dash: active TODOs*"))
            (should (memq 'filename denote-dash--visible-columns))
            (should (memq 'todo denote-dash--visible-columns))
            (let ((files (mapcar #'car tabulated-list-entries)))
              (should (= 2 (length files)))
              (should (member f-a files))
              (should (member f-b files))
              (should-not (member f-done files)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/todo-and-filename-columns ()
  "Todo and filename columns are valid and render expected values."
  (should (memq 'todo denote-dash-column-order))
  (should (memq 'filename denote-dash-column-order))
  (let ((dir (make-temp-file "denote-dash-cols-" t)))
    (unwind-protect
        (let ((file (expand-file-name "20261120T100000==1a--sample.org" dir)))
          (with-temp-file file
            (insert "#+title: Sample\n* TODO Item\n"))
          (with-temp-buffer
            (denote-dash-mode)
            (setq-local denote-dash--visible-columns '(sequence todo filename))
            (denote-dash--setup-columns)
            (should (assoc "TODO" (append tabulated-list-format nil)))
            (should (assoc "Filename" (append tabulated-list-format nil)))
            (let ((entry (denote-dash--file-entry file)))
              (should (equal "TODO" (aref (cadr entry) 1)))
              (should (equal "20261120T100000==1a--sample.org" (aref (cadr entry) 2))))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/active-todo-keywords-extracts-org-sequences ()
  "Extracts active keywords from `org-todo-keywords' when `org-not-done-keywords' is nil."
  (require 'org)
  (let ((org-not-done-keywords nil)
        (org-todo-keywords '((sequence "TODO(t)" "BLOCKED(l!)" "|" "DONE(d!)"))))
    (let ((kws (denote-dash--active-todo-keywords)))
      (should (member "TODO" kws))
      (should (member "BLOCKED" kws))
      (should-not (member "DONE" kws)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Multi +/- tag filter and count annotations

(ert-deftest denote-dash-test/keyword-counts ()
  "`denote-dash--keyword-counts' counts notes per keyword."
  (let ((dir (make-temp-file "denote-dash-kw-counts-" t)))
    (unwind-protect
        (let ((denote-directory (list dir)))
          (with-temp-file (expand-file-name "20260101T100000--one__elisp_project.org" dir)
            (insert "#+title: One\n"))
          (with-temp-file (expand-file-name "20260101T100100--two__elisp_draft.org" dir)
            (insert "#+title: Two\n"))
          (with-temp-file (expand-file-name "20260101T100200--three__journal.org" dir)
            (insert "#+title: Three\n"))
          (let ((counts (denote-dash--keyword-counts)))
            (should (= 2 (map-elt counts "elisp")))
            (should (= 1 (map-elt counts "project")))
            (should (= 1 (map-elt counts "draft")))
            (should (= 1 (map-elt counts "journal")))
            (should (equal '("draft" "elisp" "journal" "project")
                           (denote-dash--all-keywords)))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/tag-completion-table-annotations ()
  "Tag completion table exposes +/- candidates and cached count metadata."
  (let ((dir (make-temp-file "denote-dash-tag-meta-" t)))
    (unwind-protect
        (let ((denote-directory (list dir))
              (scan-count 0)
              (orig-dir-files (symbol-function 'denote-directory-files)))
          (with-temp-file (expand-file-name "20260101T100000--one__alpha_beta.org" dir)
            (insert "#+title: One\n"))
          (with-temp-file (expand-file-name "20260101T100100--two__alpha.org" dir)
            (insert "#+title: Two\n"))
          (cl-letf (((symbol-function 'denote-directory-files)
                     (lambda (&rest args)
                       (setq scan-count (1+ scan-count))
                       (apply orig-dir-files args))))
            (let* ((table (denote-dash--tag-completion-table))
                   (meta (completion-metadata "" table nil))
                   (annotate (alist-get 'annotation-function meta))
                   (cands (all-completions "" table nil)))
              (should (= 1 scan-count))
              (should (functionp annotate))
              (should (equal '("alpha" "+alpha" "-alpha" "beta" "+beta" "-beta") cands))
              (should (equal " (2)" (funcall annotate "alpha")))
              (should (equal " (2)" (funcall annotate "+alpha")))
              (should (equal " (2)" (funcall annotate "-alpha")))
              (should (equal " (1)" (funcall annotate "beta")))
              (should (equal " (1)" (funcall annotate "+beta")))
              (should (equal " (1)" (funcall annotate "-beta")))
              (should-not (funcall annotate "unknown"))
              (should (= 1 scan-count)))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/filter-multi-plus-minus ()
  "`denote-dash-filter' applies multi +/- tag selection and clears on empty."
  (let ((dir (make-temp-file "denote-dash-filter-multi-" t))
        (denote-dash-title-source 'filename))
    (unwind-protect
        (let ((denote-directory (list dir))
              (f1 (expand-file-name "20260101T100000--keep__project_elisp.org" dir))
              (f2 (expand-file-name "20260101T100100--skip-draft__project_draft.org" dir))
              (f3 (expand-file-name "20260101T100200--other__journal.org" dir))
              captured-table)
          (with-temp-file f1 (insert "#+title: Keep\n"))
          (with-temp-file f2 (insert "#+title: Skip\n"))
          (with-temp-file f3 (insert "#+title: Other\n"))
          (with-temp-buffer
            (denote-dash-mode)
            (dashux-mode -1)
            ;; Multi +/- selection: +project then -draft
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (_prompt table &rest _)
                         (setq captured-table table)
                         '("+project" "-draft"))))
              (denote-dash-filter))
            (should (alist-get 'annotation-function (completion-metadata "" captured-table nil)))
            (should (equal '(tags "+project" "-draft") denote-dash--current-filter))
            (should (equal (list f1) (mapcar #'car tabulated-list-entries)))
            ;; Single bare tag simplifies to string
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (&rest _) '("journal"))))
              (denote-dash-filter))
            (should (equal "journal" denote-dash--current-filter))
            (should (equal (list f3) (mapcar #'car tabulated-list-entries)))
            ;; Empty selection clears filter
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (&rest _) nil)))
              (denote-dash-filter))
            (should-not denote-dash--current-filter)
            (should (= 3 (length tabulated-list-entries)))
            ;; Prefix arg delegates to expression filter
            (let ((expr-called nil))
              (cl-letf (((symbol-function 'denote-dash-filter-expression)
                         (lambda () (interactive) (setq expr-called t))))
                (denote-dash-filter t))
              (should expr-called))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/filter-menu-and-keymap-bindings ()
  "Redundant keyword toggle is removed; multi filter is primary across menus."
  (should-not (fboundp 'denote-dash-toggle-keyword))
  (should-not (boundp 'denote-dash--keyword-toggles))
  (should-not (keymap-lookup denote-dash-narrow-map "k"))
  (should (eq #'denote-dash-narrow-to-sequence (keymap-lookup denote-dash-narrow-map "s")))
  (should (eq #'denote-dash-toggle-sequence-narrow (keymap-lookup denote-dash-narrow-map "t")))
  (should (eq #'denote-dash-widen (keymap-lookup denote-dash-narrow-map "w")))
  (should (eq #'denote-dash-filter (keymap-lookup denote-dash-mode-map "f")))
  (should (eq #'denote-dash-clear-filter (keymap-lookup denote-dash-mode-map "-")))
  (should (eq #'denote-dash-filter-menu (keymap-lookup denote-dash-mode-map "/")))
  (should (eq #'denote-dash-filter-expression (keymap-lookup denote-dash-mode-map "e")))
  (should (eq #'denote-dash-filter-shortcut (keymap-lookup denote-dash-mode-map "s")))
  (should (eq #'denote-dash-toggle-todo-filter (keymap-lookup denote-dash-mode-map "T")))
  (should (eq #'denote-dash-cycle-directory (keymap-lookup denote-dash-mode-map "d")))
  (should (eq #'denote-dash-filter
              (nth 1 (assoc "tags: filter (multi)" denote-dash-filter-menu-actions))))
  (should-not (seq-find (lambda (e) (eq (nth 1 e) 'denote-dash-toggle-keyword))
                        denote-dash-filter-menu-actions))
  (denote-dash--setup-transients t)
  (should-not (member "wk" (transient-test/collect-keys 'denote-dash-dispatch)))
  (let ((fk (transient-get-suffix 'denote-dash-dispatch "fk")))
    (should fk)
    (should (equal fk (transient-get-suffix 'denote-dash-dispatch 'denote-dash-filter)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sequence completion annotations for narrowing and series prompts

(ert-deftest denote-dash-test/sequence-completion-table-annotations ()
  "Sequence completion table annotates known IDs and skips missing files."
  (let ((dir (make-temp-file "denote-dash-seq-meta-" t)))
    (unwind-protect
        (let ((denote-directory (list dir)))
          (denote-dash-test--make-seq-note dir "20260101T100000" "7a" "Emacs Lisp Hacking")
          (with-temp-file (expand-file-name "20260101T100200--plain.org" dir)
            (insert "#+title: Plain\n#+identifier: 20260101T100200\n"))
          ;; Single sequence: exact two-space padding
          (let* ((table (denote-dash--sequence-completion-table))
                 (meta (completion-metadata "" table nil))
                 (annotate (alist-get 'annotation-function meta)))
            (should (functionp annotate))
            (should (equal '("7a") (all-completions "" table nil)))
            (should (equal "  Emacs Lisp Hacking" (funcall annotate "7a")))
            (should-not (funcall annotate "9z")))
          ;; Multiple widths + sequence without a backing file
          (denote-dash-test--make-seq-note dir "20260101T100100" "7a5m" "Macros")
          (cl-letf (((symbol-function 'denote-sequence-get-all-sequences)
                     (lambda () '("7a" "7a5m" "9z"))))
            (let* ((table (denote-dash--sequence-completion-table))
                   (meta (completion-metadata "" table nil))
                   (annotate (alist-get 'annotation-function meta)))
              (should (equal '("7a" "7a5m" "9z") (all-completions "" table nil)))
              (should (equal "    Emacs Lisp Hacking" (funcall annotate "7a")))
              (should (equal "  Macros" (funcall annotate "7a5m")))
              (should-not (funcall annotate "9z")))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/narrow-sequence-uses-annotated-table ()
  "Use CRM for multiple sequences and ACR for single sequence prompts."
  (let ((dir (make-temp-file "denote-dash-narrow-ann-" t))
        (denote-dash-title-source 'filename))
    (unwind-protect
        (let ((denote-directory (list dir))
              (f1 (denote-dash-test--make-seq-note dir "20260101T100000" "7a" "Emacs Lisp Hacking"))
              (f2 (denote-dash-test--make-seq-note dir "20260101T100100" "7a5m" "Macros"))
              (f3 (denote-dash-test--make-seq-note dir "20260101T100200" "8b" "Other Series"))
              captured-table
              captured-options)
          (with-temp-buffer
            (denote-dash-mode)
            ;; Narrow multi via completing-read-multiple
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (_prompt table &rest _)
                         (setq captured-table table)
                         '("7a"))))
              (denote-dash-narrow-to-sequence))
            (let ((ann (alist-get 'annotation-function
                                  (completion-metadata "" captured-table nil))))
              (should (functionp ann))
              (should (string-match-p "Emacs Lisp Hacking" (funcall ann "7a"))))
            (should (equal '("7a") denote-dash--narrowed-sequences))
            (should (equal (list f1 f2) (mapcar #'car tabulated-list-entries)))
            (setq captured-table nil)
            (cl-letf (((symbol-function 'annotated-completing-read)
                       (lambda (table &rest options)
                         (setq captured-table table)
                         (setq captured-options options)
                         "8b")))
              (denote-dash-toggle-sequence-narrow))
            (should (equal "Other Series" (cdr (assoc "8b" captured-table))))
            (should (equal "Toggle sequence: " (plist-get captured-options :prompt)))
            (should (plist-get captured-options :require-match))
            (should (equal '("8b" "7a") denote-dash--narrowed-sequences))
            (should (equal (list f1 f2 f3) (mapcar #'car tabulated-list-entries)))
            (cl-letf (((symbol-function 'annotated-completing-read)
                       (lambda (&rest _) "8b")))
              (denote-dash-toggle-sequence-narrow))
            (should (equal '("7a") denote-dash--narrowed-sequences))
            (cl-letf (((symbol-function 'annotated-completing-read)
                       (lambda (&rest _) "")))
              (denote-dash-toggle-sequence-narrow))
            (should (equal '("7a") denote-dash--narrowed-sequences))
            (goto-char (point-min))
            (setq captured-table nil)
            (cl-letf (((symbol-function 'annotated-completing-read)
                       (lambda (table &rest options)
                         (setq captured-table table)
                         (setq captured-options options)
                         (plist-get options :default))))
              (should (equal "7a" (denote-dash--series-prompt))))
            (should (equal "7a" (plist-get captured-options :default)))
            (should (equal "Series (default 7a): "
                           (plist-get captured-options :prompt)))
            (should (plist-get captured-options :require-match))
            (should (equal "Emacs Lisp Hacking"
                           (cdr (assoc "7a" captured-table))))))
      (delete-directory dir t))))

(ert-deftest denote-dash-test/fold-indicator-glyph-and-face ()
  (let ((denote-dash--fold-state (make-hash-table :test #'equal))
        (has-dashux-face t)
        (facep-original (symbol-function 'facep)))
    (cl-letf (((symbol-function 'facep)
               (lambda (face)
                 (if (eq face 'dashux-fold-indicator)
                     has-dashux-face
                   (funcall facep-original face)))))
      (should (equal (denote-dash--fold-indicator nil) " "))
      (should (equal (denote-dash--fold-indicator "1") " "))
      (setf (map-elt denote-dash--fold-state "1") 'folded)
      (let ((indicator (denote-dash--fold-indicator "1")))
        (should (equal indicator "▸"))
        (should (eq (get-text-property 0 'face indicator) 'dashux-fold-indicator)))
      (setq has-dashux-face nil)
      (setf (map-elt denote-dash--fold-state "1") 'children)
      (let ((indicator (denote-dash--fold-indicator "1")))
        (should (equal indicator "▾"))
        (should (eq (get-text-property 0 'face indicator) 'bold)))
      (setf (map-elt denote-dash--fold-state "1") 'subtree)
      (should (equal (denote-dash--fold-indicator "1") " ")))))
