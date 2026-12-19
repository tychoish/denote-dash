;;; test-denote-dash-views.el --- Cached note and hierarchy views -*- lexical-binding: t; -*-

;;; Commentary:
;; Fixture notes exercise the real view protocol and outline rendering.

;;; Code:

(require 'ert)
(require 'denote-dash)
(require 'denote-tree)

(defmacro denote-dash-views--fixture (&rest body)
  "Run BODY with a parent, matching child, and unrelated note."
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "dashux-notes-" t))
          (denote-directory directory)
          (denote-dash-default-filter nil)
          (denote-dash-hierarchy-excluded-tags nil)
          (dashux-saved-views nil)
          (parent (expand-file-name "20260101T100000==1--parent__context.org" directory))
          (child (expand-file-name "20260101T100100==1a--child__agent_plan.org" directory))
          (other (expand-file-name "20260101T100200==2--other__agent.org" directory)))
     (unwind-protect
         (progn
           (with-temp-file parent (insert "#+title: Parent\n"))
           (with-temp-file child (insert "#+title: Child\n* TODO Implement\n"))
           (with-temp-file other (insert "#+title: Other\n"))
           ,@body)
       (delete-directory directory t))))

(ert-deftest denote-dash-views-cached-filtering-and-independent-clones ()
  (denote-dash-views--fixture
    (with-temp-buffer
      (denote-dash-mode)
      (denote-dash-refresh)
      (should (= 3 (length tabulated-list-entries)))
      (dashux-add-clause '(tag + "agent"))
      (dashux-add-clause '(tag + "plan"))
      (should (equal (list child) (seq-map #'car tabulated-list-entries)))
      (should-error (dashux-add-clause '(grep + "missing")) :type 'user-error)
      (dashux-save "plans")
      (let ((original-insert (symbol-function 'insert-file-contents))
            (original-files (symbol-function 'denote-directory-files))
            (source (current-buffer))
            clone)
        (unwind-protect
            (progn
              (fset 'insert-file-contents (lambda (&rest _) (error "Unexpected file read")))
              (fset 'denote-directory-files (lambda (&rest _) (error "Unexpected directory scan")))
              (setq clone (save-window-excursion (dashux-clone)))
              (with-current-buffer clone
                (should (equal "plans" (dashux-state-name dashux--base)))
                (should-not (eq denote-dash--entry-cache
                                (buffer-local-value 'denote-dash--entry-cache source)))
                (dashux-add-clause '(todo + "TODO"))
                (dashux-reset-to-base)
                (should (equal (list child) (seq-map #'car tabulated-list-entries)))))
          (fset 'insert-file-contents original-insert)
          (fset 'denote-directory-files original-files)
          (when (buffer-live-p clone) (kill-buffer clone)))))))

(ert-deftest denote-dash-views-metadata-refresh-and-migration ()
  (denote-dash-views--fixture
    (with-temp-buffer
      (denote-dash-mode)
      (denote-dash-refresh)
      (should (equal "Child" (plist-get (denote-dash--view-metadata child) :title)))
      (with-temp-file child (insert "#+title: Changed title\n* WAIT Waiting\n"))
      (set-file-times child (time-add (current-time) 2))
      (denote-dash-refresh)
      (should (equal "Changed title" (plist-get (denote-dash--view-metadata child) :title)))
      (let ((denote-dash-saved-views
             (list (make-denote-dash-view :name "legacy" :filter '(or "agent" "context")
                                          :show-non-sequence t :visible-columns '(title)))))
        (denote-dash--migrate-views)
        (denote-dash--migrate-views)
        (should (= 1 (length dashux-saved-views)))
        (should (equal '(or "agent" "context")
                       (plist-get (dashux-state-extra (dashux-record-state (car dashux-saved-views)))
                                  :legacy-filter-expr)))))))

(ert-deftest denote-dash-views-hierarchy-keeps-context-and-outline-state ()
  (denote-dash-views--fixture
    (let (buffer clone)
      (unwind-protect
          (progn
            (save-window-excursion (denote-sequence-view-hierarchy))
            (setq buffer (get-buffer "*denote-hierarchy: all*"))
            (with-current-buffer buffer
              (should dashux-mode)
              (dashux-add-clause '(tag + "plan"))
              (should (equal (list child) denote-dash--hierarchy-direct-files))
              (should (equal (list parent) denote-dash--hierarchy-context-files))
              (should-not (denote-dash--hierarchy-file-position other))
              (goto-char (denote-dash--hierarchy-file-position parent))
              (should (memq 'shadow (ensure-list (get-text-property (point) 'face))))
              (outline-hide-subtree)
              (goto-char (denote-dash--hierarchy-file-position child))
              (narrow-to-region (point) (point-max))
              (setq clone (save-window-excursion (denote-tree-hierarchy-clone)))
              (with-current-buffer clone
                (should (buffer-narrowed-p))
                (should (equal dashux--base dashux--current))
                (should (seq-some (lambda (overlay) (eq 'outline (overlay-get overlay 'invisible)))
                                  (overlays-in (point-min) (point-max))))
                (denote-tree--hierarchy-revert nil nil)
                (should (buffer-narrowed-p))
                (should (equal (list child) denote-dash--hierarchy-direct-files)))))
        (when (buffer-live-p clone) (kill-buffer clone))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest denote-dash-views-directory-includes-descendants-and-clears ()
  (denote-dash-views--fixture
    (let* ((nested (expand-file-name "nested" directory))
           (moved (expand-file-name (file-name-nondirectory child) nested)))
      (make-directory nested)
      (rename-file child moved)
      (with-temp-buffer
        (denote-dash-mode)
        (denote-dash-refresh)
        (dashux-add-clause (list 'dir '+ directory))
        (dashux-add-clause '(seq + "1"))
        (should (member moved (seq-map #'car tabulated-list-entries)))
        (dashux-clear-all)
        (should-not (dashux-state-clauses dashux--current))
        (should (= 3 (length tabulated-list-entries)))))))

(ert-deftest denote-dash-views-legacy-dashux-value-candidates ()
  "Dashux without per-item values still gets all enumerable attributes."
  (denote-dash-views--fixture
    (cl-letf (((symbol-function 'dashux-attribute-item-values-fn) nil))
      (seq-do
       (lambda (entry)
         (let* ((attributes (denote-dash--view-attributes t))
                (attribute (seq-find
                            (lambda (candidate)
                              (eq (dashux-attribute-name candidate) (car entry)))
                            attributes))
                (values (funcall (dashux-attribute-values-fn attribute)
                                 (list parent child other))))
           (should (member (list (cdr entry)) values))))
       (list '(tag . "plan") '(todo . "TODO") '(depth . 1)
             '(non-seq . false) (cons 'dir (file-name-as-directory directory)))))))

(ert-deftest denote-dash-views-prompts-sequences-without-materializing ()
  (denote-dash-views--fixture
    (with-temp-buffer
      (denote-dash-mode)
      (denote-dash-refresh)
      (let ((table (dashux--candidate-table
                    (dashux-backend-for-mode)
                    dashux--current (denote-dash--view-items))))
        (should (eq 'prompt (nth 2 (assoc "+seq:…" table))))
        (should (eq 'prompt (nth 2 (assoc "-seq:…" table))))
        (should-not (assoc "+seq:1" table))
        (should-not (assoc "+seq:1a" table))
        (should (equal "→ 2 / 3" (cadr (assoc "+tag:agent" table))))
        (should (equal "→ 1 / 3" (cadr (assoc "+tag:plan" table)))))
      (dashux-add-clause '(tag + "plan"))
      (let ((original-insert (symbol-function 'insert-file-contents))
            (original-acr (symbol-function 'annotated-completing-read))
            (captured-seq-candidates nil)
            (step 0))
        (unwind-protect
            (progn
              (fset 'insert-file-contents
                    (lambda (&rest _) (error "Unexpected file read")))
              (fset 'annotated-completing-read
                    (lambda (choices &rest _)
                      (setq step (1+ step))
                      (if (= step 1)
                          (cddr (assoc "+seq:…" choices))
                        (setq captured-seq-candidates choices)
                        "1")))
              (dashux-filter)
              (should (equal "Parent" (cdr (assoc "1" captured-seq-candidates))))
              (should (equal "Child" (cdr (assoc "1a" captured-seq-candidates))))
              (should-not (assoc "2" captured-seq-candidates))
              (should (equal '((tag + "plan") (seq + "1"))
                             (dashux-state-clauses dashux--current)))
              (should (equal (list child) (seq-map #'car tabulated-list-entries))))
          (fset 'insert-file-contents original-insert)
          (fset 'annotated-completing-read original-acr))))))

(provide 'test-denote-dash-views)
;;; test-denote-dash-views.el ends here
