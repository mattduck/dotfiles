;;; md-org-scan-tags.el --- Faster `org-scan-tags' -*- lexical-binding: t; -*-

;; `md/org-scan-tags' is copied from `org-scan-tags' in org.el of Org 9.8.7,
;; which is GPL-3.0-or-later, Copyright (C) Free Software Foundation, Inc.
;;
;; The original looks up the category and sort timestamp of every headline
;; before testing whether it matches, which is slow for tags and tags-todo
;; agenda blocks in large files. The only change is that those lookups now
;; happen after the match.
;;
;; The override is only installed for the Org version that it was copied from.
;; After an upgrade, check whether Org still needs it and copy the function again.

;;; Code:

(require 'org)
(eval-when-compile
  (require 'org-agenda)
  (require 'org-element))

(defconst md/org-scan-tags-version "9.8.7"
  "The Org version that `md/org-scan-tags' was copied from.")

(defun md/org-scan-tags (action matcher todo-only &optional start-level)
  "Copy of `org-scan-tags' that does less work for headlines that do not match.

ACTION can be `sparse-tree' to produce a sparse tree in the current buffer,
or `agenda' to produce an entry list for an agenda view.  It can also be
a Lisp form or a function that should be called at each matched headline, in
this case the return value is a list of all return values from these calls.

MATCHER is a function accepting three arguments, returning
a non-nil value whenever a given set of tags qualifies a headline
for inclusion.  See `org-make-tags-matcher' for more information.
As a special case, it can also be set to t (respectively nil) in
order to match all (respectively none) headline.

When TODO-ONLY is non-nil, only lines with a TODO keyword are
included in the output.

START-LEVEL can be a string with asterisks, reducing the scope to
headlines matching this string."
  (require 'org-agenda)
  (let* ((heading-re
          (concat ;;FIXME: use cache
           "^"
           (if start-level
	       ;; Get the correct level to match
	       (concat "\\*\\{" (number-to-string start-level) "\\} ")
	     org-outline-regexp)))
	 (props (list 'face 'default
		      'done-face 'org-agenda-done
		      'undone-face 'default
		      'mouse-face 'highlight
		      'org-not-done-regexp org-not-done-regexp
		      'org-todo-regexp org-todo-regexp
		      'org-complex-heading-regexp org-complex-heading-regexp
		      'help-echo
		      (format "mouse-2 or RET jump to Org file %S"
			      (abbreviate-file-name
			       (or (buffer-file-name (buffer-base-buffer))
				   (buffer-name (buffer-base-buffer)))))))
	 (org-map-continue-from nil)
         tags-list rtn rtn1 level category txt
	 todo marker priority
	 ts-date ts-date-type ts-date-pair)
    (unless (or (member action '(agenda sparse-tree)) (functionp action))
      (setq action (list 'lambda nil action)))
    (save-excursion
      (goto-char (point-min))
      (when (eq action 'sparse-tree)
	(org-cycle-overview)
	(org-remove-occur-highlights))
      (org-element-cache-map
       (lambda (el)
         (goto-char (org-element-begin el))
         (setq todo (org-element-property :todo-keyword el)
               level (org-element-property :level el)
               tags-list (org-get-tags el)
               org-scanner-tags tags-list)
         (catch :skip
           (when (and

		  ;; eval matcher only when the todo condition is OK
		  (and (or (not todo-only) (member todo org-todo-keywords-1))
		       (if (functionp matcher)
			   (let ((case-fold-search t) (org-trust-scanner-tags t))
			     (funcall matcher todo tags-list level))
			 matcher))

		  ;; Call the skipper, but return t if it does not
		  ;; skip, so that the `and' form continues evaluating.
		  (progn
		    (unless (eq action 'sparse-tree) (org-agenda-skip el))
		    t)

		  ;; Check if timestamps are deselecting this entry
		  (or (not todo-only)
		      (and (member todo org-todo-keywords-1)
			   (or (not org-agenda-tags-todo-honor-ignore-options)
			       (not (org-agenda-check-for-timestamp-as-reason-to-ignore-todo-item))))))

	     ;; select this headline
	     (cond
	      ((eq action 'sparse-tree)
	       (and org-highlight-sparse-tree-matches
		    (org-get-heading) (match-end 0)
		    (org-highlight-new-match
		     (match-beginning 1) (match-end 1)))
	       (org-fold-show-context 'tags-tree))
	      ((eq action 'agenda)
               ;; md: moved here from the top of the lambda, so that only
               ;; matching headlines pay for these lookups.
               (setq category (org-entry-get-with-inheritance "CATEGORY" nil el)
                     ts-date-pair (org-agenda-entry-get-agenda-timestamp el)
                     ts-date (car ts-date-pair)
                     ts-date-type (cdr ts-date-pair))
               (let* ((effort (org-entry-get (point) org-effort-property))
                      (effort-minutes (when effort (save-match-data (org-duration-to-minutes effort)))))
	         (setq txt (org-agenda-format-item
			    ""
                            ;; Add `effort' and `effort-minutes'
                            ;; properties for prefix format.
                            (org-add-props
                                (concat
			         (if (eq org-tags-match-list-sublevels 'indented)
			             (make-string (1- level) ?.) "")
			         (org-get-heading))
                                nil
                              'effort effort
                              'effort-minutes effort-minutes)
			    (make-string level ?\s)
			    category
			    tags-list)
		       priority (org-get-priority txt))
                 ;; Now add `effort' and `effort-minutes' to
                 ;; full agenda line.
                 (setq txt (org-add-props txt nil
                             'effort effort
                             'effort-minutes effort-minutes)))
	       (goto-char (org-element-begin el))
	       (setq marker (org-agenda-new-marker))
	       (org-add-props txt props
		 'org-marker marker 'org-hd-marker marker 'org-category category
		 'todo-state todo
                 'ts-date ts-date
		 'priority priority
                 'urgency priority
                 'type (concat "tagsmatch" ts-date-type))
	       (push txt rtn))
	      ((functionp action)
	       (setq org-map-continue-from nil)
	       (save-excursion
		 (setq rtn1 (funcall action))
		 (push rtn1 rtn)))
	      (t (user-error "Invalid action")))

	     ;; if we are to skip sublevels, jump to end of subtree
	     (unless org-tags-match-list-sublevels
	       (goto-char (1- (org-element-end el))))))
         ;; Get the correct position from where to continue
	 (when org-map-continue-from
           (setq org-element-cache-map-continue-from org-map-continue-from)
	   (goto-char org-map-continue-from))
         ;; Return nil.
         nil)
       :next-re heading-re
       :fail-re heading-re
       :narrow t))
    (when (eq action 'sparse-tree)
      (unless org-sparse-tree-open-archived-trees
        (org-fold-hide-archived-subtrees (point-min) (point-max)))
      (when org-highlight-sparse-tree-matches
        (setq next-error-last-buffer (current-buffer))))
    (nreverse rtn)))

(if (equal (org-version) md/org-scan-tags-version)
    (advice-add 'org-scan-tags :override #'md/org-scan-tags)
  (display-warning
   'md-org-scan-tags
   (format "Org is %s but the `org-scan-tags' override is for %s, so it is off"
           (org-version) md/org-scan-tags-version)))

(provide 'md-org-scan-tags)
;;; md-org-scan-tags.el ends here
