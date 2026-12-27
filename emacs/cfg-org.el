;;; -*- lexical-binding: t; -*-
;;;; Org Related Customization (org-mode, org-roam, etc)
(setq org-dir (file-truename "~/git/roam-notes/"))

;;; org-mode Customization
;;(setq org-adapt-indentation t)
(use-package org
  :ensure t
  :bind (("C-c c" . org-capture)
         ("C-c g" . org-agenda)
         )
  :custom
  (
   ;; Uncomment to have org indent lines in accordance with their heading depth
   ;;(org-adapt-indentation t)
   (org-agenda-current-time-string "<- Now --------")
   (org-agenda-files `("tasks.org"
                       "inbox.org"
                       "issues.org"
                       "cse/homelab/tasks.org"
                       "school/thesis/thesis-tasks.org"
                       "school/thesis/thesis-plan.org"
                       "school/assignments.org"))
   (org-agenda-start-on-weekday 1)
   (org-agenda-start-hour 6)
   (org-agenda-end-hour 24)
   (org-agenda-time-grid
    '((daily today week)
      (0800 0830 0900 0930 1000 1030 1100 1130 1200 1230 1300 1330
            1400 1430 1500 1530 1600 1630 1700 1730
            1800 1830 1900 1930 2000 2030 2100 2130
            2200 2230 2300 2330)
      " ..... "
      "---------------"))
   ;========================== Custom org-agenda Views =========================
   (org-agenda-custom-commands
      '(("g" "Get Things Done (GTD)"
         ((agenda ""
                  (;; (org-agenda-skip-function
                   ;;  ;; Don't show done entries
                   ;;  '(org-agenda-skip-entry-if 'todo '("DONE")))
                   (org-deadline-warning-days 0)))
          (todo "TODO"
                ((org-agenda-skip-function
                  '(org-agenda-skip-entry-if 'deadline))
                 (org-agenda-prefix-format "  %i %-12:c [%e] ")
                 (org-agenda-overriding-header "\nTasks\n")))
          ;; (agenda nil
          ;;         ((org-agenda-entry-types '(:deadline))
          ;;          ;;(org-agenda-format-date "")
          ;;          ;;(org-deadline-warning-days 7)
          ;;          (org-agenda-skip-function
          ;;           '(org-agenda-skip-entry-if 'notregexp "\\* TODO"))
          ;;          (org-agenda-overriding-header "\nDeadlines")))
          (tags-todo "inbox"
                     ((org-agenda-prefix-format "  %?-12t% s")
                      (org-agenda-overriding-header "\nInbox\n")))
          (tags "CLOSED>=\"<today>\""
                ((org-agenda-overriding-header "\nCompleted Today\n")))))))

   ;============================= Capture Templates ============================
   (org-capture-templates `(("i" "Inbox" entry  (file "inbox.org")
                             ,(concat "* TODO %?\n"
                                      "  /Entered on/ %U"))
                            ))
   (org-directory org-dir)
   (org-global-properties '(("Effort_ALL" . "0:00 0:05 0:10 0:15 0:30 0:45 \
                                             1:00 2:00 3:00 4:00 5:00 6:00 7:00 \
                                             8:00 12:00 16:00 24:00 32:00 40:00")))
   (org-log-done 'time)
   (org-outline-path-complete-in-steps nil)
   (org-refile-targets '((org-agenda-files :maxlevel . 2)))
   (org-refile-use-outline-path 'file)
   )
  :config
  (with-eval-after-load 'company
    (advice-add 'company-idle-begin :before-while
                (lambda (&rest _)
                  (not (and (derived-mode-p 'org-mode) (org-at-table-p)))))))

;; Automatically toggle LaTeX fragments in org-mode when cursor is over them
;; (use-package org-fragtog
;;   :ensure t
;;   :hook (org-mode . org-fragtog-mode) ; this auto-enables it when you enter an org-buffer
;; )

;;; org-roam Customization
;; Let `org-roam-node-insert' find singular titles from a plural region, e.g.
;; "Application guardrails" -> "Application Guardrail".
(defun my/org-roam-singular-forms (text)
  "Return possible singular forms of TEXT, judging by its last word."
  (let ((case-fold-search nil))
    (cl-loop for (suffix . replacements) in '(("ies" "y")
                                              ("ices" "ix" "ex")
                                              ("ses" "sis")
                                              ("ves" "f" "fe")
                                              ("s" "")
                                              ("es" ""))
             when (and (string-suffix-p suffix text)
                       (not (string-suffix-p "ss" text)))
             append (mapcar (lambda (r) (concat (string-remove-suffix suffix text) r))
                            replacements))))

(defun my/org-roam-match-plural (text)
  "Return TEXT, or a singular form of it if that better matches a node.
Exact title/alias matches win over partial ones, and TEXT wins over its
singular forms.  If nothing matches, return TEXT unchanged."
  (let* ((titles (mapcar (lambda (row) (downcase (or (car row) "")))
                         (append (org-roam-db-query [:select title :from nodes])
                                 (org-roam-db-query [:select alias :from aliases]))))
         (forms (cons text (my/org-roam-singular-forms text))))
    (or (cl-find-if (lambda (form) (member (downcase form) titles)) forms)
        (cl-find-if (lambda (form)
                      (cl-some (lambda (title)
                                 (string-search (downcase form) title))
                               titles))
                    forms)
        text)))

(defun my/org-roam-node-read-plural-args (args)
  "Singularize the initial input in ARGS when inserting a link.
Other commands, such as `org-roam-node-find', are left alone."
  (if (and (eq this-command 'org-roam-node-insert)
           (stringp (car args))
           (not (string-empty-p (car args))))
      (cons (my/org-roam-match-plural (car args)) (cdr args))
    args))

;; Sample Config from the git repo
(use-package org-roam
  :ensure t
  :custom
  (org-roam-directory (file-truename "~/git/roam-notes/"))
  ;; Default excludes any path containing "data/" (org-attach-id-dir),
  ;; which silently drops notes under directories like cse/data/.
  (org-roam-file-exclude-regexp nil)
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n g" . org-roam-graph)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n c" . org-roam-capture)
         ;; Dailies
         ("C-c n j" . org-roam-dailies-capture-today)
         ;; Only bind these when we're in org-mode, since we'll only use them
         ;; within a file, not globally like the above
         :map org-mode-map
         ("C-c a t" . org-roam-tag-add)
         ("C-c a a" . org-roam-alias-add)
         ("C-c a r" . org-roam-ref-add)
         ("C-c r t" . org-roam-tag-remove)
         ("C-c r a" . org-roam-alias-remove)
         ("C-c r r" . org-roam-ref-remove)
         )
  :config
  ;; Display hierarchy like: Title > Heading > Subheading
  (cl-defmethod org-roam-node-hierarchy ((node org-roam-node))
    (let ((level (org-roam-node-level node)))
      (concat
       (when (> level 0) (concat (org-roam-node-file-title node) " > "))
       (when (> level 1) (concat (string-join (org-roam-node-olp node) " > ") " > "))
       (org-roam-node-title node))))
  ;; Compute tag column width as 25% of the current frame width each invocation,
  ;; so it scales on wide monitors and stays usable on narrow ones.
  ;; cl-letf overrides window-width so ${hierarchy:*} fills the correct remainder.
  (advice-add 'org-roam-node-read :around
              (lambda (orig &rest args)
                (let* ((fw (frame-width))
                       (tags-width (round (* fw 0.25)))
                       (org-roam-node-display-template
                        (concat "${hierarchy:*} "
                                (propertize (format "${tags:%d}" tags-width)
                                            'face 'org-tag))))
                  (cl-letf (((symbol-function 'window-width) (lambda (&rest _) fw)))
                    (apply orig args)))))
  (advice-add 'org-roam-node-read :filter-args
              #'my/org-roam-node-read-plural-args)
  (org-roam-db-autosync-mode)
  ;; If using org-roam-protocol
  (require 'org-roam-protocol)
  ;; helm-mode intercepts completing-read-multiple but loses the crm--collection-fn
  ;; dynamic binding, producing zero candidates. Bypass Helm for tag commands.
  (dolist (cmd '(org-roam-tag-add org-roam-tag-remove))
    (add-to-list 'helm-completing-read-handlers-alist
                 (cons cmd 'completing-read-default))))

;; Use a new default template for org-roam-captures. This just gives us the node
;; name as the filename, instead of a loooong timestamp. I think my note-taking
;; method (at least for now until I look into journaling and whatnot, I won't
;; have nodes with the same name; instead just expanding on the current one.
(setq org-roam-capture-templates
      '(("d" "default" plain "%?"
	 :target (file+head "${title}.org"
                            "#+title: ${title}\n")
	 :unnarrowed t)))
