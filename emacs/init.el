;; -*- lexical-binding: t; -*-

;; Use bash (not the login shell) for Emacs subprocesses such as grep/xref.
;; Fish's Environment Modules init prints "manpath: Too many arguments" to
;; stderr on startup, which xref-matches-in-files misreports as a failed search.
(setq shell-file-name "/bin/bash")

(require 'package)
;; (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives '("melpa" . "https://www.mirrorservice.org/sites/melpa.org/packages/") t)
;; Comment/uncomment this line to enable MELPA Stable if desired.  See `package-archive-priorities`
;; and `package-pinned-packages`. Most users will not need or want to do this.
;;(add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/") t)
(package-initialize)
                                        ;
;This is only needed once, near the top of the file
(eval-when-compile
;; Following line is not needed if use-package.el is in ~/.emacs.d
  ;; (add-to-list 'load-path "~/.config/emacs/lisp/")
  (require 'use-package))


;(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "lisp" "~/src/config/emacs"))
(require 'init-packages)
(require 'custom-functions)

(defun bc/org-agenda-refresh-after-save ()
  "Refresh a visible agenda after saving an Org agenda file."
  (when (and buffer-file-name
             (derived-mode-p 'org-mode)
             (member (file-truename buffer-file-name)
                     (mapcar #'file-truename (org-agenda-files t))))
    (org-agenda-maybe-redo)))

(add-hook 'after-save-hook #'bc/org-agenda-refresh-after-save)

(use-package org
  :ensure nil
  :bind (("C-c a" . org-agenda)
         ("C-c c" . org-capture))
  :custom
  (org-directory (expand-file-name "~/private"))
  (org-agenda-files (list (expand-file-name "tasks.org" org-directory)
                          (expand-file-name "routines.org" org-directory)))
  (org-todo-keywords '((sequence "TODO(t)" "NEXT(n)" "WAITING(w@/!)"
                                 "|" "DONE(d!)" "CANCELLED(c@)")))
  (org-log-done 'time)
  (org-log-into-drawer t)
  (org-agenda-prefix-format
   '((agenda . " %i %-12:c%?-12t%6e ")
     (todo   . " %i %-12:c%6e ")
     (tags   . " %i %-12:c%6e ")
     (search . " %i %-12:c%6e ")))
  (org-archive-location (expand-file-name "archive.org::* From %s" org-directory))
  (org-capture-templates
   '(("t" "Task" entry
      (file "~/private/tasks.org")
      "* TODO %?\n  Created: %U\n"
      :empty-lines 1)
     ("j" "Journal entry" entry
      (file+olp+datetree "~/private/journal.org")
      "* %U %?\n%i\n"
      :empty-lines 1)))
  (org-agenda-custom-commands
   '(("d" "Plan today"
      ((agenda ""
               ((org-agenda-span 1)
                (org-agenda-start-day nil)
                (org-agenda-use-time-grid t)
                (org-agenda-time-grid
                 '((daily today)
                   (800 830 900 930 1000 1030 1100 1130 1200 1230
                    1300 1330 1400 1430 1500 1530 1600 1630 1700)
                   "......"
                   "----------------"))
                (org-agenda-overriding-header "Today's schedule")))
       (todo "NEXT"
             ((org-agenda-overriding-header "Next actions")))
       (todo "TODO"
             ((org-agenda-overriding-header "Unscheduled backlog")
              (org-agenda-skip-function
               '(org-agenda-skip-entry-if 'scheduled 'deadline)))))))))

(setq custom-file (expand-file-name "custom.el" (file-name-directory load-file-name)))
(load custom-file) 
