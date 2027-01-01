;;; org.el --- Org and Denote configuration -*- lexical-binding: t -*-
;;; Commentary:
;;; org-contrib, org, denote, evil-org, calendar, hl-todo, org-journal, org-super-agenda, muesli, org-sync-mode
;;; Code:
(use-package org-contrib
  :ensure t)
(use-package org
  :after evil evil-org org-contrib consult
  :diminish org-indent-mode eldoc-mode auto-revert-mode
  ; Enable word wrap and org indenting
  :hook ((org-mode . org-indent-mode)
         ; Disable flycheck using org-lint, since it doesn't like my hidden tag
         (org-mode . (lambda () (setq-local flycheck-disabled-checkers '(org-lint)))))
  :bind (("C-c n L" . org-store-link)
         ("C-c n a" . org-agenda)
         ("C-c c" . org-capture)
         :map org-mode-map
         ; Ensure consult gets it's bindings in org
         ("C-," . consult-yank-from-kill-ring)
         ("C-'" . consult-bookmark)
         ; Custom org bindings
         ("C-c ," . org-time-stamp-inactive)
         ("C-c ." . org-time-stamp)
         ("C-c x" . org-cut-subtree)
         ("C-c t t" . org-toggle-timestamp-type)
         ("S-<return>" . evil-org-open-below))
  :mode (("\\.org\\'" . org-mode)
         ("\\.org$" . org-mode))
  :init
  (setq org-enforce-todo-dependencies t
        org-enfocre-todo-checkbox-dependencies t
        diary-file (concat org-directory "/diary")
        appt-display-diary nil
        ;; Open links in the same window
        org-link-frame-setup '((file . find-file))
        ;; Archive when closed
        org-todo-state-tags-triggers '(("CLOSED" ("ARCHIVE" . t)))
        ;; Theming
        org-hide-emphasis-markers t
        org-pretty-entities t
        org-tags-column 0
        org-auto-align-tags nil
        org-agenda-tags-column 0
        org-catch-invisible-edits 'show-and-error
        org-special-ctrl-a/e t
        org-insert-heading-respect-content t
        ;; Never insert a blank line before new list items (auto copies
        ;; existing blank lines in the list, causing gaps on o/O/S-RET)
        org-blank-before-new-entry '((heading . auto) (plain-list-item . nil))
        ;; Headings at 4 *s deep will appear in imenu
        org-imenu-depth 4
        ;; Follow links on RET (cannot always use gx)
        org-return-follows-link t
        ;; Use ID links instead of file position links
        org-id-link-to-org-use-id t
        ;; Make org look better
        org-hide-leading-stars t
        ;; When a todo is set to done, add the completion time
        org-log-done 'note
        ;; Include diary stuff in the org agenda
        org-agenda-include-diary t
        ;; set default to day
        org-agenda-span 'day
        ;; Set default directories, files
        org-default-notes-file (concat org-directory "/inbox.org")
        org-work-file (concat org-directory "/org-private/work.org")
        org-home-file (concat org-directory "/home.org")
        org-idea-file (concat org-directory "/org-private/ideas.org")
        org-app-file (concat org-directory "/org-private/dnd-app.org")
        org-personal-file (concat org-directory "/org-private/personal.org")
        org-agenda-files (list org-work-file
                               org-home-file
                               org-idea-file
                               org-app-file
                               org-personal-file
                               org-default-notes-file)
        org-archive-location (concat "%s_archive::" org-directory "/archive")
        org-tag-persistent-alist '((:startgroup . nil)
                                   ("important" . ?i)
                                   ("backlog" . ?x)
                                   (:endgroup . nil)
                                   ("ARCHIVE" . ?A)
                                   (:startgroup . nil)
                                   ("@Work" . ?w)
                                   ("@Home" . ?h)
                                   ("@Personal" . ?p)
                                   (:endgroup . nil))
        org-todo-keywords '((sequence "TODO" "IN-PROGRESS" "WAITING" "|" "DONE" "CLOSED"))
        org-capture-templates '(("t" "Inbox" entry (file+headline org-default-notes-file "Inbox")
                                 "* TODO %?\n:PROPERTIES:\n:CREATION: %U\n:END:\n")
                                ("w" "Work Task" entry (file+headline org-work-file "Inbox")
                                 "* TODO %? :@Work:\n:PROPERTIES:\n:CREATION: %U\n:TRACKZILLA: N/A\n:PROGRESS: 0%\n:END:\n- Notes:\n- To Do:\n")
                                ("i" "Work Issue" entry (file+headline org-work-file "Inbox")
                                 "* TODO %? :@Work:\n:PROPERTIES:\n:CREATION: %U\n:TRACKZILLA: N/A\n:PROGRESS: 0%\n:END:\n#+TITLE: Issue comment\n#+BEGIN_SRC markdown :hidden\n#+END_SRC\n- Notes:\n- To Do:\n")
                                ("h" "Home Task" entry (file+headline org-home-file "Inbox")
                                 "* TODO %? :@Home:\n:PROPERTIES:\n:CREATION: %U\n:END:\n")
                                ("a" "App Task" entry (file+headline org-app-file "Inbox")
                                 "* TODO %?\n:PROPERTIES:\n:CREATION: %U\n:END:\n")
                                ("d" "Idea" entry (file+headline org-idea-file "New")
                                 "* %?\n:PROPERTIES:\n:CREATION: %U\n:END:\n")
                                ("j" "Journal" entry (file+datetree org-default-notes-file)
                                 "* %?\n%U\n%a")
                                ("n" "Link Inbox" entry (file+headline org-default-notes-file "Inbox")
                                 "* TODO %?\n:PROPERTIES:\n:CREATION: %U\n:END:\n%a")
                                ("o" "Link Work Issue" entry (file+headline org-work-file "Inbox")
                                 "* TODO %?\n:PROPERTIES:\n:CREATION: %U\n:END:\n%a")
                                ("m" "Meeting" plain
                                 (file+function org-meetings-file my/org-find-meeting-category)
                                 "*** %u %(org-capture-get :meeting-title)\n%?")))
  (defvar org-meetings-file (concat org-directory "/meetings.org")
    "Path to the Org file storing meeting notes.")

  (defun my/org-find-meeting-category ()
    "Locate category, prompt for title, and position point at the end of that category."
    (widen)
    (goto-char (point-min))

    ;; 1. Ensure top-level '* Meetings' exists
    (unless (re-search-forward "^\\* +Meetings\\b" nil t)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert "* Meetings\n")
      (goto-char (point-min))
      (re-search-forward "^\\* +Meetings\\b" nil t))

    ;; Record where the '* Meetings' block ends
    (org-back-to-heading t)
    ;; A marker, so it stays valid after a new category is inserted at the
    ;; end of '* Meetings' (a plain position goes stale and breaks the
    ;; bounded searches below with "Invalid search bound").
    (let ((meetings-end (copy-marker (save-excursion (org-end-of-subtree t t)) t))
          (categories '()))

      ;; 2. Collect existing Level 2 subheadings under '* Meetings'
      (save-excursion
        (while (re-search-forward "^\\*\\* +\\(.+\\)$" meetings-end t)
          (push (org-trim (match-string-no-properties 1)) categories)))
      (setq categories (nreverse categories))

      ;; 3. Prompt for category
      (let* ((choice (completing-read
                      "Meeting category: "
                      categories nil nil nil nil
                      (or (car categories) "Unsorted Meetings")))
             (target-cat (if (string-blank-p choice) "Unsorted Meetings" choice)))

        ;; 4. Move to or create the Level 2 category
        (goto-char (point-min))
        (re-search-forward "^\\* +Meetings\\b" nil t)
        (let ((pattern (concat "^\\*\\* +" (regexp-quote target-cat) "[ \t]*$")))
          (if (re-search-forward pattern meetings-end t)
              (org-back-to-heading t)
            ;; Missing: insert at the very end of '* Meetings'
            (goto-char meetings-end)
            (unless (bolp) (insert "\n"))
            (insert "** " target-cat "\n")
            (forward-line -1)
            (org-back-to-heading t)))

        ;; 5. Collect existing Level 3 titles under THIS category
        (let* ((cat-pos (point))
               ;; Find boundary: either the next ** heading or the end of * Meetings
               (cat-end (save-excursion
                          (forward-line 1)
                          (if (re-search-forward "^\\*\\*? " meetings-end t)
                              (match-beginning 0)
                            meetings-end)))
               (titles '()))
          (save-excursion
            (while (re-search-forward "^\\*\\*\\* +\\(?:\\[[^]]+\\] +\\)?\\(.+\\)$" cat-end t)
              (push (org-trim (match-string-no-properties 1)) titles)))
          (setq titles (delete-dups (nreverse titles)))

          ;; 6. Prompt for Title
          (let ((chosen-title (completing-read "Meeting Title: " titles nil nil nil nil nil)))
            (org-capture-put :meeting-title chosen-title))

          ;; 7. Land point right before next heading, cleanly after existing notes
          (goto-char cat-end)
          (skip-chars-backward " \t\n")
          (insert "\n\n")))))
  :config
  ; For some reason, this assignment leaks into inappropriate maps
  (evil-define-key 'normal org-mode-map (kbd "RET") 'org-open-at-point)
  (evil-define-key 'normal org-mode-map (kbd "TAB") 'org-cycle)
  ; Shamelessly stolen from https://emacs.stackexchange.com/questions/44914/choose-individual-startup-visibility-of-org-modes-source-blocks
  ; This code lets you put :hidden on an org code block to hide it by default
  (defun individual-visibility-source-blocks ()
    "Fold some blocks in the current buffer."
    (interactive)
    (org-show-block-all)
    (org-block-map
     (lambda ()
       (let ((case-fold-search t))
         (when (and
                (save-excursion
                  (beginning-of-line 1)
                  (looking-at org-block-regexp))
                (cl-assoc
                 ':hidden
                 (cl-third
                  (org-babel-get-src-block-info))))
           (org-hide-block-toggle))))))
  (add-hook 'org-mode-hook (function individual-visibility-source-blocks))
  (require 'org-checklist)
  ;; Org Babel
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((java . t)
     (python . t)
     (sql . t)
     (sqlite . t)))
  (nconc org-babel-default-header-args:java
         '((:dir . nil)
           (:results . value))))

; Denote settings
(use-package denote
  :ensure t
  :after evil org
  :demand t
  ; Make denote links work
  :hook ((find-file . denote-fontify-links-mode)
         ; Denote formatting for files in dired
         (dired-mode . denote-dired-mode))
  :bind (("C-c n n" . denote)
         ("C-c n r" . denote-rename-file)
         ("C-c n l" . denote-link)
         ("C-c n t" . denote-type)
         ("C-c n b" . denote-org-extras-dblock-insert-files)
         ("C-c n f" . denote-rename-file-using-front-matter))
  :init
  (setq denote-directory (concat org-directory "/denote")
        ; Eventually I want template added here, need to define denote-templates
        denote-prompts '(subdirectory title keywords)
        denote-file-type 'org
        denote-known-keywords '("emacs" "work" "reflection" "denote" "politics" "philosophy" "recipe" "discussion")
        denote-link-button-action #'find-file
        denote-date-prompt-use-org-read-date t)
  :config
  (evil-define-key 'normal 'global
    (kbd "SPC n n") 'denote
    (kbd "SPC n r") 'denote-rename-file
    (kbd "SPC n l") 'denote-link
    (kbd "SPC n t") 'denote-type
    (kbd "SPC n f") 'denote-rename-file-using-front-matter))
;; Denote explore, config stolen from ews
;; https://github.com/pprevos/emacs-writing-studio
(use-package denote-explore
  :ensure t
  :after denote
  :bind
  (;; Statistics
   ("C-c n x c" . denote-explore-count-notes)
   ("C-c n x C" . denote-explore-count-keywords)
   ("C-c n x b" . denote-explore-keywords-barchart)
   ("C-c n x x" . denote-explore-extensions-barchart)
   ;; Random walks
   ("C-c n x r" . denote-explore-random-note)
   ("C-c n x l" . denote-explore-random-link)
   ("C-c n x k" . denote-explore-random-keyword)
   ;; Denote Janitor
   ("C-c n x d" . denote-explore-identify-duplicate-notes)
   ("C-c n x z" . denote-explore-zero-keywords)
   ("C-c n x s" . denote-explore-single-keywords)
   ("C-c n x o" . denote-explore-sort-keywords)
   ("C-c n x w" . denote-explore-rename-keyword)
   ;; Visualise denote
   ("C-c n x n" . denote-explore-network)
   ("C-c n x v" . denote-explore-network-regenerate)
   ("C-c n x D" . denote-explore-degree-barchart)))
(use-package org-fragtog
  :ensure t
  :after org
  :hook (org-mode . org-fragtog-mode))
;; Consult extension to search all org and denote files
(use-package consult-notes
  :ensure t
  :after denote consult evil org
  :bind (("C-c n s" . consult-notes))
  :init
  ;; Ensure the org directory is available here, needs to change if org dir ever does
  (if (or (eq system-type 'ms-dos) (eq system-type 'windows-nt))
      (setq consult-notes-file-dir-sources '(("Org" ?o "C:/org/org-notes")
                                             ("Org Private/Work" ?p "C:/org/org-notes/org-private")))
      (setq consult-notes-file-dir-sources '(("Org" ?o "~/Documents/GitHub/org-notes")
                                             ("Org Private/Work" ?p "~/Documents/GitHub/org-notes/org-private"))))
  :config
  (consult-notes-denote-mode t)
  (consult-notes-org-headings-mode t))

;; Diary and calendar
(use-package calendar
  :after org
  :bind (("C-x c" . calendar)
         ("C-x y" . diary))
  :hook ((today-visible-calendar . calendar-mark-today)
         (diary-display . fancy-diary-display)
         (list-diary-entries . sort-diary-entries)
         (list-diary-entries . include-other-diary-files)
         (mark-diary-entries . mark-include-diary-files))
  :init
  (setq view-diary-entries-initially t
        appt-display-mode-line t
        view-calendar-holidays-initially t
        mark-diary-entries-in-calendar t
        mark-holidays-in-calendar t))

;; TODO keywords in org
(use-package hl-todo
  :ensure t
  :init
  (setq hl-todo-keyword-faces
	    '(("TODO"           . "#FF0000")
	      ("IN-PROGRESS"    . "#A020F0")
	      ("WAITING"        . "#FF4500")
	      ("DONE"           . "#1E90FF")
          ("CLOSED"         . "#1E90FF")))
  :config
  (global-hl-todo-mode))
; Load org extensions
(use-package org-super-agenda
  :ensure t
  :demand t
  :after org
  :init
  (setq org-super-agenda-groups
        '((:name "Personal Tasks"
                 :tag "@Home"
                 :tag "@Runescape"
                 :tag "@Personal"
                 :order 3)
          (:name "Schedule"
                 :time-grid t
                 :todo "IN-PROGRESS"
                 :order 0)
          (:name "Important"
                 :tag "important"
                 :priority "A"
                 :order 1)
          (:name "High-Priority"
                 :priority "B"
                 :order 2)
          (:name "Medium-Priority"
                 :priority "C"
                 :order 4)))
  :config
  (org-super-agenda-mode))
(use-package evil-org
  :ensure t
  :demand t
  :diminish evil-org-mode
  :hook (org-mode . evil-org-mode)
  :config
  (require 'evil-org-agenda)
  (evil-org-set-key-theme '(navigation insert textobjects additional calendar))
  (evil-org-agenda-set-keys)
  (defun my-evil-org-open-below (count)
    "Insert org item below, fixes issue with lists on evil-org-open-below.
Argument COUNT number of lines to insert."
    (interactive "P")
    ; Using 2 whens because I needed a multiline statement for the else
    ; and it didn't work putting the else in parens
    (when (not (org-at-item-p))
      (evil-org-open-below count))
    (when (org-at-item-p)
      (evil-org-open-above count)
      (org-metadown)))
  (evil-define-key 'normal 'evil-org-mode (kbd "o") 'my-evil-org-open-below))
(use-package remember
  :ensure nil
  :bind ("C-x M-r" . remember))

;; muesli: record meetings, transcribe locally (LocalAI in docker), and
;; let Claude Code turn notes + transcript into org notes.
;; Installed by elpaca from my GitHub repo; only on Linux where ffmpeg/PipeWire exist.
(use-package muesli
  :ensure (:host github :repo "zauberen/muesliel")
  :if (eq system-type 'gnu/linux)
  :after org
  :demand t
  :commands (muesli-capture muesli-start muesli-stop muesli-abort
             muesli-show-transcript muesli-regenerate muesli-restore-notes
             muesli-name-speakers muesli-resume)
  :bind (("C-c M c" . muesli-capture)
         ("C-c M s" . muesli-start)
         ("C-c M q" . muesli-stop)
         ("C-c M a" . muesli-abort)
         ("C-c M t" . muesli-show-transcript)
         ("C-c M n" . muesli-name-speakers)
         ("C-c M g" . muesli-regenerate)
         ("C-c M u" . muesli-restore-notes)
         ("C-c M r" . muesli-resume))
  :custom
  ;; Same file as `org-meetings-file' (which isn't defined yet when this loads)
  (muesli-meetings-file (expand-file-name "meetings.org" org-directory))
  (muesli-default-mode 'room)
  ;; LocalAI on localhost:8080 (see the muesli README)
  (muesli-stt-base-url "http://localhost:8080/v1")
  (muesli-stt-model "parakeet-cpp-tdt-0.6b-v3")
  (muesli-diarization-backend 'localai)
  (muesli-diarization-model "parakeet-cpp-nemotron-3-diarization")
  ;; Summaries through headless Claude Code (claude -p, tools disabled)
  (muesli-summary-backend 'claude-code)
  (muesli-claude-command (or (executable-find "claude")
                             (expand-file-name "~/.local/bin/claude")))
  (muesli-action-item-style 'checkbox)
  ;; The "m" capture template above keeps working: `muesli-start' adds
  ;; the :ID: muesli needs.  (`muesli-capture' is muesli's own variant.)
  )

;; org-sync-mode: auto-commit (and pull/push) org notes on save, debounced
;; per git repo.
(use-package org-sync-mode
  :ensure (:host github :repo "zauberen/org-sync-mode")
  :after org
  :demand t
  :custom
  (org-sync-mode-auto-push t)
  (org-sync-mode-auto-pull t)
  (org-sync-mode-wait-seconds 60)
  :config
  (org-sync-mode 1))
;;; org.el ends here
