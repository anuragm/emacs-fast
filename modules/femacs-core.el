;; -*- lexical-binding: nil; -*-
;;; femacs-core.el --- Contains core fast EMacs functionality
;;
;; Copyright © 2016-2021 Anurag Mishra
;;
;; Author: Anurag Mishra
;; URL: https://github.com/anuragm/emacs-fast
;; Version: 1.0.0
;; Keywords: convenience

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Defines function which are used later for setting up packages.

;;; License:

;; Copyright (c) 2016-2021 Anurag Mishra, MIT License.

;; Permission is hereby granted, free of charge, to any person obtaining
;; a copy of this software and associated documentation files (the
;; "Software"), to deal in the Software without restriction, including
;; without limitation the rights to use, copy, modify, merge, publish,
;; distribute, sublicense, and/or sell copies of the Software, and to
;; permit persons to whom the Software is furnished to do so, subject to
;; the following conditions:
;;
;; The above copyright notice and this permission notice shall be
;; included in all copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
;; IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY
;; CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
;; TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
;; SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

;;; Code:


;; Add a group for custom user options.
(defgroup femacs
  nil
  "A Emacs customization package focused on fast load speeds."
  :prefix "femacs/"
  :group 'convenience)

;; Add a way to multiple align
(defun align-repeat (start end regexp)
  "Repeat alignment with respect START and END of region to the given REGEXP."
  (interactive "r\nsAlign regexp: ")
  (align-regexp start end
                (concat "\\(\\s-*\\)" regexp) 1 1 t))



;; Useful functions

(defun rename-file-and-buffer (new-name)
  "Renames both current buffer and file it's visiting to NEW-NAME."
  (interactive "sNew name: ")
  (let ((name (buffer-name))
        (filename (buffer-file-name)))
    (if (not filename)
        (message "Buffer '%s' is not visiting a file!" name)
      (if (get-buffer new-name)
          (message "A buffer named '%s' already exists!" new-name)
        (progn
          (rename-file name new-name 1)
          (rename-buffer new-name)
          (set-visited-file-name new-name)
          (set-buffer-modified-p nil))))))

(defun sort-minor-mode-list ()
  "Sort the minor mode list in alphabetical order by mode name."
  (interactive)
  (let ((templist (copy-tree minor-mode-alist)))
    (setq minor-mode-alist
          (copy-tree
           (sort templist
                 (lambda (arg1 arg2)
                   (string< (car arg1) (car arg2))))))))

;; Edit root files as super user.
;; Taken from http://emacsredux.com/blog/2013/04/21/edit-files-as-root/
(defun sudo-edit (&optional arg)
  "Edit currently visited file as root.

With a prefix ARG prompt for a file to visit.
Will also prompt for a file to visit if current
buffer is not visiting a file."
  (interactive "P")
  (if (or arg (not buffer-file-name))
      (find-file (concat "/sudo:root@localhost:"
                         (ido-read-file-name "Find file(as root): ")))
    (find-alternate-file (concat "/sudo:root@localhost:" buffer-file-name))))

;;Kill everything except current buffer, *scratch* and *Messages*
(defun kill-rest-buffers ()
  "Kill all the other buffers except this buffer, *scratch* and *Messages*."
  (interactive)
  (dolist (currentb (buffer-list) nil)
    (let ((bufname (buffer-name currentb)))
      (unless (or (string= bufname "*scratch*")
                  (string= bufname "*Messages*")
                  (equal currentb (current-buffer))
                  (= (aref bufname 0) 32))
        (kill-buffer currentb)))))

;; Create a new scratch buffer, in text mode.
(defun create-scratch-buffer nil
  "Create a new scratch buffer, or switch to existing one."
       (interactive)
       (switch-to-buffer (get-buffer-create "*scratch*"))
       (text-mode))

;; Convert dos mode files to unix
(defun dos2unix ()
    "Convert DOS mode file to UNIX and save the buffer."
    (interactive)
    (set-buffer-file-coding-system 'undecided-unix)
    (save-buffer))


;; Useful misc keybindings
(global-set-key (kbd "C-x \\") 'align-regexp)


;; Save recent list of files
(use-package recentf
  :straight nil
  :defer 1
  :commands (recentf-save-list)
  :custom
  (recentf-max-menu-items 25)
  (recentf-max-saved-items 500)
  (recentf-auto-cleanup 'never)
  (recentf-save-file (concat user-emacs-directory "private/recentf"))
  :config
  (add-to-list 'recentf-exclude (expand-file-name package-user-dir))
  (add-to-list 'recentf-exclude "COMMIT_EDITMSG\\'")
  (recentf-mode 1)
  (run-at-time nil (* 30 60 ) ; Save recent list every 30 minutes.
               (lambda ()
                 (let ((inhibit-message t)) ; Suppress save message.
                   (recentf-save-list)))))

;; Keep recent list of commands persistent across sessions
(use-package savehist
  :straight nil
  :defer 2
  :custom
  (savehist-additional-variables '(kill-ring search-ring regexp-search-ring))
  (savehist-autosave-interval 60)
  (savehist-file (concat user-emacs-directory "private/history"))
  :config
  (savehist-mode 1))


;; Don't warn about these commands
(put 'erase-buffer 'disabled nil)


;; Backup and auto save

;; Backup options
(setq make-backup-files    t ; Enable file backup
      vc-make-backup-files t ; and also backup version controlled files
      version-control      t ; Store multiple named backups
      kept-new-versions   10 ; Store 10 new backups
      kept-old-versions    3 ; And 3 of the very original ones
      delete-old-versions  t ; Delete without asking
      backup-by-copying-when-linked t ; Don't clobber hard links
      backup-by-copying-when-privileged-mismatch t ; Nor root files
      backup-directory-alist ; Location of backup
      `(("." . ,(concat user-emacs-directory "private/backups"))))

;; Auto file save options
(defvar tramp-auto-save-directory)
(setq auto-save-file-name-transforms ; Location of auto save files.
      `((".*" ,temporary-file-directory t))
      auto-save-list-file-prefix     ; Location of session recovery file
      (concat user-emacs-directory "private/auto-save-list/auto-save-list.saves-")
      tramp-auto-save-directory      ; Location of tramp auto-save files.
      (concat user-emacs-directory "private/auto-save-list"))


;; File Locations

;; Move tramp persistent file.
(setq-default tramp-persistency-file-name
              (concat user-emacs-directory "private/tramp-connection-history"))

;; Helm runs its candidate updates inside `while-no-input'.  A keystroke
;; arriving mid-command aborts Tramp after it has sent a command but before
;; it has read the reply, which desyncs the connection and produces errors
;; like "`tramp_stat_file_attributes ...' returns with error".  Make remote
;; operations uninterruptible by input.
(defun femacs--tramp-ignore-throw-on-input (orig-fn &rest args)
  "Call ORIG-FN with ARGS while ignoring `throw-on-input'."
  (let ((throw-on-input nil))
    (apply orig-fn args)))

(with-eval-after-load 'tramp
  (advice-add 'tramp-file-name-handler :around
              #'femacs--tramp-ignore-throw-on-input))

;; Move default location of network security file.
(setq-default nsm-settings-file
              (concat user-emacs-directory "private/network-security.data"))

;; Move default bookmark file.
(setq-default bookmark-default-file
              (concat user-emacs-directory "private/bookmarks"))

;; Move Eshell temporary file directory
(setq-default eshell-directory-name
              (concat user-emacs-directory "private/eshell"))

;; Move the default location of abbreviation file.
(setq-default abbrev-file-name
              (concat user-emacs-directory "private/abbrev_defs"))

(provide 'femacs-core)
;;; femacs-core.el ends here
