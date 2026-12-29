;;; competitive-companion.el --- Competitive Companion Integration -*- lexical-binding: t; -*-

;; Copyright (C) 2024, 2025, 2026 Luis Higino

;; Author: Luis Higino <luis.higino@dcc.ufmg.br>
;; URL: https://github.com/luishgh/competitive-companion.el
;; Created: 25 Dec 2024
;; Package-Version: 0.0.3
;; Package-Requires: ((emacs "30.1") (magit-section "4.0.0"))
;; Keywords: convenience

;;; License:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; This plugin provides an Emacs interface to interact with the Competitive Companion browser extension.
;; Inspired by competitest.nvim and cphelper.nvim, it allows users to fetch competitive programming problem
;; data and manage test cases directly within Emacs.

;;; Code:

;;;; Requirements

(require 'competitive-companion-task)
(require 'competitive-companion-server)
(require 'competitive-companion-runner)
(require 'competitive-companion-output)

;; Chill compiler...
(declare-function evil-set-initial-state "evil-core" (mode state))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))

;;;; Variables

(defvar competitive-companion-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c .") #'competitive-companion-run-tests)
    map)
  "Keymap for `competitive-companion-mode'.")

(defvar competitive-companion--modeline-item nil
  "Competitive Companion item for the global-mode-line.")

;;;; Customization

(defgroup competitive-companion nil
  "Competitive Companion integration for Emacs."
  :group 'tools
  :prefix "competitive-companion-")

(defcustom competitive-companion-modeline-support t
  "Enable modeline icon to indicate mode is on.

This uses `global-mode-string', which means it should work on things
like `doom-modeline' and similars.
See `competitive-companion-modeline-face'."
  :type 'boolean
  :group 'competitive-companion)

;;;; Faces

(defface competitive-companion-modeline-face
  '((t :foreground "#ff0000"))
  "Face for the balloon icon in modeline.
See `competitive-companion-modeline-support'."
  :group 'competitive-companion)

;;;; Commands

;;;###autoload
(define-minor-mode competitive-companion-mode
  "Minor mode for Competitive Companion integration.
Turning this on sets the variable
`competitive-companion--contest-directory' to
`default-directory', so it should be done inside
the contest's dedicated folder."
  :global t
  :lighter nil
  :keymap competitive-companion-mode-map
  (if competitive-companion-mode
      (progn
        (setq competitive-companion--contest-directory default-directory)
        (setq competitive-companion--prompt-task-filename competitive-companion-prompt-task-filename)
        (competitive-companion--start-server)
        (when competitive-companion-modeline-support
          (setq competitive-companion--modeline-item
                '(:eval (when competitive-companion-mode
                          (if (require 'nerd-icons nil 'noerror)
                              (concat " " (nerd-icons-mdicon "nf-md-balloon" :face 'competitive-companion-modeline-face) " ")
                            (concat " " (propertize "CC" 'face 'competitive-companion-modeline-face) " ")))))
          (add-to-list 'global-mode-string competitive-companion--modeline-item))

        (message "Competitive Companion mode activated."))
    (setq global-mode-string
          (seq-remove (lambda (item) (equal item competitive-companion--modeline-item))
                      global-mode-string))
    (setq competitive-companion--contest-directory nil)
    (setq competitive-companion--current-task nil)
    (setq competitive-companion--prompt-task-filename nil)
    (setq competitive-companion--pending-tasks nil)
    (when (timerp competitive-companion--pending-tasks-timer)
      (cancel-timer competitive-companion--pending-tasks-timer))
    (when-let* ((server (get-process "competitive-companion-server")))
      (delete-process server))
    (competitive-companion--kill-buffers)
    (message "Competitive Companion mode deactivated.")))

(defun competitive-companion-setup-evil ()
  "Set up default Evil bindings for `competitive-companion'.
See Info node `(competitive-companion) Evil integration'"
  (interactive)
  (when (featurep 'evil)
    (evil-set-initial-state 'competitive-companion-output-mode 'motion)
    (evil-define-key* 'motion competitive-companion-output-mode-map
             "+" #'competitive-companion--add-test-case)))

;;;; Functions

(defun competitive-companion--kill-buffers ()
  "Kill all buffers that start with '*competitive-companion'."
  (dolist (buffer (buffer-list))
    (let ((buffer-name (buffer-name buffer)))
      (when (and buffer-name (string-prefix-p "*competitive-companion" buffer-name))
        (kill-buffer buffer)))))

;;; _
;; Local Variables:
;; read-symbol-shorthands: (
;;   ("cc-"       . "competitive-companion-"))
;; End:
(provide 'competitive-companion)
;;; competitive-companion.el ends here
