;;; competitive-companion-task.el --- Tasks of Competitive Companion -*- lexical-binding: t; -*-

;; Copyright (C) 2024, 2025, 2026 Luis Higino

;; Author: Luis Higino <luis.higino@dcc.ufmg.br>
;; URL: https://github.com/luishgh/competitive-companion.el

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

;; A task is a problem received from the browser extension: an
;; implementation file, whose buffer holds the task's data in local
;; variables, and a hidden directory with its test cases.  Received tasks
;; are queued and processed one at a time.

;;; Code:

(require 'cl-lib)

;;;; Variables

(defvar-local competitive-companion--current-task nil
  "Holds the current task's (i.e. problem), associated with its data dir.")

(defvar-local competitive-companion--current-task-name nil
  "Holds the current task's (i.e. problem) name.")

(defvar-local competitive-companion--original-test-count nil
  "Holds the original number of test cases for output buffer's task.")

(defvar-local competitive-companion--current-time-limit nil
  "Holds the current task's time limit on the judge, in milliseconds.
It is nil when the judge's time limit is unknown.")

(defvar competitive-companion--contest-directory nil
  "Holds the current contest's directory.")

(defvar competitive-companion-last-problem-data nil
  "Holds the data alist for the last problem received from the browser extension.

This is an alist representing the JSON replied by the browser extension")

(defvar competitive-companion--prompt-task-filename nil
  "Holds value of `competitive-companion-prompt-task-filename' when mode turns on.")

(defvar competitive-companion--pending-tasks nil
  "Problem data received from the browser extension, not processed yet.
Oldest first.  See `competitive-companion--process-pending-tasks'.")

(defvar competitive-companion--pending-tasks-timer nil
  "Timer that will process `competitive-companion--pending-tasks'.")

(defvar competitive-companion--processing-tasks nil
  "Non-nil while pending tasks are being processed.")

(defvar competitive-companion--running-tests nil
  "Non-nil while test cases run.")

;;;; Customization

(defcustom competitive-companion-file-generation-hook
  '(competitive-companion-insert-default-header
    competitive-companion-insert-template-file)
  "Hook run when a new task file is created.
The functions in this hook are run in a temporary buffer visiting
the newly created file.  They can use
`competitive-companion-last-problem-data' to access problem
metadata.  See Info node `(competitive-companion) Language/file options'"
  :type 'hook
  :group 'competitive-companion)

(defcustom competitive-companion-task-major-mode 'c++-mode
  "Major mode for task's implementation file.
This value should be one of the mode names present in
`competitive-companion-languages'.
Make sure the mode defines comment syntax!"
  :type 'symbol
  :group 'competitive-companion)

(defcustom competitive-companion-task-template-file "~/Documents/Maratona/templ.cpp"
  "Path to a template file to use for task files.

If file is non-empty, its contents will be inserted verbatim below
the task file header.

If the user prefers using proper templating packages for this,
this variable should be set to nil."
  :type 'file
  :group 'competitive-companion)

(defcustom competitive-companion-languages
  '((c-mode . ".c")
    (c++-mode . ".cpp")
    (python-mode . ".py")
    (java-mode . ".java")
    (ruby-mode . ".rb")
    (javascript-mode . ".js"))
  "List of available languages to choose when fetching a new task.

Each entry should be of the form `(MAJOR-MODE . EXTENSION)', where
`MAJOR-MODE' is the name of the major mode used for that programming
language and `EXTENSION' is a string indicating the file extension,
always preceded by a dot."
  :type '(repeat (cons symbol string))
  :group 'competitive-companion)

(defcustom competitive-companion-prompt-task-filename nil
  "If non-nil, prompt for a task filename instead of automatically generating one.
This option must be set to the correct value BEFORE turning on the mode,
because it is only read when turning on.
This is to enable setting it as a directory local variable consistently."
  :type 'boolean
  :group 'competitive-companion)

(defcustom competitive-companion-insert-header t
  "If non-nil, insert the package's header on created files."
  :type 'boolean
  :group 'competitive-companion)

(defun competitive-companion-default-task-filename-generator (problem-data)
  "Default task filename generator.
`PROBLEM-DATA' should be an alist representing a return from
the browser extension about a task.
The default behaviour extracts the first alphanumerical characters from
problem's name and uses them, lowercased, as filename.
This behaviour works on Codeforces and AtCoder,
it is recommended to try it for yourself
and customize this (possibly on a dir local basis) for other judges."
  (let ((name (alist-get 'name problem-data)))
    (when (string-match "\\`[[:alnum:]]+" name)
      (downcase (match-string 0 name)))))

(defcustom competitive-companion-task-filename-generator
  #'competitive-companion-default-task-filename-generator
  "Function that generates the task filename based on problem's data.
The problem's data is an alist representing the JSON replied by
the browser extension.

The default behaviour is defined at
`competitive-companion-default-task-filename-generator'.
This behaviour works on Codeforces and AtCoder,
it is recommended to try it for yourself
and customize this (possibly on a dir local basis) for other judges.

Unfornunately, an everywhere works, sensible solution seems impossible."
  :type 'function
  :group 'competitive-companion)

;;;; Queue

(defun competitive-companion--queue-task (data)
  "Queue problem DATA to be processed as soon as Emacs is free.
Tasks are not processed in the process filter that receives them: a
filter can run whenever Emacs waits, for instance in the middle of a
filename prompt for another task or of a test run."
  (setq competitive-companion--pending-tasks
        (append competitive-companion--pending-tasks (list data)))
  (competitive-companion--schedule-pending-tasks 0))

(defun competitive-companion--schedule-pending-tasks (delay)
  "Process pending tasks in DELAY seconds, if there are any."
  (when (and competitive-companion--pending-tasks
             (not (memq competitive-companion--pending-tasks-timer timer-list)))
    (setq competitive-companion--pending-tasks-timer
          (run-at-time delay nil #'competitive-companion--process-pending-tasks))))

(defun competitive-companion--process-pending-tasks ()
  "Process `competitive-companion--pending-tasks', one at a time, oldest first.
Tasks wait while test cases run (fetching the running task again would
change its test cases), and, when the filename is prompted for, while
the minibuffer is in use.  Whoever makes them wait schedules them again."
  (setq competitive-companion--pending-tasks-timer nil)
  (cond
   ((or competitive-companion--processing-tasks
        competitive-companion--running-tests))
   ((and competitive-companion--prompt-task-filename
         (> (minibuffer-depth) 0))
    ;; Nothing tells us when the minibuffer is free again.
    (competitive-companion--schedule-pending-tasks 0.5))
   (t
    (let ((competitive-companion--processing-tasks t))
      (while competitive-companion--pending-tasks
        (let ((data (pop competitive-companion--pending-tasks)))
          (condition-case err
              ;; Timers run with quitting inhibited; allow it, so that
              ;; \\[keyboard-quit] in the filename prompt skips this task.
              (let ((inhibit-quit nil))
                (competitive-companion--process-data data))
            (quit (message "Skipped problem '%s'" (alist-get 'name data)))
            (error (message "Could not process problem '%s': %s"
                            (alist-get 'name data) (error-message-string err))))))))))

;;;; Task files

(defun competitive-companion--default-task-extension ()
  "Get the default file extension based on `competitive-companion-task-major-mode'."
  (let ((mode-name competitive-companion-task-major-mode))
    (cdr (or (assoc mode-name competitive-companion-languages #'equal)
             '("_" . ".txt")))))

(defun competitive-companion--task-filename (problem-data)
  "Return the filename used for task.

If `competitive-companion-prompt-task-filename' is non-nil,
prompt for the filename.  Otherwise, generate it automatically passing
`PROBLEM-DATA' to `competitive-companion-task-filename-generator'."
  (let ((default-filename (concat (funcall competitive-companion-task-filename-generator problem-data)
                                  (competitive-companion--default-task-extension))))
    (if competitive-companion--prompt-task-filename
        (read-file-name "Task file: " competitive-companion--contest-directory
                        (expand-file-name default-filename competitive-companion--contest-directory))
      default-filename)))

(defun competitive-companion-insert-default-header ()
  "Insert the default header in the current buffer.
This function uses `competitive-companion-last-problem-data' to
get the problem metadata.

If `competitive-companion-insert-header' is nil, this is a no-op."
  (when competitive-companion-insert-header
    (let-alist competitive-companion-last-problem-data
      (funcall competitive-companion-task-major-mode)
      (unless comment-start
        (user-error "The major mode %s, set by `competitive-companion-task-major-mode', does not define comment syntax!" competitive-companion-task-major-mode))
      (let ((start (point)))
        (insert (format "Problem: '%s'
Contest: '%s'
Judge: %s
URL: '%s'
Memory Limit: %s MB
Time Limit: %s ms

Powered by competitive-companion.el (https://github.com/luishgh/competitive-companion.el)

" .name .contest .judge .url .memoryLimit .timeLimit))
        (comment-region start (point))))))

(defun competitive-companion-insert-template-file ()
  "Insert the contents of `competitive-companion-task-template-file'."
  (when (and competitive-companion-task-template-file
             (file-regular-p competitive-companion-task-template-file))
    (insert-file-contents competitive-companion-task-template-file)))

(defun competitive-companion--process-data (data)
  "Process problem DATA received from Competitive Companion."
  ;; Augment data
  (when-let* ((group-str (alist-get 'group data))
              (parts (split-string group-str " - " t)))
    (push `(judge . ,(string-trim (car parts))) data)
    (push `(contest . ,(string-trim (cadr parts))) data))

  (setq competitive-companion-last-problem-data data)

  (let* ((name (alist-get 'name data))
         (group (alist-get 'group data))
         (tests (alist-get 'tests data))
         (task-filename (expand-file-name (competitive-companion--task-filename data) competitive-companion--contest-directory))
         (test-dir (expand-file-name (concat "." (file-name-base task-filename))
                                      (file-name-directory task-filename))))

    (make-directory test-dir t)
    (competitive-companion--write-test-cases test-dir tests)
    (unless (file-exists-p task-filename)
      (with-temp-file task-filename
        ;; The hook sees this problem's data, even if another one
        ;; arrives meanwhile.
        (let ((competitive-companion-last-problem-data data))
          (run-hooks 'competitive-companion-file-generation-hook))))
    (with-current-buffer (find-file-noselect task-filename)
      ;; Turning the mode on again would forget the buffer's local
      ;; variables, like its output buffer, when a task is fetched again.
      (unless (eq major-mode competitive-companion-task-major-mode)
        (funcall competitive-companion-task-major-mode))
      (setq-local competitive-companion--current-task test-dir)
      (setq-local competitive-companion--current-task-name name)
      (setq-local competitive-companion--original-test-count (length tests))
      (setq-local competitive-companion--current-time-limit (alist-get 'timeLimit data)))
    (message "Problem '%s' (%s) fetched and saved to %s" name group task-filename)))

(defun competitive-companion--write-test-cases (directory test-cases)
  "Write TEST-CASES to DIRECTORY.  Each test case is a pair of input and output."
  (cl-loop for index from 1
           for test across test-cases do
           (let ((input-file (expand-file-name (format "input%d.txt" index) directory))
                 (output-file (expand-file-name (format "output%d.txt" index) directory)))
             (write-region (alist-get 'input test) nil input-file)
             (write-region (alist-get 'output test) nil output-file))))

;;; _
;; Local Variables:
;; read-symbol-shorthands: (
;;   ("cc-"       . "competitive-companion-"))
;; End:
(provide 'competitive-companion-task)
;;; competitive-companion-task.el ends here
