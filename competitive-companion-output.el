;;; competitive-companion-output.el --- Run tests and show their results -*- lexical-binding: t; -*-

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

;; The commands to run a task's test cases and the output buffer, which
;; shows the failed ones and lets the user edit them.

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'magit-section)
(require 'competitive-companion-task)
(require 'competitive-companion-runner)

;; Defined in competitive-companion.el, which loads this file.
(defvar competitive-companion-mode)

;;;; Variables

(defvar-local competitive-companion--test-count nil
  "Holds the number of test cases for output buffer's task.")

(defvar-local competitive-companion--output-buffer nil
  "Holds the output buffer corresponding to this implementation file.")

(defvar-local competitive-companion--current-command nil
  "Holds last called command for output buffer.")

(defvar competitive-companion-test-section-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "-") 'competitive-companion--remove-test-section-files)
    map)
  "Keymap for output buffer's file sections.")

;; comment: only RET works currently
(defvar competitive-companion-file-section-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'competitive-companion--open-section-file)
    (define-key map [mouse-2] 'competitive-companion--open-section-file)
    map)
  "Keymap for output buffer's file sections.")

(defvar competitive-companion-output-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "+") 'competitive-companion--add-test-case)
    map))

;;;; Customization

(defcustom competitive-companion-collapse-test-cases t
  "Controls whether test cases in the output buffer should be initially collapsed.

If it is set to nil, all test cases are initially
expanded."
  :type 'symbol
  :group 'competitive-companion)

(defcustom competitive-companion-guess-program
  (lambda (filename)
    (let ((guess (file-name-sans-extension filename)))
      (when (file-regular-p guess)
        guess)))
  "Function that guesses the program's name based on FILENAME.
NOTE: the function should always check if the guessed path exists
before returning.
Set this to a function that always returns nil if you don't want any guessing."
  :type 'function
  :group 'competitive-companion)

;;;; Faces

(defface competitive-companion-verdict-wa
  '((t :inherit error))
  "Face for the WA text in output buffer."
  :group 'competitive-companion)

(defface competitive-companion-verdict-tle
  '((t :inherit warning))
  "Face for the TLE text in output buffer."
  :group 'competitive-companion)

(defface competitive-companion-verdict-ole
  '((t :inherit warning))
  "Face for the OLE text in output buffer."
  :group 'competitive-companion)

(defface competitive-companion-verdict-rte
  '((t :inherit warning))
  "Face for the RTE text in output buffer."
  :group 'competitive-companion)

(defface competitive-companion-verdict-ac
  '((t :inherit success))
  "Face for the AC text in output buffer."
  :group 'competitive-companion)

;;;; Output mode

(define-derived-mode competitive-companion-output-mode
  magit-section-mode
  "Competitive Companion Output"
  :interactive nil
  (setq-local revert-buffer-function #'competitive-companion-output-revert))

;; TODO: rework those classes, they don't work exactly as
;; intended. Only the keymap field is used, the file is recovered by
;; the value field

(defclass competitive-companion-root-section (magit-section) ())

(defclass competitive-companion-test-section (magit-section)
  ((test-index :initarg :test-index :type string :documentation "Index of the test case.")
   (keymap :initform 'competitive-companion-test-section-map)))

(defclass competitive-companion-input-section (magit-section)
  ((file :initarg :file :type string :documentation "Path to the input file.")
   (keymap :initform 'competitive-companion-file-section-map)))

(defclass competitive-companion-expected-section (magit-section)
  ((keymap :initform 'competitive-companion-file-section-map)
   (file :initarg :file :type string :documentation "Path to the expected output file.")))

(defclass competitive-companion-actual-section (magit-section) ())

(defun competitive-companion-output-revert (_ignore-auto _noconfirm)
  "Revert current Competitive Companion output buffer, using last used command."
  (interactive)
  (unless competitive-companion--current-command
    (error "`competitive-companion--current-command' is not set! Cannot revert output buffer!"))
  (competitive-companion-run-tests competitive-companion--current-command (current-buffer)))

;;;; Commands

;; TODO: would be cool for this to close the current window
;; if current buffer is a competitive-companion-output buffer
(defun competitive-companion-toggle-output-buffer ()
  "Toggle the output buffer for the current Competitive Companion task.

If the output buffer does not exist or is dead, tries
to run `competitive-companion-run-tests'.

If the output buffer is visible, select its window.
If it is alive but not visible, display it and select its window."
  (interactive)

  (unless (buffer-file-name)
    (user-error "Current buffer is not visiting a file"))

  ;; Guard: minor mode
  (unless (bound-and-true-p competitive-companion-mode)
    (user-error "Competitive Companion mode is not enabled"))

  ;; Guard: current task
  (unless competitive-companion--current-task
    (user-error "No current Competitive Companion task"))

  ;; Ensure output buffer exists
  (if (and competitive-companion--output-buffer
           (buffer-live-p competitive-companion--output-buffer))
      (let ((buf competitive-companion--output-buffer))
        (cond
         ;; Visible: select window
         ((get-buffer-window buf 'visible)
          (select-window (get-buffer-window buf 'visible)))

         ;; Alive but not visible: display and select
         ((buffer-live-p buf)
          (pop-to-buffer buf))

         ;; Defensive fallback
         (t
          (error "Output buffer is not available"))))
    (let* ((file (buffer-file-name))
           (program
            (progn
              (unless file
                (error "Current buffer is not visiting a file"))
              (funcall competitive-companion-guess-program file)))

           (keys (where-is-internal #'competitive-companion-run-tests nil t))
           (key-desc (when keys (key-description keys))))
      (unless (and program
                   (file-regular-p program))
        (user-error "This task has not been run before! Try `%s'"
                    (if key-desc
                        key-desc
                      "`competitive-companion-run-tests'")))

      (setq-local competitive-companion--output-buffer
                  (generate-new-buffer "*competitive-companion-output*"))
      (competitive-companion-run-tests program competitive-companion--output-buffer))))

(defconst competitive-companion--run-options
  '(competitive-companion-time-limit
    competitive-companion-minimum-time-limit
    competitive-companion-slow-test-delay
    competitive-companion-output-limit
    competitive-companion-separate-stderr
    competitive-companion-collapse-test-cases)
  "Options that decide how test cases run and how their results are shown.
Their buffer-local values, set by directory local variables for
instance, are copied from the task buffer to its output buffer.")

(defun competitive-companion-run-tests (&optional command output-buffer)
  "Run all test cases for current task using `COMMAND'.
Reports success if all tests pass,
show failed test cases outputs on `OUTPUT-BUFFER' otherwise.
Default value for `COMMAND' is the last used command for the current task,
if that exists.
Otherwise, we take the suggestion from `competitive-companion-guess-program'.
Non internal uses should set `OUTPUT-BUFFER' to nil.

The return value indicates if all test cases were successful."
  (interactive (progn
                 (unless (buffer-file-name)
                   (user-error "Current buffer is not visiting a file"))
                 (unless competitive-companion-mode
                   (user-error "Competitive Companion mode is not turned on"))
                 (unless competitive-companion--current-task
                   (user-error "The current task has not been fetched"))
                 (list (expand-file-name
                        (read-file-name
                         "Command to run: "
                         competitive-companion--contest-directory nil t
                         (if competitive-companion--current-command
                             (file-name-nondirectory competitive-companion--current-command)
                           (when-let* ((guess (funcall competitive-companion-guess-program (buffer-file-name))))
                             (file-name-nondirectory guess)))))
                       nil)))

  (unless output-buffer
    (setq output-buffer
          (if (buffer-live-p competitive-companion--output-buffer)
              competitive-companion--output-buffer
            (setq-local competitive-companion--output-buffer
                        (generate-new-buffer "*competitive-companion-output*"))
            competitive-companion--output-buffer)))

  (unless command
    (setq command
          (expand-file-name
           (if competitive-companion--current-command
               (file-name-nondirectory competitive-companion--current-command)
             (when-let* ((guess (funcall competitive-companion-guess-program (buffer-file-name))))
               (file-name-nondirectory guess))))))

  (unless command
    (user-error "Could not guess value of `COMMAND'"))

  (unless (file-regular-p command)
    (user-error "`%s' is not a regular file!" command))

  (let* ((task-directory competitive-companion--current-task)
         (default-directory task-directory)
         (task-hashname (file-name-nondirectory task-directory))
         (task (if competitive-companion--current-task-name
                   competitive-companion--current-task-name
                 (substring task-hashname 0 1)))
         (original-test-count competitive-companion--original-test-count)
         (time-limit competitive-companion--current-time-limit)
         ;; Only local values: global ones may change before a revert.
         (local-options
          (cl-loop for option in competitive-companion--run-options
                   when (local-variable-p option)
                   collect (cons option (symbol-value option))))
         (test-results
          ;; Tasks received meanwhile wait for the run to end.
          (unwind-protect
              (let ((competitive-companion--running-tests t))
                (competitive-companion--run-test-cases command task-directory time-limit))
            (competitive-companion--schedule-pending-tasks 0)))
         (failed-test-results
          (seq-filter
           (lambda (test-result)
             (not (equal (competitive-companion-test-result-verdict test-result)
                         'ac)))
           test-results))
         (aborted-result (seq-find #'competitive-companion-test-result-aborted test-results))
         (all-success (and (null failed-test-results) (null aborted-result)))
         (empty-stderr t))

    ;; We first check if there was any output to stderr:
    (dolist (test-result test-results)
      (unless (or (null (competitive-companion-test-result-stderr test-result))
                  (string-empty-p (competitive-companion-test-result-stderr test-result)))
        (setq empty-stderr nil)))

    ;; NOTE: Currently we only displayed failed results, maybe this should be user defined
    ;; I do think failed tests should come first nonetheless
    (with-current-buffer output-buffer
      (let ((inhibit-read-only t)
            (default-directory task-directory))

        ;; we don't want the test count to reset if the user reverts the buffer
        (put 'competitive-companion--test-count 'permanent-local t)
        (put 'competitive-companion--original-test-count 'permanent-local t)

        (erase-buffer)
        (competitive-companion-output-mode)

        ;; save some metadata on output buffer:
        (setq-local competitive-companion--current-task task-directory)
        (setq-local competitive-companion--current-command command)
        (setq-local competitive-companion--current-task-name task)
        (setq-local competitive-companion--current-time-limit time-limit)
        (pcase-dolist (`(,option . ,value) local-options)
          (set (make-local-variable option) value))
        (unless competitive-companion--original-test-count
          (setq-local competitive-companion--test-count original-test-count)
          (setq-local competitive-companion--original-test-count competitive-companion--test-count))

        (magit-insert-section (competitive-companion-root-section)
          (magit-insert-heading
            (format "Failed Test Results: (%s)" task)
            (when aborted-result
              (format " (aborted at test %d)"
                      (competitive-companion-test-result-index aborted-result))))
          (insert "\n")
          (dolist (test-result failed-test-results)
            (let ((index (competitive-companion-test-result-index test-result))
                  (input-text (competitive-companion-test-result-input test-result))
                  (expected-output (competitive-companion-test-result-expected test-result))
                  (verdict (competitive-companion-test-result-verdict test-result))
                  (stdout (competitive-companion-test-result-stdout test-result))
                  (stderr (competitive-companion-test-result-stderr test-result))
                  (input-file (competitive-companion-test-result-input-file test-result))
                  (output-file (competitive-companion-test-result-output-file test-result)))
              (magit-insert-section (competitive-companion-test-section index competitive-companion-collapse-test-cases)
                (magit-insert-heading (propertize (format "Test %s " index) 'font-lock-face 'magit-section-heading)
                  (competitive-companion--verdict-string verdict)
                  " "
                  (competitive-companion--time-string test-result))
                (magit-insert-section (competitive-companion-input-section input-file)
                  (magit-insert-heading "Input")
                  (insert (format "%s\n" input-text)))
                (magit-insert-section (competitive-companion-expected-section output-file)
                  (magit-insert-heading "Expected Output")
                  (insert (format "%s\n" expected-output)))
                (if (and competitive-companion-separate-stderr
                         (not (string-empty-p stderr)))
                    (progn
                      (magit-insert-section (competitive-companion-actual-section)
                        (magit-insert-heading "Actual Output")
                        (competitive-companion--insert-actual-output stdout))
                      (magit-insert-section (competitive-companion-actual-section)
                        (magit-insert-heading "Actual Output [stderr]")
                        (competitive-companion--insert-actual-output stderr)))
                  (magit-insert-section (competitive-companion-actual-section)
                    (magit-insert-heading "Actual Output")
                    (competitive-companion--insert-actual-output stdout)))))))
        (goto-char (point-min))
        (if all-success
            (message "All tests passed! (slowest: %.2fs)%s"
                     (/ (apply #'max 0 (mapcar #'competitive-companion-test-result-time-ms test-results))
                        1000.0)
                     (if empty-stderr "" " [stderr IS BEING USED]"))

          (if aborted-result
              (message "Aborted at test %d."
                       (competitive-companion-test-result-index aborted-result))
            (message "Some tests failed."))
          (pop-to-buffer output-buffer))))
    all-success))

(defun competitive-companion--open-section-file ()
  "Open the file associated with the current section."
  (interactive)
  (let ((file
         (magit-section-value-if
          '(competitive-companion-input-section competitive-companion-expected-section))))
    (if file
        (find-file file)
      (message "No file associated with this section."))))

(defun competitive-companion--remove-test-section-files ()
  "Remove the files associated with the current section."
  (interactive)
  (let ((index
         (magit-section-value-if 'competitive-companion-test-section)))
    (when index
      (unless competitive-companion--original-test-count
        (error "`competitive-companion--original-test-count' is not set! Cannot remove test case!"))
      (if (<= index competitive-companion--original-test-count)
          (message "This is an original test case! You should not remove it ;)")
        (let ((default-directory competitive-companion--current-task))
          (delete-file (expand-file-name (format "input%s.txt" index)))
          (delete-file (expand-file-name (format "output%s.txt" index))))
        (revert-buffer)))))

(defun competitive-companion--add-test-case ()
  "Add test case to current output buffer task, and move point to it."
  (interactive)
  (unless competitive-companion--test-count
    (error "`competitive-companion--test-count' is not set! Cannot add test case!"))
  (unless competitive-companion--current-task
    (error "`competitive-companion--current-task' is not set! Cannot add test case!"))
  (setq-local competitive-companion--test-count (1+ competitive-companion--test-count))
  (let ((input-file (expand-file-name (format "input%d.txt" competitive-companion--test-count) competitive-companion--current-task))
        (output-file (expand-file-name (format "output%d.txt" competitive-companion--test-count) competitive-companion--current-task)))
    (write-region "" nil input-file)
    (write-region "" nil output-file)
    (revert-buffer)
    (goto-char (point-min))
    (when (search-forward (format "Test %d " competitive-companion--test-count) nil t)
      (beginning-of-line))))

;;;; Displaying results

(defconst competitive-companion--shown-output-length 100000
  "Most characters of a program's output shown in the output buffer.")

(defun competitive-companion--insert-actual-output (output)
  "Insert OUTPUT with ANSI colors and a trailing newline.
Only its first `competitive-companion--shown-output-length' characters
are inserted, because Emacs is slow to display huge outputs."
  (let ((ansi-color-context nil)
        (limit competitive-companion--shown-output-length))
    (insert (ansi-color-apply (substring output 0 (min limit (length output)))) "\n")
    (when (> (length output) limit)
      (insert (format "[truncated: showing the first %d of %d characters]\n"
                      limit (length output))))))

(defun competitive-companion--time-string (test-result)
  "Return how long TEST-RESULT's program ran, for the output buffer."
  (let ((seconds (/ (competitive-companion-test-result-time-ms test-result) 1000.0)))
    (propertize (cond
                 ((competitive-companion-test-result-aborted test-result)
                  (format "(aborted after %.1fs)" seconds))
                 ((memq (competitive-companion-test-result-verdict test-result) '(tle ole))
                  (format "(killed after %.1fs)" seconds))
                 (t (format "(%.2fs)" seconds)))
                'font-lock-face 'shadow)))

(defun competitive-companion--verdict-string (verdict)
  "Get VERDICT identifying string.
Returns a string propertized with a semantic font-locking."
  (pcase verdict
    ('wa (propertize " WA " 'font-lock-face 'competitive-companion-verdict-wa))
    ('tle (propertize " TLE " 'font-lock-face 'competitive-companion-verdict-tle))
    ('ole (propertize " OLE " 'font-lock-face 'competitive-companion-verdict-ole))
    ('rte (propertize " RTE " 'font-lock-face 'competitive-companion-verdict-rte))
    ('ac (propertize " AC " 'font-lock-face 'competitive-companion-verdict-ac))
    (_ (error "Competitive Companion: not recognized verdict: %s" verdict))))

;;; _
;; Local Variables:
;; read-symbol-shorthands: (
;;   ("cc-"       . "competitive-companion-"))
;; End:
(provide 'competitive-companion-output)
;;; competitive-companion-output.el ends here
