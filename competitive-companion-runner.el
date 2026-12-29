;;; competitive-companion-runner.el --- Run programs against test cases -*- lexical-binding: t; -*-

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

;; Runs a program against a task's test cases, within the time and output
;; limits, and decides its verdicts.  Showing the results is up to
;; competitive-companion-output.el.

;;; Code:

(require 'cl-lib)

;;;; Customization

(defcustom competitive-companion-separate-stderr nil
  "If non-nil, stdout and stderr are shown separately on output buffers."
  :type 'boolean
  :group 'competitive-companion)

(defcustom competitive-companion-time-limit '(factor . 3)
  "How long a program may run on a single test case before being killed.

The killed test case gets a TLE verdict.  The value can be:
- nil: never kill the program (abort it with \\[keyboard-quit]);
- a number: a fixed limit in seconds;
- (factor . F): F times the judge's time limit, but never less than
  `competitive-companion-minimum-time-limit'.

Local builds (debug flags, sanitizers) are often much slower than on the
judge, so this limit is meant to catch infinite loops, not to tell how
close a solution is to the judge's time limit."
  :type '(choice (const :tag "No limit" nil)
                 (number :tag "Fixed limit (seconds)")
                 (cons :tag "Multiple of the judge's limit"
                       (const factor) (number :tag "Factor")))
  :group 'competitive-companion)

(defcustom competitive-companion-minimum-time-limit 5
  "Least time limit in seconds when `competitive-companion-time-limit' is a factor.
It is also the time limit when the judge's time limit is unknown."
  :type 'number
  :group 'competitive-companion)

(defcustom competitive-companion-slow-test-delay nil
  "Seconds before reporting that a test case is still running.
If nil, use the judge's time limit, or 2 seconds when it is unknown."
  :type '(choice (const :tag "Judge's time limit" nil)
                 (number :tag "Seconds"))
  :group 'competitive-companion)

(defcustom competitive-companion-output-limit 8
  "Megabytes a program may print on a single test case before being killed.
Both stdout and stderr count.  The killed test case gets an OLE (output
limit exceeded) verdict.

This keeps a program that prints in an infinite loop from using up all
memory before `competitive-companion-time-limit' is over.  If nil, there
is no limit."
  :type '(choice (const :tag "No limit" nil)
                 (number :tag "Megabytes"))
  :group 'competitive-companion)

;;;; Structs

(cl-defstruct competitive-companion-test-result
  index
  verdict ;; one of: 'ac 'wa 'tle 'mle 'ole 'rte
  time-ms
  memory-kb
  aborted ;; non-nil if the user quit while the program ran
  input
  stdout ;; contains stderr as well if `competitive-companion-separate-stderr' is nil
  stderr
  expected
  ;; file metadata for sections
  input-file
  output-file)

;;;; Limits

(defun competitive-companion--hard-limit (judge-limit)
  "Return the seconds a test case may run, or nil for no limit.
JUDGE-LIMIT is the judge's time limit in milliseconds, or nil if unknown.
See `competitive-companion-time-limit'."
  (pcase competitive-companion-time-limit
    ('nil nil)
    ((pred numberp) competitive-companion-time-limit)
    (`(factor . ,factor)
     (if judge-limit
         (max (* factor (/ judge-limit 1000.0))
              competitive-companion-minimum-time-limit)
       competitive-companion-minimum-time-limit))
    (value (user-error "Invalid `competitive-companion-time-limit': %S" value))))

(defun competitive-companion--slow-test-delay (judge-limit)
  "Return the seconds before reporting that a test case is still running.
JUDGE-LIMIT is the judge's time limit in milliseconds, or nil if unknown.
See `competitive-companion-slow-test-delay'."
  (cond
   (competitive-companion-slow-test-delay)
   (judge-limit (/ judge-limit 1000.0))
   (t 2)))

;;;; Running

(defun competitive-companion--run-test-cases (command task-directory &optional judge-limit)
  "Run COMMAND against all test cases in TASK-DIRECTORY, in order.

JUDGE-LIMIT is the judge's time limit in milliseconds, or nil if unknown.
It decides how long each test case may run, see
`competitive-companion-time-limit'.

If the user quits while a test case runs, that test case is aborted
and the remaining ones are skipped.

Return a list of `competitive-companion-test-result', in that order."
  (let* ((default-directory task-directory)
         (indexes (sort (mapcar (lambda (file)
                                  (string-to-number (substring (file-name-nondirectory file) 5)))
                                (directory-files task-directory t "^input[0-9]+\\.txt$"))
                        #'<))
         (total (length indexes))
         (hard-limit (competitive-companion--hard-limit judge-limit))
         (warn-after (competitive-companion--slow-test-delay judge-limit))
         (test-results (list)))
    (cl-loop for index in indexes
             for position from 1 do
             (message "Running test %d/%d..." position total)
             (let ((result (competitive-companion--run-program
                            command index
                            (expand-file-name (format "input%d.txt" index))
                            (expand-file-name (format "output%d.txt" index))
                            hard-limit warn-after)))
               (push result test-results)
               (when (competitive-companion-test-result-aborted result)
                 (cl-return))))
    (nreverse test-results)))

(cl-defun competitive-companion--execute (command input-file
                                                  &key index hard-limit warn-after merge-stderr)
  "Run COMMAND with the contents of INPUT-FILE on its stdin.

INDEX is the test case number, used to report a slow test case after
WARN-AFTER seconds.  The program is killed after HARD-LIMIT seconds;
if HARD-LIMIT is nil, it runs until it exits or the user quits.  If
MERGE-STDERR is non-nil, stderr is mixed into stdout, keeping the order
in which the program wrote them.  The program is also killed when it
prints more than `competitive-companion-output-limit'.

Return a plist with:
  :status   `exit', `signal', `timeout', `output-limit' or `aborted'
            (the user quit)
  :code     the exit status or signal number, if the program ended itself
  :stdout   the program's stdout (with stderr, if MERGE-STDERR)
  :stderr   the program's stderr, or nil if MERGE-STDERR
  :elapsed  wall-clock seconds the program ran"
  (let ((stdout-buffer (generate-new-buffer " *competitive-companion-stdout*"))
        (stderr-buffer (unless merge-stderr
                         (generate-new-buffer " *competitive-companion-stderr*")))
        (start (float-time))
        (stop (make-symbol "stop"))
        (max-output (and competitive-companion-output-limit
                         (* 1000000 competitive-companion-output-limit)))
        (output-length 0)
        (waiting nil)
        collect stderr-process process status elapsed timers)
    ;; Collect output in the process's buffer, up to the output limit.
    ;; Output may still arrive after the wait below is over; the limit
    ;; holds then too, but there is no catch to throw to.
    (setq collect
          (lambda (process string)
            (unless (and max-output (> output-length max-output))
              (setq output-length (+ output-length (length string)))
              (with-current-buffer (process-buffer process)
                (goto-char (point-max))
                (insert string)))
            (when (and waiting max-output (> output-length max-output))
              (throw stop 'output-limit))))
    (unwind-protect
        (progn
          (when stderr-buffer
            (setq stderr-process
                  (make-pipe-process :name "competitive-companion-stderr"
                                     :buffer stderr-buffer
                                     :coding 'utf-8-unix
                                     :noquery t
                                     :filter collect
                                     :sentinel #'ignore)))
          (setq process
                (make-process :name "competitive-companion-run"
                              :command (list command)
                              :buffer stdout-buffer
                              :stderr stderr-process
                              :coding 'utf-8-unix
                              :connection-type 'pipe
                              :noquery t
                              :filter collect
                              :sentinel #'ignore))
          ;; Writing the input blocks while the pipe is full, so the
          ;; deadline and the slow test report are timers: they also run
          ;; while Emacs waits to write.  The deadline and the output
          ;; limit leave the write with a throw, like C-g does, and the
          ;; program is killed afterwards: killing it during the write would make the
          ;; write fail with SIGPIPE, which ends Emacs in batch mode.
          (when hard-limit
            (push (run-at-time hard-limit nil (lambda () (throw stop 'timeout)))
                  timers))
          (when warn-after
            (push (run-at-time warn-after 1
                               (lambda ()
                                 (when (and (not status) (process-live-p process))
                                   (message "Test %d still running (%.1fs)... %s to abort"
                                            index (- (float-time) start)
                                            (substitute-command-keys "\\[keyboard-quit]")))))
                  timers))
          (condition-case nil
              (setq status
                    (catch stop
                      (setq waiting t)
                      ;; Programs that exit without reading all of their
                      ;; input close the pipe early; that is not an error.
                      (ignore-error error
                        (with-temp-buffer
                          (insert-file-contents input-file)
                          (process-send-region process (point-min) (point-max)))
                        (process-send-eof process))
                      (while (process-live-p process)
                        (accept-process-output process 0.05))
                      nil))
            (quit (setq status 'aborted)))
          ;; Nothing may throw once the catch above is gone.
          (setq waiting nil)
          (mapc #'cancel-timer timers)
          (setq elapsed (- (float-time) start))
          (when (and status (process-live-p process))
            (kill-process process))
          ;; Wait for the process to end and read whatever it wrote.
          (while (accept-process-output process 0.01))
          (while (process-live-p process)
            (accept-process-output process 0.01))
          (when stderr-process
            (while (accept-process-output stderr-process 0.01)))
          (list :status (or status (process-status process))
                :code (unless status (process-exit-status process))
                :stdout (with-current-buffer stdout-buffer (buffer-string))
                :stderr (when stderr-buffer
                          (with-current-buffer stderr-buffer (buffer-string)))
                :elapsed elapsed))
      (mapc #'cancel-timer timers)
      (when process (delete-process process))
      (when stderr-process (delete-process stderr-process))
      (kill-buffer stdout-buffer)
      (when stderr-buffer (kill-buffer stderr-buffer)))))

(defun competitive-companion--normalize-output (output)
  "Return OUTPUT without blank lines and surrounding whitespace on each line."
  (concat (string-join (split-string output "\n" t "[ \t\r]+") "\n") "\n"))

(defun competitive-companion--run-program (command index input-file output-file
                                                   &optional hard-limit warn-after)
  "Run COMMAND with INPUT-FILE as input and return a test-result record.

INDEX should be the number identifing the test case and the contents of
OUTPUT-FILE are used to decide the verdict.  HARD-LIMIT and WARN-AFTER
are passed to `competitive-companion--execute'."
  (let* ((expected-output (with-temp-buffer
                            (insert-file-contents output-file)
                            (buffer-string)))
         (input-text (with-temp-buffer
                       (insert-file-contents input-file)
                       (buffer-string)))
         ;; The verdict is always decided on stdout alone.
         (run (competitive-companion--execute command input-file
                                              :index index
                                              :hard-limit hard-limit
                                              :warn-after warn-after))
         (aborted (eq (plist-get run :status) 'aborted))
         (stdout (competitive-companion--normalize-output (plist-get run :stdout)))
         (stderr (plist-get run :stderr))
         (verdict (pcase (plist-get run :status)
                    ((or 'timeout 'aborted) 'tle)
                    ('output-limit 'ole)
                    ('exit (cond ((/= (plist-get run :code) 0) 'rte)
                                 ((string= stdout expected-output) 'ac)
                                 (t 'wa)))
                    (_ 'rte)))
         (judged-output
          (lambda ()
            (competitive-companion--normalize-output (concat (plist-get run :stdout) stderr))))
         (shown-output
          (cond
           ((or competitive-companion-separate-stderr (eq verdict 'ac)) stdout)
           ;; Running a killed program again would mean waiting for it twice.
           ((memq verdict '(tle ole)) (funcall judged-output))
           ;; Run again with stderr mixed into stdout, keeping their order.
           (t
            (let ((merged (competitive-companion--execute command input-file
                                                          :index index
                                                          :hard-limit hard-limit
                                                          :warn-after warn-after
                                                          :merge-stderr t)))
              (when (eq (plist-get merged :status) 'aborted)
                (setq aborted t))
              ;; A program may behave differently on the second run
              ;; (randomness, timing).  If that run ended differently, its
              ;; output would not match the verdict: show the judged run's.
              (if (and (eq (plist-get merged :status) (plist-get run :status))
                       (eql (plist-get merged :code) (plist-get run :code)))
                  (competitive-companion--normalize-output (plist-get merged :stdout))
                (funcall judged-output)))))))
    (make-competitive-companion-test-result
     :index index
     :verdict verdict
     :time-ms (round (* 1000 (plist-get run :elapsed)))
     :aborted aborted
     :input input-text
     :stdout shown-output
     :stderr stderr
     :expected expected-output
     :input-file input-file
     :output-file output-file)))

;;; _
;; Local Variables:
;; read-symbol-shorthands: (
;;   ("cc-"       . "competitive-companion-"))
;; End:
(provide 'competitive-companion-runner)
;;; competitive-companion-runner.el ends here
