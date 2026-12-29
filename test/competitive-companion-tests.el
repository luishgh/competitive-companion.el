;;; competitive-companion-tests.el --- ERT suite for competitive-companion -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run with `make check' (or `make test') from the repository root.

;;; Code:

(require 'ert)
(require 'project)
(require 'competitive-companion)
(require 'competitive-companion-test-helpers)

;;;; Characterization: verdicts and output of `competitive-companion-run-tests'
;;
;; These pin down the behaviour before the test runner is rewritten.

(ert-deftest cc-test-run-tests/accepted ()
  "A program printing the expected output passes."
  (let ((run (cc-test-run :tests '(("1 2\n" . "1 2\n")) :program 'cat)))
    (should (eq (plist-get run :result) t))
    (should (cc-test-message-matching "\\`All tests passed! (slowest: [0-9.]+s)\\'" run))
    (should-not (string-search "Test 1" (plist-get run :output)))))

(ert-deftest cc-test-run-tests/accepted-ignores-surrounding-whitespace ()
  "Trailing spaces and blank lines in the program's output are ignored."
  (let ((run (cc-test-run :tests '(("x" . "1 2\n"))
                          :program "printf '1 2  \\n\\n'")))
    (should (eq (plist-get run :result) t))))

(ert-deftest cc-test-run-tests/wrong-answer ()
  "A wrong output fails and shows up in the output buffer."
  (let* ((run (cc-test-run :tests '(("1\n" . "2\n")) :program 'cat))
         (output (plist-get run :output)))
    (should (null (plist-get run :result)))
    (should (member "Some tests failed." (plist-get run :messages)))
    (should (string-search "Failed Test Results: (A. Test)" output))
    (should (string-match-p "Test 1 +WA" output))
    (should (string-search "Expected Output\n2\n" output))
    (should (string-search "Actual Output\n1\n" output))))

(ert-deftest cc-test-run-tests/only-failed-tests-are-shown ()
  "Accepted tests are left out of the output buffer."
  (let* ((run (cc-test-run :tests '(("1\n" . "1\n") ("2\n" . "3\n")) :program 'cat))
         (output (plist-get run :output)))
    (should-not (string-search "Test 1" output))
    (should (string-match-p "Test 2 +WA" output))))

(ert-deftest cc-test-run-tests/killed-by-signal-is-rte ()
  (let ((run (cc-test-run :tests '(("1\n" . "1\n")) :program 'segv)))
    (should (null (plist-get run :result)))
    (should (string-match-p "Test 1 +RTE" (plist-get run :output)))))

(ert-deftest cc-test-run-tests/nonzero-exit-is-rte ()
  (let ((run (cc-test-run :tests '(("1\n" . "1\n")) :program 'exit3)))
    (should (null (plist-get run :result)))
    (should (string-match-p "Test 1 +RTE" (plist-get run :output)))))

(ert-deftest cc-test-run-tests/stderr-merged-by-default ()
  "Without `competitive-companion-separate-stderr', stderr joins stdout."
  (let ((output (plist-get (cc-test-run :tests '(("" . "nope\n")) :program 'stderr)
                           :output)))
    (should (string-search "Actual Output\nout\nerr\n" output))
    (should-not (string-search "[stderr]" output))))

(ert-deftest cc-test-run-tests/stderr-separated ()
  "With `competitive-companion-separate-stderr', stderr has its own section."
  (let ((output (plist-get (cc-test-run :tests '(("" . "nope\n"))
                                        :program 'stderr
                                        :separate-stderr t)
                           :output)))
    (should (string-search "Actual Output\nout\n" output))
    (should (string-search "Actual Output [stderr]\nerr\n" output))))

(ert-deftest cc-test-run-tests/stderr-does-not-affect-verdict ()
  "Only stdout is judged, but the user is warned that stderr was used."
  (dolist (separate '(nil t))
    (let ((run (cc-test-run :tests '(("" . "out\n"))
                            :program 'stderr
                            :separate-stderr separate)))
      (should (eq (plist-get run :result) t))
      (should (cc-test-message-matching
               "\\`All tests passed! (slowest: [0-9.]+s) \\[stderr IS BEING USED\\]\\'"
               run)))))

(ert-deftest cc-test-run-tests/empty-test-case-is-shown ()
  "An empty test case, as `+' creates it, always shows up."
  (let ((run (cc-test-run :tests '(("" . "")) :program 'cat)))
    (should (null (plist-get run :result)))
    (should (string-match-p "Test 1 +WA" (plist-get run :output)))))

(ert-deftest cc-test-run-tests/input-is-fed-on-stdin ()
  "The whole input file reaches the program's stdin."
  (let* ((input (mapconcat #'number-to-string (number-sequence 1 5000) "\n"))
         (run (cc-test-run :tests `((,input . ,(concat input "\n"))) :program 'cat)))
    (should (eq (plist-get run :result) t))))

;;;; Time limits

(ert-deftest cc-test-hard-limit/disabled ()
  (let ((competitive-companion-time-limit nil))
    (should (null (competitive-companion--hard-limit 2000)))
    (should (null (competitive-companion--hard-limit nil)))))

(ert-deftest cc-test-hard-limit/fixed-seconds ()
  "A fixed limit ignores both the judge's limit and the minimum."
  (let ((competitive-companion-time-limit 7)
        (competitive-companion-minimum-time-limit 10))
    (should (= (competitive-companion--hard-limit 2000) 7))
    (should (= (competitive-companion--hard-limit nil) 7))))

(ert-deftest cc-test-hard-limit/factor-of-judge-limit ()
  (let ((competitive-companion-time-limit '(factor . 3))
        (competitive-companion-minimum-time-limit 5))
    (should (= (competitive-companion--hard-limit 2000) 6))
    (should (= (competitive-companion--hard-limit 2500) 7.5))))

(ert-deftest cc-test-hard-limit/factor-respects-minimum ()
  (let ((competitive-companion-time-limit '(factor . 3))
        (competitive-companion-minimum-time-limit 5))
    (should (= (competitive-companion--hard-limit 1000) 5))))

(ert-deftest cc-test-hard-limit/factor-without-judge-limit ()
  "When the judge's limit is unknown, the minimum is used."
  (let ((competitive-companion-time-limit '(factor . 3))
        (competitive-companion-minimum-time-limit 5))
    (should (= (competitive-companion--hard-limit nil) 5))))

(ert-deftest cc-test-slow-test-delay/defaults-to-judge-limit ()
  (let ((competitive-companion-slow-test-delay nil))
    (should (= (competitive-companion--slow-test-delay 1500) 1.5))
    (should (= (competitive-companion--slow-test-delay nil) 2))))

(ert-deftest cc-test-slow-test-delay/explicit ()
  (let ((competitive-companion-slow-test-delay 0.5))
    (should (= (competitive-companion--slow-test-delay 1500) 0.5))
    (should (= (competitive-companion--slow-test-delay nil) 0.5))))

(ert-deftest cc-test-process-data/stores-time-limit ()
  "Fetching a task keeps the judge's time limit in the task buffer."
  (let* ((dir (file-name-as-directory (make-temp-file "cc-test-" t)))
         (competitive-companion--contest-directory dir)
         (competitive-companion--prompt-task-filename nil)
         (competitive-companion-task-major-mode 'fundamental-mode)
         (competitive-companion-file-generation-hook nil)
         (competitive-companion-last-problem-data nil)
         buffer)
    (unwind-protect
        (progn
          (competitive-companion--process-data
           `((name . "A. Sum") (group . "Codeforces - Round 1")
             (timeLimit . 2000) (memoryLimit . 256)
             (tests . [((input . "1 2\n") (output . "3\n"))])))
          (setq buffer (get-file-buffer (expand-file-name "a.txt" dir)))
          (should buffer)
          (should (equal (buffer-local-value 'competitive-companion--current-time-limit buffer)
                         2000)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest cc-test-run-tests/output-buffer-keeps-time-limit ()
  "The time limit reaches the output buffer and survives a revert."
  (let ((run (cc-test-run
              :tests '(("1\n" . "2\n")) :program 'cat :time-limit 2000
              :after (lambda ()
                       (let ((before competitive-companion--current-time-limit))
                         (revert-buffer)
                         (list before competitive-companion--current-time-limit))))))
    (should (equal (plist-get run :after) '(2000 2000)))))

;;;; Options local to the task buffer, as directory local variables are

(ert-deftest cc-test-run-tests/revert-keeps-local-limits ()
  "Reverting the output buffer uses the task buffer's local limits."
  (let* ((competitive-companion-time-limit 5)
         (run (cc-test-run :tests '(("1\n" . "1\n")) :program 'hang
                           :local-options '((competitive-companion-time-limit . 0.3))
                           :after (lambda ()
                                    ;; Twice: the options must survive each revert.
                                    (revert-buffer)
                                    (revert-buffer)
                                    (buffer-string)))))
    (should (string-match-p "(killed after 0\\.[3-9]s)" (plist-get run :output)))
    (should (string-match-p "(killed after 0\\.[3-9]s)" (plist-get run :after)))))

(ert-deftest cc-test-run-tests/local-display-options ()
  "The output buffer is displayed with the task buffer's local options."
  (let ((run (cc-test-run :tests '(("" . "nope\n")) :program 'stderr
                          :local-options '((competitive-companion-separate-stderr . t))
                          :after (lambda () (revert-buffer) (buffer-string)))))
    (should (string-search "Actual Output [stderr]\nerr\n" (plist-get run :output)))
    (should (string-search "Actual Output [stderr]\nerr\n" (plist-get run :after)))))

(ert-deftest cc-test-run-tests/global-options-are-not-copied ()
  "A global option changed after a run is used when reverting."
  (let ((run (cc-test-run :tests '(("" . "nope\n")) :program 'stderr
                          :after (lambda ()
                                   (let ((competitive-companion-separate-stderr t))
                                     (revert-buffer)
                                     (buffer-string))))))
    (should-not (string-search "[stderr]" (plist-get run :output)))
    (should (string-search "Actual Output [stderr]" (plist-get run :after)))))

;;;; Running a single program: `competitive-companion--execute'

(ert-deftest cc-test-execute/normal-exit ()
  (let ((run (cc-test-execute 'cat "1 2\n")))
    (should (eq (plist-get run :status) 'exit))
    (should (eql (plist-get run :code) 0))
    (should (equal (plist-get run :stdout) "1 2\n"))
    (should (equal (plist-get run :stderr) ""))
    (should (< 0 (plist-get run :elapsed) 1))))

(ert-deftest cc-test-execute/exit-code ()
  (let ((run (cc-test-execute 'exit3 "")))
    (should (eq (plist-get run :status) 'exit))
    (should (eql (plist-get run :code) 3))))

(ert-deftest cc-test-execute/killed-by-signal ()
  (should (eq (plist-get (cc-test-execute 'segv "") :status) 'signal)))

(ert-deftest cc-test-execute/timeout ()
  (let ((run (cc-test-execute 'hang "" :hard-limit 0.3)))
    (should (eq (plist-get run :status) 'timeout))
    (should (<= 0.3 (plist-get run :elapsed) 1.0))
    (should-not (cc-test-leftovers))))

(ert-deftest cc-test-execute/timeout-while-writing-input ()
  "The hard limit holds while the input is still being written.
A program that never reads fills the pipe, so writing a large input
blocks; the program must still be killed on time.  The quit is only a
safety net that makes a regression fail instead of hang."
  (let ((run (cc-test-execute 'hang (make-string 2000000 ?x)
                              :hard-limit 0.3 :quit-after 3)))
    (should (eq (plist-get run :status) 'timeout))
    (should (<= 0.3 (plist-get run :elapsed) 1.5))
    (should-not (cc-test-leftovers))))

(ert-deftest cc-test-execute/slow-report-while-writing-input ()
  "Slow test cases are reported while the input is still being written."
  (let ((run (cc-test-execute 'hang (make-string 2000000 ?x)
                              :hard-limit 0.5 :warn-after 0.1 :quit-after 3)))
    (should (seq-some (lambda (msg) (string-prefix-p "Test 1 still running" msg))
                      (plist-get run :messages)))))

(ert-deftest cc-test-execute/no-limit-until-quit ()
  "Without a hard limit, \\[keyboard-quit] stops the program."
  (let ((run (cc-test-execute 'hang "" :quit-after 0.3)))
    (should (eq (plist-get run :status) 'aborted))
    (should (<= 0.3 (plist-get run :elapsed) 1.0))
    (should-not (cc-test-leftovers))))

(ert-deftest cc-test-execute/separate-stderr ()
  (let ((run (cc-test-execute 'stderr "")))
    (should (equal (plist-get run :stdout) "out\n"))
    (should (equal (plist-get run :stderr) "err\n"))))

(ert-deftest cc-test-execute/merged-stderr-keeps-order ()
  (let ((run (cc-test-execute 'stderr "" :merge-stderr t)))
    (should (equal (plist-get run :stdout) "out\nerr\n"))))

(ert-deftest cc-test-execute/large-output-is-complete ()
  (should (= (length (plist-get (cc-test-execute 'bigout "") :stdout)) 2000000)))

(ert-deftest cc-test-execute/program-not-reading-stdin ()
  (let ((run (cc-test-execute 'noread "1 2 3\n")))
    (should (eq (plist-get run :status) 'exit))
    (should (equal (plist-get run :stdout) "x\n"))))

(ert-deftest cc-test-execute/reports-slow-test ()
  (let ((run (cc-test-execute 'slow "" :warn-after 0.1)))
    (should (eq (plist-get run :status) 'exit))
    (should (seq-some (lambda (msg) (string-prefix-p "Test 1 still running" msg))
                      (plist-get run :messages)))))

(ert-deftest cc-test-execute/quiet-when-fast ()
  (let ((run (cc-test-execute 'cat "" :warn-after 0.5)))
    (should-not (seq-some (lambda (msg) (string-search "still running" msg))
                          (plist-get run :messages)))))

(ert-deftest cc-test-execute/cleans-up ()
  (dolist (program '(cat stderr exit3 segv))
    (cc-test-execute program "1\n")
    (should-not (cc-test-leftovers))))

;;;; Output limit

(ert-deftest cc-test-execute/output-limit ()
  "A program printing forever is killed once it printed too much."
  (dolist (program '(flood flood-stderr))
    (dolist (merge '(nil t))
      (let* ((competitive-companion-output-limit 0.5)
             (run (cc-test-execute program "" :hard-limit 5 :merge-stderr merge)))
        (should (eq (plist-get run :status) 'output-limit))
        (should (< (plist-get run :elapsed) 4))
        ;; The last read may go past the limit, but not by much.
        (should (<= 500000
                    (+ (length (plist-get run :stdout)) (length (plist-get run :stderr)))
                    2000000))
        (should-not (cc-test-leftovers))))))

(ert-deftest cc-test-execute/output-limit-while-writing-input ()
  "The output limit holds while the input is still being written.
The quit is only a safety net, as in the hard limit's test."
  (let* ((competitive-companion-output-limit 0.5)
         (run (cc-test-execute 'flood (make-string 2000000 ?x) :quit-after 5)))
    (should (eq (plist-get run :status) 'output-limit))
    (should-not (cc-test-leftovers))))

(ert-deftest cc-test-execute/no-output-limit ()
  (let ((competitive-companion-output-limit nil))
    (should (= (length (plist-get (cc-test-execute 'bigout "") :stdout)) 2000000))))

(ert-deftest cc-test-run-tests/output-limit-is-ole ()
  "Too much output gets an OLE verdict; only its beginning is shown."
  (let* ((competitive-companion-output-limit 0.5)
         (run (cc-test-run :tests '(("1\n" . "1\n")) :program 'flood))
         (output (plist-get run :output)))
    (should (null (plist-get run :result)))
    (should (string-match-p "^Test 1 +OLE +(killed after [0-9.]+s)$" output))
    (should (string-search "Actual Output\n12345\n12345\n" output))
    (should (string-match-p "^\\[truncated: showing the first [0-9]+ of [0-9]+ characters\\]$" output))
    (should (< (length output) 200000))))

(ert-deftest cc-test-run-tests/large-wrong-output-is-truncated ()
  "A long output within the limit is judged whole, but not shown whole."
  (let ((output (plist-get (cc-test-run :tests '(("" . "nope\n")) :program 'bigout) :output)))
    (should (string-match-p "^Test 1 +WA" output))
    (should (string-search "[truncated: " output))
    (should (< (length output) 200000))))

;;;; Verdicts from `competitive-companion--execute' results

(ert-deftest cc-test-run-tests/timeout-is-tle ()
  (let* ((competitive-companion-time-limit 0.3)
         (run (cc-test-run :tests '(("1\n" . "1\n")) :program 'hang)))
    (should (null (plist-get run :result)))
    (should (string-match-p "Test 1 +TLE" (plist-get run :output)))))

(ert-deftest cc-test-run-tests/judge-limit-sets-hard-limit ()
  "With a factor, the judge's limit decides when the program is killed."
  (let* ((competitive-companion-time-limit '(factor . 1))
         (competitive-companion-minimum-time-limit 0)
         (start (float-time))
         (run (cc-test-run :tests '(("1\n" . "1\n")) :program 'hang :time-limit 300)))
    (should (string-match-p "Test 1 +TLE" (plist-get run :output)))
    (should (< (- (float-time) start) 1.5))))

(ert-deftest cc-test-run-program/records-time ()
  (cc-test-with-temp-dir dir
    (let ((command (cc-test-make-program dir 'cat))
          (input-file (expand-file-name "input1.txt" dir))
          (output-file (expand-file-name "output1.txt" dir)))
      (write-region "1\n" nil input-file)
      (write-region "1\n" nil output-file)
      (let ((result (competitive-companion--run-program command 1 input-file output-file)))
        (should (eq (competitive-companion-test-result-verdict result) 'ac))
        (should (natnump (competitive-companion-test-result-time-ms result)))))))

(ert-deftest cc-test-run-tests/runs-passing-test-once ()
  "Accepted tests run once, also when stderr is merged into the output."
  (cc-test-with-temp-dir dir
    (let ((counter (expand-file-name "count" dir)))
      (cc-test-run :tests '(("1\n" . "1\n"))
                   :program (cc-test-counting-program counter "exec cat"))
      (should (= (cc-test-count-lines counter) 1)))))

(ert-deftest cc-test-run-tests/rerun-differs-shows-judged-run ()
  "When the run merging stderr ends differently, the judged run is shown.
The program prints a wrong answer on its first run and hangs on the
next one, so the merged run times out."
  (cc-test-with-temp-dir dir
    (let* ((flag (shell-quote-argument (expand-file-name "flag" dir)))
           (competitive-companion-time-limit 0.3)
           (run (cc-test-run
                 :tests '(("1\n" . "nope\n"))
                 :program (format "[ -e %s ] && exec sleep 100\ntouch %s\necho first\necho err >&2"
                                  flag flag)))
           (output (plist-get run :output)))
      (should (string-match-p "^Test 1 +WA" output))
      (should (string-search "Actual Output\nfirst\nerr\n" output)))))

(ert-deftest cc-test-run-tests/runs-timed-out-test-once ()
  "A hanging program is not waited for twice."
  (cc-test-with-temp-dir dir
    (let ((counter (expand-file-name "count" dir))
          (competitive-companion-time-limit 0.3))
      (cc-test-run :tests '(("1\n" . "1\n"))
                   :program (cc-test-counting-program counter "exec sleep 100"))
      (should (= (cc-test-count-lines counter) 1)))))


;;;; Running all test cases

(defconst cc-test-three-tests '(("1\n" . "1\n") ("2\n" . "2\n") ("3\n" . "3\n")))

(ert-deftest cc-test-run-tests/hanging-test-does-not-stop-others ()
  (cc-test-with-temp-dir dir
    (let* ((log (expand-file-name "log" dir))
           (competitive-companion-time-limit 0.3)
           (run (cc-test-run :tests cc-test-three-tests
                             :program (cc-test-dispatching-program log "2")))
           (output (plist-get run :output)))
      (should (null (plist-get run :result)))
      (should (string-match-p "^Test 2 +TLE" output))
      (should-not (string-search "Test 1" output))
      (should-not (string-search "Test 3" output))
      (should (equal (cc-test-file-string log) "1\n2\n3\n")))))

(ert-deftest cc-test-run-tests/quit-stops-the-run ()
  "\\[keyboard-quit] aborts the running test and skips the rest."
  (cc-test-with-temp-dir dir
    (let* ((log (expand-file-name "log" dir))
           (competitive-companion-time-limit nil)
           (run (cc-test-run :tests cc-test-three-tests
                             :program (cc-test-dispatching-program log "2")
                             :quit-after 0.3))
           (output (plist-get run :output)))
      (should (null (plist-get run :result)))
      (should (string-search "aborted at test 2" output))
      (should (string-match-p "^Test 2 +TLE +(aborted after 0\\.[3-9]s)$" output))
      (should (cc-test-message-matching "\\`Aborted at test 2" run))
      (should (equal (cc-test-file-string log) "1\n2\n")))))

(ert-deftest cc-test-run-tests/reports-progress ()
  (let ((run (cc-test-run :tests cc-test-three-tests :program 'cat)))
    (should (cc-test-message-matching "\\`Running test 2/3" run))))

(ert-deftest cc-test-run-tests/numeric-order ()
  (cc-test-with-temp-dir dir
    (let* ((log (expand-file-name "log" dir))
           (tests (mapcar (lambda (i) (let ((s (format "%d\n" i))) (cons s s)))
                          (number-sequence 1 11))))
      (cc-test-run :tests tests :program (cc-test-dispatching-program log "none"))
      (should (equal (cc-test-file-string log)
                     (mapconcat (lambda (i) (format "%d\n" i)) (number-sequence 1 11) ""))))))

(ert-deftest cc-test-run-test-cases/results-in-order ()
  "Results come in the order of the test cases, not in alphabetical order."
  (cc-test-with-temp-dir dir
    (dolist (index '(10 2 1))
      (write-region "x\n" nil (expand-file-name (format "input%d.txt" index) dir))
      (write-region "x\n" nil (expand-file-name (format "output%d.txt" index) dir)))
    (should (equal (mapcar #'competitive-companion-test-result-index
                           (competitive-companion--run-test-cases
                            (cc-test-make-program dir 'cat) dir))
                   '(1 2 10)))))

(ert-deftest cc-test-time-limit/documentation-shows-quit-key ()
  (should (string-search "C-g" (substitute-command-keys
                                (documentation-property 'competitive-companion-time-limit
                                                        'variable-documentation t)))))

;;;; The task server

(ert-deftest cc-test-server/request-in-one-piece ()
  (cc-test-with-server (port dir)
    (let ((response (cc-test-send-request
                     port (list (cc-test-http-request (cc-test-problem "A. Sum"))))))
      (should (string-prefix-p "HTTP/1.1 200 " response))
      (should (cc-test-task-buffer dir "a.txt")))))

(ert-deftest cc-test-server/headers-and-body-apart ()
  "Browsers may write the headers and the body separately."
  (cc-test-with-server (port dir)
    (let* ((request (cc-test-http-request (cc-test-problem "A. Sum")))
           (body-start (+ 4 (string-search "\r\n\r\n" request))))
      (cc-test-capturing-messages messages
        (should (string-prefix-p
                 "HTTP/1.1 200 "
                 (cc-test-send-request port (cc-test-split-at request body-start))))
        (should (cc-test-task-buffer dir "a.txt"))
        (should-not (seq-some (lambda (msg) (string-search "Invalid data" msg))
                              messages))))))

(ert-deftest cc-test-server/body-in-pieces ()
  "A body read in several pieces, one split inside a character, is decoded."
  (cc-test-with-server (port dir)
    (let* ((request (cc-test-http-request (cc-test-problem "A - 積分")))
           (char-start (string-search (encode-coding-string "積" 'utf-8) request))
           (buffer nil))
      (should char-start)
      (cc-test-send-request port (cc-test-split-at request 30 (1+ char-start) (+ 2 char-start)))
      (setq buffer (cc-test-task-buffer dir "a.txt"))
      (should buffer)
      (should (equal (buffer-local-value 'competitive-companion--current-task-name buffer)
                     "A - 積分")))))

(ert-deftest cc-test-server/large-body ()
  "Samples larger than a socket read still arrive whole."
  (cc-test-with-server (port dir)
    (let* ((input (make-string 300000 ?7))
           (problem (cc-test-problem "A. Big" `(tests . [((input . ,input) (output . "7\n"))])))
           (request (cc-test-http-request problem)))
      (cc-test-send-request port (cc-test-split-at request 100 100000 200000))
      (should (cc-test-task-buffer dir "a.txt"))
      (should (equal (cc-test-file-string (expand-file-name ".a/input1.txt" dir)) input)))))

(ert-deftest cc-test-server/invalid-json-is-answered ()
  "Invalid data gets an error response and the connection is closed."
  (cc-test-with-server (port _dir)
    (cc-test-capturing-messages messages
      (let ((response (cc-test-send-request port (list (cc-test-http-request "{nope")))))
        (should (string-prefix-p "HTTP/1.1 400 " response))
        (should (seq-some (lambda (msg) (string-search "Invalid data" msg)) messages))))))

;;;; Turning the mode on and off

(ert-deftest cc-test-mode/on-and-off ()
  "The mode starts the task server; turning it off stops the server and
kills the package's buffers.  It can be turned on again afterwards."
  (cc-test-with-mode (port dir)
    (let ((leftover (get-buffer-create "*competitive-companion-leftover*")))
      (should (string-prefix-p
               "HTTP/1.1 200 "
               (cc-test-send-request port (list (cc-test-http-request (cc-test-problem "A. Sum"))))))
      (should (cc-test-task-buffer dir "a.txt"))
      (competitive-companion-mode -1)
      (should-not (get-process "competitive-companion-server"))
      (should-not (buffer-live-p leftover))
      (competitive-companion-mode 1)
      (should (process-live-p (get-process "competitive-companion-server"))))))

(ert-deftest cc-test-mode/survives-project-kill-buffers ()
  "Killing the contest folder's buffers leaves the task server running,
and the mode can still be turned off.  See issue #21."
  (cc-test-with-mode (port dir)
    (let ((project-find-functions
           (list (lambda (directory)
                   (and (file-in-directory-p directory dir) (cons 'transient dir)))))
          ;; Keep the user's list of known projects out of this.
          (project-list-file (expand-file-name "projects.eld" dir))
          (project--list 'unset))
      ;; Answer yes if killing a buffer asks about its process.
      (cl-letf (((symbol-function 'yes-or-no-p) #'always)
                ((symbol-function 'y-or-n-p) #'always))
        (project-kill-buffers t)))
    (should (process-live-p (get-process "competitive-companion-server")))
    (should (string-prefix-p
             "HTTP/1.1 200 "
             (cc-test-send-request port (list (cc-test-http-request (cc-test-problem "A. Sum"))))))
    (competitive-companion-mode -1)
    (should-not competitive-companion-mode)
    (should-not (get-process "competitive-companion-server"))))

;;;; Receiving several tasks
;;
;; Parsing a contest sends one request per problem, all at once, and
;; requests can arrive whenever Emacs waits: in a minibuffer, or while
;; test cases run.

(defun cc-test-insert-problem-name ()
  "File generation hook inserting the problem's name."
  (insert (alist-get 'name competitive-companion-last-problem-data)))

(ert-deftest cc-test-tasks/prompts-do-not-nest ()
  "A task arriving while the filename of another is prompted for waits.
Each task file gets its own problem's data."
  (cc-test-with-server (port dir)
    (let ((competitive-companion--prompt-task-filename t)
          (competitive-companion-file-generation-hook '(cc-test-insert-problem-name))
          (depth 0) (max-depth 0) (calls 0))
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (_prompt _dir default &rest _)
                   (cl-incf calls)
                   (cl-incf depth)
                   (setq max-depth (max depth max-depth))
                   (when (= calls 1)
                     ;; The second problem arrives during the first prompt.
                     (cc-test-send-request
                      port (list (cc-test-http-request (cc-test-problem "B. Second")))))
                   (cl-decf depth)
                   default)))
        (cc-test-send-request port (list (cc-test-http-request (cc-test-problem "A. First"))))
        (should (cc-test-task-buffer dir "a.txt"))
        (should (cc-test-task-buffer dir "b.txt"))
        (should (= max-depth 1))
        (should (equal (cc-test-file-string (expand-file-name "a.txt" dir)) "A. First"))
        (should (equal (cc-test-file-string (expand-file-name "b.txt" dir)) "B. Second"))))))

(ert-deftest cc-test-tasks/wait-for-the-minibuffer ()
  "When the filename is prompted for, tasks wait until the minibuffer is free."
  (cc-test-with-server (port dir)
    (let ((competitive-companion--prompt-task-filename t)
          (busy t))
      (cl-letf (((symbol-function 'minibuffer-depth) (lambda () (if busy 1 0)))
                ((symbol-function 'read-file-name)
                 (lambda (_prompt _dir default &rest _) default)))
        (cc-test-send-request port (list (cc-test-http-request (cc-test-problem "A. First"))))
        (should-not (cc-test-task-buffer dir "a.txt" 0.3))
        (setq busy nil)
        (should (cc-test-task-buffer dir "a.txt" 2))))))

(ert-deftest cc-test-tasks/quit-skips-one-task ()
  "Quitting the filename prompt skips that task only."
  (cc-test-with-server (port dir)
    (let ((competitive-companion--prompt-task-filename t))
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (_prompt _dir default &rest _)
                   (if (string-suffix-p "a.txt" default)
                       (signal 'quit nil)
                     default))))
        (let ((clients (list (cc-test-start-request
                              port (cc-test-http-request (cc-test-problem "A. First")))
                             (cc-test-start-request
                              port (cc-test-http-request (cc-test-problem "B. Second"))))))
          (unwind-protect
              (progn
                (should (cc-test-task-buffer dir "b.txt"))
                (should-not (file-exists-p (expand-file-name "a.txt" dir))))
            (mapc #'delete-process clients)))))))

(ert-deftest cc-test-tasks/wait-for-the-test-run ()
  "A task arriving while test cases run does not touch them.
Here the running task is fetched again with other test cases."
  (cc-test-with-server (port dir)
    (let* ((refetch (cc-test-http-request
                     (cc-test-problem "A. Test" '(tests . [((input . "3\n") (output . "4\n"))
                                                           ((input . "3\n") (output . "4\n"))]))))
           (client nil)
           (timer (run-at-time 0.1 nil (lambda () (setq client (cc-test-start-request port refetch))))))
      (unwind-protect
          (let ((run (cc-test-run :contest-dir dir
                                  :tests '(("1\n" . "1\n") ("2\n" . "2\n"))
                                  :program 'slow)))
            (should client)
            (should (eq (plist-get run :result) t))
            ;; The task is fetched once the run is over.
            (should (cc-test-wait-for
                     (lambda () (equal (cc-test-file-string (expand-file-name ".a/input2.txt" dir))
                                       "3\n")))))
        (cancel-timer timer)
        (when client (delete-process client))))))

(ert-deftest cc-test-tasks/refetch-keeps-task-buffer-state ()
  "Fetching a task again keeps what its buffer knows, like its output buffer."
  (cc-test-with-server (port dir)
    (let ((output (generate-new-buffer " *cc-test-output*")))
      (unwind-protect
          (let (buffer)
            (cc-test-send-request port (list (cc-test-http-request (cc-test-problem "A. Sum"))))
            (setq buffer (cc-test-task-buffer dir "a.txt"))
            (should buffer)
            (with-current-buffer buffer
              (setq-local competitive-companion--output-buffer output))
            (cc-test-send-request
             port (list (cc-test-http-request
                         (cc-test-problem "A. Sum" '(tests . [((input . "5\n") (output . "5\n"))])))))
            (should (cc-test-wait-for
                     (lambda () (equal (cc-test-file-string (expand-file-name ".a/input1.txt" dir))
                                       "5\n"))))
            (should (eq (buffer-local-value 'competitive-companion--output-buffer buffer) output)))
        (kill-buffer output)))))

;;;; Display

(ert-deftest cc-test-display/failed-heading-shows-time ()
  (let ((run (cc-test-run :tests '(("1\n" . "2\n")) :program 'cat)))
    (should (string-match-p "^Test 1 +WA +([0-9]+\\.[0-9][0-9]s)$" (plist-get run :output)))))

(ert-deftest cc-test-display/tle-heading-shows-when-killed ()
  (let* ((competitive-companion-time-limit 0.3)
         (run (cc-test-run :tests '(("1\n" . "1\n")) :program 'hang)))
    (should (string-match-p "^Test 1 +TLE +(killed after 0\\.[3-9]s)$" (plist-get run :output)))))

(ert-deftest cc-test-display/success-reports-slowest-test ()
  (let ((run (cc-test-run :tests '(("1\n" . "1\n") ("2\n" . "2\n"))
                          :program "sleep 0.2; exec cat")))
    (should (cc-test-message-matching "slowest: 0\\.[2-9][0-9]s" run))))

(provide 'competitive-companion-tests)

;; Local Variables:
;; read-symbol-shorthands: (("cc-" . "competitive-companion-"))
;; End:
;;; competitive-companion-tests.el ends here
