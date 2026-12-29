;;; competitive-companion-output-tests.el --- Tests for competitive-companion-output -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; These run `competitive-companion-run-tests' and look at its output buffer
;; and messages, so they cover the verdicts from end to end.
;;
;; Run with `make check' (or `make test') from the repository root.

;;; Code:

(require 'ert)
(require 'competitive-companion-output)
(require 'competitive-companion-test-helpers)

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

(ert-deftest cc-test-run-tests/output-buffer-keeps-time-limit ()
  "The time limit reaches the output buffer and survives a revert."
  (let ((run (cc-test-run
              :tests '(("1\n" . "2\n")) :program 'cat :time-limit 2000
              :after (lambda ()
                       (let ((before competitive-companion--current-time-limit))
                         (revert-buffer)
                         (list before competitive-companion--current-time-limit))))))
    (should (equal (plist-get run :after) '(2000 2000)))))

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

(provide 'competitive-companion-output-tests)

;; Local Variables:
;; read-symbol-shorthands: (("cc-" . "competitive-companion-"))
;; End:
;;; competitive-companion-output-tests.el ends here
