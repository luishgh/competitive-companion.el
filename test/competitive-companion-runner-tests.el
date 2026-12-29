;;; competitive-companion-runner-tests.el --- Tests for competitive-companion-runner -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run with `make check' (or `make test') from the repository root.

;;; Code:

(require 'ert)
(require 'competitive-companion-runner)
(require 'competitive-companion-test-helpers)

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

(provide 'competitive-companion-runner-tests)

;; Local Variables:
;; read-symbol-shorthands: (("cc-" . "competitive-companion-"))
;; End:
;;; competitive-companion-runner-tests.el ends here
