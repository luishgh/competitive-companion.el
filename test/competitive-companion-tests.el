;;; competitive-companion-tests.el --- Tests for competitive-companion-mode -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run with `make check' (or `make test') from the repository root.

;;; Code:

(require 'ert)
(require 'project)
(require 'competitive-companion)
(require 'competitive-companion-test-helpers)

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

(provide 'competitive-companion-tests)

;; Local Variables:
;; read-symbol-shorthands: (("cc-" . "competitive-companion-"))
;; End:
;;; competitive-companion-tests.el ends here
