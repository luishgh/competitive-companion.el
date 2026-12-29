;;; competitive-companion-server.el --- Task server of Competitive Companion -*- lexical-binding: t; -*-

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

;; The HTTP server the browser extension sends problems to.  Received
;; problems are handed to `competitive-companion--queue-task'.

;;; Code:

(require 'server)
(require 'competitive-companion-task)

;;;; Customization

(defcustom competitive-companion-server-port 10050
  "Port on which the Competitive Companion server listens."
  :type 'integer
  :group 'competitive-companion)

;;;; Server

(defun competitive-companion--start-server ()
  "Start a Competitive Companion server to receive problem data.

If a server is already running, fails silently."
  (unless (get-process "competitive-companion-server")
    (make-network-process
     :name "competitive-companion-server"
     ;; No buffer: the filter reads all input, and a buffer could be
     ;; killed under the server, by `project-kill-buffers' for instance.
     :buffer nil
     :host "127.0.0.1"
     :service competitive-companion-server-port
     :family 'ipv4
     :server t
     ;; Requests are read as bytes: Content-Length counts bytes, and a
     ;; read may end inside a multibyte character.
     :coding 'binary
     :filter 'competitive-companion--handle-request)))

(defun competitive-companion--handle-request (connection chunk)
  "Handle CHUNK of an HTTP request from the Competitive Companion CONNECTION.
A request may arrive in several chunks (the browser can write the
headers and the body separately, and large bodies take several reads),
so chunks are collected on CONNECTION until the whole body, as told by
its Content-Length header, is there."
  (let* ((request (concat (process-get connection 'competitive-companion-request) chunk))
         (header-end (string-search "\r\n\r\n" request))
         (headers (and header-end (substring request 0 header-end)))
         (body-start (and header-end (+ header-end 4)))
         (body-length (and headers
                           (let ((case-fold-search t))
                             (and (string-match "^content-length:[ \t]*\\([0-9]+\\)" headers)
                                  (string-to-number (match-string 1 headers)))))))
    (process-put connection 'competitive-companion-request request)
    (cond
     ;; Wait for the rest of the headers.
     ((null header-end))
     ((null body-length)
      (competitive-companion--respond connection "411 Length Required"))
     ;; Wait for the rest of the body.
     ((< (- (length request) body-start) body-length))
     (t
      (let* ((body (decode-coding-string
                    (substring request body-start (+ body-start body-length))
                    'utf-8))
             (data (condition-case nil
                       (json-parse-string body :object-type 'alist)
                     (error nil))))
        (if (not (and data (listp data)))
            (progn
              (message "Invalid data received from Competitive Companion: '%s'" body)
              (competitive-companion--respond connection "400 Bad Request"))
          ;; Queue the problem before answering: the browser gives up
          ;; waiting after a while, and then the answer fails.
          (competitive-companion--queue-task data)
          (competitive-companion--respond connection "200 OK")))))))

(defun competitive-companion--respond (connection status)
  "Answer the request on CONNECTION with STATUS, then close it.
The client may have closed the connection already; that is not an error."
  (process-put connection 'competitive-companion-request nil)
  (ignore-errors
    (process-send-string
     connection (format "HTTP/1.1 %s\r\nContent-Length: 0\r\nConnection: close\r\n\r\n" status)))
  (delete-process connection))

;;; _
;; Local Variables:
;; read-symbol-shorthands: (
;;   ("cc-"       . "competitive-companion-"))
;; End:
(provide 'competitive-companion-server)
;;; competitive-companion-server.el ends here
