(in-package #:cl-lsp)

(-> lsp-transport-tests--frame (t) (vector (unsigned-byte 8)))
(defun lsp-transport-tests--frame (object)
  "Return OBJECT encoded as a native LSP frame."
  (let ((body (json-encode-utf8 object)))
    (concatenate '(vector (unsigned-byte 8))
                 (sb-ext:string-to-octets
                  (format nil "Content-Length: ~D~C~C~C~C" (length body)
                          #\Return #\Newline #\Return #\Newline))
                 body)))

(-> test-lsp-transport-framing nil boolean)
(defun test-lsp-transport-framing ()
  "Test UTF-8 framing, consecutive frames, and malformed input rejection."
  (let* ((object (json-object "jsonrpc" "2.0" "method" "žluť"))
         (bytes  (lsp-transport-tests--frame object))
         (stream
          (flexi-streams:make-in-memory-input-stream
           (concatenate '(vector (unsigned-byte 8)) bytes bytes))))
    (dotimes (index 2)
      (tests--assert
       (equal (json-get (lsp-read-message stream) "method") "žluť")
       "each frame is decoded by UTF-8 octet length"))
    (tests--assert (null (lsp-read-message stream))
     "clean EOF is distinct from malformed input"))
  (dolist
      (text
       (list
        (format nil "Content-Length: nope~C~C~C~C{}" #\Return #\Newline
                #\Return #\Newline)
        (format nil "Content-Length: 2~C~CContent-Length: 2~C~C~C~C{}" #\Return
                #\Newline #\Return #\Newline #\Return #\Newline)
        "Content-Length: 10"
        (format nil "Content-Length: 4~C~C~C~C{}" #\Return #\Newline #\Return
                #\Newline)))
    (tests--assert
     (handler-case
      (progn
       (lsp-read-message
        (flexi-streams:make-in-memory-input-stream
         (sb-ext:string-to-octets text)))
       nil)
      (lsp-error nil t))
     "malformed headers and truncated frames signal protocol failure")))

(-> test-lsp-transport-write-frame nil boolean)
(defun test-lsp-transport-write-frame ()
  "Round-trip a generated frame with multibyte Unicode content."
  (let ((stream (flexi-streams:make-in-memory-output-stream)))
    (lsp-write-message stream (json-object "text" "ž😀"))
    (let* ((bytes (flexi-streams:get-output-stream-sequence stream))
           (decoded
            (lsp-read-message
             (flexi-streams:make-in-memory-input-stream bytes))))
      (tests--assert (string= (json-get decoded "text") "ž😀")
       "writer and reader preserve Unicode and CRLF framing"))))

(-> lsp-transport-tests--server-form (list) list)
(defun lsp-transport-tests--server-form (body)
  "Return a standalone ASCII stdio fixture that executes BODY."
  `(labels ((read-size ()
              (let ((size nil))
                (loop for line = (read-line *standard-input* nil nil)
                      while (and line (plusp (length (string-trim '(#\Return) line))))
                      do (when (search "Content-Length:" line)
                           (setf size (parse-integer line :start 15 :junk-allowed t))))
                size))
            (read-frame ()
              (let ((body (make-string (read-size))))
                (read-sequence body *standard-input*)
                body))
            (write-frame (body)
              (format t "Content-Length: ~D~C~C~C~C~A" (length body) #\Return
                      #\Newline #\Return #\Newline body)
              (finish-output)))
     ,@body))

(-> lsp-transport-tests--arguments (list) list)
(defun lsp-transport-tests--arguments (body)
  "Return the SBCL arguments that run the stdio fixture with BODY."
  (list "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive" "--eval"
        (with-standard-io-syntax
          (let ((*package* (find-package '#:cl-lsp)))
            (prin1-to-string (lsp-transport-tests--server-form body))))))

(-> lsp-transport-tests--open
    (pathname list &key (:notification-handler function)) lsp-transport)
(defun lsp-transport-tests--open (root body &key (notification-handler (constantly nil)))
  "Start an isolated SBCL fixture over the actual stdio transport."
  (lsp-transport-open :command              (namestring sb-ext:*runtime-pathname*)
                      :arguments            (lsp-transport-tests--arguments body)
                      :directory root :request-handler
                      (lambda (method params)
                        (declare (ignore params))
                        (assert (string= method "fixture"))
                        "ack")
                      :notification-handler notification-handler))

(-> lsp-transport-tests--assert-closed (lsp-transport t list) null)
(defun lsp-transport-tests--assert-closed (transport process threads)
  "Check that close released all resources owned by TRANSPORT."
  (tests--assert (and (null (lsp-transport-process transport))
                      (not (process-alive-p process)))
    "closed server is reaped")
  (tests--assert (notany #'thread-alive-p threads) "all transport workers have stopped")
  (tests--assert (notany #'open-stream-p
                        (list (lsp-transport-input transport) (lsp-transport-output transport)
                              (lsp-transport-error-output transport)))
    "all server pipes are closed")
  nil)

(-> test-lsp-transport-process-lifecycle nil null)
(defun test-lsp-transport-process-lifecycle ()
  "Test callback replies, EOF propagation, and cleanup over real pipes."
  (with-test-directory (configuration)
    (let* ((transport
             (lsp-transport-tests--open
              configuration
              '((read-frame)
                (write-frame "{\"jsonrpc\":\"2.0\",\"id\":\"callback\",\"method\":\"fixture\"}")
                (unless (search "ack" (read-frame)) (sb-ext:exit :code 2))
                (write-frame "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":true}")
                (read-frame))))
           (process (lsp-transport-process transport))
           (threads (copy-list (lsp-transport-threads transport)))
           (failure nil))
      (unwind-protect
           (sb-sys:with-deadline (:seconds 10)
             (tests--assert (eq t (lsp-transport-request transport "roundtrip" nil))
               "server answers after it receives the client callback result")
             (setf failure (handler-case (lsp-transport-request transport "eof" nil)
                             (lsp-error (condition) condition)))
             (tests--assert (and (typep failure 'lsp-error)
                                 (not (typep failure 'lsp-cancelled)))
               "server EOF wakes a waiting request with a transport failure"))
        (lsp-transport-close transport))
      (tests--assert (eq failure (lsp-transport-failure transport))
        "explicit close preserves the previously observed failure")
      (lsp-transport-tests--assert-closed transport process threads)))
  nil)

(-> test-lsp-transport-cancellation nil null)
(defun test-lsp-transport-cancellation ()
  "Test explicit close with an unanswered request and a blocked pipe writer."
  (with-test-directory (configuration)
    (let* ((pending (sb-thread:make-semaphore))
           (blocked (sb-thread:make-semaphore))
           (transport
             (lsp-transport-tests--open
              configuration
              '((read-frame)
                (write-frame "{\"jsonrpc\":\"2.0\",\"method\":\"pending\"}")
                (assert (> (read-size) (* 2 1024 1024)))
                (read-char *standard-input*)
                (write-frame "{\"jsonrpc\":\"2.0\",\"method\":\"blocked\"}")
                (sleep 60))
              :notification-handler
              (lambda (method params)
                (declare (ignore params))
                (sb-thread:signal-semaphore (if (string= method "pending") pending blocked)))))
           (process (lsp-transport-process transport))
           (threads (copy-list (lsp-transport-threads transport)))
           (request nil)
           (sender  nil))
      (unwind-protect
           (progn
             (setf request (make-thread
                            (lambda ()
                              (handler-case (lsp-transport-request transport "unanswered" nil)
                                (lsp-cancelled (condition) condition)))))
             (tests--assert (sb-thread:wait-on-semaphore pending :timeout 10)
               "server read the first request without answering it")
             (setf sender (make-thread
                           (lambda ()
                             (handler-case
                                 (lsp-transport-notify transport "large" (make-string (* 2 1024 1024)
                                                                             :initial-element #\x))
                               (lsp-cancelled (condition) condition)))))
             (tests--assert (sb-thread:wait-on-semaphore blocked :timeout 10)
               "server began receiving the large frame and stopped before consuming it")
             (lsp-transport-close transport)
             (dolist (thread (list request sender))
               (let ((result (sb-thread:join-thread thread :timeout 10 :default nil)))
                 (tests--assert (and (typep result 'lsp-cancelled)
                                     (eq result (lsp-transport-failure transport)))
                   "each waiter receives the same explicit cancellation")))
             (tests--assert (zerop (hash-table-count (lsp-transport-pending transport)))
               "cancelled requests deregister before returning")
             (lsp-transport-tests--assert-closed transport process threads))
        (lsp-transport-close transport)
        (dolist (thread (remove nil (list request sender)))
          (when (thread-alive-p thread)
            (destroy-thread thread)
            (sb-thread:join-thread thread :default nil))))))
  nil)
