(in-package #:cl-lsp)

;;;; -- Bounded Stdio JSON-RPC --

(defparameter *lsp-maximum-header-bytes* 8192
  "Maximum bytes in a Content-Length header block.")

(defparameter *lsp-maximum-body-bytes* (* 4 1024 1024)
  "Maximum bytes in an incoming or outgoing JSON document.")

(defparameter *lsp-maximum-stderr-characters* 8192
  "Maximum retained diagnostic characters from server stderr.")

(defparameter *lsp-maximum-callbacks* 128
  "Maximum queued notifications and requests from one server.")

(define-condition lsp-error (error)
  ((message :initarg :message :reader lsp-error-message
            :documentation "Bounded explanation of the protocol failure."))
  (:report (lambda (condition stream) (write-string (lsp-error-message condition) stream)))
  (:documentation "A language server protocol or lifecycle failure."))

(define-condition lsp-rpc-error (lsp-error)
  ((code :initarg :code :reader lsp-rpc-error-code
         :documentation "JSON-RPC error code.")
   (data :initarg :data :initform nil :reader lsp-rpc-error-data
         :documentation "Optional structured server error data."))
  (:documentation "A remote JSON-RPC request failure."))

(define-condition lsp-cancelled (lsp-error)
  ()
  (:documentation "An explicit close cancelled a language server operation."))

(-> lsp--octets-to-string ((vector (unsigned-byte 8))) string)
(defun lsp--octets-to-string (octets)
  "Decode strict UTF-8, reporting malformed bytes as a protocol error."
  (handler-case (sb-ext:octets-to-string octets :external-format ':utf-8)
    (error () (error 'lsp-error :message "Invalid UTF-8 in LSP message."))))

(-> lsp--string-to-octets (string) (vector (unsigned-byte 8)))
(defun lsp--string-to-octets (string)
  "Encode one string as UTF-8 octets."
  (sb-ext:string-to-octets string :external-format ':utf-8))

(defparameter *lsp-json-limits* (make-json-limits :maximum-depth 64)
  "The structural bounds checked before any LSP message value is built.")

(-> lsp--decode-message (string) json-object)
(defun lsp--decode-message (text)
  "Decode exactly one JSON object, bounding nesting before any value is built."
  (let ((message
          (handler-case (json-decode text :limits *lsp-json-limits*)
            (json-limit-exceeded (condition)
              (error 'lsp-error
                     :message (format nil "LSP JSON nesting exceeds ~D levels."
                                      (json-limit-exceeded-limit condition))))
            (json-error ()
              (error 'lsp-error :message "Malformed LSP JSON object.")))))
    (unless (json-object-p message)
      (error 'lsp-error :message "LSP message must contain exactly one JSON object."))
    message))

(-> lsp-read-message (stream) (option json-object))
(defun lsp-read-message (stream)
  "Read one framed JSON object; return NIL only for EOF before the first header byte."
  (let ((header (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop
      (let ((byte (read-byte stream nil nil)))
        (unless byte
          (if (zerop (length header))
              (return-from lsp-read-message nil)
              (error 'lsp-error :message "Unexpected EOF in LSP headers.")))
        (unless (< byte 128)
          (error 'lsp-error :message "LSP headers must contain ASCII bytes."))
        (vector-push-extend byte header)
        (when (> (length header) *lsp-maximum-header-bytes*)
          (error 'lsp-error :message "LSP headers exceed the configured limit."))
        (when (and (>= (length header) 4)
                   (equalp (subseq header (- (length header) 4)) #(13 10 13 10)))
          (return))))
    (let ((length-text nil))
      (dolist (line (uiop:split-string (lsp--octets-to-string header) :separator '(#\Newline)))
        (let* ((line  (string-trim '(#\Return) line))
               (colon (position #\: line)))
          (unless (zerop (length line))
            (unless colon (error 'lsp-error :message "Malformed LSP header."))
            (when (string-equal (subseq line 0 colon) "Content-Length")
              (when length-text (error 'lsp-error :message "Duplicate LSP Content-Length header."))
              (setf length-text (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))))
      (unless (and length-text (plusp (length length-text))
                   (<= (length length-text) 10) (every #'digit-char-p length-text))
        (error 'lsp-error :message "Missing or invalid LSP Content-Length."))
      (let ((length (parse-integer length-text)))
        (unless (<= 1 length *lsp-maximum-body-bytes*)
          (error 'lsp-error :message "LSP body exceeds the configured limit."))
        (let ((body (make-array length :element-type '(unsigned-byte 8))))
          (loop with position = 0 while (< position length)
                do (let ((end (read-sequence body stream :start position)))
                     (when (= end position) (error 'lsp-error :message "Unexpected EOF in LSP message body."))
                     (setf position end)))
          (lsp--decode-message (lsp--octets-to-string body)))))))

(-> lsp-write-message (stream json-object) null)
(defun lsp-write-message (stream message)
  "Write a JSON object with its UTF-8 octet length and literal CRLF delimiters."
  (let ((body (json-encode-utf8 message)))
    (when (> (length body) *lsp-maximum-body-bytes*)
      (error 'lsp-error :message "Outgoing LSP message exceeds the configured limit."))
    (write-sequence (lsp--string-to-octets
                     (format nil "Content-Length: ~D~C~C~C~C" (length body)
                             #\Return #\Newline #\Return #\Newline)) stream)
    (write-sequence body stream)
    (finish-output stream))
  nil)

(defclass lsp-pending-request ()
  ((condition :initform (make-condition-variable) :reader lsp-pending-condition
              :documentation "Per-request wakeup, protected by the transport state lock.")
   (response :initform nil :accessor lsp-pending-response
             :documentation "The matching JSON-RPC response."))
  (:documentation "One admitted request, registered before sending its bytes."))

(defclass lsp-pending-write ()
  ((message :initarg :message :reader lsp-write-message-object
            :documentation "The JSON-RPC object queued for the writer.")
   (complete-p :initform nil :accessor lsp-write-complete-p
               :documentation "True after the frame is flushed."))
  (:documentation "One queued write and its result, protected by the transport lock."))

(defclass lsp-transport ()
  ((process :initarg :process :accessor lsp-transport-process :documentation "Owned UIOP subprocess.")
   (input :initarg :input :reader lsp-transport-input :documentation "Binary server stdout stream.")
   (output :initarg :output :reader lsp-transport-output :documentation "Binary server stdin stream.")
   (error-output :initarg :error-output :reader lsp-transport-error-output :documentation "Binary stderr drain.")
   (request-handler :initarg :request-handler :reader lsp-transport-request-handler :documentation "Server request callback.")
   (notification-handler :initarg :notification-handler :reader lsp-transport-notification-handler :documentation "Server notification callback.")
   (lock :initform (make-lock "LSP transport") :reader lsp-transport-lock :documentation "Response and callback state lock.")
   (writes :initform nil :accessor lsp-transport-writes :documentation "The bounded FIFO of outgoing frames.")
   (write-ready :initform (make-condition-variable) :reader lsp-transport-write-ready :documentation "Wake the writer on admission or failure.")
   (write-complete :initform (make-waitqueue) :reader lsp-transport-write-complete :documentation "Wake senders on completion or failure.")
   (closing-p :initform nil :accessor lsp-transport-closing-p :documentation "True while one thread owns cleanup.")
   (close-condition :initform (make-waitqueue) :reader lsp-transport-close-condition :documentation "Wake other closers after cleanup.")
   (next-id :initform 0 :accessor lsp-transport-next-id :documentation "Monotonic outgoing request identifier.")
   (pending :initform (make-hash-table :test #'eql) :reader lsp-transport-pending :documentation "Admitted request waiters.")
   (live-p :initform t :accessor lsp-transport-live-p :documentation "False after any terminal transport failure.")
   (failure :initform nil :accessor lsp-transport-failure :documentation "First terminal failure condition.")
   (stderr :initform "" :accessor lsp-transport-stderr :documentation "Bounded printable stderr tail.")
   (callbacks :initform nil :accessor lsp-transport-callbacks :documentation "Bounded ordered server callback queue.")
   (callback-condition :initform (make-condition-variable) :reader lsp-transport-callback-condition :documentation "Callback queue wakeup.")
   (threads :initform nil :accessor lsp-transport-threads :documentation "Owned reader, writer, stderr, and callback threads."))
  (:documentation "Concurrent, bounded stdio JSON-RPC transport with ordered callbacks."))

(-> lsp-transport--fail (lsp-transport condition) null)
(defun lsp-transport--fail (transport condition)
  "Retain the first terminal failure and wake every waiter."
  (with-lock-held ((lsp-transport-lock transport))
    (setf (lsp-transport-live-p transport) nil
          (lsp-transport-writes transport) nil
          (lsp-transport-callbacks transport) nil)
    (unless (lsp-transport-failure transport) (setf (lsp-transport-failure transport) condition))
    (maphash (lambda (id pending)
               (declare (ignore id)) (condition-notify (lsp-pending-condition pending)))
             (lsp-transport-pending transport))
    (condition-notify (lsp-transport-callback-condition transport))
    (condition-notify (lsp-transport-write-ready transport))
    (condition-broadcast (lsp-transport-write-complete transport)))
  nil)

(-> lsp-transport--ensure-live (lsp-transport) null)
(defun lsp-transport--ensure-live (transport)
  "Signal the terminal condition if TRANSPORT is closed. Hold the transport lock."
  (unless (lsp-transport-live-p transport)
    (error (or (lsp-transport-failure transport)
               (make-condition 'lsp-cancelled :message "LSP transport closed."))))
  nil)

(-> lsp-transport--send (lsp-transport json-object &optional (or null lsp-pending-request)) null)
(defun lsp-transport--send (transport message &optional pending)
  "Enqueue MESSAGE and await its flush, a matching reply, or terminal failure."
  (let ((write (make-instance 'lsp-pending-write :message message)))
    (with-lock-held ((lsp-transport-lock transport))
      (lsp-transport--ensure-live transport)
      (when (>= (length (lsp-transport-writes transport)) 128)
        (error 'lsp-error :message "Too many queued LSP writes."))
      (unwind-protect
           (progn
             (setf (lsp-transport-writes transport)
                   (nconc (lsp-transport-writes transport) (list write)))
             (condition-notify (lsp-transport-write-ready transport))
             (loop until (or (lsp-write-complete-p write)
                             (and pending (lsp-pending-response pending)))
                   do (lsp-transport--ensure-live transport)
                      (condition-wait (lsp-transport-write-complete transport)
                                      (lsp-transport-lock transport))))
        (setf (lsp-transport-writes transport)
              (delete write (lsp-transport-writes transport) :test #'eq)))))
  nil)

(-> lsp-transport--writer-loop (lsp-transport) null)
(defun lsp-transport--writer-loop (transport)
  "Flush frames in queue order without holding the transport state lock during I/O."
  (handler-case
      (loop
        (let ((write
                (with-lock-held ((lsp-transport-lock transport))
                  (loop while (and (lsp-transport-live-p transport)
                                   (null (lsp-transport-writes transport)))
                        do (condition-wait (lsp-transport-write-ready transport)
                                           (lsp-transport-lock transport)))
                  (unless (lsp-transport-live-p transport)
                    (return-from lsp-transport--writer-loop nil))
                  (pop (lsp-transport-writes transport)))))
          (lsp-write-message (lsp-transport-output transport) (lsp-write-message-object write))
          (with-lock-held ((lsp-transport-lock transport))
            (when (lsp-transport-live-p transport)
              (setf (lsp-write-complete-p write) t)
              (condition-broadcast (lsp-transport-write-complete transport))))))
    (error (condition) (lsp-transport--fail transport condition)))
  nil)

(-> lsp--dispatch (lsp-transport json-object) null)
(defun lsp--dispatch (transport message)
  "Route matching responses directly; queue server callbacks in wire order."
  (unless (json-string= (json-get message "jsonrpc") "2.0")
    (error 'lsp-error :message "Invalid LSP JSON-RPC version."))
  (multiple-value-bind (id id-p) (json-get-present message "id")
    (let ((method (json-get message "method")))
      (with-lock-held ((lsp-transport-lock transport))
        (unless (lsp-transport-live-p transport) (return-from lsp--dispatch nil))
        (cond
          ((stringp method)
           (when (>= (length (lsp-transport-callbacks transport)) *lsp-maximum-callbacks*)
             (error 'lsp-error :message "LSP callback queue exceeded its limit."))
           (setf (lsp-transport-callbacks transport)
                 (nconc (lsp-transport-callbacks transport) (list message)))
           (condition-notify (lsp-transport-callback-condition transport)))
          ((and id-p (null method))
           (let ((pending (gethash id (lsp-transport-pending transport))))
             (when (and pending (null (lsp-pending-response pending)))
               (setf (lsp-pending-response pending) message)
               (condition-notify (lsp-pending-condition pending))
               (condition-broadcast (lsp-transport-write-complete transport)))))
          (t
           (error 'lsp-error :message "Invalid LSP request or response."))))))
  nil)

(-> lsp-transport--callback (lsp-transport json-object) null)
(defun lsp-transport--callback (transport message)
  "Run one server callback outside transport locks and reply to every request."
  (multiple-value-bind (id id-p) (json-get-present message "id")
    (let ((method (json-get message "method")) (params (json-get message "params")))
      (if id-p
          (let ((response
                  (handler-case
                      (json-object "jsonrpc" "2.0" "id" id "result"
                                   (funcall (lsp-transport-request-handler transport) method params))
                    (error (condition)
                      (json-object "jsonrpc" "2.0" "id" id "error"
                                   (json-object "code" (if (typep condition 'lsp-rpc-error)
                                                          (lsp-rpc-error-code condition) -32603)
                                                "message" (if (typep condition 'lsp-error)
                                                              (lsp-error-message condition)
                                                              "LSP client callback failed.")))))))
            (lsp-transport--send transport response))
          (funcall (lsp-transport-notification-handler transport) method params))))
  nil)

(-> lsp-transport--callback-loop (lsp-transport) null)
(defun lsp-transport--callback-loop (transport)
  "Drain ordered callbacks without blocking the response reader."
  (handler-case
      (loop
        (let ((message
                (with-lock-held ((lsp-transport-lock transport))
                  (loop while (and (lsp-transport-live-p transport)
                                   (null (lsp-transport-callbacks transport)))
                        do (condition-wait (lsp-transport-callback-condition transport)
                                           (lsp-transport-lock transport)))
                  (unless (lsp-transport-live-p transport) (return-from lsp-transport--callback-loop nil))
                  (pop (lsp-transport-callbacks transport)))))
          (lsp-transport--callback transport message)))
    (error (condition) (lsp-transport--fail transport condition)))
  nil)

(-> lsp--reader-loop (lsp-transport) null)
(defun lsp--reader-loop (transport)
  "Decode responses until EOF, propagating terminal failure to all waiters."
  (handler-case
      (loop while (lsp-transport-live-p transport)
            for message = (lsp-read-message (lsp-transport-input transport))
            do (unless message (error 'lsp-error :message "Language server closed stdout."))
               (lsp--dispatch transport message))
    (error (condition) (lsp-transport--fail transport condition)))
  nil)

(-> lsp--stderr-loop (lsp-transport) null)
(defun lsp--stderr-loop (transport)
  "Drain server stderr while retaining only a bounded printable tail."
  (handler-case
      (loop for byte = (read-byte (lsp-transport-error-output transport) nil nil)
            while byte
            do (with-lock-held ((lsp-transport-lock transport))
                 (let ((text (concatenate 'string (lsp-transport-stderr transport)
                                          (string (if (or (<= 32 byte 126) (member byte '(9 10 13)))
                                                      (code-char byte) #\?)))))
                   (setf (lsp-transport-stderr transport)
                         (subseq text (max 0 (- (length text) *lsp-maximum-stderr-characters*)))))))
    (error () nil))
  nil)

(-> lsp-transport--launch (&key (:command string) (:arguments list) (:directory pathname)
                                (:request-handler function) (:notification-handler function))
    (values lsp-transport &optional))
(defun lsp-transport--launch (&key command arguments directory request-handler notification-handler)
  "Launch the process and return its owned pipes before starting any workers."
  (let ((process (uiop:launch-program (cons command arguments) :directory directory
                                     :input ':stream :output ':stream :error-output ':stream
                                     :element-type                        '(unsigned-byte 8))))
    (make-instance 'lsp-transport :process      process
                                  :input        (uiop:process-info-output process)
                                  :output       (uiop:process-info-input process)
                                  :error-output (uiop:process-info-error-output process)
                                  :request-handler request-handler :notification-handler notification-handler)))

(-> lsp-transport--start-workers (lsp-transport) (values lsp-transport &optional))
(defun lsp-transport--start-workers (transport)
  "Start and record workers. The caller owns TRANSPORT and cleans up on failure."
  (dolist (function (list #'lsp--reader-loop #'lsp--stderr-loop
                          #'lsp-transport--writer-loop #'lsp-transport--callback-loop))
    (let ((function function))
      (push (make-thread (lambda () (funcall function transport)) :name "LSP transport")
            (lsp-transport-threads transport))))
  transport)

(-> lsp-transport-open (&key (:command string) (:arguments list) (:directory pathname)
                             (:request-handler function) (:notification-handler function)) lsp-transport)
(defun lsp-transport-open (&key command arguments directory request-handler notification-handler)
  "Start a trusted local command with binary pipes and transport worker threads."
  (let ((transport  nil)
        (complete-p nil))
    (unwind-protect
         (sb-sys:without-interrupts
           (setf transport (lsp-transport--launch :command command :arguments arguments :directory directory
                                                  :request-handler request-handler :notification-handler notification-handler))
           (lsp-transport--start-workers transport)
           (setf complete-p t)
           transport)
      (when (and transport (not complete-p))
        (lsp-transport-close transport)))))

(-> lsp-transport-request (lsp-transport string t) t)
(defun lsp-transport-request (transport method params)
  "Send METHOD and return its matching result, or signal cancellation or failure."
  (let ((pending (make-instance 'lsp-pending-request))
        (id      nil))
    (unwind-protect
         (progn
           (with-lock-held ((lsp-transport-lock transport))
             (lsp-transport--ensure-live transport)
             (when (>= (hash-table-count (lsp-transport-pending transport)) 128)
               (error 'lsp-error :message "Too many concurrent LSP requests."))
             (setf id (incf (lsp-transport-next-id transport))
                   (gethash id (lsp-transport-pending transport)) pending))
           (lsp-transport--send transport
                                (json-object "jsonrpc" "2.0" "id" id "method" method "params" params)
                                pending)
           (let ((reply
                   (with-lock-held ((lsp-transport-lock transport))
                     (loop
                       (when (lsp-pending-response pending) (return (lsp-pending-response pending)))
                       (lsp-transport--ensure-live transport)
                       (condition-wait (lsp-pending-condition pending) (lsp-transport-lock transport))))))
             (let ((remote-error (json-get reply "error")))
               (when remote-error
                 (unless (hash-table-p remote-error) (error 'lsp-error :message "Malformed LSP error response."))
                 (error 'lsp-rpc-error :message (json-get remote-error "message" "Language server request failed.")
                                      :code (json-get remote-error "code" -32603) :data (json-get remote-error "data")))
               (multiple-value-bind (result present-p) (json-get-present reply "result")
                 (unless present-p (error 'lsp-error :message "LSP response has neither result nor error."))
                 result))))
      (when id
        (with-lock-held ((lsp-transport-lock transport))
          (remhash id (lsp-transport-pending transport)))))))

(-> lsp-transport-notify (lsp-transport string t) null)
(defun lsp-transport-notify (transport method params)
  "Flush a notification in wire order, or signal cancellation or failure."
  (lsp-transport--send transport (json-object "jsonrpc" "2.0" "method" method "params" params)))

(-> lsp-transport--cleanup (lsp-transport) null)
(defun lsp-transport--cleanup (transport)
  "Terminate and reap the owned process, then stop workers and close descriptors."
  (let ((process (lsp-transport-process transport)))
    (when process
      (when (process-alive-p process)
        (handler-case (uiop:terminate-process process :urgent t)
          (error (condition)
            (when (process-alive-p process) (error condition)))))
      (uiop:wait-process process)))
  ;; A pipe write can stay blocked even after the child has been reaped.
  ;; Stop its owner before closing the stream. Never join the current callback.
  (dolist (thread (lsp-transport-threads transport))
    (unless (eq thread (current-thread))
      (when (thread-alive-p thread)
        (destroy-thread thread))
      (sb-thread:join-thread thread :default nil)))
  (dolist (stream (list (lsp-transport-output transport) (lsp-transport-input transport)
                        (lsp-transport-error-output transport)))
    (handler-case (close stream :abort t)
      (stream-error () nil)))
  (with-lock-held ((lsp-transport-lock transport))
    (setf (lsp-transport-process transport) nil
          (lsp-transport-threads transport) nil))
  nil)

(-> lsp-transport-close (lsp-transport) null)
(defun lsp-transport-close (transport)
  "Cancel pending operations and reap the owned server without a protocol handshake."
  ;; Cleanup also runs when a caller unwinds from an abandoned request.
  (sb-sys:with-deadline (:seconds nil :override t)
    (let ((owner-p nil))
      (unwind-protect
           (progn
             (with-lock-held ((lsp-transport-lock transport))
               (loop while (lsp-transport-closing-p transport)
                     do (when (member (current-thread) (lsp-transport-threads transport) :test #'eq)
                          (return-from lsp-transport-close nil))
                        (condition-wait (lsp-transport-close-condition transport)
                                        (lsp-transport-lock transport)))
               (unless (lsp-transport-process transport) (return-from lsp-transport-close nil))
               (setf owner-p t (lsp-transport-closing-p transport) t))
             (lsp-transport--fail transport (make-condition 'lsp-cancelled :message "LSP transport closed."))
             (lsp-transport--cleanup transport))
        (when owner-p
          (with-lock-held ((lsp-transport-lock transport))
            (setf (lsp-transport-closing-p transport) nil)
            (condition-broadcast (lsp-transport-close-condition transport)))))))
  nil)

(-> lsp-transport-detach (lsp-transport) null)
(defun lsp-transport-detach (transport)
  "Close inherited descriptors without flush, locks, process signals, waits, or callbacks."
  (dolist (stream (list (lsp-transport-input transport) (lsp-transport-output transport)
                        (lsp-transport-error-output transport)))
    (handler-case (close stream :abort t)
      (stream-error () nil)))
  (setf (lsp-transport-process transport) nil (lsp-transport-threads transport) nil
        (lsp-transport-callbacks transport) nil (lsp-transport-writes transport) nil
        (lsp-transport-live-p transport) nil)
  (clrhash (lsp-transport-pending transport))
  nil)
