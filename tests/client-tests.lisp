(in-package #:cl-lsp)

(-> lsp-client-tests--configuration (&key (:name string) (:command string))
    lsp-server-configuration)
(defun lsp-client-tests--configuration
       (&key (name "test") (command "test-lsp"))
  "Build a small server configuration for client tests."
  (make-instance 'lsp-server-configuration :name name :command command
                 :arguments nil :extensions '(".txt") :language-id "text"
                 :root-markers nil :initialization-options (json-object)
                 :settings (json-object) :disabled-p nil))

(-> lsp-client-tests--transport () lsp-transport)
(defun lsp-client-tests--transport ()
  "Build transport state for tests that replace its wire operations."
  (make-instance 'lsp-transport :process nil :input nil :output nil :error-output nil
                                :request-handler nil :notification-handler nil))

(-> lsp-client-tests--client (pathname &key (:capabilities (option json-object)) (:transport t))
    lsp-client)
(defun lsp-client-tests--client (root &key capabilities transport)
  "Build a client without starting a process."
  (let ((client
         (make-instance 'lsp-client :configuration
                        (lsp-client-tests--configuration) :root
                        (uiop/pathname:ensure-directory-pathname root))))
    (setf (lsp-client-capabilities client) (or capabilities (json-object))
          (lsp-client-transport client) transport)
    client))

(defmacro lsp-client-tests--assert (form)
  "Record a client-test assertion with a stable description."
  `(tests--assert ,form "LSP client assertion"))

(defmacro lsp-client-tests--with-replacements (replacements &body body)
  "Run BODY while temporarily replacing the listed functions."
  `(tests--call-with-replacements ,replacements (lambda () ,@body)))

(-> lsp-client-tests--write (pathname string string) pathname)
(defun lsp-client-tests--write (configuration name text)
  "Write TEXT beneath CONFIGURATION's temporary workspace."
  (let ((path (merge-pathnames name configuration)))
    (ensure-directories-exist path)
    (with-open-file
        (stream path :direction ':output :if-exists ':supersede
         :if-does-not-exist ':create)
      (write-string text stream))
    path))

(-> test-lsp-client-position-and-sync-options nil boolean)
(defun test-lsp-client-position-and-sync-options ()
  "Test UTF-16 positions and advertised synchronization modes."
  (lsp-client-tests--assert (= 3 (json-get (lsp-position "a😀") "character")))
  (with-test-directory (configuration)
   (let ((client (lsp-client-tests--client configuration)))
     (setf (lsp-client-capabilities client) (json-object "textDocumentSync" 2))
     (multiple-value-bind (kind open save)
         (lsp-client--sync-options client)
       (lsp-client-tests--assert (and (= kind 2) open (null save))))
     (setf (lsp-client-capabilities client)
           (json-object "textDocumentSync"
                        (json-object "change" 1 "openClose" t "save"
                                     (json-object "includeText" t))))
     (multiple-value-bind (kind open save)
         (lsp-client--sync-options client)
       (lsp-client-tests--assert
        (and (= kind 1) open (json-get save "includeText")))))))

(-> test-lsp-client-handshake-callbacks nil boolean)
(defun test-lsp-client-handshake-callbacks ()
  "Test initialize negotiation and initialized notifications."
  (with-test-directory (configuration)
   (let ((requests nil) (notifications nil) (identity nil) (transport (lsp-client-tests--transport)))
     (lsp-client-tests--with-replacements
      (list
        (list 'lsp-transport--launch
              (lambda (&rest arguments) (declare (ignore arguments)) transport))
        (list 'lsp-transport--start-workers #'identity)
       (list 'lsp-transport-request
             (lambda (ignored method params)
                (declare (ignore ignored))
                (setf identity (json-get params "clientInfo"))
               (push method requests)
               (json-object "capabilities"
                            (json-object "positionEncoding" "utf-16"))))
       (list 'lsp-transport-notify
             (lambda (ignored method params)
               (declare (ignore ignored params))
               (push method notifications)))
       (list 'lsp-transport-close
             (lambda (ignored)
               (declare (ignore ignored))
               (setf (lsp-transport-live-p transport) nil))))
      (let ((client
             (lsp-client-start (lsp-client-tests--configuration)
                               configuration :client-name "Fixture" :client-version "2.3")))
         (tests--assert
          (and (string= "Fixture" (json-get identity "name"))
               (string= "2.3" (json-get identity "version"))
               (string= "Fixture" (lsp-client-name client))
               (string= "2.3" (lsp-client-version client)))
          "initialize advertises the caller's client identity")
        (lsp-client-tests--assert
         (string=
          (json-get (lsp-client-capabilities client) "positionEncoding")
          "utf-16"))
        (lsp-client-tests--assert (equal (reverse requests) '("initialize")))
        (lsp-client-tests--assert
         (equal (reverse notifications)
                '("initialized" "workspace/didChangeConfiguration"))))))))

(-> test-lsp-client-full-and-incremental-sync nil boolean)
(defun test-lsp-client-full-and-incremental-sync ()
  "Test full-document and ranged incremental synchronization notifications."
  (with-test-directory (configuration)
   (let* ((path (lsp-client-tests--write configuration "a.txt" "hello"))
          (sent nil)
          (client
            (lsp-client-tests--client configuration :transport (lsp-client-tests--transport))))
     (setf (lsp-client-capabilities client)
           (json-object "textDocumentSync"
                        (json-object "change" 2 "openClose" t)))
     (lsp-client-tests--with-replacements
      (list
       (list 'lsp-transport-notify
             (lambda (transport method params)
               (declare (ignore transport))
               (push (list method params) sent))))
      (lsp-client-sync client path)
      (with-open-file (stream path :direction ':output :if-exists ':supersede)
        (write-string "hello!" stream))
      (lsp-client-sync client path))
     (lsp-client-tests--assert (= 2 (length sent)))
     (lsp-client-tests--assert
      (string= (first (first sent)) "textDocument/didChange"))
     (let* ((change (aref (json-get (second (first sent)) "contentChanges") 0))
            (end    (json-get (json-get change "range") "end")))
       (lsp-client-tests--assert
        (and (= (json-get end "line") 0) (= (json-get end "character") 5)
             (string= (json-get change "text") "hello!")))))))

(-> test-lsp-client-diagnostics-and-stale-invalidation nil boolean)
(defun test-lsp-client-diagnostics-and-stale-invalidation ()
  "Test stale diagnostic rejection and invalidation after source changes."
  (with-test-directory (configuration)
   (let* ((path (lsp-client-tests--write configuration "a.txt" "x"))
          (client
            (lsp-client-tests--client configuration :transport (lsp-client-tests--transport))))
     (lsp-client-sync client path)
     (let ((document
            (gethash (lsp-path-uri path) (lsp-client-documents client))))
       (lsp-client--publish-diagnostics client
                                        (json-object "uri" (lsp-path-uri path)
                                                     "version" 1 "diagnostics"
                                                     (vector
                                                      (json-object "message"
                                                                   "old"))))
       (lsp-client-tests--assert
        (= 1 (length (lsp-document-diagnostics document))))
       (with-open-file (stream path :direction ':output :if-exists ':supersede)
         (write-string "xx" stream))
       (lsp-client-sync client path)
       (lsp-client-tests--assert
        (zerop (length (lsp-document-diagnostics document))))
       (lsp-client--publish-diagnostics client
                                        (json-object "uri" (lsp-path-uri path)
                                                     "version" 1 "diagnostics"
                                                     #()))
       (lsp-client-tests--assert
        (zerop (length (lsp-document-diagnostics document))))))))

(-> test-lsp-client-document-bounds nil boolean)
(defun test-lsp-client-document-bounds ()
  "Test document byte and open-document limits."
  (with-test-directory (configuration)
   (let* ((path (lsp-client-tests--write configuration "large.txt" "12345"))
          (client
            (lsp-client-tests--client configuration :transport (lsp-client-tests--transport))))
     (let ((*lsp-maximum-document-bytes* 4))
       (lsp-client-tests--assert
        (handler-case (progn (lsp-client-sync client path) nil)
                      (lsp-error nil t))))
     (let ((*lsp-maximum-document-bytes* 100) (*lsp-maximum-open-documents* 0))
       (lsp-client-tests--assert
        (handler-case (progn (lsp-client-sync client path) nil)
                      (lsp-error nil t)))))))

(-> test-lsp-client-diagnostics-push-pull nil boolean)
(defun test-lsp-client-diagnostics-push-pull ()
  "Test pending versus empty push reports and pull diagnostics."
  (with-test-directory (configuration)
   (let* ((path     (lsp-client-tests--write configuration "a.txt" "x"))
          (requests 0)
          (client
            (lsp-client-tests--client configuration :transport (lsp-client-tests--transport))))
     (lsp-client-sync client path)
     (let ((document
            (gethash (lsp-path-uri path) (lsp-client-documents client))))
       (let ((pending (lsp-client-diagnostics client document :wait-seconds 0)))
         (lsp-client-tests--assert
          (string= (json-get pending "state") "pending")))
       (lsp-client--publish-diagnostics client
                                        (json-object "uri" (lsp-path-uri path)
                                                     "version" 1 "diagnostics"
                                                     #()))
       (let ((empty (lsp-client-diagnostics client document :wait-seconds 0)))
         (lsp-client-tests--assert
          (and (string= (json-get empty "state") "received")
               (zerop (length (json-get empty "items"))))))
       (setf (lsp-client-capabilities client)
             (json-object "diagnosticProvider" t))
       (lsp-client-tests--with-replacements
        (list
         (list 'lsp-transport-request
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (incf requests)
                 (json-object "kind" "full" "items" #()))))
        (let ((empty (lsp-client-diagnostics client document :wait-seconds 0)))
          (lsp-client-tests--assert
           (and (string= (json-get empty "state") "received")
                (zerop (length (json-get empty "items")))))
          (lsp-client-tests--assert (= 1 requests))))))))

(-> test-lsp-client-manager-reuse-restart-and-cleanup nil boolean)
(defun test-lsp-client-manager-reuse-restart-and-cleanup ()
  "Test reuse, dead-client restart, and reconfiguration and reopening after close."
  (with-test-directory (configuration)
   (let* ((root                 configuration)
          (server-configuration (lsp-client-tests--configuration))
          (starts               0)
          (closes               0)
          (manager              (make-instance 'lsp-manager :client-name "Pool" :client-version "4.5")))
     (lsp-client-tests--with-replacements
      (list
        (list 'lsp-client--open
              (lambda (client)
                (setf (lsp-client-transport client) (lsp-client-tests--transport))))
        (list 'lsp-client--initialize
              (lambda (client)
                (tests--assert (and (string= "Pool" (lsp-client-name client))
                                    (string= "4.5" (lsp-client-version client)))
                  "manager forwards client identity on every start")
                (incf starts)
                client))
       (list 'lsp-client-close
             (lambda (client &key detach-p)
               (declare (ignore detach-p))
               (incf closes)
               (setf (lsp-client-transport client) nil))))
      (let ((one (lsp-manager-client manager server-configuration root)))
        (lsp-client-tests--assert
         (eq one (lsp-manager-client manager server-configuration root)))
        (setf (lsp-client-transport one) nil)
        (let ((replacement (lsp-manager-client manager server-configuration root)))
          (lsp-client-tests--assert (= starts 2))
          (lsp-manager-close manager)
          (lsp-client-tests--assert (= closes 2))
          (lsp-manager-configurations-load manager (lambda () (list server-configuration)))
          (let ((reopened (lsp-manager-client manager server-configuration root)))
            (tests--assert (and (not (eq replacement reopened)) (= starts 3))
                           "a reconfigured manager opens a fresh client after close"))
          (lsp-manager-close manager)))))))

(-> test-lsp-client-independent-diagnostic-sources nil null)
(defun test-lsp-client-independent-diagnostic-sources ()
  "Keep push and pull reports independent across replacement, clearing, and edits."
  (with-test-directory (configuration)
   (let* ((path           (lsp-client-tests--write configuration "mixed.txt" "x"))
          (client
           (lsp-client-tests--client configuration :capabilities
            (json-object "diagnosticProvider" t)))
          (document       (lsp-client-sync client path))
          (compiler-error (json-object "message" "compiler error"))
          (native-error   (json-object "message" "native error"))
          (pulled         #()))
     (labels ((publish
                  (items
                   &key (source ':push)
                   (version (lsp-document-version document)))
                (lsp-client--publish-diagnostics client
                                                 (json-object "uri"
                                                              (lsp-path-uri
                                                               path)
                                                              "version" version
                                                              "diagnostics"
                                                              items)
                                                 :source source))

              (messages (report)
                (map 'list (lambda (item) (json-get item "message"))
                     (json-get report "items"))))
       (lsp-client-tests--with-replacements
        (list
         (list 'lsp-transport-request
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (json-object "kind" "full" "items" pulled))))
        (publish (vector compiler-error))
        (dotimes (iteration 2)
          (tests--assert
           (equal '("compiler error")
                  (messages
                   (lsp-client-diagnostics client document :wait-seconds 0)))
           "repeated empty pulls cannot erase pushed compiler errors"))
        (setf pulled (vector native-error compiler-error))
        (tests--assert
         (equal '("compiler error" "native error")
                (messages
                 (lsp-client-diagnostics client document :wait-seconds 0)))
         "both diagnostic sources are included without duplicate items")
        (publish #())
        (tests--assert (= 2 (length (lsp-document-diagnostics document)))
         "clearing push reports does not clear pull reports")
        (setf pulled #())
        (tests--assert
         (null
          (messages (lsp-client-diagnostics client document :wait-seconds 0)))
         "each source can clear its own report")
        (publish (vector compiler-error) :version nil)
        (let ((report (lsp-client-diagnostics client document :wait-seconds 0)))
          (tests--assert
           (and (string= "unversioned" (json-get report "state"))
                (argo:json-false-p (gethash "versioned" report)))
           "a versioned pull does not upgrade an unversioned push"))
        (let ((*lsp-maximum-diagnostics* 1))
          (publish (vector compiler-error))
          (setf pulled (vector native-error))
          (let ((report
                 (lsp-client-diagnostics client document :wait-seconds 0)))
            (tests--assert
             (and (= 1 (length (json-get report "items")))
                  (json-get report "truncated"))
             "the combined report obeys the document diagnostic bound")))
        (tests--write-text path "xx") (lsp-client-sync client path)
        (dolist (source '(:push :pull))
          (publish (vector compiler-error) :source source :version 1))
        (let ((report (lsp-document--diagnostic-snapshot document t)))
          (tests--assert
           (and (zerop (length (json-get report "items")))
                (string= "pending" (json-get report "state")))
           "an edit invalidates both reports and rejects stale replacements"))))))
  nil)

(-> lsp-client-tests--blocking-server (string list) lsp-server-configuration)
(defun lsp-client-tests--blocking-server (name body)
  "Return a real SBCL stdio server configuration for the cancellation cases."
  (make-instance 'lsp-server-configuration :name name
                 :command                        (namestring sb-ext:*runtime-pathname*)
                 :arguments                      (lsp-transport-tests--arguments body)
                 :extensions '(".txt") :language-id "text" :root-markers nil
                 :initialization-options (json-object) :settings (json-object) :disabled-p nil))

(-> lsp-client-tests--manager-cancellation (symbol boolean) null)
(defun lsp-client-tests--manager-cancellation (shutdown active-p)
  "Run SHUTDOWN during initialize or, with ACTIVE-P, during an RPC over real pipes."
  (with-test-directory (root)
    (let* ((manager   (make-instance 'lsp-manager))
           (path      (tests--write-text (merge-pathnames "fixture.txt" root) "x"))
           (blocked   (merge-pathnames "blocked" root))
           (first-server
             (lsp-client-tests--blocking-server
              "first"
              `((assert (search "initialize" (read-frame)))
                ,@(when active-p
                    '((write-frame "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"capabilities\":{\"documentSymbolProvider\":true}}}")
                      (assert (search "initialized" (read-frame)))
                      (assert (search "workspace/didChangeConfiguration" (read-frame)))
                      (assert (search "textDocument/documentSymbol" (read-frame)))))
                (with-open-file (stream "blocked" :direction :output) (write-line "ready" stream))
                (loop (sleep 60)))))
           (second-server
             (lsp-client-tests--blocking-server "second" '((loop (sleep 60)))))
           (open      (symbol-function 'lsp-client--open))
           (starts    nil)
           (operation nil)
           (closer    nil))
      (lsp-manager-configurations-load manager (lambda () (list first-server second-server)))
      (lsp-client-tests--with-replacements
       (list (list 'lsp-client--open
                   (lambda (client)
                     (push (lsp-client-configuration client) starts)
                     (funcall open client))))
       (unwind-protect
            (progn
              (setf operation
                    (make-thread
                     (lambda ()
                       (handler-case
                           (lsp-manager-map-file
                            manager path (lambda (client document)
                                           (lsp-client-query client "document-symbols" document)))
                         (error (condition) condition)))))
              (sb-sys:with-deadline (:seconds 10)
                (loop until (probe-file blocked) do (sleep 0.01)))
              (let* ((transport
                       (with-recursive-lock-held ((lsp-manager-lock manager))
                         (lsp-client-transport
                          (first (alexandria:hash-table-values (lsp-manager-clients manager))))))
                     (process (lsp-transport-process transport))
                     (threads (copy-list (lsp-transport-threads transport))))
                (setf closer (make-thread (lambda () (funcall shutdown manager) t)))
                (tests--assert (sb-thread:join-thread closer :timeout 10 :default nil)
                              "manager shutdown returns while the server is withholding its reply")
                (tests--assert
                 (typep (sb-thread:join-thread operation :timeout 10 :default nil) 'lsp-cancelled)
                 "the invalidated operation signals cancellation")
                (tests--assert (equal starts (list first-server)) "fan-out did not start a later server")
                (tests--assert (typep (lsp-transport-failure transport) 'lsp-cancelled)
                              "manager shutdown cancels the real blocked transport")
                (lsp-transport-tests--assert-closed transport process threads)))
         (when (and operation (thread-alive-p operation))
           (destroy-thread operation)
           (sb-thread:join-thread operation :default nil))
         (when closer (sb-thread:join-thread closer :timeout 10 :default nil))
         (lsp-manager-close manager)))))
  nil)

(-> test-lsp-manager-cancellation () null)
(defun test-lsp-manager-cancellation ()
  "Test that both reusable close and retirement cancel and reap blocked servers."
  (dolist (shutdown '(lsp-manager-close lsp-manager-retire))
    (dolist (active-p '(nil t))
      (lsp-client-tests--manager-cancellation shutdown active-p)))
  nil)
