(in-package #:cl-lsp)

;;;; -- Workspace Language Servers --

(defparameter *lsp-maximum-document-bytes* (* 2 1024 1024)
  "The largest file synchronized with a language server.")

(defparameter *lsp-maximum-open-documents* 64
  "The maximum synchronized documents per language server.")

(defparameter *lsp-maximum-clients* 16
  "The maximum live project/server pairs in one tool registry.")

(defparameter *lsp-maximum-diagnostics* 200
  "The maximum retained diagnostics for one open document.")

(defclass lsp-diagnostic-report ()
  ((items :initform #() :accessor lsp-diagnostic-report-items
          :documentation "Bounded items from one diagnostic source.")
   (received-p :initform nil :accessor lsp-diagnostic-report-received-p
               :documentation "Whether this source has reported for the current version.")
   (versioned-p :initform nil :accessor lsp-diagnostic-report-versioned-p
                :documentation "Whether the report explicitly identifies the document version.")
   (received-at :initform 0 :accessor lsp-diagnostic-report-received-at
                :documentation "Monotonic arrival time for diagnostic settling.")
   (truncated-p :initform nil :accessor lsp-diagnostic-report-truncated-p
                :documentation "Whether this source exceeded the retained item limit."))
  (:documentation "The latest push or pull report, guarded by the client lock."))

(defclass lsp-document ()
  ((path :initarg :path :reader lsp-document-path
         :documentation "Canonical local pathname.")
   (text :initarg :text :accessor lsp-document-text
         :documentation "Last synchronized complete text.")
   (version :initform 1 :accessor lsp-document-version
            :documentation "Monotonically increasing document version.")
   (identity :initform (gensym "LSP-DOCUMENT-") :reader lsp-document-identity
             :documentation "Opaque open-document identity, independent of version reuse.")
   (push-report :initform      (make-instance 'lsp-diagnostic-report)
                :accessor      lsp-document-push-report
                :documentation "Latest published diagnostics for this version.")
   (pull-report :initform      (make-instance 'lsp-diagnostic-report)
                :accessor      lsp-document-pull-report
                :documentation "Latest pulled diagnostics for this version."))
  (:documentation "One synchronized file with independent push and pull diagnostic state."))

(defclass lsp-client ()
  ((configuration :initarg :configuration :reader lsp-client-configuration
                  :documentation "Trusted server launch configuration.")
   (root :initarg :root :reader lsp-client-root
         :documentation "Canonical project root inside the workspace.")
   (client-name :initarg :client-name :initform "cl-lsp" :reader lsp-client-name
                :documentation "Name advertised in initialize clientInfo.")
   (client-version :initarg :client-version :initform "0.1.0" :reader lsp-client-version
                   :documentation "Version advertised in initialize clientInfo.")
   (transport :initform nil :accessor lsp-client-transport
              :documentation "The external JSON-RPC transport, when started.")
   (session :initform (gensym "LSP-SESSION-") :accessor lsp-client-session
            :documentation "Opaque lifecycle identity, replaced whenever the client closes.")
   (capabilities :initform (json-object) :accessor lsp-client-capabilities
                 :documentation "Static capabilities returned by initialize.")
   (documents :initform (make-hash-table :test #'equal) :reader lsp-client-documents
              :documentation "File URIs mapped to synchronized documents.")
   (lock :initform (make-lock "LSP document state") :reader lsp-client-lock
         :documentation "Protects state shared with the notification thread."))
  (:documentation "One persistent language server for a project root."))

(defclass lsp-manager ()
  ((clients :initform (make-hash-table :test #'equal) :reader lsp-manager-clients
            :documentation "Project/server identities mapped to clients.")
   (closing-clients :initform nil :accessor lsp-manager-closing-clients
                    :documentation "Detached clients with cleanup still in progress.")
   (configurations :initform nil :accessor lsp-manager-configurations
                   :documentation "Validated user configuration, loaded lazily.")
   (loaded-p :initform nil :accessor lsp-manager-loaded-p
             :documentation "Whether configuration has been loaded.")
   (configuration-lock :initform      (make-recursive-lock "LSP configuration loading")
                       :reader        lsp-manager-configuration-lock
                       :documentation "Serializes configuration loaders without blocking shutdown.")
   (retired-p :initform nil :accessor lsp-manager-retired-p
              :documentation "Whether this manager has permanently stopped accepting work.")
   (client-name :initarg :client-name :initform "cl-lsp" :reader lsp-manager-client-name
                :documentation "Client name supplied to every managed server.")
   (client-version :initarg :client-version :initform "0.1.0" :reader lsp-manager-client-version
                   :documentation "Client version supplied to every managed server.")
   (lock :initform (make-recursive-lock "LSP manager state") :reader lsp-manager-lock
         :documentation "Protects lifecycle state, the pool and the configuration cache.")
   (operations-lock :initform      (make-recursive-lock "LSP manager operations")
                    :reader        lsp-manager-operations-lock
                    :documentation "Serializes document synchronization and queries independently of close.")
   (generation :initform (gensym "LSP-MANAGER-") :accessor lsp-manager-generation
               :documentation "Identity of the current pool, replaced on close or retirement."))
  (:documentation "Registry-owned lazy language server pool; contains no persistent process state."))

(-> lsp--seconds () real)
(defun lsp--seconds ()
  "Return monotonic time in seconds."
  (/ (get-internal-real-time) internal-time-units-per-second))

(-> lsp-position (string) json-object)
(defun lsp-position (text)
  "Return the zero-based UTF-16 position at the end of TEXT."
  (let ((line 0) (character 0))
    (loop for index below (length text)
          for value = (char text index)
          do (cond
               ((char= value #\Newline)
                (incf line) (setf character 0))
               ((char= value #\Return)
                (unless (and (< (1+ index) (length text))
                             (char= (char text (1+ index)) #\Newline))
                  (incf line) (setf character 0)))
               (t
                (incf character (if (> (char-code value) #xffff) 2 1)))))
    (json-object "line" line "character" character)))

(-> lsp--settings-section (json-object t) t)
(defun lsp--settings-section (settings section)
  "Return SECTION from SETTINGS, interpreting dotted configuration section names."
  (if (and (stringp section) (plusp (length section)))
      (or (json-get settings section)
          (reduce (lambda (value key)
                    (and (hash-table-p value) (json-get value key)))
                  (uiop:split-string section :separator ".")
                  :initial-value settings))
      settings))

(-> lsp-client--server-request (lsp-client string t) t)
(defun lsp-client--server-request (client method params)
  "Answer the small advertised client protocol without permitting server-driven edits."
  (cond
    ((string= method "workspace/configuration")
     (map 'vector
          (lambda (item)
            (lsp--settings-section
             (lsp-server-configuration-settings (lsp-client-configuration client))
             (and (hash-table-p item) (json-get item "section"))))
          (if (hash-table-p params) (or (json-get params "items") #()) #())))
    ((string= method "workspace/workspaceFolders")
     (vector (json-object "uri" (lsp-path-uri (lsp-client-root client))
                          "name" (file-namestring
                                  (directory-namestring (lsp-client-root client))))))
    ((string= method "workspace/applyEdit")
     (json-object "applied" (json-false)
                  "failureReason" "This client does not accept server-driven workspace edits."))
    ((member method '("window/workDoneProgress/create" "window/showMessageRequest")
             :test #'string=)
     nil)
    (t
     (error 'lsp-rpc-error :code -32601
            :message             (format nil "Unsupported language server request: ~A" method)))))

(-> lsp-client--publish-diagnostics
    (lsp-client json-object &key (:source (member :push :pull))) null)
(defun lsp-client--publish-diagnostics (client params &key (source ':push))
  "Replace only SOURCE's report for an open file, rejecting explicitly stale versions."
  (let ((uri     (json-get params "uri"))
        (version (json-get params "version"))
        (items   (json-get params "diagnostics")))
    (when (and (stringp uri) (vectorp items) (not (stringp items)))
      (with-lock-held ((lsp-client-lock client))
        (let ((document (gethash uri (lsp-client-documents client))))
          (when (and document
                     (or (null version)
                         (eql version (lsp-document-version document))))
            (let ((report (ecase source
                            (:push
                             (lsp-document-push-report document))
                            (:pull
                             (lsp-document-pull-report document)))))
              (setf (lsp-diagnostic-report-items report)
                    (subseq items 0 (min (length items) *lsp-maximum-diagnostics*))
                    (lsp-diagnostic-report-truncated-p report)
                    (> (length items) *lsp-maximum-diagnostics*)
                    (lsp-diagnostic-report-received-p report) t
                    (lsp-diagnostic-report-versioned-p report) (integerp version)
                    (lsp-diagnostic-report-received-at report) (lsp--seconds))))))))
  nil)

(-> lsp-client--notification (lsp-client string t) null)
(defun lsp-client--notification (client method params)
  "Handle bounded diagnostics; progress and window messages need no terminal output."
  (when (and (string= method "textDocument/publishDiagnostics") (hash-table-p params))
    (lsp-client--publish-diagnostics client params))
  nil)

(-> lsp-client--open (lsp-client) lsp-transport)
(defun lsp-client--open (client)
  "Attach the process before starting workers. The caller owns cleanup on failure."
  (let ((configuration (lsp-client-configuration client)))
    (setf (lsp-client-transport client)
          (lsp-transport--launch
           :command              (lsp-server-configuration-command configuration)
           :arguments            (lsp-server-configuration-arguments configuration)
           :directory            (lsp-client-root client)
           :request-handler      (lambda (method params)
                                   (lsp-client--server-request client method params))
           :notification-handler (lambda (method params)
                                   (lsp-client--notification client method params))))
    (lsp-transport--start-workers (lsp-client-transport client))))

(-> lsp-client--initialize (lsp-client) (values lsp-client &optional))
(defun lsp-client--initialize (client)
  "Negotiate capabilities and finish the startup handshake on the attached transport."
  (let* ((configuration  (lsp-client-configuration client))
         (root           (lsp-client-root client))
         (client-name    (lsp-client-name client))
         (client-version (lsp-client-version client))
         (transport      (lsp-client-transport client))
         (reply
           (lsp-transport-request
            transport "initialize"
            (json-object
                      "processId" nil
                      "clientInfo" (json-object "name" client-name "version" client-version)
                      "rootUri" (lsp-path-uri root)
                      "workspaceFolders" (vector (json-object "uri" (lsp-path-uri root)
                                                               "name" (namestring root)))
                      "capabilities"
                      (json-object
                       "general" (json-object "positionEncodings" (vector "utf-16"))
                       "workspace"
                       (json-object "configuration" t "workspaceFolders" t
                                    "applyEdit" (json-false)
                                    "workspaceEdit"
                                    (json-object "documentChanges" t
                                                 "resourceOperations" (vector "create" "rename" "delete")
                                                 "changeAnnotationSupport"
                                                 (json-object "groupsOnLabel" (json-false)))
                                    "fileOperations"
                                    (json-object "dynamicRegistration" (json-false) "willRename" t))
                       "textDocument"
                       (json-object
                        "synchronization" (json-object "didSave" t)
                        "publishDiagnostics" (json-object "versionSupport" t)
                        "diagnostic" (json-object "dynamicRegistration" (json-false))
                        "rename" (json-object "dynamicRegistration" (json-false)
                                              "prepareSupport" t "prepareSupportDefaultBehavior" 1
                                              "honorsChangeAnnotations" t)
                        "codeAction"
                        (json-object "dynamicRegistration" (json-false)
                                     "codeActionLiteralSupport"
                                     (json-object "codeActionKind"
                                                  (json-object "valueSet"
                                                               (vector "" "quickfix" "refactor"
                                                                       "source")))
                                     "isPreferredSupport" t "disabledSupport" t "dataSupport" t
                                     "resolveSupport" (json-object "properties" (vector "edit" "command"))
                                     "honorsChangeAnnotations" t)
                        "hover" (json-object "contentFormat" (vector "markdown" "plaintext"))))
                      "initializationOptions"
                      (lsp-server-configuration-initialization-options configuration))))
         (capabilities   (and (hash-table-p reply) (json-get reply "capabilities"))))
    (unless (json-object-p capabilities)
      (error 'lsp-protocol-error :field "capabilities"
             :message                   "Language server returned no initialize capabilities."))
    (unless (equal (json-get capabilities "positionEncoding" "utf-16") "utf-16")
      (error 'lsp-protocol-error :field "positionEncoding"
             :message                   "Language server did not negotiate UTF-16 positions."))
    (setf (lsp-client-capabilities client) capabilities)
    (lsp-transport-notify transport "initialized" (json-object))
    (lsp-transport-notify
     transport "workspace/didChangeConfiguration"
     (json-object "settings" (lsp-server-configuration-settings configuration))))
  client)

(-> lsp-client-start (lsp-server-configuration pathname
                      &key (:client-name string) (:client-version string)) lsp-client)
(defun lsp-client-start (configuration root &key (client-name "cl-lsp") (client-version "0.1.0"))
  "Start and initialize one configured server, closing partial startup if the caller unwinds."
  (let ((client      (make-instance 'lsp-client :configuration configuration :root root
                                               :client-name client-name :client-version client-version))
        (completed-p nil))
    (unwind-protect
         (progn
           (sb-sys:without-interrupts (lsp-client--open client))
           (lsp-client--initialize client)
           (setf completed-p t)
           client)
      (unless completed-p (lsp-client-close client)))))

(-> lsp-client-close (lsp-client &key (:detach-p boolean)) null)
(defun lsp-client-close (client &key detach-p)
  "Cancel and reap the server of CLIENT, or detach only inherited descriptors in a saver child."
  (let ((transport (lsp-client-transport client)))
    (when transport
      (if detach-p
          (progn
            (lsp-transport-detach transport)
            (setf (lsp-client-transport client) nil))
          ;; In-flight operations can still see the terminal transport condition.
          (lsp-transport-close transport))))
  (flet ((forget-documents ()
           (clrhash (lsp-client-documents client))
           (setf (lsp-client-session client) (gensym "LSP-SESSION-"))))
    (if detach-p
        (forget-documents)
        (with-lock-held ((lsp-client-lock client))
          (forget-documents))))
  nil)

(-> lsp-manager--release-clients (lsp-manager &key (:retire-p boolean) (:detach-p boolean)) null)
(defun lsp-manager--release-clients (manager &key retire-p detach-p)
  "Invalidate admitted work and take a snapshot of the clients to release.
If RETIRE-P is true, stop admitting work permanently. DETACH-P is for a saver
child only and uses no locks. Clean up the snapshot outside the state lock."
  (flet ((detach-clients ()
           (unless (lsp-manager-retired-p manager)
             (setf (lsp-manager-retired-p manager) retire-p
                   (lsp-manager-generation manager) (gensym "LSP-MANAGER-")
                   (lsp-manager-loaded-p manager) nil
                   (lsp-manager-configurations manager) nil))
           (maphash (lambda (key client)
                      (declare (ignore key))
                      (push client (lsp-manager-closing-clients manager)))
                    (lsp-manager-clients manager))
           (clrhash (lsp-manager-clients manager))
           (lsp-manager-closing-clients manager)))
    (if detach-p
        (progn
          (dolist (client (detach-clients))
            (lsp-client-close client :detach-p t))
          (setf (lsp-manager-closing-clients manager) nil))
        (let ((clients (with-recursive-lock-held ((lsp-manager-lock manager))
                         (detach-clients))))
          ;; A concurrent shutdown can also wait for these transports to reap.
          (dolist (client clients)
            (lsp-client-close client)
            (with-recursive-lock-held ((lsp-manager-lock manager))
              (setf (lsp-manager-closing-clients manager)
                    (remove client (lsp-manager-closing-clients manager) :test #'eq)))))))
  nil)

(-> lsp-manager-close (lsp-manager &key (:detach-p boolean)) null)
(defun lsp-manager-close (manager &key detach-p)
  "Cancel and release managed clients and invalidate the configuration cache.
A live manager may be used again after close. With DETACH-P, only detach
inherited resources in a saver child. Return NIL."
  (lsp-manager--release-clients manager :detach-p detach-p))

(-> lsp-manager-retire (lsp-manager) null)
(defun lsp-manager-retire (manager)
  "Permanently stop admitting work on MANAGER, cancel clients and reap their servers.
Retirement is idempotent. Return NIL after releasing the managed transports."
  (lsp-manager--release-clients manager :retire-p t))

(-> lsp-manager--check-active (lsp-manager) null)
(defun lsp-manager--check-active (manager)
  "Signal LSP-CANCELLED if MANAGER is retired. Hold the manager state lock."
  (when (lsp-manager-retired-p manager)
    (error 'lsp-cancelled :message "LSP manager retired."))
  nil)

(-> lsp-manager-check-active (lsp-manager) null)
(defun lsp-manager-check-active (manager)
  "Signal LSP-CANCELLED if MANAGER is retired. Otherwise, return NIL."
  (with-recursive-lock-held ((lsp-manager-lock manager))
    (lsp-manager--check-active manager)))

(-> lsp-manager--check-generation (lsp-manager symbol) null)
(defun lsp-manager--check-generation (manager generation)
  "Signal cancellation if GENERATION is no longer active. Hold the manager state lock."
  (lsp-manager--check-active manager)
  (unless (eq generation (lsp-manager-generation manager))
    (error 'lsp-cancelled :message "LSP manager closed."))
  nil)

(-> lsp-manager--client (lsp-manager lsp-server-configuration pathname
                           &key (:generation symbol)) (values lsp-client &optional))
(defun lsp-manager--client (manager configuration root &key generation)
  "Reuse or initialize one client for GENERATION. Hold the manager operations lock."
  (let ((key         (list (lsp-server-configuration-name configuration) (namestring root)))
        (client      nil)
        (completed-p nil))
    (unwind-protect
         (progn
            (let ((existing
                    (with-recursive-lock-held ((lsp-manager-lock manager))
                      (lsp-manager--check-generation manager generation)
                      (let* ((existing  (gethash key (lsp-manager-clients manager)))
                             (transport (and existing (lsp-client-transport existing))))
                        (when (and transport (lsp-transport-live-p transport))
                          (return-from lsp-manager--client existing))
                        existing))))
              (when existing (lsp-client-close existing)))
            (with-recursive-lock-held ((lsp-manager-lock manager))
              (lsp-manager--check-generation manager generation)
              (remhash key (lsp-manager-clients manager))
             (when (>= (hash-table-count (lsp-manager-clients manager)) *lsp-maximum-clients*)
               (error 'lsp-error :message "Language server limit reached; close clients before opening more."))
             (setf client (make-instance 'lsp-client
                                         :configuration configuration :root root
                                         :client-name    (lsp-manager-client-name manager)
                                         :client-version (lsp-manager-client-version manager)))
             (sb-sys:without-interrupts
               ;; Keep failed starts visible to shutdown until cleanup completes.
               (setf (gethash key (lsp-manager-clients manager)) client)
               (lsp-client--open client)))
           (lsp-client--initialize client)
           (with-recursive-lock-held ((lsp-manager-lock manager))
             (lsp-manager--check-generation manager generation)
             (setf completed-p t))
           client)
      (when (and client (not completed-p))
        (lsp-client-close client)
        (with-recursive-lock-held ((lsp-manager-lock manager))
          (when (eq client (gethash key (lsp-manager-clients manager)))
            (remhash key (lsp-manager-clients manager))))))))

(-> lsp-manager-client (lsp-manager lsp-server-configuration pathname) lsp-client)
(defun lsp-manager-client (manager configuration root)
  "Return a live client for CONFIGURATION and ROOT, restarting a dead process once.
Signal LSP-CANCELLED if MANAGER is retired or close invalidates this acquisition."
  (let ((generation (with-recursive-lock-held ((lsp-manager-lock manager))
                      (lsp-manager--check-active manager)
                      (lsp-manager-generation manager))))
    (with-recursive-lock-held ((lsp-manager-operations-lock manager))
      (lsp-manager--client manager configuration root :generation generation))))

(-> lsp--read-document (pathname) string)
(defun lsp--read-document (path)
  "Read a bounded UTF-8 source file for synchronization."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (when (> (file-length stream) *lsp-maximum-document-bytes*)
      (error 'lsp-error :message "File exceeds the language server document size limit.")))
  (let ((text (uiop:read-file-string path :external-format ':utf-8)))
    (when (or (> (length text) *lsp-maximum-document-bytes*) (find #\Null text))
      (error 'lsp-error :message "Language server input must be a bounded UTF-8 text file."))
    text))

(-> lsp-client--sync-options (lsp-client) (values integer boolean t))
(defun lsp-client--sync-options (client)
  "Return change kind, open/close support, and save options advertised by CLIENT."
  (let ((sync (json-get (lsp-client-capabilities client) "textDocumentSync")))
    (cond
      ((integerp sync)
       (values sync (plusp sync) nil))
      ((hash-table-p sync)
       (values (json-get sync "change" 0) (not (null (json-get sync "openClose")))
               (json-get sync "save")))
      (t
       (values 0 nil nil)))))

(-> lsp-client-sync (lsp-client pathname) lsp-document)
(defun lsp-client-sync (client path)
  "Synchronize PATH, invalidating diagnostics before sending changed content."
  (let* ((uri       (lsp-path-uri path))
         (text      (lsp--read-document path))
         (document nil) (old-text nil) (changed-p nil) (opened-p nil)
         (transport (lsp-client-transport client)))
    (with-lock-held ((lsp-client-lock client))
      (when transport
        (with-lock-held ((lsp-transport-lock transport))
          (lsp-transport--ensure-live transport)))
      (setf document (gethash uri (lsp-client-documents client)))
      (unless document
        (when (>= (hash-table-count (lsp-client-documents client)) *lsp-maximum-open-documents*)
          (error 'lsp-error :message "Open document limit reached; use lsp.restart to release documents."))
        (setf document (make-instance 'lsp-document :path path :text text)
              (gethash uri (lsp-client-documents client)) document
              opened-p t))
      (unless (string= text (lsp-document-text document))
        (setf old-text (lsp-document-text document)
              changed-p t
              (lsp-document-text document) text
              (lsp-document-push-report document) (make-instance 'lsp-diagnostic-report)
              (lsp-document-pull-report document) (make-instance 'lsp-diagnostic-report))
        (incf (lsp-document-version document))))
    (multiple-value-bind (kind open-close-p save) (lsp-client--sync-options client)
      (when (and opened-p open-close-p)
        (lsp-transport-notify
         transport "textDocument/didOpen"
         (json-object "textDocument"
                      (json-object "uri" uri "languageId"
                                   (lsp-server-configuration-language-id (lsp-client-configuration client))
                                   "version" (lsp-document-version document) "text" text))))
      (when (and changed-p (plusp kind))
        (let ((change (json-object "text" text)))
          (when (= kind 2)
            (setf (gethash "range" change)
                  (json-object "start" (json-object "line" 0 "character" 0)
                               "end" (lsp-position old-text))))
          (lsp-transport-notify
           transport "textDocument/didChange"
           (json-object "textDocument" (json-object "uri" uri "version" (lsp-document-version document))
                        "contentChanges" (vector change)))))
      (when (and (or opened-p changed-p) save)
        (let ((params (json-object "textDocument" (json-object "uri" uri))))
          (when (and (hash-table-p save) (json-get save "includeText"))
            (setf (gethash "text" params) text))
          (lsp-transport-notify transport "textDocument/didSave" params))))
    document))

(-> lsp-client-resync (lsp-client) null)
(defun lsp-client-resync (client)
  "Refresh open files before each query, including changes made through the shell."
  (let ((documents nil))
    (with-lock-held ((lsp-client-lock client))
      (maphash (lambda (uri document) (push (cons uri document) documents))
               (lsp-client-documents client)))
    (dolist (entry documents)
      (let ((path (lsp-document-path (rest entry))))
        (if (probe-file path)
            (lsp-client-sync client path)
            (progn
              (multiple-value-bind (kind open-close-p) (lsp-client--sync-options client)
                (declare (ignore kind))
                (when open-close-p
                  (lsp-transport-notify (lsp-client-transport client) "textDocument/didClose"
                                        (json-object "textDocument" (json-object "uri" (first entry))))))
              (with-lock-held ((lsp-client-lock client))
                (remhash (first entry) (lsp-client-documents client))))))))
  nil)

(-> lsp-diagnostic-report--state (lsp-diagnostic-report) string)
(defun lsp-diagnostic-report--state (report)
  "Describe freshness for one diagnostic source."
  (cond
    ((not (lsp-diagnostic-report-received-p report))
     "pending")
    ((lsp-diagnostic-report-versioned-p report)
     "received")
    (t
     "unversioned")))

(-> lsp-document-diagnostics (lsp-document) (values vector boolean))
(defun lsp-document-diagnostics (document)
  "Return the bounded union and truncation flag; the caller holds the client lock."
  (let* ((reports (list (lsp-document-push-report document) (lsp-document-pull-report document)))
         (items   (remove-duplicates
                   (concatenate 'vector (lsp-diagnostic-report-items (first reports))
                                        (lsp-diagnostic-report-items (second reports)))
                   :test #'equalp :from-end t)))
    (values (subseq items 0 (min (length items) *lsp-maximum-diagnostics*))
            (not (null (or (> (length items) *lsp-maximum-diagnostics*)
                           (some #'lsp-diagnostic-report-truncated-p reports)))))))

(-> lsp-document--diagnostic-snapshot (lsp-document boolean) json-object)
(defun lsp-document--diagnostic-snapshot (document pull-p)
  "Combine independent reports without treating an empty source as clearing another."
  (let* ((push-report (lsp-document-push-report document))
         (pull-report (lsp-document-pull-report document))
         (reports     (remove-if-not #'lsp-diagnostic-report-received-p
                                     (list push-report pull-report)))
         (versioned-p (and reports (every #'lsp-diagnostic-report-versioned-p reports))))
    (multiple-value-bind (items truncated-p) (lsp-document-diagnostics document)
      (json-object "uri" (lsp-path-uri (lsp-document-path document))
                   "version" (lsp-document-version document)
                   "state" (cond
                             ((null reports)
                              "pending")
                             (versioned-p
                              "received")
                             (t
                              "unversioned"))
                   "sources" (json-object "push" (lsp-diagnostic-report--state push-report)
                                          "pull" (if pull-p
                                                     (lsp-diagnostic-report--state pull-report)
                                                     "unsupported"))
                   "versioned" (if versioned-p t (json-false))
                   "truncated" (if truncated-p t (json-false))
                   "items" items))))

(-> lsp-client-diagnostics (lsp-client lsp-document &key (:wait-seconds real)) json-object)
(defun lsp-client-diagnostics (client document &key (wait-seconds 2))
  "Pull one report and wait for quiet push reports, retaining both diagnostic sources."
  (let ((pull-p    (not (null (json-get (lsp-client-capabilities client) "diagnosticProvider"))))
        (transport (lsp-client-transport client)))
    (when pull-p
      (let ((reply (lsp-transport-request
                    transport "textDocument/diagnostic"
                    (json-object "textDocument" (json-object "uri" (lsp-path-uri (lsp-document-path document)))))))
        ;; No previousResultId is sent: a full report is required for this snapshot.
        (unless (and (hash-table-p reply) (json-string= (json-get reply "kind") "full")
                     (vectorp (json-get reply "items")) (not (stringp (json-get reply "items"))))
          (error 'lsp-error :message "Language server returned no full diagnostic report."))
        (lsp-client--publish-diagnostics
         client (json-object "uri" (lsp-path-uri (lsp-document-path document))
                             "version" (lsp-document-version document)
                             "diagnostics" (json-get reply "items"))
         :source ':pull)))
    (let ((deadline (+ (lsp--seconds) wait-seconds)))
      (loop
        (with-lock-held ((lsp-client-lock client))
          (let ((reports (remove-if-not #'lsp-diagnostic-report-received-p
                                       (list (lsp-document-push-report document)
                                             (lsp-document-pull-report document)))))
            (when (or (>= (lsp--seconds) deadline)
                      (and reports
                           (every (lambda (report)
                                    (>= (- (lsp--seconds) (lsp-diagnostic-report-received-at report)) 0.15))
                                  reports)))
              (return (lsp-document--diagnostic-snapshot document pull-p)))))
        (when transport
          (with-lock-held ((lsp-transport-lock transport))
            (lsp-transport--ensure-live transport)))
        (sleep 0.02)))))
