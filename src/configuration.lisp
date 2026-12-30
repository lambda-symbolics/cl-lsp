(in-package #:cl-lsp)

(defclass lsp-server-configuration ()
  ((name :initarg :name :reader lsp-server-configuration-name :type string
         :documentation "Unique user-selected server name.")
   (command :initarg :command :reader lsp-server-configuration-command :type string
            :documentation "Trusted executable, resolved on the inherited PATH.")
   (arguments :initarg :arguments :initform nil :reader lsp-server-configuration-arguments :type list
              :documentation "Literal argv strings, without shell expansion.")
   (extensions :initarg :extensions :initform nil :reader lsp-configuration--extension-entries :type list
               :documentation "Handled filename suffixes, each a string or a (SUFFIX LANGUAGE-ID) list.")
   (language-id :initarg :language-id :reader lsp-server-configuration-language-id :type string
                :documentation "LSP language identifier for suffixes without their own.")
   (root-markers :initarg :root-markers :initform nil :reader lsp-server-configuration-root-markers :type list
                 :documentation "Literal marker filenames used for nearest project-root selection.")
   (initialization-options :initarg :initialization-options :initform nil
                           :reader lsp-server-configuration-initialization-options :type (option hash-table)
                           :documentation "Decoded initializationOptions object, or JSON null.")
   (settings :initarg :settings :initform (json-object) :reader lsp-server-configuration-settings :type hash-table
             :documentation "Decoded workspace configuration object.")
   (disabled-p :initarg :disabled-p :initform nil :reader lsp-server-configuration-disabled-p :type boolean
               :documentation "Whether this entry is excluded from automatic selection."))
  (:documentation "One strict declarative LSP server configuration."))

(-> lsp-server-configuration-extensions (lsp-server-configuration) list)
(defun lsp-server-configuration-extensions (configuration)
  "Return the filename suffixes CONFIGURATION handles."
  (mapcar (lambda (entry) (first (uiop:ensure-list entry)))
          (lsp-configuration--extension-entries configuration)))

(-> lsp-configuration--language-id (lsp-server-configuration pathname) string)
(defun lsp-configuration--language-id (configuration path)
  "Return the language identifier CONFIGURATION gives PATH."
  (or (loop for entry in (lsp-configuration--extension-entries configuration)
            for (extension language-id) = (uiop:ensure-list entry)
            when (uiop:string-suffix-p (namestring path) extension)
              return language-id)
      (lsp-server-configuration-language-id configuration)))
