(in-package #:cl-lsp)

;;;; -- Manager Observations and Configuration Cache --

(define-condition lsp-no-matching-server (lsp-error)
  ((path :initarg :path :reader lsp-no-matching-server-path
         :documentation "The source pathname without an enabled server."))
  (:documentation "No enabled language server handles a source pathname."))

(-> lsp-manager-configurations-load (lsp-manager function) list)
(defun lsp-manager-configurations-load (manager loader)
  "Cache LOADER's configurations, including NIL, until MANAGER closes.
A failed loader leaves the cache unloaded and may be retried. Signal LSP-CANCELLED
if MANAGER is retired or close invalidates this load."
  (let ((generation
          (with-recursive-lock-held ((lsp-manager-lock manager))
            (lsp-manager--check-active manager)
            (when (lsp-manager-loaded-p manager)
              (return-from lsp-manager-configurations-load (lsp-manager-configurations manager)))
            (lsp-manager-generation manager))))
    (with-recursive-lock-held ((lsp-manager-configuration-lock manager))
      (with-recursive-lock-held ((lsp-manager-lock manager))
        (lsp-manager--check-generation manager generation)
        (when (lsp-manager-loaded-p manager)
          (return-from lsp-manager-configurations-load (lsp-manager-configurations manager))))
      (let ((configurations (funcall loader)))
        (with-recursive-lock-held ((lsp-manager-lock manager))
          (lsp-manager--check-generation manager generation)
          (setf (lsp-manager-loaded-p manager) t
                (lsp-manager-configurations manager) configurations))))))

(-> lsp-manager-status (lsp-manager) list)
(defun lsp-manager-status (manager)
  "Return configurations and client observations without loading or starting servers.
The plist contains :LOADED-P, a copied :CONFIGURATIONS list, and :CLIENTS rows
with :SERVER, :ROOT and :LIVE-P. No mutable manager collection is returned.
Signal LSP-CANCELLED if MANAGER is retired."
  (with-recursive-lock-held ((lsp-manager-lock manager))
    (lsp-manager--check-active manager)
    (let ((clients nil))
      (maphash (lambda (key client)
                 (declare (ignore key))
                 (let ((transport (lsp-client-transport client)))
                   (push (list :server (copy-seq (lsp-server-configuration-name
                                                  (lsp-client-configuration client)))
                               :root   (lsp-client-root client)
                               :live-p (and transport (lsp-transport-live-p transport) t))
                         clients)))
               (lsp-manager-clients manager))
      (list :loaded-p       (lsp-manager-loaded-p manager)
            :configurations (copy-list (lsp-manager-configurations manager))
            :clients        (nreverse clients)))))
