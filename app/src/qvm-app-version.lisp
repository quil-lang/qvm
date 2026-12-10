;;;; qvm-app-version.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-app)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun system-version (system-designator)
    (let ((sys (asdf:find-system system-designator nil)))
      (if (and sys (slot-boundp sys 'asdf:version))
          (asdf:component-version sys)
          "unknown")))

  (defun git-hash (system)
    "Get the short git hash of the system SYSTEM."
    (let ((sys-path (namestring (asdf:system-source-directory system))))
      (multiple-value-bind (output err-output status)
          (uiop:run-program `("git" "-C" ,sys-path "rev-parse" "--short" "HEAD")
                            :output '(:string :stripped t)
                            :ignore-error-status t)
        (declare (ignore err-output))
        (if (not (zerop status))
            "unknown"
            output)))))

(eval-when (:compile-toplevel :load-toplevel)
  (alexandria:define-constant +QVM-VERSION+
      (system-version '#:qvm)
    :test #'string=
    :documentation "The version of the QVM itself.")

  (alexandria:define-constant +GIT-HASH+
      (git-hash '#:qvm-app)
    :test #'string=
    :documentation "The git hash of the QVM repo.")
  )

(declaim (special *logger*))

(defparameter *latest-release-url* "https://api.github.com/repos/quil-lang/qvm/releases/latest"
  "The URL of a JSON description of the latest QVM release.")

(defparameter *releases-page-url* "https://github.com/quil-lang/qvm/releases"
  "The URL of a page listing QVM releases.")

(defun query-latest-sdk-version (&key (proxy nil))
  "Get the version of the latest QVM release, or NIL if unavailable."
  (handler-case
      (let ((s (drakma:http-request *latest-release-url*
                                    :want-stream t
                                    :proxy proxy
                                    :additional-headers '(("Accept" . "application/vnd.github+json")))))
        (unwind-protect
             (let* ((p (yason:parse s))
                    (tag (and (hash-table-p p) (gethash "tag_name" p))))
               (when (stringp tag)
                 (string-left-trim "v" tag)))
          (close s)))
    (usocket:ns-error (condition)
      (cl-syslog:rfc-log (*logger* :warning "Encountered a name resolution error when fetching the latest QVM version. (~A)" condition)
        (:msgid "LOG0000"))
      nil)
    (usocket:socket-error (condition)
      (cl-syslog:rfc-log (*logger* :warning "Encountered a socket error when fetching the latest QVM version. (~A)" condition)
        (:msgid "LOG0000"))
      nil)
    (usocket:ns-try-again-condition (condition)
      (cl-syslog:rfc-log (*logger* :warning "Encountered EAGAIN when fetching the latest QVM version. Not retrying; just ignoring. (~A)" condition)
        (:msgid "LOG0000"))
      nil)
    (usocket:ns-condition (condition)
      (cl-syslog:rfc-log (*logger* :warning "Encountered a presumably benign socket condition that prohibits fetching the latest QVM version. Just ignoring. (~A)" condition)
        (:msgid "LOG0000"))
      nil)
    (error (condition)
      (cl-syslog:rfc-log (*logger* :warning "Encountered an error when fetching the latest QVM version. (~A)" condition)
        (:msgid "LOG0000"))
      nil)))

(defun sdk-update-available-p (current-version &key (proxy nil))
  "Test whether CURRENT-VERSION is older than the latest QVM release. Second value returned indicates the latest version."
  (let ((latest (query-latest-sdk-version :proxy proxy)))
    (values (and latest (uiop:version< current-version latest))
            latest)))

(defun asynchronously-indicate-update-availability (current-version &key (proxy nil))
  "Write to the logger the state of the software version (whether it's the latest, if there's an update, if an update couldn't be queried)."
  (bt:make-thread
   (lambda ()
     (multiple-value-bind (available? latest) (sdk-update-available-p current-version :proxy proxy)
       (cond
         ((null latest)
          ;; There was some kind of issue getting the version and a warning was already emitted.
          )
         ((not available?)
          (cl-syslog:rfc-log (*logger* :info "This is the latest version of the QVM.")
            (:msgid "LOG0001")))
         (available?
          (cl-syslog:rfc-log (*logger* :notice "An update is available to the QVM. You have version ~A. ~
Version ~A is available from ~A~%"
                                       +QVM-VERSION+ latest *releases-page-url*)
            (:msgid "LOG0001"))))))
   :name "Version Check"))
