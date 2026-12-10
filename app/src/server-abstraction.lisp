;;;; server-abstraction.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-app)

(defclass server-request (tbnl:request)
  ()
  (:documentation "A request to the QVM server, whose body is checked before it's read."))

(defclass vhost (tbnl:acceptor)
  ((dispatch-table
    :initform '()
    :accessor dispatch-table
    :documentation "List of dispatch functions"))
  (:default-initargs
   :address (error "Host address must be specified.")
   :document-root nil
   :error-template-directory nil
   :persistent-connections-p t
   :request-class 'server-request
   ;; Request bodies must declare their length, so that it can be
   ;; checked before they're read.
   :input-chunking-p nil))

(defmethod tbnl:acceptor-persistent-connections-p ((acceptor vhost))
  ;; The unread body of a refused request would be taken for the next
  ;; request, so its connection is closed.
  (and (call-next-method)
       (not (and (boundp 'tbnl:*request*)
                 tbnl:*request*
                 (tbnl:aux-request-value 'body-refused tbnl:*request*)))))

(defmethod tbnl:process-connection :around ((acceptor vhost) socket)
  (declare (ignore socket))
  ;; Running out of memory or stack isn't an ERROR, so Hunchentoot
  ;; doesn't handle it. Without a debugger, it would end the process.
  (handler-case (call-next-method)
    (storage-condition (c)
      (format-log :err "Closed a connection after running out of resources: ~A" c))))

(defun check-request-body (request)
  "Refuse the body of REQUEST without reading it, unless it's the body of a POST request that can be handled. Return the status code and message of the response to a request that's refused as a whole, or NIL."
  (let ((length (tbnl:header-in :content-length request)))
    (flet ((refuse (&optional status-code format-control &rest format-arguments)
             ;; Hunchentoot reads the whole body into memory before
             ;; it responds, even with an error, unless it has a
             ;; stream to read the body from instead.
             (tbnl:raw-post-data :request request :want-stream t)
             (setf (tbnl:aux-request-value 'body-refused request) t)
             (and status-code
                  (values status-code (apply #'format nil format-control format-arguments)))))
      (cond
        ;; Only POST requests are handled, and so have their bodies
        ;; read. A request whose target is malformed already has an
        ;; error status.
        ((or (not (eq ':post (tbnl:request-method request)))
             (/= tbnl:+http-ok+ (tbnl:return-code*)))
         (when (and length (string/= length "0"))
           (refuse))
         nil)
        ((null length)
         (refuse tbnl:+http-length-required+ "A request must have a Content-Length."))
        ((not (and (plusp (length length))
                   (every #'digit-char-p length)))
         (refuse tbnl:+http-bad-request+ "The Content-Length ~S is invalid." length))
        ((> (parse-integer length) *max-request-octets*)
         (refuse tbnl:+http-request-entity-too-large+
                 "A request must have a Content-Length of at most ~D octets."
                 *max-request-octets*))
        (t
         nil)))))

(defmethod tbnl:process-request :before ((request server-request))
  ;; A request with an error status isn't dispatched to a handler.
  (multiple-value-bind (status-code message) (check-request-body request)
    (when status-code
      (setf (tbnl:return-code*) status-code
            (tbnl:aux-request-value 'refusal request) message))))

(defmethod tbnl:acceptor-status-message ((acceptor vhost) http-status-code &key error &allow-other-keys)
  ;; Errors are reported as JSON. The descriptions of internal errors
  ;; are only reported in debug mode; otherwise they're only logged.
  (cond
    ((<= 400 http-status-code)
     (setf (tbnl:content-type*) "application/json; charset=utf-8")
     (error-json
      (cond
        ((/= http-status-code tbnl:+http-internal-server-error+)
         (or (tbnl:aux-request-value 'refusal)
             (tbnl:reason-phrase http-status-code)))
        ((and *debug* error)
         error)
        (t
         "An internal error occurred. The server log has the details."))))
    (t
     (call-next-method))))
(defmethod tbnl:acceptor-log-access ((acceptor vhost) &key return-code)
  (with-locked-log ()
    (cl-syslog:format-log *logger* ':info
                          "~:[-~@[ (~A)~]~;~:*~A~@[ (~A)~]~] ~:[-~;~:*~A~] [~A] \"~A ~A~@[?~A~] ~
                          ~A\" ~D ~:[-~;~:*~D~] \"~:[-~;~:*~A~]\" \"~:[-~;~:*~A~]\"~%"
                          (tbnl::remote-addr*)
                          (tbnl::header-in* :x-forwarded-for)
                          (tbnl::authorization)
                          (tbnl::iso-time)
                          (tbnl::request-method*)
                          (tbnl::script-name*)
                          (tbnl::query-string*)
                          (tbnl::server-protocol*)
                          return-code
                          (tbnl::content-length*)
                          (tbnl::referer)
                          (tbnl::user-agent))))

(defmethod tbnl:acceptor-log-message ((acceptor vhost) log-level format-string &rest format-arguments)
  (with-locked-log ()
    (cl-syslog:format-log *logger* ':err
                          "[~A~@[ [~A]~]] ~?~%"
                          (tbnl::iso-time) log-level
                          format-string format-arguments)))

(defun create-prefix/method-dispatcher (prefix method handler)
  "Creates a request dispatch function which will dispatch to the
function denoted by HANDLER if the file name of the current request
starts with the string PREFIX."
  (lambda (request)
    (and (eq method (tbnl:request-method request))
         (let ((mismatch (mismatch (tbnl:script-name request) prefix
                                   :test #'char=)))
           (and (or (null mismatch)
                    (>= mismatch (length prefix)))
                handler)))))


(defmethod tbnl:acceptor-dispatch-request ((vhost vhost) request)
  ;; try REQUEST on each dispatcher in turn

  (mapc (lambda (dispatcher)
          (let ((handler (funcall dispatcher request)))
            (when handler               ; Handler found. FUNCALL it and return result
              (return-from tbnl:acceptor-dispatch-request (funcall handler request)))))
        (dispatch-table vhost))
  (call-next-method))
