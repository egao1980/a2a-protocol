(in-package #:a2a-protocol)

;;; Typed A2A errors + restarts. Wire still uses integer codes; handler-bind
;;; uses A2A-ERROR-REASON or a subclass instead of switching on -32001.

(defparameter *a2a-error-code-reasons*
  '((-32001 . :task-not-found)
    (-32002 . :not-cancelable)
    (-32003 . :push-not-supported)
    (-32004 . :unsupported)
    (-32005 . :content-type-not-supported)
    (-32006 . :invalid-response)
    (-32007 . :extended-card-not-configured)
    (-32008 . :extension-support-required)
    (-32009 . :version-not-supported)))

(defun a2a-code-reason (code)
  (or (cdr (assoc code *a2a-error-code-reasons*)) :unknown))

(defun a2a-reason-code (reason)
  (or (car (rassoc reason *a2a-error-code-reasons*)) -32603))

(define-condition a2a-error (error)
  ((message :initarg :message :reader a2a-error-message :initform "A2A error")
   (code :initarg :code :reader a2a-error-code :initform -32603)
   (data :initarg :data :reader a2a-error-data :initform nil)
   (reason :initarg :reason :reader a2a-error-reason :initform nil)
   (cause :initarg :cause :reader a2a-error-cause :initform nil))
  (:report (lambda (c s)
             (format s "~A~@[ [~A]~]" (a2a-error-message c) (a2a-error-code c)))))

(defmethod initialize-instance :after ((c a2a-error) &key)
  (unless (a2a-error-reason c)
    (setf (slot-value c 'reason) (a2a-code-reason (a2a-error-code c)))))

(define-condition a2a-task-not-found (a2a-error) ()
  (:default-initargs :code -32001 :reason :task-not-found))

(define-condition a2a-task-not-cancelable (a2a-error) ()
  (:default-initargs :code -32002 :reason :not-cancelable))

(define-condition a2a-push-not-supported (a2a-error) ()
  (:default-initargs :code -32003 :reason :push-not-supported))

(define-condition a2a-unsupported (a2a-error) ()
  (:default-initargs :code -32004 :reason :unsupported))

(define-condition a2a-content-type-not-supported (a2a-error) ()
  (:default-initargs :code -32005 :reason :content-type-not-supported))

(define-condition a2a-invalid-response (a2a-error) ()
  (:default-initargs :code -32006 :reason :invalid-response))

(define-condition a2a-extended-card-not-configured (a2a-error) ()
  (:default-initargs :code -32007 :reason :extended-card-not-configured))

(define-condition a2a-extension-support-required (a2a-error) ()
  (:default-initargs :code -32008 :reason :extension-support-required))

(define-condition a2a-version-not-supported (a2a-error) ()
  (:default-initargs :code -32009 :reason :version-not-supported))

(define-condition a2a-transport-error (a2a-error) ()
  (:default-initargs :reason :transport :message "A2A transport error")
  (:documentation
   "The request may not have reached the agent, or its answer was lost:
    connection refused or reset, timeout, a gateway's 502/503. A backend
    signals it with the transport's condition as :CAUSE. The one A2A error
    that A2A-RETRYABLE-P accepts by default."))

(defun a2a-reason-class (reason)
  (case reason
    (:task-not-found 'a2a-task-not-found)
    (:not-cancelable 'a2a-task-not-cancelable)
    (:push-not-supported 'a2a-push-not-supported)
    (:unsupported 'a2a-unsupported)
    (:content-type-not-supported 'a2a-content-type-not-supported)
    (:invalid-response 'a2a-invalid-response)
    (:extended-card-not-configured 'a2a-extended-card-not-configured)
    (:extension-support-required 'a2a-extension-support-required)
    (:version-not-supported 'a2a-version-not-supported)
    (:transport 'a2a-transport-error)
    (t 'a2a-error)))

(defun signal-a2a-error (&key message code data reason cause)
  (let* ((reason (or reason (and code (a2a-code-reason code)) :unknown))
         (code (or code (a2a-reason-code reason))))
    (error (a2a-reason-class reason)
           :message (or message "A2A error")
           :code code :data data :reason reason :cause cause)))

;;; --- restart helpers -------------------------------------------------------

(defun %read-replacement ()
  "Interactive argument of USE-VALUE: one form read from *QUERY-IO*, never
   evaluated (*READ-EVAL* is NIL, so #. is a reader error)."
  (format *query-io* "Value to use: ")
  (force-output *query-io*)
  (list (let ((*read-eval* nil))
          (read *query-io*))))

(defun call-with-a2a-restarts (thunk &key (retry t))
  "Call THUNK with USE-VALUE (return a supplied value instead) and, unless
   RETRY is NIL, RETRY (call THUNK again). Pass :RETRY NIL where a second
   call would repeat a side effect."
  (tagbody
    :retry
    (return-from call-with-a2a-restarts
      (restart-case (funcall thunk)
        (retry ()
          :report "Retry the A2A operation"
          :test (lambda (condition)
                  (declare (ignore condition))
                  retry)
          (go :retry))
        (use-value (value)
          :report "Use a supplied value instead"
          :interactive %read-replacement
          value)))))

(defmacro with-a2a-restarts (&body body)
  `(call-with-a2a-restarts (lambda () ,@body)))

(defun invoke-retry (&optional condition)
  (let ((r (find-restart 'retry condition)))
    (when r (invoke-restart r))))

(defun invoke-use-value (value &optional condition)
  (let ((r (find-restart 'use-value condition)))
    (when r (invoke-restart r value))))

(defgeneric a2a-retryable-p (condition)
  (:documentation
   "True when repeating the operation that signalled CONDITION may succeed:
    the request may not have arrived. Only A2A-TRANSPORT-ERROR by default; an
    answer from the agent (task not found, unsupported, ...) stays the same
    however often it is asked. A backend adds methods for the conditions of
    its transport.")
  (:method ((condition t)) nil)
  (:method ((condition a2a-transport-error)) t))

(defclass a2a-retry-policy ()
  ((max-attempts :initarg :max-attempts :reader a2a-retry-policy-max-attempts
                 :initform 3
                 :documentation "Calls in all, the first one included.")
   (delay :initarg :delay :reader a2a-retry-policy-delay :initform 0
          :documentation "Seconds to sleep before a retry: a real, or a function
   of the number of the attempt that just failed (1 for the first).")
   (retryable-p :initarg :retryable-p :reader a2a-retry-policy-retryable-p
                :initform 'a2a-retryable-p
                :documentation "Function of the condition: retry it?"))
  (:documentation "When WITH-AUTO-RETRY retries: how often, how soon, which errors."))

(defun make-a2a-retry-policy (&key (max-attempts 3) (delay 0)
                                (retryable-p 'a2a-retryable-p))
  "A retry policy: MAX-ATTEMPTS calls in all (default 3), DELAY seconds before
   each retry (a real, or a function of the failed attempt's number; default
   0), RETRYABLE-P a function of the condition (default A2A-RETRYABLE-P:
   transport errors only)."
  (check-type max-attempts (integer 1))
  (check-type delay (or (real 0) function symbol))
  (check-type retryable-p (or function symbol))
  (make-instance 'a2a-retry-policy :max-attempts max-attempts :delay delay
                                   :retryable-p retryable-p))

(defvar *a2a-retry-policy* (make-a2a-retry-policy)
  "The policy of WITH-AUTO-RETRY and AUTO-RETRY: three attempts, no delay,
   transport errors only. Bind it to change them.")

(defun %retry-delay (policy attempt)
  (let ((delay (a2a-retry-policy-delay policy)))
    (if (realp delay) delay (funcall delay attempt))))

(defun auto-retry (condition)
  "A HANDLER-BIND handler: invoke RETRY when it is there and CONDITION is
   retryable by *A2A-RETRY-POLICY*. It keeps no count, so on its own it
   retries a retryable error without limit; WITH-AUTO-RETRY counts."
  (when (and (find-restart 'retry condition)
             (funcall (a2a-retry-policy-retryable-p *a2a-retry-policy*) condition))
    (invoke-retry condition)))

(defun call-with-auto-retry (thunk &key (policy *a2a-retry-policy*))
  "Call THUNK under RETRY / USE-VALUE and retry it as POLICY says: an error
   its RETRYABLE-P accepts, after its DELAY, MAX-ATTEMPTS calls at most.
   Any other error, and the error of the last attempt, reaches the caller."
  (let ((attempt 1))
    (handler-bind
        ((error (lambda (condition)
                  (when (and (< attempt (a2a-retry-policy-max-attempts policy))
                             (find-restart 'retry condition)
                             (funcall (a2a-retry-policy-retryable-p policy)
                                      condition))
                    (let ((delay (%retry-delay policy attempt)))
                      (when (plusp delay)
                        (sleep delay)))
                    (incf attempt)
                    (invoke-retry condition)))))
      (call-with-a2a-restarts thunk))))

(defmacro with-auto-retry (&body body)
  "Run BODY, retrying it as *A2A-RETRY-POLICY* says (CALL-WITH-AUTO-RETRY)."
  `(call-with-auto-retry (lambda () ,@body)))
