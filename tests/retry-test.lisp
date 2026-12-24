(in-package #:a2a-protocol/tests)

;;; #23: RETRY only around a remote backend, a bounded WITH-AUTO-RETRY, a safe
;;; interactive USE-VALUE, and a handler's error kept on the failed task.

(defclass scripted-backend (a2a-protocol:a2a-backend)
  ((calls :initform 0 :accessor scripted-calls)
   (script :initarg :script :accessor scripted-script
           :documentation "Function of the call number: signals, or returns the task id to answer with."))
  (:documentation "A remote backend's stand-in: GET-TASK runs SCRIPT."))

(defmethod a2a-protocol:get-task ((backend scripted-backend) task-id &key history-length)
  (declare (ignore history-length))
  (funcall (scripted-script backend) (incf (scripted-calls backend)))
  (a2a-protocol:make-a2a-task :id task-id))

(defun %not-found ()
  (a2a-protocol:signal-a2a-error
   :message "task not found" :code a2a-protocol:+a2a-error-task-not-found+))

(defun %failing-agent (signal-fn &rest options)
  "An agent whose handler counts its calls in the returned cell, then calls SIGNAL-FN."
  (let ((calls (list 0)))
    (values (apply #'a2a-protocol:make-a2a-agent
                   :handler (lambda (agent message task &key)
                              (declare (ignore agent message task))
                              (incf (first calls))
                              (funcall signal-fn))
                   options)
            calls)))

(defun %task-count (agent)
  (length (getf (a2a-protocol:list-tasks agent) :tasks)))

(deftest local-send-offers-no-retry
  (multiple-value-bind (agent calls)
      (%failing-agent (lambda () (a2a-protocol:signal-a2a-error :message "nope")))
    (let ((retry :unseen))
      (handler-case
          (handler-bind ((a2a-protocol:a2a-error
                           (lambda (c)
                             (setf retry (and (find-restart 'a2a-protocol:retry c) t))
                             ;; A policy that retries once: must find nothing to invoke.
                             (when (< (first calls) 2)
                               (a2a-protocol:invoke-retry c)))))
            (a2a-protocol:send-message
             agent (a2a-protocol:make-a2a-message :text "x")))
        (a2a-protocol:a2a-error () nil))
      (ok (null retry) "no RETRY restart around a local send")
      (ok (eql 1 (first calls)) "the handler ran once")
      (ok (eql 1 (%task-count agent)) "one task, not two"))))

(deftest remote-call-offers-retry
  (let ((backend (make-instance 'scripted-backend
                                :script (lambda (n) (when (< n 3) (%not-found)))))
        (task nil))
    (handler-bind ((a2a-protocol:a2a-error #'a2a-protocol:invoke-retry))
      (setf task (a2a-protocol:get-task backend "t1")))
    (ok (equal "t1" (a2a-protocol:a2a-task-id task)))
    (ok (eql 3 (scripted-calls backend)))))

(deftest local-agent-keeps-use-value
  (ok (null (a2a-protocol:a2a-backend-retryable-p (%echo-agent))))
  (ok (a2a-protocol:a2a-backend-retryable-p
       (make-instance 'scripted-backend :script #'identity)))
  (let ((task (handler-bind ((a2a-protocol:a2a-task-not-found
                               (lambda (c)
                                 (use-value (a2a-protocol:make-a2a-task :id "supplied") c))))
                (a2a-protocol:get-task (%echo-agent) "missing"))))
    (ok (equal "supplied" (a2a-protocol:a2a-task-id task)))))

(deftest auto-retry-stops-on-a-persistent-error
  (let* ((runaway nil)
         (backend (make-instance
                   'scripted-backend
                   :script (lambda (n)
                             (when (>= n 50)
                               (setf runaway t)
                               (throw 'runaway nil))
                             (%not-found))))
         (seen nil))
    (catch 'runaway
      (handler-case (a2a-protocol:with-auto-retry
                      (a2a-protocol:get-task backend "gone"))
        (a2a-protocol:a2a-task-not-found (c) (setf seen c))))
    (ok (not runaway) "did not loop")
    (ok (typep seen 'a2a-protocol:a2a-task-not-found) "the error reaches the caller")
    (ok (eql 1 (scripted-calls backend)) "task-not-found is not retried")))

(defun %transport-down ()
  (error 'a2a-protocol:a2a-transport-error :message "connection refused"))

(deftest auto-retry-gives-up-after-the-policy-attempts
  (testing "default policy: three attempts, then the last error"
    (let ((backend (make-instance 'scripted-backend
                                  :script (lambda (n) (declare (ignore n)) (%transport-down))))
          (seen nil))
      (handler-case (a2a-protocol:with-auto-retry
                      (a2a-protocol:get-task backend "t1"))
        (a2a-protocol:a2a-transport-error (c) (setf seen c)))
      (ok (typep seen 'a2a-protocol:a2a-transport-error))
      (ok (eq :transport (a2a-protocol:a2a-error-reason seen)))
      (ok (eql 3 (scripted-calls backend)))))
  (testing "a transport error that clears is retried to success"
    (let* ((backend (make-instance 'scripted-backend
                                   :script (lambda (n) (when (< n 3) (%transport-down)))))
           (task (a2a-protocol:with-auto-retry
                   (a2a-protocol:get-task backend "t1"))))
      (ok (equal "t1" (a2a-protocol:a2a-task-id task)))
      (ok (eql 3 (scripted-calls backend)))))
  (testing "a bound policy: attempts, delay per failed attempt, predicate"
    (let* ((backend (make-instance 'scripted-backend
                                   :script (lambda (n) (declare (ignore n)) (%not-found))))
           (delays nil)
           (a2a-protocol:*a2a-retry-policy*
             (a2a-protocol:make-a2a-retry-policy
              :max-attempts 5
              :delay (lambda (attempt) (push attempt delays) 0)
              :retryable-p (lambda (c) (typep c 'a2a-protocol:a2a-task-not-found))))
           (seen nil))
      (handler-case (a2a-protocol:with-auto-retry
                      (a2a-protocol:get-task backend "gone"))
        (a2a-protocol:a2a-task-not-found (c) (setf seen c)))
      (ok seen)
      (ok (eql 5 (scripted-calls backend)))
      (ok (equal '(4 3 2 1) delays))))
  (testing "an explicit policy; a non-A2A condition the predicate accepts"
    (let ((calls 0))
      (ok (eq :done
              (a2a-protocol:call-with-auto-retry
               (lambda ()
                 (when (< (incf calls) 2)
                   (error "flaky"))
                 :done)
               :policy (a2a-protocol:make-a2a-retry-policy
                        :max-attempts 2 :retryable-p (constantly t)))))
      (ok (eql 2 calls))))
  (testing "policy arguments are checked"
    (ok (signals (a2a-protocol:make-a2a-retry-policy :max-attempts 0) 'type-error))))

(defvar *read-eval-probe* nil)

(deftest interactive-use-value-does-not-evaluate
  (let ((*read-eval-probe* nil)
        (refused nil))
    (handler-case
        (handler-bind ((a2a-protocol:a2a-error
                         (lambda (c)
                           (let ((*query-io*
                                   (make-two-way-stream
                                    (make-string-input-stream
                                     "#.(setf a2a-protocol/tests::*read-eval-probe* t)")
                                    (make-broadcast-stream))))
                             (invoke-restart-interactively (find-restart 'use-value c))))))
          (a2a-protocol:get-task (%echo-agent) "missing"))
      (reader-error () (setf refused t)))
    (ok (null *read-eval-probe*) "#. was not evaluated")
    (ok refused "the reader refused #.")))

;;; A handler's error: the task goes failed and says why, in every mode.

(defun %failed-with-text-p (agent id text)
  (let* ((status (a2a-protocol:a2a-task-status (a2a-protocol:get-task agent id)))
         (message (a2a-protocol:task-status-message status)))
    (and (eq :failed (a2a-protocol:task-status-state status))
         message
         (search text (a2a-protocol:message-text message))
         t)))

(defun %boom () (error "boom ~a" 42))

(deftest handler-error-fails-the-task-blocking
  (let ((agent (%failing-agent #'%boom))
        (message (a2a-protocol:make-a2a-message :text "x"))
        (seen nil))
    (handler-case (a2a-protocol:send-message agent message)
      (simple-error (c) (setf seen c)))
    (ok seen "the error still reaches a blocking caller")
    (ok (%failed-with-text-p agent (a2a-protocol:a2a-message-task-id message) "boom 42"))))

(deftest handler-error-fails-the-task-streaming
  (let ((agent (%failing-agent #'%boom))
        (message (a2a-protocol:make-a2a-message :text "x"))
        (seen nil))
    (handler-case (a2a-protocol:stream-message agent message)
      (simple-error (c) (setf seen c)))
    (ok seen "the error still reaches a streaming caller")
    (ok (%failed-with-text-p agent (a2a-protocol:a2a-message-task-id message) "boom 42"))))

(deftest handler-error-fails-the-task-background
  (let* ((agent (%failing-agent #'%boom :executor #'funcall))
         (message (a2a-protocol:make-a2a-message :text "x"))
         (snapshot (handler-bind ((warning #'muffle-warning))
                     (a2a-protocol:send-message agent message :blocking nil))))
    (ok (eq :submitted (a2a-protocol:a2a-task-state snapshot)))
    (ok (%failed-with-text-p agent (a2a-protocol:a2a-task-id snapshot) "boom 42"))))

(deftest handler-error-is-on-the-wire
  (let* ((agent (%failing-agent #'%boom :executor #'funcall))
         (id (%task-id-of (handler-bind ((warning #'muffle-warning))
                            (a2a-protocol:dispatch-a2a-method
                             agent "SendMessage"
                             (%send-params "x" :return-immediately t)))))
         (status (gethash "status" (a2a-protocol:dispatch-a2a-method
                                    agent "GetTask"
                                    (a2a-protocol:json-object "id" id))))
         (part (elt (gethash "parts" (gethash "message" status)) 0)))
    (ok (equal "TASK_STATE_FAILED" (gethash "state" status)))
    (ok (search "boom 42" (gethash "text" part)))))

(deftest background-failure-warns
  (let ((agent (%failing-agent #'%boom :executor #'funcall))
        (warned nil))
    (handler-bind ((warning (lambda (w)
                              (setf warned (princ-to-string w))
                              (muffle-warning w))))
      (a2a-protocol:send-message
       agent (a2a-protocol:make-a2a-message :text "x") :blocking nil))
    (ok (and warned (search "boom 42" warned)))))

(deftest handler-error-takes-a-replacement-result
  (multiple-value-bind (agent calls) (%failing-agent #'%boom)
    (let* ((message (a2a-protocol:make-a2a-message :text "x"))
           (result (handler-bind
                       ((simple-error
                          (lambda (c)
                            (use-value (a2a-protocol:make-a2a-message
                                        :role :agent :text "fallback")
                                       c))))
                     (a2a-protocol:send-message agent message))))
      (ok (equal "fallback" (a2a-protocol:message-text result)))
      (ok (eql 1 (first calls)))
      (ok (not (eq :failed
                   (a2a-protocol:a2a-task-state
                    (a2a-protocol:get-task
                     agent (a2a-protocol:a2a-message-task-id message)))))
          "a handled error does not fail the task"))))

(deftest handler-a2a-error-is-an-answer-not-a-crash
  (let ((agent (%failing-agent
                (lambda ()
                  (a2a-protocol:signal-a2a-error
                   :message "text only"
                   :code a2a-protocol:+a2a-error-content-type-not-supported+))))
        (message (a2a-protocol:make-a2a-message :text "x")))
    (ok (signals (a2a-protocol:send-message agent message)
                 'a2a-protocol:a2a-content-type-not-supported))
    (ok (eq :submitted
            (a2a-protocol:a2a-task-state
             (a2a-protocol:get-task
              agent (a2a-protocol:a2a-message-task-id message)))))))

(deftest unimplemented-operation-signals-a2a-error
  (let ((backend (make-instance 'scripted-backend :script #'identity)))
    (ok (signals (a2a-protocol:cancel-task backend "t1") 'a2a-protocol:a2a-error))
    (ok (signals (a2a-protocol:list-tasks backend) 'a2a-protocol:a2a-error))))

(deftest-parametrize operations-are-documented
    ((name)
     ('a2a-protocol:fetch-agent-card)
     ('a2a-protocol:serve-agent-card)
     ('a2a-protocol:send-message)
     ('a2a-protocol:stream-message)
     ('a2a-protocol:get-task)
     ('a2a-protocol:list-tasks)
     ('a2a-protocol:cancel-task)
     ('a2a-protocol:resubscribe-task))
  (ok (plusp (length (documentation name 'function)))))
