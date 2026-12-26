(in-package #:a2a-protocol/tests)

(defun %echo-agent ()
  (a2a-protocol:make-a2a-agent :name "echo"))

(defun %wired ()
  (let* ((agent (%echo-agent))
         (transport (rpc-backend-inprocess:make-inprocess-rpc-transport)))
    (a2a-protocol:serve-a2a agent :transport transport)
    (values agent transport)))

(defun %artifact-text (task)
  (a2a-protocol:a2a-part-text
   (first (a2a-protocol:a2a-artifact-parts
           (first (a2a-protocol:a2a-task-artifacts task))))))

(deftest classes-exist
  (ok (find-class 'a2a-protocol:agent-card))
  (ok (find-class 'a2a-protocol:a2a-task))
  (ok (find-class 'a2a-protocol:a2a-backend))
  (ok (find-class 'a2a-protocol:a2a-agent))
  (ok (equal "1.0" a2a-protocol:+a2a-protocol-version+))
  (ok (equal -32001 a2a-protocol:+a2a-error-task-not-found+))
  (ok (equal -32009 a2a-protocol:+a2a-error-version-not-supported+)))

(deftest make-id-is-csprng-uuid
  (testing "prefixed UUIDv7 drawn from secrets-protocol, not CL RANDOM"
    (let ((id (a2a-protocol:make-id "task")))
      (ok (= (length id) (+ 5 36)))
      (ok (string= "task-" id :end2 5))
      (ok (char= #\7 (char id (+ 5 14))))))
  (testing "ids do not depend on *random-state*"
    (let* ((state (make-random-state nil))
           (a (let ((*random-state* (make-random-state state)))
                (a2a-protocol:make-id)))
           (b (let ((*random-state* (make-random-state state)))
               (a2a-protocol:make-id))))
      (ok (= 36 (length a)))
      (ng (string= a b))))
  (testing "1000 ids are distinct"
    (let ((seen (make-hash-table :test #'equal)))
      (dotimes (i 1000) (setf (gethash (a2a-protocol:make-id) seen) t))
      (ok (= 1000 (hash-table-count seen))))))

(deftest-parametrize task-state-roundtrip
    ((lisp wire)
     (:submitted "TASK_STATE_SUBMITTED")
     (:working "TASK_STATE_WORKING")
     (:completed "TASK_STATE_COMPLETED")
     (:failed "TASK_STATE_FAILED")
     (:canceled "TASK_STATE_CANCELED")
     (:rejected "TASK_STATE_REJECTED")
     (:input-required "TASK_STATE_INPUT_REQUIRED")
     (:auth-required "TASK_STATE_AUTH_REQUIRED"))
  (ok (equal wire (a2a-protocol:task-state-to-wire lisp)))
  (ok (eq lisp (a2a-protocol:task-state-from-wire wire))))

(deftest task-state-short-names
  (ok (eq :completed (a2a-protocol:task-state-from-wire "completed")))
  (ok (eq :canceled (a2a-protocol:task-state-from-wire "cancelled")))
  (ok (eq :input-required (a2a-protocol:task-state-from-wire "input_required"))))

(deftest role-roundtrip
  (ok (equal "ROLE_USER" (a2a-protocol:role-to-wire :user)))
  (ok (equal "ROLE_AGENT" (a2a-protocol:role-to-wire :agent)))
  (ok (eq :user (a2a-protocol:role-from-wire "ROLE_USER")))
  (ok (eq :agent (a2a-protocol:role-from-wire "agent"))))

(deftest-parametrize wire-enums-do-not-intern
    ((fn probe)
     (#'a2a-protocol:role-from-wire "zz-a2a-role-probe-1")
     (#'a2a-protocol:task-state-from-wire "zz_a2a_state_probe_2"))
  (ok (signals (funcall fn probe) 'a2a-protocol:a2a-error))
  (ok (null (find-symbol (string-upcase (substitute #\- #\_ probe)) :keyword))))

(deftest dispatch-does-not-intern-wire-enums
  (let ((agent (%echo-agent)))
    (ok (signals (a2a-protocol:dispatch-a2a-method
                  agent "SendMessage"
                  (a2a-protocol:json-object
                   "message" (a2a-protocol:json-object
                              "messageId" "m" "role" "zz-a2a-role-probe-3"
                              "parts" #())))
                 'a2a-protocol:a2a-error))
    (ok (signals (a2a-protocol:dispatch-a2a-method
                  agent "ListTasks"
                  (a2a-protocol:json-object "status" "zz_a2a_state_probe_4"))
                 'a2a-protocol:a2a-error))
    (ok (null (find-symbol "ZZ-A2A-ROLE-PROBE-3" :keyword)))
    (ok (null (find-symbol "ZZ-A2A-STATE-PROBE-4" :keyword)))))

(deftest message-json-roundtrip
  (let* ((msg (a2a-protocol:make-a2a-message
               :role :user :text "hi" :message-id "msg-1"))
         (decoded (a2a-protocol:decode-message (a2a-protocol:encode-message msg))))
    (ok (equal "msg-1" (a2a-protocol:a2a-message-id decoded)))
    (ok (eq :user (a2a-protocol:a2a-message-role decoded)))
    (ok (equal "hi" (a2a-protocol:message-text decoded)))))

(deftest card-json-roundtrip
  (let* ((card (a2a-protocol:make-agent-card
                :name "Recipe"
                :description "cooks"
                :supported-interfaces
                (list (a2a-protocol:make-agent-interface "https://example.com/a2a"
                                                         :protocol-binding "JSONRPC"))
                :skills (list (a2a-protocol:make-agent-skill "echo" :name "Echo"))))
         (decoded (a2a-protocol:decode-agent-card
                   (a2a-protocol:decode-json
                    (a2a-protocol:encode-json (a2a-protocol:encode-agent-card card))))))
    (ok (equal "Recipe" (a2a-protocol:agent-card-name decoded)))
    (ok (equal "https://example.com/a2a"
               (a2a-protocol:agent-interface-url
                (first (a2a-protocol:agent-card-supported-interfaces decoded)))))
    (ok (equal "echo" (a2a-protocol:agent-skill-id
                       (first (a2a-protocol:agent-card-skills decoded)))))))

(deftest local-echo-send
  (let* ((agent (%echo-agent))
         (result (a2a-protocol:send-message
                  agent (a2a-protocol:make-a2a-message :text "pong"))))
    (ok (typep result 'a2a-protocol:a2a-task))
    (ok (eq :completed (a2a-protocol:a2a-task-state result)))
    (ok (equal "pong" (%artifact-text result)))))

(deftest dispatch-send-and-get
  (let* ((agent (%echo-agent))
         (params (a2a-protocol:json-object
                  "message" (a2a-protocol:encode-message
                             (a2a-protocol:make-a2a-message :text "hi"))))
         (sent (a2a-protocol:dispatch-a2a-method agent "SendMessage" params))
         (task (a2a-protocol:decode-send-result sent)))
    (ok (hash-table-p (gethash "task" sent)))
    (ok (eq :completed (a2a-protocol:a2a-task-state task)))
    (ok (equal "hi" (%artifact-text task)))
    (let ((got (a2a-protocol:dispatch-a2a-method
                agent "GetTask"
                (a2a-protocol:json-object "id" (a2a-protocol:a2a-task-id task)))))
      (ok (equal (a2a-protocol:a2a-task-id task) (gethash "id" got)))
      (ok (equal "TASK_STATE_COMPLETED"
                 (gethash "state" (gethash "status" got)))))))

(deftest dispatch-slash-alias
  (let* ((agent (%echo-agent))
         (sent (a2a-protocol:dispatch-a2a-method
                agent "message/send"
                (a2a-protocol:json-object
                 "message" (a2a-protocol:encode-message
                            (a2a-protocol:make-a2a-message :text "alias")))))
         (task (a2a-protocol:decode-send-result sent)))
    (ok (equal "alias" (%artifact-text task)))))

(deftest cancel-and-errors
  (let ((agent (a2a-protocol:make-a2a-agent
                ;; Hold the background run so the task stays submitted.
                :executor (lambda (thunk) (declare (ignore thunk))))))
    (ok (signals (a2a-protocol:dispatch-a2a-method
                  agent "GetTask" (a2a-protocol:json-object "id" "missing"))
                 'a2a-protocol:a2a-error))
    (let* ((task (a2a-protocol:send-message
                  agent (a2a-protocol:make-a2a-message :text "x") :blocking nil)))
      (ok (eq :submitted (a2a-protocol:a2a-task-state task)))
      (let ((canceled (a2a-protocol:cancel-task agent (a2a-protocol:a2a-task-id task))))
        (ok (eq :canceled (a2a-protocol:a2a-task-state canceled))))
      (ok (signals (a2a-protocol:cancel-task agent (a2a-protocol:a2a-task-id task))
                   'a2a-protocol:a2a-error)))))

(deftest list-tasks-and-extended-card
  (let ((agent (%echo-agent)))
    (a2a-protocol:send-message agent (a2a-protocol:make-a2a-message :text "a"))
    (a2a-protocol:send-message agent (a2a-protocol:make-a2a-message :text "b"))
    (let ((listed (a2a-protocol:dispatch-a2a-method agent "ListTasks"
                                                    (a2a-protocol:json-object))))
      (ok (eql 2 (gethash "totalSize" listed)))
      (ok (equal "" (gethash "nextPageToken" listed)))
      (ok (null (gethash "artifacts" (elt (gethash "tasks" listed) 0)))))
    (handler-case
        (progn
          (a2a-protocol:dispatch-a2a-method
           agent "GetExtendedAgentCard" (a2a-protocol:json-object))
          (fail "expected unsupported extended card"))
      (a2a-protocol:a2a-error (c)
        (ok (eql a2a-protocol:+a2a-error-unsupported-operation+
                 (a2a-protocol:a2a-error-code c)))))
    (setf (a2a-protocol:agent-card-capabilities (a2a-protocol:a2a-agent-card agent))
          '(:streaming t :push-notifications nil :extended-agent-card t)
          (a2a-protocol:a2a-agent-extended-card agent)
          (a2a-protocol:a2a-agent-card agent))
    (ok (equal "echo"
               (gethash "name"
                        (a2a-protocol:dispatch-a2a-method
                         agent "GetExtendedAgentCard" (a2a-protocol:json-object)
                         :principal "alice"))))))

(deftest stream-echo
  (let* ((agent (%echo-agent))
         (events nil)
         (stream (a2a-protocol:stream-message
                  agent (a2a-protocol:make-a2a-message :text "stream")
                  :on-event (lambda (ev) (push ev events)))))
    (ok (typep stream 'a2a-protocol:a2a-stream-result))
    (ok (= 3 (length (a2a-protocol:a2a-stream-events stream))))
    (ok (gethash "task" (first (a2a-protocol:a2a-stream-events stream))))
    (ok (gethash "artifactUpdate" (second (a2a-protocol:a2a-stream-events stream))))
    (ok (gethash "statusUpdate" (third (a2a-protocol:a2a-stream-events stream))))))

(deftest version-not-supported
  (ok (signals (a2a-protocol:dispatch-a2a-method
                (%echo-agent) "SendMessage"
                (a2a-protocol:json-object
                 "protocolVersion" "9.9"
                 "message" (a2a-protocol:encode-message
                            (a2a-protocol:make-a2a-message :text "x"))))
               'a2a-protocol:a2a-error)))

(deftest inprocess-rpc
  (multiple-value-bind (agent transport)
      (%wired)
    (declare (ignore agent))
    (let* ((result (rpc-protocol:rpc-call
                    "SendMessage"
                    (a2a-protocol:json-object
                     "message" (a2a-protocol:encode-message
                                (a2a-protocol:make-a2a-message :text "rpc")))
                    :transport transport))
           (task (a2a-protocol:decode-send-result result)))
      (ok (eq :completed (a2a-protocol:a2a-task-state task)))
      (ok (equal "rpc" (%artifact-text task)))
      (let ((got (rpc-protocol:rpc-call
                  "GetTask"
                  (a2a-protocol:json-object "id" (a2a-protocol:a2a-task-id task))
                  :transport transport)))
        (ok (equal (a2a-protocol:a2a-task-id task) (gethash "id" got)))))))

(deftest unknown-method
  (ok (signals (a2a-protocol:dispatch-a2a-method
                (%echo-agent) "NoSuchMethod" (a2a-protocol:json-object))
               'rpc-protocol:rpc-error)))

(deftest card-1.0-shape
  (let ((encoded (a2a-protocol:encode-agent-card
                  (a2a-protocol:a2a-agent-card (%echo-agent)))))
    (ok (null (gethash "protocolVersion" encoded)))
    (ok (null (gethash "url" encoded)))
    (ok (plusp (length (gethash "supportedInterfaces" encoded))))
    (ok (equal "1.0"
               (gethash "protocolVersion"
                        (elt (gethash "supportedInterfaces" encoded) 0))))))

(deftest empty-version-is-0.3
  (ok (hash-table-p
       (a2a-protocol:dispatch-a2a-method
        (%echo-agent) "SendMessage"
        (a2a-protocol:json-object
         "protocolVersion" ""
         "message" (a2a-protocol:encode-message
                    (a2a-protocol:make-a2a-message :text "v03"))))))
  (ok (hash-table-p
       (a2a-protocol:dispatch-a2a-method
        (%echo-agent) "SendMessage"
        (a2a-protocol:json-object
         "A2A-Version" ""
         "message" (a2a-protocol:encode-message
                    (a2a-protocol:make-a2a-message :text "hdr")))))))

(deftest extended-card-declared-but-missing
  (let ((agent (%echo-agent)))
    (setf (a2a-protocol:agent-card-capabilities (a2a-protocol:a2a-agent-card agent))
          '(:streaming t :extended-agent-card t))
    (handler-case
        (progn
          (a2a-protocol:dispatch-a2a-method
           agent "GetExtendedAgentCard" (a2a-protocol:json-object))
          (fail "expected not configured"))
      (a2a-protocol:a2a-error (c)
        (ok (eql a2a-protocol:+a2a-error-extended-card-not-configured+
                 (a2a-protocol:a2a-error-code c)))))))

(deftest list-tasks-paginates-and-sorts
  (let ((agent (%echo-agent)))
    (let ((old (a2a-protocol:send-message
                agent (a2a-protocol:make-a2a-message :text "old")))
          (new (a2a-protocol:send-message
                agent (a2a-protocol:make-a2a-message :text "new"))))
      (setf (a2a-protocol:task-status-timestamp (a2a-protocol:a2a-task-status old))
            "2020-01-01T00:00:00Z"
            (a2a-protocol:task-status-timestamp (a2a-protocol:a2a-task-status new))
            "2024-01-01T00:00:00Z"))
    (let ((page1 (a2a-protocol:dispatch-a2a-method
                  agent "ListTasks"
                  (a2a-protocol:json-object "pageSize" 1))))
      (ok (eql 2 (gethash "totalSize" page1)))
      (ok (equal "1" (gethash "nextPageToken" page1)))
      (ok (eql 1 (length (gethash "tasks" page1))))
      (let* ((first-id (gethash "id" (elt (gethash "tasks" page1) 0)))
             (page2 (a2a-protocol:dispatch-a2a-method
                     agent "ListTasks"
                     (a2a-protocol:json-object "pageSize" 1 "pageToken" "1")))
             (second-id (gethash "id" (elt (gethash "tasks" page2) 0))))
        (ok (not (equal first-id second-id)))
        (ok (equal "" (gethash "nextPageToken" page2)))))))

(deftest-parametrize context-id-mismatch
    ((agent-fn) ('%input-required-agent) ('%echo-agent))
  ;; Echo: the task may be terminal by the second send; still invalid-params (#25).
  (let* ((agent (funcall agent-fn))
         (task (a2a-protocol:send-message
                agent (a2a-protocol:make-a2a-message :text "keep"))))
    (handler-case
        (progn
          (a2a-protocol:send-message
           agent
           (a2a-protocol:make-a2a-message
            :text "bad"
            :task-id (a2a-protocol:a2a-task-id task)
            :context-id "other-ctx"))
          (fail "expected context mismatch"))
      (a2a-protocol:a2a-error (c)
        (ok (eql rpc-protocol:+invalid-params+ (a2a-protocol:a2a-error-code c)))))))

(deftest push-is-32003
  (handler-case
      (progn
        (a2a-protocol:dispatch-a2a-method
         (%echo-agent) "CreateTaskPushNotificationConfig"
         (a2a-protocol:json-object))
        (fail "expected push not supported"))
    (a2a-protocol:a2a-error (c)
      (ok (eql a2a-protocol:+a2a-error-push-not-supported+
               (a2a-protocol:a2a-error-code c))))))

(deftest task-not-found-is-typed
  (handler-bind ((a2a-protocol:a2a-task-not-found
                  (lambda (c)
                    (ok (eq :task-not-found (a2a-protocol:a2a-error-reason c)))
                    (ok (eql a2a-protocol:+a2a-error-task-not-found+
                             (a2a-protocol:a2a-error-code c)))
                    (use-value
                     (a2a-protocol:make-a2a-task :id "supplied")
                     c))))
    (let ((task (a2a-protocol:get-task (%echo-agent) "missing")))
      (ok (equal "supplied" (a2a-protocol:a2a-task-id task))))))

(deftest missing-task-reason-without-restart
  (handler-case
      (a2a-protocol:get-task (%echo-agent) "gone")
    (a2a-protocol:a2a-error (c)
      (ok (typep c 'a2a-protocol:a2a-task-not-found))
      (ok (eq :task-not-found (a2a-protocol:a2a-error-reason c))))))

(defun %send-params (text &key task-id return-immediately)
  (let ((params (a2a-protocol:json-object
                 "message" (a2a-protocol:encode-message
                            (a2a-protocol:make-a2a-message :text text
                                                           :task-id task-id)))))
    (when return-immediately
      (setf (gethash "configuration" params)
            (a2a-protocol:json-object "returnImmediately" t)))
    params))

(defun %task-id-of (sent)
  (gethash "id" (gethash "task" sent)))

(defun %signals-not-found (thunk)
  (handler-case (progn (funcall thunk) nil)
    (a2a-protocol:a2a-error (c)
      (eql a2a-protocol:+a2a-error-task-not-found+ (a2a-protocol:a2a-error-code c)))))

(deftest tasks-are-scoped-to-the-principal
  (let* ((agent (a2a-protocol:make-a2a-agent
                 :handler (lambda (agent message task &key)
                            (declare (ignore agent message))
                            (setf (a2a-protocol:a2a-task-state task) :input-required)
                            task)))
         (a-id (%task-id-of (a2a-protocol:dispatch-a2a-method
                             agent "SendMessage" (%send-params "secret of A")
                             :principal "alice"))))
    (flet ((as-bob (method params)
             (a2a-protocol:dispatch-a2a-method agent method params :principal "bob")))
      (ok (eql 0 (gethash "totalSize" (as-bob "ListTasks" (a2a-protocol:json-object)))))
      (ok (eql 0 (gethash "totalSize" (a2a-protocol:dispatch-a2a-method
                                       agent "ListTasks" (a2a-protocol:json-object))))
          "no principal sees no one else's tasks either")
      (ok (%signals-not-found
           (lambda () (as-bob "GetTask" (a2a-protocol:json-object "id" a-id)))))
      (ok (%signals-not-found
           (lambda () (as-bob "CancelTask" (a2a-protocol:json-object "id" a-id)))))
      (ok (%signals-not-found
           (lambda () (as-bob "SendMessage" (%send-params "hijack" :task-id a-id)))))
      (ok (%signals-not-found
           (lambda () (as-bob "SubscribeToTask" (a2a-protocol:json-object "id" a-id))))))
    (ok (eql 1 (gethash "totalSize" (a2a-protocol:dispatch-a2a-method
                                     agent "ListTasks" (a2a-protocol:json-object)
                                     :principal "alice"))))
    (ok (equal a-id (gethash "id" (a2a-protocol:dispatch-a2a-method
                                   agent "GetTask" (a2a-protocol:json-object "id" a-id)
                                   :principal "alice"))))))

(deftest extended-card-needs-a-principal
  (let* ((card (a2a-protocol:make-agent-card :name "private"))
         (agent (a2a-protocol:make-a2a-agent :name "echo" :extended-card card)))
    (ok (signals (a2a-protocol:dispatch-a2a-method
                  agent "GetExtendedAgentCard" (a2a-protocol:json-object))
                 'a2a-protocol:a2a-error))
    (ok (equal "private"
               (gethash "name" (a2a-protocol:dispatch-a2a-method
                                agent "GetExtendedAgentCard" (a2a-protocol:json-object)
                                :principal "alice"))))))

;;; #15: serve-a2a takes the caller from RPC-PROTOCOL:*RPC-PRINCIPAL*, which the
;;; serving transport binds (rpc-protocol 0.3.0), and passes its options on.

(defun %input-required-agent ()
  (a2a-protocol:make-a2a-agent
   :handler (lambda (agent message task &key)
              (declare (ignore agent message))
              (setf (a2a-protocol:a2a-task-state task) :input-required)
              task)))

(defclass authenticating-transport (rpc-protocol:rpc-transport)
  ((handler :initform nil :accessor served-handler)
   (options :initform nil :accessor served-options))
  (:documentation "Records what RPC-SERVE passed; AS-CALLER plays the transport's part."))

(defmethod rpc-protocol:backend-rpc-serve ((transport authenticating-transport) handler
                                           &rest options &key authenticate)
  (declare (ignore authenticate))
  (setf (served-handler transport) handler
        (served-options transport) options)
  transport)

(defun %as-caller (transport who method params)
  "What an authenticating transport does: bind *RPC-PRINCIPAL*, call the handler."
  (let ((rpc-protocol:*rpc-principal* who))
    (funcall (served-handler transport) method params)))

(defun %rpc-not-found-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (rpc-protocol:rpc-error (c)
      (eql a2a-protocol:+a2a-error-task-not-found+ (rpc-protocol:rpc-error-code c)))))

(deftest serve-a2a-scopes-tasks-by-rpc-principal
  (let* ((tr (make-instance 'authenticating-transport))
         (authenticate (constantly nil)))
    (a2a-protocol:serve-a2a (%input-required-agent) :transport tr :authenticate authenticate)
    (ok (equal (list :authenticate authenticate) (served-options tr))
        "serve-a2a passes its options to rpc-serve")
    (let ((a-id (%task-id-of (%as-caller tr "alice" "SendMessage" (%send-params "A"))))
          (anon-id (%task-id-of (%as-caller tr nil "SendMessage" (%send-params "anon")))))
      (flet ((total (who)
               (gethash "totalSize" (%as-caller tr who "ListTasks" (a2a-protocol:json-object)))))
        (ok (eql 1 (total "alice")))
        (ok (eql 0 (total "bob")))
        (ok (eql 1 (total nil)) "anonymous sees only the anonymous task"))
      (ok (%rpc-not-found-p
           (lambda () (%as-caller tr "bob" "GetTask" (a2a-protocol:json-object "id" a-id)))))
      (ok (%rpc-not-found-p
           (lambda () (%as-caller tr "bob" "CancelTask" (a2a-protocol:json-object "id" a-id)))))
      (ok (%rpc-not-found-p
           (lambda () (%as-caller tr nil "GetTask" (a2a-protocol:json-object "id" a-id)))))
      (ok (%rpc-not-found-p
           (lambda () (%as-caller tr "alice" "GetTask" (a2a-protocol:json-object "id" anon-id)))))
      (ok (equal a-id (gethash "id" (%as-caller tr "alice" "GetTask"
                                                (a2a-protocol:json-object "id" a-id))))))
    (testing "*a2a-principal* bound around the call does not reach serve-a2a"
      (let ((a2a-protocol:*a2a-principal* "alice"))
        (ok (eql 0 (gethash "totalSize" (%as-caller tr "bob" "ListTasks"
                                                    (a2a-protocol:json-object)))))))))

(defun %header-principal (env)
  (gethash "x-test-principal" (getf env :headers)))

(defun %http-call (url who method params)
  ;; The stack's client: http-backend-async × libuv, one loop per synchronous call.
  (let ((http-backend-async:*event-backend-maker*
          (lambda () (event-backend-libuv:make-libuv-backend)))
        (http-protocol:*http-backend* (http-backend-async:make-async-backend)))
    (rpc-protocol:rpc-call method params
                           :transport (rpc-backend-http:make-http-rpc-transport
                                       :url url
                                       :headers (and who (list (cons "X-Test-Principal" who)))))))

(deftest serve-a2a-over-loopback-http
  (http-server-backend-hunchentoot:use-hunchentoot-backend)
  (let* ((port (let* ((sock (usocket:socket-listen "127.0.0.1" 0 :reuseaddress t))
                      (port (usocket:get-local-port sock)))
                 (usocket:socket-close sock)
                 port))
         (url (format nil "http://127.0.0.1:~a/a2a" port))
         (server (a2a-protocol:serve-a2a (%input-required-agent)
                                         :transport (rpc-backend-http:make-http-rpc-transport)
                                         :port port :path "/a2a"
                                         :authenticate #'%header-principal)))
    (unwind-protect
         (progn
           (sleep 0.2)
           (let ((a-id (%task-id-of (%http-call url "alice" "SendMessage" (%send-params "A"))))
                 (b-id (%task-id-of (%http-call url "bob" "SendMessage" (%send-params "B")))))
             (flet ((ids (who)
                      (map 'list (lambda (task) (gethash "id" task))
                           (gethash "tasks" (%http-call url who "ListTasks"
                                                        (a2a-protocol:json-object))))))
               (ok (equal (list a-id) (ids "alice")))
               (ok (equal (list b-id) (ids "bob")))
               (ok (null (ids nil)) "an unauthenticated caller sees no one's tasks"))
             (ok (%rpc-not-found-p
                  (lambda () (%http-call url "bob" "GetTask" (a2a-protocol:json-object "id" a-id)))))
             (ok (%rpc-not-found-p
                  (lambda () (%http-call url "bob" "CancelTask" (a2a-protocol:json-object "id" a-id)))))
             (ok (%rpc-not-found-p
                  (lambda () (%http-call url nil "GetTask" (a2a-protocol:json-object "id" b-id)))))
             (ok (equal a-id (gethash "id" (%http-call url "alice" "GetTask"
                                                       (a2a-protocol:json-object "id" a-id)))))))
      (http-server-protocol:stop server))))

(deftest concurrent-sends-keep-the-store-intact
  (let* ((agent (%echo-agent))
         (threads (loop for i below 8
                        collect (concurrency-protocol:make-thread
                                 (lambda ()
                                   (dotimes (j 25)
                                     (a2a-protocol:dispatch-a2a-method
                                      agent "SendMessage" (%send-params "x"))))
                                 :name "a2a-test-sender"))))
    (mapc #'concurrency-protocol:join-thread threads)
    (ok (eql 200 (gethash "totalSize" (a2a-protocol:dispatch-a2a-method
                                       agent "ListTasks" (a2a-protocol:json-object)))))))

(deftest task-store-is-capped
  (let ((agent (a2a-protocol:make-a2a-agent :max-tasks 3)))
    (dotimes (i 5)
      (a2a-protocol:dispatch-a2a-method agent "SendMessage" (%send-params "done")))
    (ok (eql 3 (gethash "totalSize" (a2a-protocol:dispatch-a2a-method
                                     agent "ListTasks" (a2a-protocol:json-object))))
        "oldest terminal tasks are evicted"))
  (let ((agent (a2a-protocol:make-a2a-agent
                :max-tasks 2
                :handler (lambda (agent message task &key)
                           (declare (ignore agent message))
                           (setf (a2a-protocol:a2a-task-state task) :input-required)
                           task))))
    (dotimes (i 2)
      (a2a-protocol:dispatch-a2a-method agent "SendMessage" (%send-params "open")))
    (ok (signals (a2a-protocol:dispatch-a2a-method
                  agent "SendMessage" (%send-params "one too many"))
                 'a2a-protocol:a2a-error)
        "no terminal task to evict: refused")))

(deftest task-ttl-evicts-expired-terminal-tasks
  (ok (null (a2a-protocol:a2a-agent-task-ttl (a2a-protocol:make-a2a-agent)))
      "default: no TTL, tasks are kept")
  (let* ((agent (a2a-protocol:make-a2a-agent
                 :task-ttl 0.2
                 :handler (lambda (agent message task &key)
                            (declare (ignore agent))
                            (setf (a2a-protocol:a2a-task-state task)
                                  (if (equal "open" (a2a-protocol:message-text message))
                                      :input-required
                                      :completed))
                            task)))
         (done (%task-id-of (a2a-protocol:dispatch-a2a-method
                             agent "SendMessage" (%send-params "done"))))
         (open (%task-id-of (a2a-protocol:dispatch-a2a-method
                             agent "SendMessage" (%send-params "open")))))
    (ok (a2a-protocol:dispatch-a2a-method
         agent "GetTask" (a2a-protocol:json-object "id" done))
        "a fresh terminal task is kept")
    (sleep 0.35)
    (ok (%signals-not-found
         (lambda ()
           (a2a-protocol:dispatch-a2a-method
            agent "GetTask" (a2a-protocol:json-object "id" done))))
        "an expired terminal task is gone on access")
    (ok (a2a-protocol:dispatch-a2a-method
         agent "GetTask" (a2a-protocol:json-object "id" open))
        "a task that is not terminal never expires")
    (ok (eql 1 (gethash "totalSize" (a2a-protocol:dispatch-a2a-method
                                     agent "ListTasks" (a2a-protocol:json-object))))))
  (let ((agent (a2a-protocol:make-a2a-agent :task-ttl 0.2)))
    (dotimes (i 2)
      (a2a-protocol:dispatch-a2a-method agent "SendMessage" (%send-params "done")))
    (sleep 0.35)
    (a2a-protocol:dispatch-a2a-method agent "SendMessage" (%send-params "new"))
    (ok (eql 1 (gethash "totalSize" (a2a-protocol:dispatch-a2a-method
                                     agent "ListTasks" (a2a-protocol:json-object))))
        "expired terminal tasks are dropped, the new one stays")))

(deftest task-ttl-counts-from-the-terminal-transition
  ;; #18: the clock starts when the task goes terminal, not when the store
  ;; first looks at it. A background task that completes (handler returns a
  ;; message) and is never read is gone on the first GetTask past the TTL.
  (let* ((agent (a2a-protocol:make-a2a-agent
                 :task-ttl 0.2
                 :handler (lambda (agent message task &key)
                            (declare (ignore agent task))
                            message)))
         (id (%task-id-of (a2a-protocol:dispatch-a2a-method
                           agent "SendMessage" (%send-params "bg" :return-immediately t)))))
    (sleep 0.45)
    (ok (%signals-not-found
         (lambda ()
           (a2a-protocol:dispatch-a2a-method
            agent "GetTask" (a2a-protocol:json-object "id" id))))
        "completed in the background, never read: expired on first access"))
  (let* ((late (a2a-protocol:make-a2a-task :state :working))
         (agent (a2a-protocol:make-a2a-agent
                 :task-ttl 0.2
                 :handler (lambda (agent message task &key)
                            (declare (ignore agent message task))
                            late))))
    ;; The handler returns a task of its own that went terminal past the TTL
    ;; before the agent stores it.
    (setf (a2a-protocol:a2a-task-state late) :completed)
    (sleep 0.3)
    (a2a-protocol:send-message agent (a2a-protocol:make-a2a-message :text "late"))
    (ok (signals (a2a-protocol:get-task agent (a2a-protocol:a2a-task-id late))
                 'a2a-protocol:a2a-task-not-found)
        "a task stored after it has been terminal past the TTL is not kept alive")))

(deftest repeating-a-terminal-state-does-not-renew-ttl
  (let* ((agent (a2a-protocol:make-a2a-agent :task-ttl 0.2))
         (task (a2a-protocol:send-message
                agent (a2a-protocol:make-a2a-message :text "echo")))
         (id (a2a-protocol:a2a-task-id task)))
    (ok (eq :completed (a2a-protocol:a2a-task-state task)))
    ;; Replay a completion before the store has swept the expired task.
    (sleep 0.3)
    (setf (a2a-protocol:a2a-task-state task) :completed)
    (ok (signals (a2a-protocol:get-task agent id)
                 'a2a-protocol:a2a-task-not-found))))

;;; #19: under a TTL, GetTask does not walk the whole store.
(defun %get-task-seconds (store-size)
  (let* ((agent (a2a-protocol:make-a2a-agent :task-ttl 600 :max-tasks nil))
         (id (a2a-protocol:a2a-task-id
              (a2a-protocol:send-message agent (a2a-protocol:make-a2a-message :text "x")))))
    (loop repeat (1- store-size)
          do (a2a-protocol:send-message agent (a2a-protocol:make-a2a-message :text "x")))
    (let ((start (get-internal-real-time)))
      (loop repeat 2000 do (a2a-protocol:get-task agent id))
      (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0))))

(deftest task-ttl-get-task-does-not-scan-the-store
  (let ((small (%get-task-seconds 10))
        (large (%get-task-seconds 20000)))
    (ok (< large (+ (* 20 small) 0.05))
        (format nil "2000 GetTask: ~,3fs on 20000 tasks, ~,3fs on 10" large small))))

(deftest return-immediately-runs-the-handler-in-the-background
  (let* ((calls 0)
         (agent (a2a-protocol:make-a2a-agent
                 :handler (lambda (agent message task &key)
                            (declare (ignore agent message))
                            (sleep 0.05)
                            (incf calls)
                            (setf (a2a-protocol:a2a-task-state task) :completed)
                            task)))
         (sent (a2a-protocol:dispatch-a2a-method
                agent "SendMessage" (%send-params "later" :return-immediately t)
                :principal "alice"))
         (id (%task-id-of sent))
         (state nil))
    (ok (member (gethash "state" (gethash "status" (gethash "task" sent)))
                '("TASK_STATE_SUBMITTED" "TASK_STATE_WORKING") :test #'equal))
    (loop repeat 100
          do (setf state (gethash "state" (gethash "status"
                                                   (a2a-protocol:dispatch-a2a-method
                                                    agent "GetTask"
                                                    (a2a-protocol:json-object "id" id)
                                                    :principal "alice"))))
          until (equal state "TASK_STATE_COMPLETED")
          do (sleep 0.05))
    (ok (equal "TASK_STATE_COMPLETED" state))
    (ok (eql 1 calls))))

(deftest return-immediately-uses-the-executor-and-records-failure
  (let* ((agent (a2a-protocol:make-a2a-agent
                 :executor (lambda (thunk) (funcall thunk))
                 :handler (lambda (agent message task &key)
                            (declare (ignore agent message task))
                            (error "boom"))))
         (id (%task-id-of (a2a-protocol:dispatch-a2a-method
                           agent "SendMessage"
                           (%send-params "x" :return-immediately t)))))
    (ok (equal "TASK_STATE_FAILED"
               (gethash "state" (gethash "status"
                                         (a2a-protocol:dispatch-a2a-method
                                          agent "GetTask"
                                          (a2a-protocol:json-object "id" id))))))))

(deftest card-security-roundtrip
  (let* ((schemes (a2a-protocol:json-object
                   "bearer" (a2a-protocol:json-object
                             "httpAuthSecurityScheme"
                             (a2a-protocol:json-object "scheme" "Bearer"))))
         (card (a2a-protocol:make-agent-card
                :name "secure"
                :security-schemes schemes
                :security (list (a2a-protocol:json-object "bearer" #()))))
         (wire (a2a-protocol:encode-agent-card card))
         (decoded (a2a-protocol:decode-agent-card
                   (a2a-protocol:decode-json (a2a-protocol:encode-json wire)))))
    (ok (hash-table-p (gethash "securitySchemes" wire)))
    (ok (= 1 (length (gethash "security" wire))))
    (ok (hash-table-p (gethash "bearer" (a2a-protocol:agent-card-security-schemes decoded))))
    (ok (= 1 (length (a2a-protocol:agent-card-security decoded))))
    (ng (nth-value 1 (gethash "securitySchemes"
                              (a2a-protocol:encode-agent-card
                               (a2a-protocol:make-agent-card :name "open")))))))

;;; #27: a message result completes its task in every mode.
(defun %message-agent ()
  (a2a-protocol:make-a2a-agent
   :handler (lambda (agent message task &key)
              (declare (ignore agent message task))
              (a2a-protocol:make-a2a-message :role :agent :text "hi"))))

(deftest-parametrize message-result-completes-the-task
    ((mode) (:blocking) (:streaming))
  (let* ((agent (%message-agent))
         (message (a2a-protocol:make-a2a-message :text "x")))
    (ecase mode
      (:blocking (a2a-protocol:send-message agent message))
      (:streaming (a2a-protocol:stream-message agent message)))
    (let ((task (a2a-protocol:get-task agent (a2a-protocol:a2a-message-task-id message))))
      (ok (eq :completed (a2a-protocol:a2a-task-state task)))
      (ok (equal "hi" (a2a-protocol:message-text
                       (a2a-protocol:task-status-message
                        (a2a-protocol:a2a-task-status task))))))))

;;; #31: GetTask over the wire goes through the GET-TASK generic function.
(defclass get-task-agent (a2a-protocol:a2a-agent) ())

(defmethod a2a-protocol:get-task ((agent get-task-agent) task-id &key history-length)
  (declare (ignore history-length))
  (a2a-protocol:make-a2a-task :id task-id :context-id "from-the-method"
                              :state :working))

(deftest dispatch-get-task-calls-the-generic-function
  (let ((result (a2a-protocol:dispatch-a2a-method
                 (make-instance 'get-task-agent) "GetTask"
                 (a2a-protocol:json-object "id" "t-1"))))
    (ok (equal "t-1" (gethash "id" result)))
    (ok (equal "from-the-method" (gethash "contextId" result)))))

;;; #30: a wrong-typed param is invalid-params, not a type error.
(deftest-parametrize wrong-typed-params-are-invalid-params
    ((method params)
     ("ListTasks" (a2a-protocol:json-object "pageSize" "ten"))
     ("ListTasks" (a2a-protocol:json-object "statusTimestampAfter" 5))
     ("ListTasks" (a2a-protocol:json-object "statusTimestampAfter" "yesterday"))
     ("ListTasks" (a2a-protocol:json-object "historyLength" "x"))
     ("ListTasks" (a2a-protocol:json-object "historyLength" -1))
     ("ListTasks" (a2a-protocol:json-object "pageToken" "abc"))
     ("ListTasks" (a2a-protocol:json-object "contextId" 7))
     ("GetTask" (a2a-protocol:json-object "id" "t" "historyLength" "x"))
     ("GetTask" (a2a-protocol:json-object "id" "t" "historyLength" -1))
     ("GetTask" (a2a-protocol:json-object "id" 42))
     ("ListTasks" (vector 1 2))
     ("ListTasks" "params"))
  (let ((code (handler-case
                  (progn (a2a-protocol:dispatch-a2a-method (%echo-agent) method params)
                    :no-error)
                (a2a-protocol:a2a-error (c) (a2a-protocol:a2a-error-code c))
                (error (c) (type-of c)))))
    (ok (eql rpc-protocol:+invalid-params+ code) (format nil "~a: ~s" method code))))

;;; #29: a cancel during a running handler is final.
(defun %gated-agent (finish)
  "An agent whose handler waits until the returned gate opens, then calls FINISH
   with the task."
  (let* ((open nil)
         (agent (a2a-protocol:make-a2a-agent
                 :handler (lambda (agent message task &key)
                            (declare (ignore agent message))
                            (loop repeat 200 until open do (sleep 0.01))
                            (funcall finish task)))))
    (values agent (lambda () (setf open t)))))

(defun %await-state (agent id state)
  (loop repeat 200
        for now = (a2a-protocol:a2a-task-state (a2a-protocol:get-task agent id))
        until (eq now state)
        do (sleep 0.01)
        finally (return now)))

(deftest-parametrize cancel-survives-the-running-handler
    ((finish)
     ((lambda (task) (setf (a2a-protocol:a2a-task-state task) :completed) task))
     ((lambda (task) (declare (ignore task))
        (a2a-protocol:make-a2a-message :role :agent :text "done")))
     ((lambda (task) (declare (ignore task)) (error "late failure"))))
  (multiple-value-bind (agent open-gate) (%gated-agent finish)
    (let ((id (a2a-protocol:a2a-task-id
               (a2a-protocol:send-message
                agent (a2a-protocol:make-a2a-message :text "x") :blocking nil))))
      (%await-state agent id :working)
      (ok (eq :canceled (a2a-protocol:a2a-task-state (a2a-protocol:cancel-task agent id))))
      (progn (funcall open-gate) (sleep 0.3))
      (ok (eq :canceled (a2a-protocol:a2a-task-state (a2a-protocol:get-task agent id)))))))

;;; #35: order by when the status changed, not by whole-second strings.
(deftest list-tasks-pages-tasks-of-one-second
  (let* ((agent (a2a-protocol:make-a2a-agent))
         (created (loop repeat 120
                        collect (a2a-protocol:a2a-task-id
                                 (a2a-protocol:send-message
                                  agent (a2a-protocol:make-a2a-message :text "x"))))))
    (let ((seen '())
          (token ""))
      (loop for page = (a2a-protocol:list-tasks agent :page-size 50 :page-token token)
            do (dolist (task (getf page :tasks))
                 (push (a2a-protocol:a2a-task-id task) seen))
               (setf token (getf page :next-page-token))
            until (equal token ""))
      (ok (equal created seen)
          "newest first, every task once, oldest last"))))

(deftest list-and-evict-by-status-change-order
  (let ((agent (%input-required-agent)))
    (setf (a2a-protocol:a2a-agent-max-tasks agent) 2)
    (flet ((send-one ()
             (a2a-protocol:a2a-task-id
              (a2a-protocol:send-message agent (a2a-protocol:make-a2a-message :text "x"))))
           (listed-ids ()
             (mapcar #'a2a-protocol:a2a-task-id
                     (getf (a2a-protocol:list-tasks agent) :tasks))))
      ;; Make the lexical tie-breaker give the wrong answer on every clock.
      (destructuring-bind (low high) (sort (list (send-one) (send-one)) #'string<)
        (let ((tick (get-internal-real-time)))
          (dolist (id (list high low))
            (let ((task (a2a-protocol:cancel-task agent id)))
              (setf (a2a-protocol::%task-status-changed-at
                     (a2a-protocol::a2a-task-status task)) tick))))
        (ok (equal (list low high) (listed-ids)) "last cancellation first")
        (let ((new (send-one)))
          (ok (equal (list new low) (listed-ids)) "first cancellation evicted"))))))

(defun %rfc3339-in-plus-one (unix-seconds)
  "UNIX-SECONDS as local time at +01:00, whole seconds."
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (+ unix-seconds 2208988800 3600) 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d+01:00"
            year month day hour min sec)))

(deftest status-timestamp-after-compares-instants
  (let* ((agent (a2a-protocol:make-a2a-agent))
         (now (datetime-protocol:instant-seconds (datetime-protocol:now))))
    (a2a-protocol:send-message agent (a2a-protocol:make-a2a-message :text "x"))
    (flet ((after (unix)
             (gethash "totalSize"
                      (a2a-protocol:dispatch-a2a-method
                       agent "ListTasks"
                       (a2a-protocol:json-object
                        "statusTimestampAfter" (%rfc3339-in-plus-one unix))))))
      (ok (eql 1 (after (- now 60))) "a minute before, at +01:00: listed")
      (ok (eql 0 (after (+ now 60))) "a minute after, at +01:00: not listed"))))

;;; #41: an own part class is a DEFSCHEMA subclass.
(stack-schema:defschema lang-part (a2a-protocol:a2a-text-part)
  (lang string :optional t :accessor lang-part-lang))

(deftest own-part-class-is-a-defschema-subclass
  (ok (signals (eval '(defclass standard-lang-part (a2a-protocol:a2a-text-part) ())))
      "defclass on a part class is refused")
  (let* ((part (make-instance 'lang-part :text "hi" :lang "en"))
         (wire (a2a-protocol:encode-part part)))
    (ok (typep part 'a2a-protocol:a2a-part))
    (ok (equal "hi" (gethash "text" wire)))
    (ok (equal "en" (gethash "lang" wire)) "the inherited encode-part writes the new slot")
    (ok (typep (a2a-protocol:decode-part wire) 'a2a-protocol:a2a-text-part)
        "decode-part returns the built-in class")))
