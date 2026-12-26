(in-package #:a2a-protocol)

;;; A2A 1.0. JSON-RPC via rpc-protocol — do not invent a second codec.
;;; Methods: PascalCase (SendMessage, …). Slash aliases accepted on dispatch.

(defgeneric a2a-backend-retryable-p (backend)
  (:documentation
   "True when an operation on BACKEND may be called again after an error, so
    it gets the RETRY restart. True for a transport adapter (the request may
    not have arrived); false for the in-memory A2A-AGENT, where a second call
    runs the agent's handler a second time.")
  (:method ((backend a2a-backend)) t)
  (:method ((backend a2a-agent)) nil))

(defmacro define-a2a-operation (name lambda-list documentation)
  "One protocol operation, so the eight cannot drift: the generic function
   NAME with its DOCUMENTATION, the restart wrapper on A2A-BACKEND (USE-VALUE
   always, RETRY when A2A-BACKEND-RETRYABLE-P) and the default method that
   signals 'not implemented'. LAMBDA-LIST is (BACKEND required* &KEY key*)."
  (let* ((keys (member '&key lambda-list))
         (required (rest (ldiff lambda-list keys)))
         (backend (first lambda-list)))
    `(progn
       (defgeneric ,name ,lambda-list
         (:documentation ,documentation))
       (defmethod ,name :around ((,backend a2a-backend) ,@required &rest args)
         (declare (ignore ,@required args))
         (call-with-a2a-restarts (lambda () (call-next-method))
                                 :retry (a2a-backend-retryable-p ,backend)))
       (defmethod ,name ((,backend a2a-backend) ,@required ,@keys)
         (declare (ignore ,@required ,@(rest keys)))
         (signal-a2a-error
          :message ,(format nil "~(~a~) not implemented" name))))))

(define-a2a-operation fetch-agent-card (backend url &key)
  "The agent card served at URL (its well-known path is added when URL has
   none). Returns an AGENT-CARD.")

(define-a2a-operation serve-agent-card (backend card &key)
  "Make CARD the agent card BACKEND serves. Returns CARD.")

(define-a2a-operation send-message (backend message &key task-id blocking)
  "Send MESSAGE (an A2A-MESSAGE) to the agent; TASK-ID continues that task.
   Returns the agent's A2A-TASK or A2A-MESSAGE. BLOCKING true waits for the
   handler; false (the wire's returnImmediately) returns the submitted task at
   once and the handler runs in the background: poll GET-TASK.")

(define-a2a-operation stream-message (backend message &key on-event)
  "Send MESSAGE and receive the agent's stream events. ON-EVENT, a function
   of one event, is called for each; returns an A2A-STREAM-RESULT of them all.
   Signals A2A-UNSUPPORTED when the agent does not stream.")

(define-a2a-operation get-task (backend task-id &key history-length)
  "The A2A-TASK with id TASK-ID, its history cut to the last HISTORY-LENGTH
   messages when given. Signals A2A-TASK-NOT-FOUND for an unknown task and for
   another caller's.")

(define-a2a-operation list-tasks (backend &key context-id status page-size page-token
                                          history-length include-artifacts
                                          status-timestamp-after)
  "One page of the caller's tasks, latest status first, filtered by
   CONTEXT-ID, STATUS (a state keyword) and STATUS-TIMESTAMP-AFTER; PAGE-SIZE
   tasks from PAGE-TOKEN. The local agent returns a plist: :TASKS :PAGE-SIZE
   :TOTAL-SIZE :NEXT-PAGE-TOKEN.")

(define-a2a-operation cancel-task (backend task-id &key)
  "Cancel the task TASK-ID and return it. Signals A2A-TASK-NOT-CANCELABLE for
   a task already in a terminal state, A2A-TASK-NOT-FOUND for an unknown one.")

(define-a2a-operation resubscribe-task (backend task-id &key on-event)
  "Attach again to the event stream of the task TASK-ID. ON-EVENT and the
   result are as for STREAM-MESSAGE.")

(defun %ensure-backend (&optional (backend *a2a-backend*))
  (or backend
      (signal-a2a-error :message "*a2a-backend* is nil — load an a2a-backend-*")))

(defun %ensure-params (params)
  (cond
    ((hash-table-p params) params)
    ((null params) (json-object))
    (t (signal-a2a-error :message "params must be an object"
                         :code rpc-protocol:+invalid-params+))))

(defun %param (params key type)
  "KEY's value in PARAMS when it is of TYPE, NIL when absent; anything else
   is invalid-params naming KEY (#30)."
  (let ((value (param params key)))
    (if (or (null value) (typep value type))
        value
        (signal-a2a-error
         :message (format nil "~a must be of type ~(~s~), got ~s" key type value)
         :code rpc-protocol:+invalid-params+))))

(defun %normalize-a2a-version (ver)
  "Empty / absent A2A-Version MUST be treated as 0.3."
  (if (or (null ver) (and (stringp ver) (zerop (length (string-trim '(#\Space) ver)))))
      "0.3"
      ver))

(defun %check-version (params &optional header-version)
  (let ((ver (%normalize-a2a-version
              (or header-version
                  (param params "A2A-Version")
                  (param params "protocolVersion")))))
    (unless (member ver *supported-protocol-versions* :test #'string=)
      (signal-a2a-error
             :message "Version not supported"
             :code +a2a-error-version-not-supported+
             :data (json-object "supported" (coerce *supported-protocol-versions* 'vector)
                                "requested" ver)))))

(defmacro %with-store ((agent) &body body)
  `(concurrency-protocol:with-lock ((%a2a-agent-lock ,agent))
     ,@body))

(defun %drop-task (agent id)
  "Under the store lock: forget task ID."
  (remhash id (a2a-agent-tasks agent))
  (remhash id (%a2a-agent-owners agent)))

(defun %task-expired-p (agent task now)
  "True when TASK has been terminal more than AGENT's TASK-TTL seconds at
   internal real time NOW, counted from when its status went terminal."
  (let ((ttl (a2a-agent-task-ttl agent))
        (status (a2a-task-status task)))
    (and ttl
         (terminal-state-p (task-status-state status))
         (> (- now (%task-status-changed-at status))
            (* ttl internal-time-units-per-second)))))

(defun %drop-expired (agent)
  "Under the store lock, when the agent has a TASK-TTL: drop each expired
   task (#18). The full scan runs at most once per TASK-TTL (#19); lookups
   check their own task with %TASK-EXPIRED-P."
  (let ((ttl (a2a-agent-task-ttl agent))
        (now (get-internal-real-time)))
    (when (and ttl
               (>= (- now (%a2a-agent-swept-at agent))
                   (* ttl internal-time-units-per-second)))
      (setf (%a2a-agent-swept-at agent) now)
      (let ((expired '()))
        (maphash (lambda (id task)
                   (when (%task-expired-p agent task now)
                     (push id expired)))
                 (a2a-agent-tasks agent))
        (dolist (id expired)
          (%drop-task agent id))))))

(defun %evict-one-terminal (agent)
  "Under the store lock: drop the terminal task whose status changed first.
   T when one was dropped."
  (let ((victim nil))
    (maphash (lambda (id task)
               (declare (ignore id))
               (when (and (terminal-state-p (a2a-task-state task))
                          (or (null victim) (%newer-task-p victim task)))
                 (setf victim task)))
             (a2a-agent-tasks agent))
    (when victim
      (%drop-task agent (a2a-task-id victim))
      t)))

(defun %record-status-change (agent task)
  "Under the store lock, order a newly stored status independently of its TTL."
  (setf (%task-status-change-order (a2a-task-status task))
        (incf (%a2a-agent-change-counter agent))))

(defun %store-task (agent task)
  "Store TASK. A new id is owned by *A2A-PRINCIPAL*; a full store drops its
   oldest terminal task or refuses the new one."
  (let ((id (a2a-task-id task))
        (full nil))
    (%with-store (agent)
      (let ((tasks (a2a-agent-tasks agent))
            (limit (a2a-agent-max-tasks agent)))
        (%drop-expired agent)
        (unless (nth-value 1 (gethash id tasks))
          (if (and limit
                   (>= (hash-table-count tasks) limit)
                   (not (%evict-one-terminal agent)))
              (setf full t)
              (progn
                (%record-status-change agent task)
                (setf (gethash id (%a2a-agent-owners agent)) *a2a-principal*))))
        (unless full
          (setf (gethash id tasks) task))))
    (when full
      (signal-a2a-error :message "task store is full"
                        :code rpc-protocol:+internal-error+))
    task))

(defun %find-task (agent task-id)
  "TASK-ID's task if *A2A-PRINCIPAL* owns it; otherwise task-not-found, the
   same answer as for an id that does not exist."
  (let ((task nil)
        (visible nil))
    (%with-store (agent)
      (multiple-value-bind (found present) (gethash task-id (a2a-agent-tasks agent))
        (when (and present
                   (%task-expired-p agent found (get-internal-real-time)))
          (%drop-task agent task-id)
          (setf present nil))
        (when (and present
                   (equal (gethash task-id (%a2a-agent-owners agent))
                          *a2a-principal*))
          (setf task found
                visible t))))
    (or (and visible task)
        (signal-a2a-error
         :message (format nil "task ~s not found" task-id)
         :code +a2a-error-task-not-found+))))

(defun %owned-tasks (agent)
  (let ((out nil)
        (expired nil)
        (now (get-internal-real-time)))
    (%with-store (agent)
      (maphash (lambda (id task)
                 (cond ((%task-expired-p agent task now)
                        (push id expired))
                       ((equal (gethash id (%a2a-agent-owners agent)) *a2a-principal*)
                        (push task out))))
               (a2a-agent-tasks agent))
      (dolist (id expired)
        (%drop-task agent id)))
    out))

(defun %copy-task (task)
  "A snapshot: own status object, history list shared."
  (let ((st (a2a-task-status task)))
    (make-a2a-task :id (a2a-task-id task)
                   :context-id (a2a-task-context-id task)
                   :status (make-task-status (task-status-state st)
                                             :message (task-status-message st)
                                             :timestamp (task-status-timestamp st))
                   :artifacts (a2a-task-artifacts task)
                   :history (a2a-task-history task)
                   :metadata (a2a-task-metadata task))))

(defun %set-task-state (task state &key message)
  "Replace TASK's status object (snapshots keep theirs)."
  (setf (a2a-task-status task) (make-task-status state :message message)))

(defun %transition-task (agent task state &key message)
  "Under the store lock: TASK goes to STATE unless it is terminal already; a
   terminal state is final (#29). True when the transition applied."
  (%with-store (agent)
    (unless (terminal-state-p (a2a-task-state task))
      (%set-task-state task state :message message)
      (%record-status-change agent task)
      t)))

(defun %commit-task (agent result)
  "Store RESULT, the task a handler returned. When the stored task of that id
   went terminal meanwhile (a cancel), that one stays (#29). Returns the
   stored task."
  (let ((id (a2a-task-id result))
        (present nil)
        (kept nil))
    (%with-store (agent)
      (multiple-value-bind (live found) (gethash id (a2a-agent-tasks agent))
        (setf present found
              kept (if (and found (terminal-state-p (a2a-task-state live)))
                       live
                       result))
        (when (and found (not (eq kept live)))
          (%record-status-change agent kept)
          (setf (gethash id (a2a-agent-tasks agent)) kept))))
    (if present kept (%store-task agent result))))

(defun %run-handler-into-task (agent message task)
  "Background half of a non-blocking send: TASK goes working, then to the
   handler's result. Nobody waits for this call, so any error ends here: it
   is reported with WARN and TASK goes failed, its status message the
   condition's text. A task canceled before or during the run stays canceled."
  (when (%transition-task agent task :working)
    (handler-case
        (let ((result (%run-handler agent message task)))
          (typecase result
            (a2a-task (%commit-task agent result))
            (a2a-message (%transition-task agent task :completed :message result))
            (t (%transition-task agent task :failed))))
      (error (condition)
        (%fail-task agent task condition)
        (warn "A2A task ~a failed in the background: ~a"
              (a2a-task-id task) condition)))))

(defun %reserve-runner (agent)
  "Count one more default-executor thread, or refuse past MAX-RUNNING."
  (let ((ok nil))
    (%with-store (agent)
      (let ((limit (a2a-agent-max-running agent)))
        (when (or (null limit) (< (%a2a-agent-running agent) limit))
          (incf (%a2a-agent-running agent))
          (setf ok t))))
    (unless ok
      (signal-a2a-error :message "too many tasks running; retry later"
                        :code +a2a-error-unsupported-operation+))))

(defun %release-runner (agent)
  (%with-store (agent)
    (decf (%a2a-agent-running agent))))

(defun %run-detached (agent message task)
  "Run the handler for TASK off the request: the agent's EXECUTOR, else a new
   thread (counted against MAX-RUNNING). *A2A-PRINCIPAL* carries over."
  (let* ((principal *a2a-principal*)
         (executor (a2a-agent-executor agent))
         (work (lambda ()
                 (let ((*a2a-principal* principal))
                   (%run-handler-into-task agent message task)))))
    (if executor
        (funcall executor work)
        (let ((started nil))
          (%reserve-runner agent)
          (unwind-protect
               (progn
                 (concurrency-protocol:make-thread
                  (lambda ()
                    (unwind-protect (funcall work)
                      (%release-runner agent)))
                  :name "a2a-task")
                 (setf started t))
            (unless started
              (%release-runner agent)))))))

(defun %require-task-id (params)
  (or (%param params "id" 'string)
      (signal-a2a-error :message "missing task id"
                        :code rpc-protocol:+invalid-params+)))

(defun default-echo-handler (agent message task &key)
  (declare (ignore agent))
  (let ((text (or (message-text message) "")))
    (setf (a2a-task-state task) :completed
          (a2a-task-artifacts task)
          (list (make-a2a-artifact
                 :name "echo"
                 :parts (list (make-text-part text)))))
    task))

(defun %fail-task (agent task condition)
  "TASK goes failed unless it is terminal; its status message (role agent) is
   CONDITION's text."
  (%transition-task
   agent task :failed
   :message (make-a2a-message :role :agent
                              :task-id (a2a-task-id task)
                              :context-id (a2a-task-context-id task)
                              :text (princ-to-string condition))))

(defun %run-handler (agent message task)
  "Call AGENT's handler. USE-VALUE supplies a result in its place. An error
   that leaves the call (nobody handled it) marks TASK failed, its status
   message the condition's text, and keeps propagating. An A2A-ERROR is the
   handler's answer to the caller, not a crash: TASK is left as it is."
  (let ((fn (or (a2a-agent-handler agent) #'default-echo-handler))
        (failure nil)
        (returned nil))
    (unwind-protect
         (multiple-value-prog1
             (handler-bind ((error (lambda (condition)
                                     (unless (typep condition 'a2a-error)
                                       (setf failure condition)))))
               (restart-case (funcall fn agent message (%copy-task task))
                 (use-value (value)
                   :report "Use a value as the handler's result"
                   :interactive %read-replacement
                   value)))
           (setf returned t))
      (when (and failure (not returned))
        (%fail-task agent task failure)))))

(defun %history-length (params)
  (let ((cfg (param params "configuration")))
    (or (%param params "historyLength" '(integer 0))
        (and (hash-table-p cfg)
             (%param cfg "historyLength" '(integer 0))))))

(defun %return-immediately (params blocking)
  (let ((cfg (param params "configuration")))
    (cond
      ((not (eq blocking :default)) (not blocking))
      (cfg (and (param cfg "returnImmediately") t))
      (t nil))))

(defun %prepare-task (agent message)
  (let* ((existing-id (a2a-message-task-id message))
         (task (if existing-id
                   (let ((found (%find-task agent existing-id)))
                     ;; Params first: a wrong contextId is invalid-params
                     ;; whatever state the task is in (#25).
                     (let ((msg-ctx (a2a-message-context-id message))
                           (task-ctx (a2a-task-context-id found)))
                       (when (and msg-ctx task-ctx (not (equal msg-ctx task-ctx)))
                         (signal-a2a-error
                          :message "contextId does not match task"
                          :code rpc-protocol:+invalid-params+)))
                     (when (terminal-state-p (a2a-task-state found))
                       (signal-a2a-error
                        :message "task is in a terminal state"
                        :code +a2a-error-unsupported-operation+))
                     found)
                   (make-a2a-task
                    :context-id (or (a2a-message-context-id message)
                                    (make-id "ctx"))
                    :state :submitted))))
    (%with-store (agent)
      (setf (a2a-message-task-id message) (a2a-task-id task)
            (a2a-message-context-id message) (a2a-task-context-id task)
            (a2a-task-history task) (append (a2a-task-history task) (list message))))
    (%store-task agent task)))

(defun %apply-history-length (task history-length)
  (when (and history-length (a2a-task-history task))
    (setf (a2a-task-history task)
          (%slice-history (a2a-task-history task) history-length)))
  task)

;;; --- local agent GFs ------------------------------------------------------

(defmethod fetch-agent-card ((agent a2a-agent) url &key)
  (declare (ignore url))
  (a2a-agent-card agent))

(defmethod serve-agent-card ((agent a2a-agent) card &key)
  (setf (a2a-agent-card agent) card))

(defmethod send-message ((agent a2a-agent) message &key task-id (blocking t))
  (when task-id
    (setf (a2a-message-task-id message) task-id))
  (let ((task (%prepare-task agent message)))
    (if (not blocking)
        (progn
          ;; The handler runs in the background; the caller polls GetTask.
          (%transition-task agent task :submitted)
          (let ((snapshot (%copy-task task)))
            (handler-case (%run-detached agent message task)
              (a2a-error (c)
                (%transition-task agent task :rejected)
                (error c)))
            snapshot))
        (let ((result (%run-handler agent message task)))
          (cond
            ((typep result 'a2a-task)
             (%commit-task agent result))
            ((typep result 'a2a-message)
             (%transition-task agent task :completed :message result)
             result)
            (t
             (signal-a2a-error
              :message "handler must return a task or message"
              :code +a2a-error-invalid-agent-response+)))))))

(defun %require-streaming (agent)
  (unless (a2a-agent-streaming-p agent)
    (signal-a2a-error :message "streaming is not supported"
                      :code +a2a-error-unsupported-operation+)))

(defmethod stream-message ((agent a2a-agent) message &key on-event)
  (%require-streaming agent)
  (let* ((task (%prepare-task agent message)))
    (%transition-task agent task :working)
    (let ((events (list (encode-stream-event :task task)))
          (result (%run-handler agent message task)))
      (cond
        ((typep result 'a2a-message)
         (%transition-task agent task :completed :message result)
         (let ((ev (encode-stream-event :message result)))
           (when on-event (funcall on-event ev))
           (make-a2a-stream-result (list ev))))
        ((typep result 'a2a-task)
         (let ((stored (%commit-task agent result)))
           (when (a2a-task-artifacts stored)
             (push (encode-stream-event :artifact-update stored :last-chunk t) events))
           (push (encode-stream-event :status-update stored) events))
         (let ((ordered (nreverse events)))
           (when on-event
             (mapc on-event ordered))
           (make-a2a-stream-result ordered)))
        (t
         (signal-a2a-error
          :message "handler must return a task or message"
          :code +a2a-error-invalid-agent-response+))))))

(defmethod get-task ((agent a2a-agent) task-id &key history-length)
  (check-type history-length (or null (integer 0)))
  ;; Copy history slice without mutating stored task.
  (%apply-history-length (%copy-task (%find-task agent task-id)) history-length))

(defun %newer-task-p (a b)
  "True when the agent recorded A's status after B's."
  (> (%task-status-change-order (a2a-task-status a))
     (%task-status-change-order (a2a-task-status b))))

(defun %status-after-p (task instant)
  "True when TASK's status timestamp is an instant after INSTANT; a missing or
   unreadable timestamp is not."
  (let ((stamp (task-status-timestamp (a2a-task-status task))))
    (and (stringp stamp)
         (handler-case (datetime-protocol:< instant (datetime-protocol:parse-rfc3339 stamp))
           (datetime-protocol:datetime-parse-error () nil)))))

(defmethod list-tasks ((agent a2a-agent) &key context-id status page-size page-token
                                           history-length include-artifacts
                                           status-timestamp-after)
  (declare (ignore include-artifacts))
  (check-type page-size (or null integer))
  (check-type history-length (or null (integer 0)))
  (let* ((after (when status-timestamp-after
                  (handler-case (datetime-protocol:parse-rfc3339 status-timestamp-after)
                    (datetime-protocol:datetime-parse-error ()
                      (signal-a2a-error
                       :message (format nil "statusTimestampAfter ~s is not RFC 3339"
                                        status-timestamp-after)
                       :code rpc-protocol:+invalid-params+)))))
         (all (loop for task in (%owned-tasks agent)
                    when (and (or (null context-id)
                                  (equal context-id (a2a-task-context-id task)))
                              (or (null status)
                                  (eq status (a2a-task-state task)))
                              (or (null after)
                                  (%status-after-p task after)))
                      collect task))
         (all (sort all #'%newer-task-p))
         (size (or page-size 50))
         (size (min 100 (max 1 size)))
         (start (if (and page-token (stringp page-token) (plusp (length page-token)))
                    (or (parse-integer page-token :junk-allowed t) 0)
                    0))
         (start (min (max 0 start) (length all)))
         (rest (nthcdr start all))
         (page (loop repeat size for task in rest collect task))
         (next (when (nthcdr size rest)
                 (princ-to-string (+ start size)))))
    (list :tasks (mapcar (lambda (task)
                           (%apply-history-length (%copy-task task) history-length))
                         page)
          :page-size size
          :total-size (length all)
          :next-page-token (or next ""))))

(defmethod cancel-task ((agent a2a-agent) task-id &key)
  (let ((task (%find-task agent task-id)))
    (unless (%transition-task agent task :canceled)
      (signal-a2a-error
       :message "task is not cancelable"
       :code +a2a-error-task-not-cancelable+))
    task))

(defmethod resubscribe-task ((agent a2a-agent) task-id &key on-event)
  (%require-streaming agent)
  (let ((task (%find-task agent task-id)))
    (when (terminal-state-p (a2a-task-state task))
      (signal-a2a-error
             :message "cannot subscribe to a terminal task"
             :code +a2a-error-unsupported-operation+))
    (let ((events (list (encode-stream-event :task task))))
      (when on-event
        (mapc on-event events))
      (make-a2a-stream-result events))))

;;; --- dispatch -------------------------------------------------------------

(defun %capability-p (card key)
  (let ((caps (and card (agent-card-capabilities card))))
    (cond
      ((hash-table-p caps)
       (and (param caps (ecase key
                          (:extended-agent-card "extendedAgentCard")
                          (:push-notifications "pushNotifications")
                          (:streaming "streaming")))
            t))
      ((listp caps) (and (getf caps key) t))
      (t nil))))

(defun %encode-list-result (plist include-artifacts history-length)
  (json-object
   "tasks" (map 'vector
                (lambda (task)
                  (encode-task task
                               :history-length history-length
                               :include-artifacts include-artifacts))
                (getf plist :tasks))
   "nextPageToken" (or (getf plist :next-page-token) "")
   "pageSize" (getf plist :page-size)
   "totalSize" (getf plist :total-size)))

(defun %message-param (params)
  "The decoded \"message\" of PARAMS, or invalid-params."
  (decode-message
   (or (param params "message")
       (signal-a2a-error :message "missing message"
                         :code rpc-protocol:+invalid-params+))))

(defvar *a2a-methods* (make-hash-table :test 'equal)
  "The method table: every accepted method spelling → handler (AGENT PARAMS).")

(defmacro define-a2a-method (spellings (agent params) &body body)
  "Store one handler under each of SPELLINGS in *A2A-METHODS*."
  `(let ((handler (lambda (,agent ,params)
                    (declare (ignorable ,agent ,params))
                    ,@body)))
     (dolist (spelling ',spellings)
       (setf (gethash spelling *a2a-methods*) handler))))

(define-a2a-method ("SendMessage" "message/send") (agent params)
  (let* ((message (%message-param params))
         (blocking (not (%return-immediately params :default)))
         (result (send-message agent message :blocking blocking)))
    (encode-send-result result)))

(define-a2a-method ("SendStreamingMessage" "message/stream") (agent params)
  (stream-message agent (%message-param params)))

(define-a2a-method ("GetTask" "tasks/get") (agent params)
  (encode-task (get-task agent (%require-task-id params)
                         :history-length (%history-length params))))

(define-a2a-method ("ListTasks" "tasks/list") (agent params)
  (let ((status (let ((s (%param params "status" 'string)))
                  (when s (task-state-from-wire s))))
        (history-length (%history-length params))
        (include-artifacts (and (param params "includeArtifacts") t))
        (page-token (%param params "pageToken" 'string)))
    (when (and page-token (plusp (length page-token))
               (not (every #'digit-char-p page-token)))
      (signal-a2a-error :message (format nil "pageToken ~s is not valid" page-token)
                        :code rpc-protocol:+invalid-params+))
    (%encode-list-result
     (list-tasks agent
                 :context-id (%param params "contextId" 'string)
                 :status status
                 :page-size (%param params "pageSize" 'integer)
                 :page-token page-token
                 :history-length history-length
                 :include-artifacts include-artifacts
                 :status-timestamp-after (%param params "statusTimestampAfter" 'string))
     include-artifacts
     history-length)))

(define-a2a-method ("CancelTask" "tasks/cancel") (agent params)
  (encode-task (cancel-task agent (%require-task-id params))))

(define-a2a-method ("SubscribeToTask" "tasks/resubscribe" "tasks/subscribe") (agent params)
  (resubscribe-task agent (%require-task-id params)))

(define-a2a-method ("CreateTaskPushNotificationConfig"
                    "GetTaskPushNotificationConfig"
                    "ListTaskPushNotificationConfig"
                    "DeleteTaskPushNotificationConfig"
                    "tasks/pushNotificationConfig/set"
                    "tasks/pushNotificationConfig/get"
                    "tasks/pushNotificationConfig/list"
                    "tasks/pushNotificationConfig/delete")
    (agent params)
  (signal-a2a-error
   :message "push notifications are not supported"
   :code +a2a-error-push-not-supported+))

(define-a2a-method ("GetExtendedAgentCard" "agent/getAuthenticatedExtendedCard") (agent params)
  (unless (%capability-p (a2a-agent-card agent) :extended-agent-card)
    (signal-a2a-error
     :message "extended agent card is not supported"
     :code +a2a-error-unsupported-operation+))
  (let ((card (a2a-agent-extended-card agent)))
    (unless card
      (signal-a2a-error
       :message "extended agent card is not configured"
       :code +a2a-error-extended-card-not-configured+))
    (unless *a2a-principal*
      (signal-a2a-error
       :message "the extended agent card needs an authenticated caller"
       :code +a2a-error-unsupported-operation+))
    (encode-agent-card card)))

(defun dispatch-a2a-method (agent method params &key protocol-version (principal *a2a-principal*))
  "HANDLER for rpc-serve. METHOD is a string. Returns a JSON-able result
   or an a2a-stream-result for streaming methods. PRINCIPAL is the caller as
   the binding authenticated it (default *A2A-PRINCIPAL*): tasks are visible
   only to the principal that created them, and GetExtendedAgentCard needs one."
  (let ((*a2a-principal* principal))
    (let ((params (%ensure-params params))
          (handler (and (stringp method) (gethash method *a2a-methods*))))
      (%check-version params protocol-version)
      (unless handler
        (error 'rpc-protocol:rpc-error
               :code rpc-protocol:+method-not-found+
               :message (format nil "unknown A2A method ~s" method)))
      (funcall handler agent params))))

(defun serve-a2a (agent &rest options &key (transport rpc-protocol:*rpc-transport*)
                  &allow-other-keys)
  "Serve AGENT's A2A methods with RPC-PROTOCOL:RPC-SERVE on TRANSPORT. Each call
   runs as the principal the transport authenticated, RPC-PROTOCOL:*RPC-PRINCIPAL*
   (0.5.0; NIL = anonymous): tasks stay with the caller that created them. Other
   OPTIONS go to RPC-SERVE and on to the transport, e.g. :PORT and :AUTHENTICATE
   for rpc-backend-http. *A2A-PRINCIPAL* around the call does not count."
  (apply #'rpc-protocol:rpc-serve
         (lambda (method params)
           (handler-case
               (dispatch-a2a-method agent method params
                                    :principal rpc-protocol:*rpc-principal*)
             (a2a-error (c)
               (error 'rpc-protocol:rpc-error
                      :message (or (a2a-error-message c) "a2a error")
                      :code (or (a2a-error-code c) rpc-protocol:+internal-error+)
                      :data (a2a-error-data c)))))
         :transport transport
         options))
