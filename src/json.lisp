(in-package #:a2a-protocol)

(defun json-object (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on kvs by #'cddr
          unless (or (null k) (eq v :omit))
            do (setf (gethash k h) v))
    h))

(defun param (obj key &optional default)
  (cond
    ((null obj) default)
    ((hash-table-p obj) (gethash key obj default))
    ((listp obj)
     (let ((cell (assoc key obj :test #'equal)))
       (if cell (cdr cell) default)))
    (t default)))

(defun encode-json (obj)
  (json-protocol:encode obj))

(defun decode-json (string)
  (json-protocol:decode string))

(defun %as-list (seq)
  (cond
    ((null seq) nil)
    ((vectorp seq) (coerce seq 'list))
    ((listp seq) seq)
    (t (list seq))))

;;; --- enums ----------------------------------------------------------------

(defparameter *task-states*
  '((:unspecified . "TASK_STATE_UNSPECIFIED")
    (:submitted . "TASK_STATE_SUBMITTED")
    (:working . "TASK_STATE_WORKING")
    (:completed . "TASK_STATE_COMPLETED")
    (:failed . "TASK_STATE_FAILED")
    (:canceled . "TASK_STATE_CANCELED")
    (:cancelled . "TASK_STATE_CANCELED")
    (:input-required . "TASK_STATE_INPUT_REQUIRED")
    (:rejected . "TASK_STATE_REJECTED")
    (:auth-required . "TASK_STATE_AUTH_REQUIRED")))

(defparameter *roles*
  '((:unspecified . "ROLE_UNSPECIFIED")
    (:user . "ROLE_USER")
    (:agent . "ROLE_AGENT")))

(defun %lookup-wire (table key)
  (or (cdr (assoc key table))
      (error 'a2a-error :message (format nil "unknown enum ~s" key)
                        :code rpc-protocol:+invalid-params+)))

(defun task-state-to-wire (state)
  (%lookup-wire *task-states* state))

(defun %wire-key-match (wire table)
  "The table key whose wire name, or whose own name with - and _ folded,
   equals WIRE (case ignored). Never interns: input is only compared."
  (let ((s (if (stringp wire) wire (princ-to-string wire))))
    (flet ((fold (string) (substitute #\- #\_ string)))
      (car (find-if (lambda (entry)
                      (or (string-equal s (cdr entry))
                          (string-equal (fold s) (fold (symbol-name (car entry))))))
                    table)))))

(defun task-state-from-wire (wire)
  (let ((key (%wire-key-match wire *task-states*)))
    (cond
      ((eq key :cancelled) :canceled)
      (key key)
      (t (error 'a2a-error
                :message "unknown task state"
                :code rpc-protocol:+invalid-params+)))))

(defun role-to-wire (role)
  (%lookup-wire *roles* role))

(defun role-from-wire (wire)
  (or (%wire-key-match wire *roles*)
      (error 'a2a-error
             :message "unknown role"
             :code rpc-protocol:+invalid-params+)))

;;; --- parts / message / artifact / task ------------------------------------

(defun %encode (object)
  (stack-schema:dump object))

(defun %parse (class obj)
  "OBJ (decoded JSON) as an instance of the wire schema CLASS. A field that
   does not fit is an A2A invalid-params error with the schema error as cause."
  (handler-bind ((stack-schema:schema-validation-error
                   (lambda (c)
                     (signal-a2a-error :message (princ-to-string c)
                                       :code rpc-protocol:+invalid-params+
                                       :cause c))))
    (stack-schema:parse class obj :coerce t)))

(defgeneric encode-part (part)
  (:documentation "PART as its A2A 1.0 JSON object.")
  (:method ((part a2a-text-part)) (%encode part))
  (:method ((part a2a-file-part)) (%encode part))
  (:method ((part a2a-data-part)) (%encode part)))

(defun %has-key (obj key)
  "KEY is present in OBJ (hash table or alist), whatever its value."
  (cond ((hash-table-p obj) (nth-value 1 (gethash key obj)))
        ((listp obj) (and (find key obj :key (lambda (e) (and (consp e) (car e)))
                                        :test #'equal)
                          t))))

(defun decode-part (obj)
  "OBJ as a text, file or data part, by which of text / raw, url / data it
   has. Exactly one of the four (A2A 1.0 oneof), else invalid-params."
  (let ((kinds (loop for (key . class) in '(("text" . a2a-text-part)
                                            ("raw" . a2a-file-part)
                                            ("url" . a2a-file-part)
                                            ("data" . a2a-data-part))
                     when (%has-key obj key) collect class)))
    (unless (= 1 (length kinds))
      (signal-a2a-error
       :message (format nil "a part has exactly one of text, raw, url, data (~d given)"
                        (length kinds))
       :code rpc-protocol:+invalid-params+
       :data obj))
    (%parse (first kinds) obj)))

(defun encode-message (message)
  (%encode message))

(defun decode-message (obj)
  (%parse 'a2a-message obj))

(defun encode-artifact (artifact)
  (%encode artifact))

(defun decode-artifact (obj)
  (%parse 'a2a-artifact obj))

(defun encode-task-status (status)
  (%encode status))

(defun decode-task-status (obj)
  (%parse 'task-status obj))

(defun %slice-history (history history-length)
  (cond
    ((null history-length) history)
    ((zerop history-length) nil)
    ((<= (length history) history-length) history)
    (t (subseq history (- (length history) history-length)))))

(defun encode-task (task &key history-length (include-artifacts t))
  (let ((wire (%encode task))
        (history (%slice-history (a2a-task-history task) history-length)))
    (when include-artifacts
      (setf (gethash "artifacts" wire)
            (map 'vector #'encode-artifact (a2a-task-artifacts task))))
    (when history
      (setf (gethash "history" wire) (map 'vector #'encode-message history)))
    wire))

(defun decode-task (obj)
  (%parse 'a2a-task obj))

(defun encode-send-result (value)
  (cond
    ((typep value 'a2a-task) (json-object "task" (encode-task value)))
    ((typep value 'a2a-message) (json-object "message" (encode-message value)))
    ((hash-table-p value) value)
    (t (error 'a2a-error
              :message "SendMessage must return a task or message"
              :code +a2a-error-invalid-agent-response+))))

(defun decode-send-result (obj)
  (cond
    ((null obj) nil)
    ((param obj "task") (decode-task (param obj "task")))
    ((param obj "message") (decode-message (param obj "message")))
    ((param obj "id") (decode-task obj))
    ((param obj "messageId") (decode-message obj))
    (t (error 'a2a-error
              :message "SendMessage result has neither task nor message"
              :code +a2a-error-invalid-agent-response+
              :data obj))))

(defun encode-stream-event (kind value &key append last-chunk metadata)
  (ecase kind
    (:task (json-object "task" (encode-task value)))
    (:message (json-object "message" (encode-message value)))
    (:status-update
     (json-object
      "statusUpdate"
      (json-object "taskId" (a2a-task-id value)
                   "contextId" (or (a2a-task-context-id value) :omit)
                   "status" (encode-task-status (a2a-task-status value))
                   "metadata" (or metadata :omit))))
    (:artifact-update
     (json-object
      "artifactUpdate"
      (json-object "taskId" (a2a-task-id value)
                   "contextId" (or (a2a-task-context-id value) :omit)
                   "artifact" (encode-artifact (first (a2a-task-artifacts value)))
                   "append" (if append t :omit)
                   "lastChunk" (if last-chunk t :omit)
                   "metadata" (or metadata :omit))))))

;;; --- agent card -----------------------------------------------------------

(defun %encode-capabilities (caps)
  (cond
    ((hash-table-p caps) caps)
    ((listp caps)
     (json-object
      "streaming" (if (getf caps :streaming) t nil)
      "pushNotifications" (if (getf caps :push-notifications) t nil)
      "extendedAgentCard" (if (getf caps :extended-agent-card) t :omit)))
    (t (json-object "streaming" t "pushNotifications" nil))))

(defun %decode-capabilities (obj)
  (if (hash-table-p obj)
      (list :streaming (and (param obj "streaming") t)
            :push-notifications (and (param obj "pushNotifications") t)
            :extended-agent-card (and (param obj "extendedAgentCard") t))
      '(:streaming t :push-notifications nil)))

(defun encode-agent-interface (iface)
  (%encode iface))

(defun decode-agent-interface (obj)
  (%parse 'agent-interface obj))

(defun encode-agent-skill (skill)
  (%encode skill))

(defun decode-agent-skill (obj)
  (%parse 'agent-skill obj))

(defun encode-agent-card (card)
  "A2A 1.0: protocolVersion and url live on supportedInterfaces[], not the card root."
  (%encode card))

(defun decode-agent-card (obj)
  "A legacy root url, and no supportedInterfaces, makes one interface
   (INITIALIZE-INSTANCE of AGENT-CARD)."
  (%parse 'agent-card obj))

;;; --- wire fields that need a mapping on DUMP ----------------------------

(defmethod stack-schema:dump-field ((schema (eql 'a2a-message)) (slot (eql 'role)) value)
  (role-to-wire value))

(defmethod stack-schema:dump-field ((schema (eql 'a2a-message)) (slot (eql 'parts)) value)
  (map 'vector #'encode-part value))

(defmethod stack-schema:dump-field ((schema (eql 'a2a-artifact)) (slot (eql 'parts)) value)
  (map 'vector #'encode-part value))

(defmethod stack-schema:dump-field ((schema (eql 'task-status)) (slot (eql 'state)) value)
  (task-state-to-wire value))

(defmethod stack-schema:dump-field ((schema (eql 'agent-card)) (slot (eql 'supported-interfaces))
                                    value)
  (map 'vector #'encode-agent-interface (or value (%default-interfaces nil))))

(defmethod stack-schema:dump-field ((schema (eql 'agent-card)) (slot (eql 'capabilities)) value)
  (%encode-capabilities value))

(defmethod stack-schema:dump-field ((schema (eql 'agent-card)) (slot (eql 'default-input-modes))
                                    value)
  (coerce (or value '("text/plain")) 'vector))

(defmethod stack-schema:dump-field ((schema (eql 'agent-card)) (slot (eql 'default-output-modes))
                                    value)
  (coerce (or value '("text/plain")) 'vector))

;;; --- wire fields that need a mapping on PARSE ---------------------------

(defmethod stack-schema:coerce-field ((schema (eql 'a2a-message)) (slot (eql 'role)) value)
  (role-from-wire value))

(defmethod stack-schema:coerce-field ((schema (eql 'a2a-message)) (slot (eql 'parts)) value)
  (unless (eq value :null)
    (mapcar #'decode-part (%as-list value))))

(defmethod stack-schema:coerce-field ((schema (eql 'a2a-artifact)) (slot (eql 'parts)) value)
  (unless (eq value :null)
    (mapcar #'decode-part (%as-list value))))

(defmethod stack-schema:coerce-field ((schema (eql 'task-status)) (slot (eql 'state)) value)
  (task-state-from-wire value))

(defmethod stack-schema:coerce-field ((schema (eql 'agent-card)) (slot (eql 'capabilities)) value)
  (%decode-capabilities value))

(defmethod stack-schema:coerce-field ((schema (eql 'agent-card)) (slot (eql 'security-schemes))
                                      value)
  (and (hash-table-p value) value))
