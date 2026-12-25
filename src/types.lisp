(in-package #:a2a-protocol)

;;; Strings are not EQL across reloads — SBCL DEFCONSTANT-UNEQL.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (boundp '+a2a-protocol-version+)
    (defconstant +a2a-protocol-version+ "1.0"
      "Preferred A2A protocol version.")))

(defparameter *supported-protocol-versions*
  (list +a2a-protocol-version+ "0.3")
  "Newest-first versions this implementation speaks. Empty A2A-Version ⇒ 0.3 per spec.")

(defvar *a2a-backend* nil)

(defvar *a2a-principal* nil
  "Who is calling, as the binding authenticated them (any EQUAL-comparable
   value; NIL = anonymous). DISPATCH-A2A-METHOD binds it from :PRINCIPAL.
   An A2A-AGENT stores it on each task it creates and shows a task only to
   the same principal. GetExtendedAgentCard needs a non-NIL principal.")

(defclass a2a-backend ()
  ()
  (:documentation "Transport adapter. Concrete backends live in a2a-backend-*."))

(defun make-id (&optional prefix)
  "Fresh id: an RFC 9562 UUIDv7 string, after \"PREFIX-\" when PREFIX is given.
   Its 74 random bits come from the secrets-protocol CSPRNG, so ids are
   unguessable and do not repeat across images (CL RANDOM did both)."
  (let ((uuid (secrets-protocol:uuid :version :v7)))
    (if prefix
        (concatenate 'string prefix "-" uuid)
        uuid)))

;;; --- card -----------------------------------------------------------------

(stack-schema:defschema wire-object ()
  (:key-style :camel)
  (:extra :ignore))

;;; Wire base. Absent = unbound: DUMP omits it, a reader answers NIL.

(defmethod slot-unbound (class (object wire-object) slot)
  (declare (ignore class slot))
  nil)

(defmethod (setf c2mop:slot-value-using-class) :after
  (value class (object wire-object) slot)
  "NIL written to an :optional slot means absent: make it unbound."
  (declare (ignore class))
  (when (and (null value) (stack-schema:slot-optional-p slot))
    (slot-makunbound object (c2mop:slot-definition-name slot))))

(stack-schema:defschema agent-interface (wire-object)
  (url string :initform nil :accessor agent-interface-url)
  (protocol-binding string :initform "JSONRPC"
                           :accessor agent-interface-protocol-binding)
  (protocol-version string :initform +a2a-protocol-version+
                           :accessor agent-interface-protocol-version)
  (tenant string :optional t :accessor agent-interface-tenant))

(defun make-agent-interface (url &key (protocol-binding "JSONRPC")
                                   (protocol-version +a2a-protocol-version+)
                                   tenant)
  (make-instance 'agent-interface
                 :url url
                 :protocol-binding protocol-binding
                 :protocol-version protocol-version
                 :tenant tenant))

(stack-schema:defschema agent-skill (wire-object)
  (id string :initform "skill" :accessor agent-skill-id)
  (name string :initform nil :accessor agent-skill-name)
  (description string :initform "" :accessor agent-skill-description)
  (tags (list string) :initform (list "echo") :dump nil :accessor agent-skill-tags)
  (examples (list string) :optional t :accessor agent-skill-examples)
  (input-modes (list string) :optional t :accessor agent-skill-input-modes)
  (output-modes (list string) :optional t :accessor agent-skill-output-modes)
  (:compute tags (self) (coerce (agent-skill-tags self) 'vector)))

(defmethod shared-initialize :after ((skill agent-skill) slot-names &key)
  (declare (ignore slot-names))
  (unless (agent-skill-name skill)
    (setf (slot-value skill 'name) (agent-skill-id skill))))

(defun make-agent-skill (id &key name description tags examples input-modes output-modes)
  (make-instance 'agent-skill
                 :id id
                 :name (or name id)
                 :description (or description "")
                 :tags (or tags '("echo"))
                 :examples examples
                 :input-modes input-modes
                 :output-modes output-modes))

(stack-schema:defschema agent-card (wire-object)
  (name string :initform "cl-stack-a2a" :accessor agent-card-name)
  (description string :initform "A2A agent" :accessor agent-card-description)
  (version string :initform "0.1.0" :accessor agent-card-version)
  ;; A2A 1.0: protocolVersion and url live on supportedInterfaces[], not the root.
  (supported-interfaces (list agent-interface) :initform nil :dump nil
                                               :accessor agent-card-supported-interfaces)
  (capabilities t :initform (list :streaming t :push-notifications nil) :dump nil
                  :accessor agent-card-capabilities)
  (default-input-modes (list string) :initform (list "text/plain") :dump nil
    :accessor agent-card-default-input-modes)
  (default-output-modes (list string) :initform (list "text/plain") :dump nil
    :accessor agent-card-default-output-modes)
  (skills (list agent-skill) :initform nil :dump nil :accessor agent-card-skills)
  (documentation-url string :optional t :accessor agent-card-documentation-url)
  (icon-url string :optional t :accessor agent-card-icon-url)
  ;; securitySchemes: JSON object, name → scheme.
  (security-schemes t :optional t :accessor agent-card-security-schemes)
  ;; security: list of JSON objects, scheme name → scopes.
  (security (list t) :optional t :accessor agent-card-security)
  ;; legacy root url: read, never written
  (url string :optional t :dump nil :accessor agent-card-url)
  (provider t :wire nil :initform nil :accessor agent-card-provider)
  (:compute supported-interfaces (self)
            (map 'vector #'encode-agent-interface (%card-interfaces self)))
  (:compute capabilities (self)
            (%encode-capabilities (agent-card-capabilities self)))
  (:compute default-input-modes (self)
            (coerce (or (agent-card-default-input-modes self) '("text/plain")) 'vector))
  (:compute default-output-modes (self)
            (coerce (or (agent-card-default-output-modes self) '("text/plain")) 'vector))
  (:compute skills (self)
            (map 'vector #'encode-agent-skill (agent-card-skills self))))

(defun %default-interfaces (url)
  (list (make-agent-interface (or url "http://127.0.0.1/"))))

(defun make-agent-card (&key name description version supported-interfaces
                          capabilities default-input-modes default-output-modes
                          skills documentation-url icon-url provider url
                          security-schemes security)
  (make-instance 'agent-card
                 :name (or name "cl-stack-a2a")
                 :description (or description "A2A agent")
                 :version (or version "0.1.0")
                 :supported-interfaces (or supported-interfaces
                                           (%default-interfaces url))
                 :capabilities (or capabilities '(:streaming t :push-notifications nil))
                 :default-input-modes (or default-input-modes '("text/plain"))
                 :default-output-modes (or default-output-modes '("text/plain"))
                 :skills skills
                 :documentation-url documentation-url
                 :icon-url icon-url
                 :provider provider
                 :url url
                 :security-schemes security-schemes
                 :security security))

;;; --- message / part / artifact / task -------------------------------------

(stack-schema:defschema a2a-part (wire-object)
  (media-type string :optional t :aliases ("mimeType") :accessor a2a-part-media-type)
  (metadata t :optional t :accessor a2a-part-metadata))

(setf (documentation 'a2a-part 'type)
      "A message or artifact part: A2A-TEXT-PART, A2A-FILE-PART or A2A-DATA-PART.
   These are STACK-SCHEMA:DEFSCHEMA classes: define a subclass with DEFSCHEMA,
   not DEFCLASS (that signals INVALID-SUPERCLASS). ENCODE-PART is inherited;
   add a method for another wire shape.")

;;; A part is exactly one kind. Readers of the other kinds answer NIL.

(defgeneric a2a-part-text (part) (:method ((part a2a-part)) nil))

(defgeneric a2a-part-raw (part) (:method ((part a2a-part)) nil))

(defgeneric a2a-part-url (part) (:method ((part a2a-part)) nil))

(defgeneric a2a-part-filename (part) (:method ((part a2a-part)) nil))

(defgeneric a2a-part-data (part) (:method ((part a2a-part)) nil))

(stack-schema:defschema a2a-text-part (a2a-part)
  (text string :accessor a2a-part-text))

(stack-schema:defschema a2a-file-part (a2a-part)
  (raw string :optional t :accessor a2a-part-raw)
  (url string :optional t :accessor a2a-part-url)
  (filename string :optional t :accessor a2a-part-filename))

(stack-schema:defschema a2a-data-part (a2a-part)
  ;; required: NIL stays bound and goes out as false
  (data t :accessor a2a-part-data))

(defun make-text-part (text &key media-type metadata)
  (make-instance 'a2a-text-part :text (if (stringp text) text (princ-to-string text))
                                :media-type media-type :metadata metadata))

(defun make-data-part (data &key media-type metadata)
  (make-instance 'a2a-data-part :data data :media-type media-type :metadata metadata))

(defun make-file-part (&key raw url filename media-type metadata)
  (make-instance 'a2a-file-part :raw raw :url url :filename filename
                                :media-type media-type :metadata metadata))

(stack-schema:defschema a2a-message (wire-object)
  (message-id string :initform (make-id "msg") :aliases ("message_id")
                     :accessor a2a-message-id)
  (context-id string :optional t :aliases ("context_id") :accessor a2a-message-context-id)
  (task-id string :optional t :aliases ("task_id") :accessor a2a-message-task-id)
  (role keyword :initform :user :dump nil :accessor a2a-message-role)
  (parts list :initform nil :dump nil :accessor a2a-message-parts)
  (metadata t :optional t :accessor a2a-message-metadata)
  (extensions (list string) :optional t :accessor a2a-message-extensions)
  (reference-task-ids (list string) :optional t :aliases ("reference_task_ids")
                                    :accessor a2a-message-reference-task-ids)
  (:compute role (self) (role-to-wire (a2a-message-role self)))
  (:compute parts (self) (map 'vector #'encode-part (a2a-message-parts self))))

(defun make-a2a-message (&key message-id context-id task-id (role :user) parts
                           metadata extensions reference-task-ids text)
  (make-instance 'a2a-message
                 :message-id (or message-id (make-id "msg"))
                 :context-id context-id
                 :task-id task-id
                 :role role
                 :parts (or parts (when text (list (make-text-part text))))
                 :metadata metadata
                 :extensions extensions
                 :reference-task-ids reference-task-ids))

(defun message-text (message)
  (loop for part in (a2a-message-parts message)
        for text = (a2a-part-text part)
        when text return text))

(stack-schema:defschema a2a-artifact (wire-object)
  (artifact-id string :initform (make-id "art") :aliases ("artifact_id")
                      :accessor a2a-artifact-id)
  (name string :optional t :accessor a2a-artifact-name)
  (description string :optional t :accessor a2a-artifact-description)
  (parts list :initform nil :dump nil :accessor a2a-artifact-parts)
  (metadata t :optional t :accessor a2a-artifact-metadata)
  (extensions (list string) :optional t :accessor a2a-artifact-extensions)
  (:compute parts (self) (map 'vector #'encode-part (a2a-artifact-parts self))))

(defun make-a2a-artifact (&key artifact-id name description parts metadata extensions)
  (make-instance 'a2a-artifact
                 :artifact-id (or artifact-id (make-id "art"))
                 :name name
                 :description description
                 :parts parts
                 :metadata metadata
                 :extensions extensions))

(stack-schema:defschema task-status (wire-object)
  (state keyword :initform :submitted :dump nil :accessor task-status-state)
  (message a2a-message :optional t :accessor task-status-message)
  (timestamp string :optional t :accessor task-status-timestamp)
  ;; Internal real time the status was made or its state last changed: when a
  ;; terminal task became terminal, the start of its TASK-TTL (#18).
  (changed-at t :wire nil :initform (get-internal-real-time)
                :accessor %task-status-changed-at)
  (:compute state (self) (task-state-to-wire (task-status-state self))))

(defmethod (setf task-status-state) :before (state (status task-status))
  (unless (eq state (task-status-state status))
    (setf (slot-value status 'changed-at) (get-internal-real-time))))

(defun iso8601-now ()
  "Now as RFC 3339 in UTC, with the fraction of the second (#35)."
  (datetime-protocol:print-rfc3339 (datetime-protocol:now)))

(defun make-task-status (state &key message timestamp)
  (make-instance 'task-status
                 :state state :message message
                 :timestamp (or timestamp (iso8601-now))))

(stack-schema:defschema a2a-task (wire-object)
  (id string :initform (make-id "task") :accessor a2a-task-id)
  (context-id string :optional t :initform (make-id "ctx") :aliases ("context_id")
                     :accessor a2a-task-context-id)
  (status task-status :initform (make-task-status :submitted) :accessor a2a-task-status)
  ;; ENCODE-TASK writes these two: include-artifacts, history-length
  (artifacts (list a2a-artifact) :initform nil :dump nil :accessor a2a-task-artifacts)
  (history (list a2a-message) :initform nil :dump nil :accessor a2a-task-history)
  (metadata t :optional t :accessor a2a-task-metadata))

(defun make-a2a-task (&key id context-id status artifacts history metadata state)
  (make-instance 'a2a-task
                 :id (or id (make-id "task"))
                 :context-id (or context-id (make-id "ctx"))
                 :status (or status (make-task-status (or state :submitted)))
                 :artifacts artifacts
                 :history history
                 :metadata metadata))

(defun a2a-task-state (task)
  (task-status-state (a2a-task-status task)))

(defun (setf a2a-task-state) (state task)
  (let ((st (a2a-task-status task)))
    (setf (task-status-state st) state
          (task-status-timestamp st) (iso8601-now))
    state))

(defun terminal-state-p (state)
  (member state '(:completed :failed :canceled :rejected)))

(defclass a2a-stream-result ()
  ((events :initarg :events :accessor a2a-stream-events :initform nil)))

(defun make-a2a-stream-result (events)
  (make-instance 'a2a-stream-result :events events))

;;; --- agent ----------------------------------------------------------------

(defclass a2a-agent (a2a-backend)
  ((name :initarg :name :accessor a2a-agent-name :initform "cl-stack-a2a")
   (card :initarg :card :accessor a2a-agent-card :initform nil)
   (extended-card :initarg :extended-card :accessor a2a-agent-extended-card
                  :initform nil)
   ;; Task store: TASKS and OWNERS (task id → principal) under LOCK.
   (tasks :initarg :tasks :accessor a2a-agent-tasks
          :initform (make-hash-table :test 'equal))
   (owners :initform (make-hash-table :test 'equal) :reader %a2a-agent-owners)
   (lock :initform (concurrency-protocol:make-lock :name "a2a-agent tasks")
         :reader %a2a-agent-lock)
   (max-tasks :initarg :max-tasks :accessor a2a-agent-max-tasks :initform 10000
              :documentation "Most tasks kept. When full, the oldest terminal
   task is dropped; with none, a new task is refused.")
   (task-ttl :initarg :task-ttl :accessor a2a-agent-task-ttl :initform nil
             :documentation "Seconds a terminal task is kept, or NIL (no limit).
   An expired terminal task is dropped on the next access or insert.")
   ;; Internal real time of the last full TTL sweep (#19).
   (swept-at :initform (get-internal-real-time) :accessor %a2a-agent-swept-at)
   (executor :initarg :executor :accessor a2a-agent-executor :initform nil
             :documentation "Function of one thunk that runs a non-blocking
   send's handler off the request. NIL: a new thread (concurrency-protocol).")
   (max-running :initarg :max-running :accessor a2a-agent-max-running :initform 32
                :documentation "Most non-blocking handlers running at once on the
   default thread executor; past it a non-blocking send is refused.")
   (running :initform 0 :accessor %a2a-agent-running)
   (handler :initarg :handler :accessor a2a-agent-handler :initform nil)
   (streaming-p :initarg :streaming-p :accessor a2a-agent-streaming-p
                :initform t)))

(defun %plist-put (plist key value)
  (let ((copy (copy-list plist)))
    (setf (getf copy key) value)
    copy))

(defun make-a2a-agent (&key name card extended-card handler (streaming-p t) url
                         (max-tasks 10000) task-ttl executor)
  (let* ((name (or name "cl-stack-a2a"))
         (card (or card
                   (make-agent-card
                    :name name
                    :description "Echo A2A agent"
                    :url url
                    :skills (list (make-agent-skill "echo"
                                                    :name "Echo"
                                                    :description "Echoes the first text part"
                                                    :tags '("echo"))))))
         (caps (agent-card-capabilities card)))
    (when (and extended-card (listp caps) (not (getf caps :extended-agent-card)))
      (setf (agent-card-capabilities card)
            (%plist-put caps :extended-agent-card t)))
    (make-instance 'a2a-agent
                   :name name
                   :card card
                   :extended-card extended-card
                   :handler handler
                   :streaming-p streaming-p
                   :max-tasks max-tasks
                   :task-ttl task-ttl
                   :executor executor)))
