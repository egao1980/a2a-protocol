(in-package a2a-protocol/tests)

;;; #24 contract (team-solve): one field table per wire type
;;; (stack-schema:defschema), parts as three classes, one error table.
;;; Brief: cl-stack docs/capabilities/a2a.md, "Wire types (a2a-protocol 0.8.0)".

(defun %external (name)
  "The symbol NAME exported from A2A-PROTOCOL, or NIL. Lets this file read
   before the exports exist; checks the public interface only."
  (multiple-value-bind (symbol status) (find-symbol name :a2a-protocol)
    (and (eq status :external) symbol)))

(defun %json-equal (a b)
  "Decoded JSON A and B are the same value; strings compare case-sensitively."
  (cond ((and (hash-table-p a) (hash-table-p b))
         (and (= (hash-table-count a) (hash-table-count b))
              (loop for k being the hash-keys of a using (hash-value v)
                    always (multiple-value-bind (w present) (gethash k b)
                             (and present (%json-equal v w))))))
        ((and (typep a '(and vector (not string)))
              (typep b '(and vector (not string))))
         (and (= (length a) (length b)) (every #'%json-equal a b)))
        ((and (consp a) (consp b))
         (and (= (length a) (length b)) (every #'%json-equal a b)))
        (t (equal a b))))

(defun %decode-one-part (part-json)
  "The single part of a message whose parts are [PART-JSON]."
  (first (a2a-protocol:a2a-message-parts
          (a2a-protocol:decode-message
           (a2a-protocol:decode-json
            (format nil "{\"messageId\":\"m\",\"role\":\"ROLE_USER\",\"parts\":[~a]}"
                    part-json))))))

;;; --- parts as three classes ----------------------------------------------

(deftest-parametrize part-classes-are-exported-subclasses
    ((name) ("A2A-TEXT-PART") ("A2A-FILE-PART") ("A2A-DATA-PART"))
  (let ((symbol (%external name)))
    (ok symbol (format nil "~a is exported" name))
    (ok (and symbol (find-class symbol nil)
             (subtypep symbol 'a2a-protocol:a2a-part))
        (format nil "~a is a subclass of a2a-part" name))))

(deftest-parametrize constructors-return-part-classes
    ((name make)
     ("A2A-TEXT-PART" (lambda () (a2a-protocol:make-text-part "hi")))
     ("A2A-FILE-PART" (lambda () (a2a-protocol:make-file-part :url "https://example.com/a")))
     ("A2A-FILE-PART" (lambda () (a2a-protocol:make-file-part :raw "AAEC")))
     ("A2A-DATA-PART" (lambda () (a2a-protocol:make-data-part 1)))
     ("A2A-DATA-PART" (lambda () (a2a-protocol:make-data-part nil))))
  (let ((class (%external name)))
    (ok (and class (typep (funcall make) class)) name)))

(deftest-parametrize decode-picks-the-part-class
    ((json name check)
     ("{\"text\":\"hi\"}" "A2A-TEXT-PART"
      (lambda (p) (equal "hi" (a2a-protocol:a2a-part-text p))))
     ("{\"kind\":\"text\",\"text\":\"hi\"}" "A2A-TEXT-PART"
      (lambda (p) (equal "hi" (a2a-protocol:a2a-part-text p))))
     ("{\"url\":\"https://example.com/a\",\"mimeType\":\"image/png\"}" "A2A-FILE-PART"
      (lambda (p) (and (equal "https://example.com/a" (a2a-protocol:a2a-part-url p))
                       (equal "image/png" (a2a-protocol:a2a-part-media-type p)))))
     ("{\"raw\":\"AAEC\",\"filename\":\"b.bin\"}" "A2A-FILE-PART"
      (lambda (p) (and (equal "AAEC" (a2a-protocol:a2a-part-raw p))
                       (equal "b.bin" (a2a-protocol:a2a-part-filename p)))))
     ("{\"data\":{\"k\":1}}" "A2A-DATA-PART"
      (lambda (p) (eql 1 (gethash "k" (a2a-protocol:a2a-part-data p)))))
     ("{\"data\":false}" "A2A-DATA-PART"
      (lambda (p) (null (a2a-protocol:a2a-part-data p))))
     ("{\"data\":null}" "A2A-DATA-PART"
      (lambda (p) (eq :null (a2a-protocol:a2a-part-data p))))
     ("{\"data\":0}" "A2A-DATA-PART"
      (lambda (p) (eql 0 (a2a-protocol:a2a-part-data p)))))
  (let ((part (%decode-one-part json))
        (class (%external name)))
    (ok (and class (typep part class)) (format nil "~a decodes as ~a" json name))
    (ok (funcall check part) (format nil "~a keeps its fields" json))))

(deftest-parametrize data-part-round-trips
    ((value wire)
     (nil "false")
     (:null "null")
     (0 "0")
     ("" "\"\""))
  (let* ((message (a2a-protocol:make-a2a-message
                   :message-id "m" :parts (list (a2a-protocol:make-data-part value))))
         (text (a2a-protocol:encode-json (a2a-protocol:encode-message message)))
         (back (first (a2a-protocol:a2a-message-parts
                       (a2a-protocol:decode-message (a2a-protocol:decode-json text))))))
    (ok (search (format nil "\"data\":~a" wire) text)
        (format nil "~s is on the wire as ~a: ~a" value wire text))
    (ok (and (%external "A2A-DATA-PART") (typep back (%external "A2A-DATA-PART")))
        "decodes as a data part")
    (ok (equal value (a2a-protocol:a2a-part-data back)) "same value back")))

(deftest-parametrize part-is-exactly-one-kind
    ((json)
     ("{}")
     ("{\"text\":\"a\",\"data\":1}")
     ("{\"url\":\"https://example.com/a\",\"raw\":\"AAEC\"}"))
  (let ((code (handler-case (progn (%decode-one-part json) :no-error)
                (a2a-protocol:a2a-error (c) (a2a-protocol:a2a-error-code c)))))
    (ok (eql rpc-protocol:+invalid-params+ code)
        (format nil "~a: ~s" json code))))

(deftest encode-part-is-a-generic-function
  (let ((encode (%external "ENCODE-PART"))
        (decode (%external "DECODE-PART")))
    (ok (and encode (typep (fdefinition encode) 'generic-function)) "encode-part")
    (ok (and decode (fboundp decode)) "decode-part")
    (when (and encode (typep (fdefinition encode) 'generic-function))
      (dolist (name '("A2A-TEXT-PART" "A2A-FILE-PART" "A2A-DATA-PART"))
        (let ((class (and (%external name) (find-class (%external name) nil))))
          (ok (and class (find-method (fdefinition encode) '() (list class) nil))
              (format nil "an encode-part method on ~a" name)))))))

;;; --- one field table per wire type ---------------------------------------

(deftest-parametrize wire-types-are-schemas
    ((name)
     ("A2A-MESSAGE") ("A2A-ARTIFACT") ("A2A-TASK") ("TASK-STATUS")
     ("AGENT-CARD") ("AGENT-SKILL") ("AGENT-INTERFACE")
     ("A2A-TEXT-PART") ("A2A-FILE-PART") ("A2A-DATA-PART"))
  (let ((symbol (%external name)))
    (ok (and symbol (find-class symbol nil)
             (typep (find-class symbol) 'stack-schema:schema-class))
        (format nil "~a is a stack-schema:schema-class" name))))

;;; Frozen from a2a-protocol 0.7.0: the refactor keeps the wire unchanged.
(defun %fixture-message ()
  (a2a-protocol:make-a2a-message
   :message-id "msg-1" :context-id "ctx-1" :task-id "task-1" :role :agent
   :parts (list (a2a-protocol:make-text-part "hello" :media-type "text/plain")
                (a2a-protocol:make-file-part :url "https://example.com/a.png"
                                             :filename "a.png" :media-type "image/png")
                (a2a-protocol:make-file-part :raw "AAEC" :filename "b.bin")
                (a2a-protocol:make-data-part (a2a-protocol:json-object "k" 1 "ok" t)))
   :metadata (a2a-protocol:json-object "m" "v")
   :extensions (list "https://example.com/ext")
   :reference-task-ids (list "task-0")))

(defun %fixture-task ()
  (a2a-protocol:make-a2a-task
   :id "task-1" :context-id "ctx-1"
   :status (a2a-protocol:make-task-status
            :input-required
            :message (a2a-protocol:make-a2a-message :message-id "msg-2" :role :agent
                                                    :text "more?")
            :timestamp "2026-12-25T00:00:00Z")
   :artifacts (list (a2a-protocol:make-a2a-artifact
                     :artifact-id "art-1" :name "out" :description "d"
                     :parts (list (a2a-protocol:make-text-part "x"))))
   :history (list (%fixture-message))
   :metadata (a2a-protocol:json-object "n" 2)))

(defun %fixture-card ()
  (a2a-protocol:make-agent-card
   :name "Recipe" :description "cooks" :version "1.2.3"
   :supported-interfaces (list (a2a-protocol:make-agent-interface
                                "https://example.com/a2a"
                                :protocol-binding "JSONRPC" :tenant "t1"))
   :capabilities (list :streaming t :push-notifications nil)
   :default-input-modes (list "text/plain")
   :default-output-modes (list "application/json")
   :skills (list (a2a-protocol:make-agent-skill
                  "echo" :name "Echo" :description "echoes" :tags (list "util")
                  :examples (list "hi") :input-modes (list "text/plain")
                  :output-modes (list "text/plain")))
   :documentation-url "https://example.com/doc"
   :icon-url "https://example.com/i.png"
   :provider (a2a-protocol:json-object "organization" "Ex" "url" "https://example.com")
   :security-schemes (a2a-protocol:json-object
                      "bearer" (a2a-protocol:json-object
                                "httpAuthSecurityScheme"
                                (a2a-protocol:json-object "scheme" "bearer")))
   :security (list (a2a-protocol:json-object "bearer" #()))))

(defparameter *golden-message*
  "{\"contextId\":\"ctx-1\",\"extensions\":[\"https://example.com/ext\"],\"messageId\":\"msg-1\",\"metadata\":{\"m\":\"v\"},\"parts\":[{\"mediaType\":\"text/plain\",\"text\":\"hello\"},{\"filename\":\"a.png\",\"mediaType\":\"image/png\",\"url\":\"https://example.com/a.png\"},{\"filename\":\"b.bin\",\"raw\":\"AAEC\"},{\"data\":{\"k\":1,\"ok\":true}}],\"referenceTaskIds\":[\"task-0\"],\"role\":\"ROLE_AGENT\",\"taskId\":\"task-1\"}")

(defparameter *golden-task*
  "{\"artifacts\":[{\"artifactId\":\"art-1\",\"description\":\"d\",\"name\":\"out\",\"parts\":[{\"text\":\"x\"}]}],\"contextId\":\"ctx-1\",\"history\":[{\"contextId\":\"ctx-1\",\"extensions\":[\"https://example.com/ext\"],\"messageId\":\"msg-1\",\"metadata\":{\"m\":\"v\"},\"parts\":[{\"mediaType\":\"text/plain\",\"text\":\"hello\"},{\"filename\":\"a.png\",\"mediaType\":\"image/png\",\"url\":\"https://example.com/a.png\"},{\"filename\":\"b.bin\",\"raw\":\"AAEC\"},{\"data\":{\"k\":1,\"ok\":true}}],\"referenceTaskIds\":[\"task-0\"],\"role\":\"ROLE_AGENT\",\"taskId\":\"task-1\"}],\"id\":\"task-1\",\"metadata\":{\"n\":2},\"status\":{\"message\":{\"messageId\":\"msg-2\",\"parts\":[{\"text\":\"more?\"}],\"role\":\"ROLE_AGENT\"},\"state\":\"TASK_STATE_INPUT_REQUIRED\",\"timestamp\":\"2026-12-25T00:00:00Z\"}}")

(defparameter *golden-card*
  "{\"capabilities\":{\"pushNotifications\":false,\"streaming\":true},\"defaultInputModes\":[\"text/plain\"],\"defaultOutputModes\":[\"application/json\"],\"description\":\"cooks\",\"documentationUrl\":\"https://example.com/doc\",\"iconUrl\":\"https://example.com/i.png\",\"name\":\"Recipe\",\"security\":[{\"bearer\":[]}],\"securitySchemes\":{\"bearer\":{\"httpAuthSecurityScheme\":{\"scheme\":\"bearer\"}}},\"skills\":[{\"description\":\"echoes\",\"examples\":[\"hi\"],\"id\":\"echo\",\"inputModes\":[\"text/plain\"],\"name\":\"Echo\",\"outputModes\":[\"text/plain\"],\"tags\":[\"util\"]}],\"supportedInterfaces\":[{\"protocolBinding\":\"JSONRPC\",\"protocolVersion\":\"1.0\",\"tenant\":\"t1\",\"url\":\"https://example.com/a2a\"}],\"version\":\"1.2.3\"}")

(deftest-parametrize wire-is-unchanged
    ((golden make encode decode)
     (*golden-message* '%fixture-message 'a2a-protocol:encode-message 'a2a-protocol:decode-message)
     (*golden-task* '%fixture-task 'a2a-protocol:encode-task 'a2a-protocol:decode-task)
     (*golden-card* '%fixture-card 'a2a-protocol:encode-agent-card 'a2a-protocol:decode-agent-card))
  (let ((expected (a2a-protocol:decode-json golden)))
    (ok (%json-equal expected
                     (a2a-protocol:decode-json
                      (a2a-protocol:encode-json (funcall encode (funcall make)))))
        "encoding the fixture gives the frozen wire")
    (ok (%json-equal expected
                     (a2a-protocol:decode-json
                      (a2a-protocol:encode-json (funcall encode (funcall decode expected)))))
        "decoding the frozen wire and encoding it again gives the same wire")))

(deftest legacy-aliases-still-decode
  (let ((m (a2a-protocol:decode-message
            (a2a-protocol:decode-json
             "{\"message_id\":\"m1\",\"context_id\":\"c1\",\"task_id\":\"t1\",\"role\":\"user\",\"reference_task_ids\":[\"t0\"],\"parts\":[{\"kind\":\"text\",\"text\":\"hi\"}]}"))))
    (ok (equal "m1" (a2a-protocol:a2a-message-id m)))
    (ok (equal "c1" (a2a-protocol:a2a-message-context-id m)))
    (ok (equal "t1" (a2a-protocol:a2a-message-task-id m)))
    (ok (eq :user (a2a-protocol:a2a-message-role m)))
    (ok (equalp #("t0") (gethash "referenceTaskIds" (a2a-protocol:encode-message m))))
    (ok (equal "hi" (a2a-protocol:message-text m)))))

(deftest nil-in-an-optional-slot-is-absent
  (testing "#39: NIL written to an optional slot is left off the wire; the reader gives NIL"
    (let ((m (a2a-protocol:make-a2a-message :message-id "m1" :context-id "c1" :text "hi")))
      (setf (a2a-protocol:a2a-message-context-id m) nil)
      (ok (null (a2a-protocol:a2a-message-context-id m)))
      (ok (not (nth-value 1 (gethash "contextId" (a2a-protocol:encode-message m)))))))
  (testing "#39: a card made without interfaces gets one at its root url"
    (let* ((card (make-instance 'a2a-protocol:agent-card :url "http://agent.test/"))
           (ifaces (gethash "supportedInterfaces" (a2a-protocol:encode-agent-card card))))
      (ok (= 1 (length ifaces)))
      (ok (equal "http://agent.test/" (gethash "url" (aref ifaces 0))))))
  (testing "#39: the part docstring is on the class"
    (ok (search "A2A-TEXT-PART" (documentation 'a2a-protocol:a2a-part 'type)))))

;;; --- one error table -----------------------------------------------------

(deftest-parametrize error-table-maps-code-reason-class
    ((code class)
     (-32001 'a2a-protocol:a2a-task-not-found)
     (-32002 'a2a-protocol:a2a-task-not-cancelable)
     (-32003 'a2a-protocol:a2a-push-not-supported)
     (-32004 'a2a-protocol:a2a-unsupported)
     (-32005 'a2a-protocol:a2a-content-type-not-supported)
     (-32006 'a2a-protocol:a2a-invalid-response)
     (-32007 'a2a-protocol:a2a-extended-card-not-configured)
     (-32008 'a2a-protocol:a2a-extension-support-required)
     (-32009 'a2a-protocol:a2a-version-not-supported))
  (let ((reason (a2a-protocol:a2a-code-reason code)))
    (ok (keywordp reason))
    (ok (eql code (a2a-protocol:a2a-reason-code reason)))
    (let ((c (handler-case (a2a-protocol:signal-a2a-error :message "x" :code code)
               (a2a-protocol:a2a-error (c) c))))
      (ok (typep c class) (format nil "~a signals ~a" code class))
      (ok (eql code (a2a-protocol:a2a-error-code c)))
      (ok (eq reason (a2a-protocol:a2a-error-reason c))))))

;;; --- method table ----------------------------------------------------------

(deftest-parametrize every-method-spelling-dispatches
    ((method)
     ("SendMessage") ("message/send")
     ("SendStreamingMessage") ("message/stream")
     ("GetTask") ("tasks/get")
     ("ListTasks") ("tasks/list")
     ("CancelTask") ("tasks/cancel")
     ("SubscribeToTask") ("tasks/resubscribe") ("tasks/subscribe")
     ("GetExtendedAgentCard") ("agent/getAuthenticatedExtendedCard")
     ("CreateTaskPushNotificationConfig") ("GetTaskPushNotificationConfig")
     ("ListTaskPushNotificationConfig") ("DeleteTaskPushNotificationConfig")
     ("tasks/pushNotificationConfig/set") ("tasks/pushNotificationConfig/get")
     ("tasks/pushNotificationConfig/list") ("tasks/pushNotificationConfig/delete"))
  (let ((code (handler-case
                  (progn (a2a-protocol:dispatch-a2a-method
                          (%echo-agent) method (a2a-protocol:json-object))
                         :answered)
                (rpc-protocol:rpc-error (c) (rpc-protocol:rpc-error-code c))
                (a2a-protocol:a2a-error (c) (a2a-protocol:a2a-error-code c)))))
    (ok (not (eql code rpc-protocol:+method-not-found+))
        (format nil "~a is known (~s)" method code))))
