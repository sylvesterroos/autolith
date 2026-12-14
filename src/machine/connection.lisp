(in-package #:autolith)

;;;; -- World Execution Records --

(defclass machine-execution ()
  ((identifier
    :initarg       :identifier
    :reader        machine-execution-identifier
    :type          non-empty-string
    :documentation "The stable identity of this execution on its machine.")
   (machine
    :initarg       :machine
    :reader        machine-execution-machine
    :type          non-empty-string
    :documentation "The name of the machine that accepted or may have accepted this execution.")
   (tool
    :initarg       :tool
    :reader        machine-execution-tool
    :type          non-empty-string
    :documentation "The canonical name of the tool this execution runs.")
   (state
    :initform      ':pending
    :accessor      machine-execution-state
    :type          (member :pending :settled)
    :documentation "Whether the world has learned this execution's terminal outcome.")
   (outcome
    :initform      nil
    :accessor      machine-execution-outcome
    :documentation "The settled terminal outcome: a portable outcome record or :UNKNOWN."))
  (:documentation "The world's authoritative record of one machine execution."))

(defvar *machine-executions* (make-hash-table :test #'equal)
  "The world's execution records by execution identifier.")

(-> machine-execution-settled-p (machine-execution) boolean)
(defun machine-execution-settled-p (execution)
  "Return true when the world has settled EXECUTION."
  (eq (machine-execution-state execution) ':settled))

(-> machine-execution-settle (machine-execution t) boolean)
(defun machine-execution-settle (execution outcome)
  "Settle EXECUTION with its terminal OUTCOME once. Return true when this call settled it."
  (when (eq (machine-execution-state execution) ':pending)
    (setf (machine-execution-state execution) ':settled
          (machine-execution-outcome execution) outcome)
    t))


;;;; -- Connections --

(defclass machine-connection ()
  ((name
    :initarg       :name
    :reader        machine-connection-name
    :type          non-empty-string
    :documentation "The name of the machine this connection reaches.")
   (input
    :initarg       :input
    :reader        machine-connection-input
    :type          stream
    :documentation "The octet stream carrying the machine's frames.")
   (output
    :initarg       :output
    :reader        machine-connection-output
    :type          stream
    :documentation "The octet stream carrying the world's frames.")
   (process
    :initarg       :process
    :initform      nil
    :reader        machine-connection-process
    :type          t
    :documentation "The process the world launched for this machine, or NIL for supplied streams.")
   (streams
    :initarg       :streams
    :initform      nil
    :reader        machine-connection-streams
    :type          list
    :documentation "The launcher streams that own the descriptors of INPUT and OUTPUT.")
   (directory
    :initform      nil
    :accessor      machine-connection-directory
    :type          (option pathname)
    :documentation "The machine's working directory, reported when the connection opened.")
   (open-p
    :initform      t
    :accessor      machine-connection-open-p
    :type          boolean
    :documentation "Whether this connection can still carry a request.")
   (lock
    :initform      (make-lock "machine connection")
    :reader        machine-connection-lock
    :documentation "Serializes request and reply exchanges on this connection."))
  (:documentation "One world-side connection to an execution machine."))

(-> machine-connection--octet-stream (stream keyword) stream)
(defun machine-connection--octet-stream (stream direction)
  "Return an octet stream on STREAM's file descriptor for DIRECTION."
  (sb-sys:make-fd-stream (sb-sys:fd-stream-fd stream)
                         :input (eq direction ':input)
                         :output (eq direction ':output)
                         :element-type '(unsigned-byte 8)
                         :buffering ':full))

(-> machine-connection-launch (non-empty-string list) machine-connection)
(defun machine-connection-launch (name command)
  "Launch COMMAND and return the world-side connection to the machine called NAME."
  (let* ((process      (uiop:launch-program command
                                            :input ':stream
                                            :output ':stream
                                            :error-output ':interactive))
         (to-machine   (uiop:process-info-input process))
         (from-machine (uiop:process-info-output process)))
    (make-instance 'machine-connection
                   :name    name
                   :input   (machine-connection--octet-stream from-machine ':input)
                   :output  (machine-connection--octet-stream to-machine ':output)
                   :process process
                   :streams (list to-machine from-machine))))

(-> machine-connection-close (machine-connection) null)
(defun machine-connection-close (connection)
  "Close CONNECTION, stop the machine process it launched and release its streams."
  (when (machine-connection-open-p connection)
    (setf (machine-connection-open-p connection) nil)
    (let ((process (machine-connection-process connection)))
      (when process
        ; mallet:suppress no-ignore-errors -- releasing a lost connection must not mask its failure
        (ignore-errors (uiop:terminate-process process :urgent t))
        (ignore-errors (uiop:wait-process process))))
    (dolist (stream (or (machine-connection-streams connection)
                        (list (machine-connection-input connection)
                              (machine-connection-output connection))))
      ; mallet:suppress no-ignore-errors -- releasing a lost connection must not mask its failure
      (ignore-errors (close stream))))
  nil)

(-> machine-connection-connected-p (machine-connection) boolean)
(defun machine-connection-connected-p (connection)
  "Return true when CONNECTION can still carry a request."
  (let ((process (machine-connection-process connection)))
    (and (machine-connection-open-p connection)
         (or (null process) (uiop:process-alive-p process)))))

(-> machine-connection--duplicate-p (list) boolean)
(defun machine-connection--duplicate-p (reply)
  "Return true when REPLY repeats the terminal outcome of an execution the world settled."
  (and (eq (first reply) ':outcome)
       (let ((execution (gethash (getf (rest reply) :id) *machine-executions*)))
         (and execution (machine-execution-settled-p execution)))))

(-> machine-connection--exchange (machine-connection list function) (option list))
(defun machine-connection--exchange (connection request accept)
  "Send REQUEST and return the first reply ACCEPT accepts, or NIL when CONNECTION fails."
  (let ((reply (with-lock-held ((machine-connection-lock connection))
                 (when (machine-connection-open-p connection)
                   (handler-case
                       (progn
                         (world-frame-write (machine-connection-output connection) request)
                         (loop for reply = (world-frame-read (machine-connection-input connection))
                               do (cond
                                    ((null reply)
                                     (return nil))
                                    ((funcall accept reply)
                                     (return reply))
                                    ((machine-connection--duplicate-p reply)
                                     nil)
                                    (t
                                     (return nil)))))
                     ((or stream-error world-frame-error) ()
                       nil))))))
    (unless reply
      (machine-connection-close connection))
    reply))

(-> machine-connection-hello (machine-connection) (option list))
(defun machine-connection-hello (connection)
  "Return the machine's hello reply, or NIL when CONNECTION fails."
  (machine-connection--exchange
   connection
   (machine-protocol--hello-request)
   (lambda (reply)
     (and (eq (first reply) ':hello)
          (eql (getf (rest reply) :version) *machine-protocol-version*)))))

(-> machine-connection-outcome (machine-connection list machine-execution) (option list))
(defun machine-connection-outcome (connection request execution)
  "Send REQUEST and return the machine's reply for EXECUTION, or NIL when CONNECTION fails."
  (machine-connection--exchange
   connection request
   (lambda (reply)
     (let ((id (getf (rest reply) :id)))
       (and (eq (first reply) ':outcome)
            (stringp id)
            (string= id (machine-execution-identifier execution)))))))
