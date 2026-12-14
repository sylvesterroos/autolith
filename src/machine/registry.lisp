(in-package #:autolith)

;;;; -- Machine Affinity --

(defgeneric tool-machine-affine-p (tool)
  (:documentation
   "Return true when TOOL executes on the machine a call selects instead of in the world process.")
  (:method ((tool tool))
    (declare (ignore tool))
    nil))

(defmethod tool-machine-affine-p ((tool shell-run-tool))
  "Run external commands on the selected machine."
  (declare (ignore tool))
  t)

(defmethod tool-machine-affine-p ((tool search-files-tool))
  "Search indexed paths on the selected machine."
  (declare (ignore tool))
  t)

(defmethod tool-machine-affine-p ((tool search-glob-tool))
  "Filter indexed paths on the selected machine."
  (declare (ignore tool))
  t)

(defmethod tool-machine-affine-p ((tool search-content-tool))
  "Search indexed contents on the selected machine."
  (declare (ignore tool))
  t)


;;;; -- Attached Machines --

(defclass machine ()
  ((name
    :initarg       :name
    :reader        machine-name
    :type          non-empty-string
    :documentation "The name tool calls use to select this machine.")
   (command
    :initarg       :command
    :reader        machine-command
    :type          list
    :documentation "The command line the world launches to reach this machine.")
   (connection
    :initarg       :connection
    :initform      nil
    :accessor      machine-current-connection
    :type          (option machine-connection)
    :documentation "The open connection to this machine, or NIL once it is gone."))
  (:documentation "One execution machine attached to this world process."))

(defvar *machines* (make-hash-table :test #'equal)
  "The machines attached to this world process, by name.")

(-> machine-find (string) (option machine))
(defun machine-find (name)
  "Return the attached machine called NAME, or NIL."
  (gethash name *machines*))

(-> machine-connected-p (machine) boolean)
(defun machine-connected-p (machine)
  "Return true when MACHINE has a connection that can still carry a request."
  (let ((connection (machine-current-connection machine)))
    (and connection (machine-connection-connected-p connection))))

(-> machine--pending-executions (non-empty-string) list)
(defun machine--pending-executions (name)
  "Return the unsettled executions of the machine called NAME."
  (loop for execution being the hash-values of *machine-executions*
        when (and (string= (machine-execution-machine execution) name)
                  (eq (machine-execution-state execution) ':pending))
          collect execution))

(-> machine--reconcile (machine-connection non-empty-string list) null)
(defun machine--reconcile (connection name hello)
  "Settle every pending execution of the machine called NAME from CONNECTION's journal."
  (let ((retained (machine-protocol--field hello :retained)))
    (unless (and (listp retained) (every #'stringp retained))
      (error 'machine-error :machine name
             :message (format nil "Machine ~A reported invalid retained executions." name)))
    (dolist (execution (machine--pending-executions name))
      (if (member (machine-execution-identifier execution) retained :test #'string=)
          (let ((reply (machine-connection-outcome
                        connection
                        (machine-protocol--outcome-request (machine-execution-identifier execution))
                        execution)))
            (unless reply
              (error 'machine-error :machine name
                     :message (format nil "Machine ~A ended its connection during reconciliation." name)))
            (machine-execution-settle execution (machine-protocol--reply-outcome reply)))
          (machine-execution-settle execution ':unknown))))
  nil)

(-> machine--connect (machine) machine-connection)
(defun machine--connect (machine)
  "Launch MACHINE's command, exchange the hello and reconcile its pending executions."
  (let* ((name       (machine-name machine))
         (connection (handler-case
                          (machine-connection-launch name (machine-command machine))
                        (error (condition)
                          (error 'machine-error :machine name
                                 :message (format nil "Could not start machine ~A: ~A" name condition)))))
         (hello      (machine-connection-hello connection)))
    (unless hello
      (machine-connection-close connection)
      (error 'machine-error :machine name
             :message (format nil "Machine ~A did not answer the hello exchange." name)))
    (setf (machine-connection-directory connection)
          (uiop:parse-native-namestring (machine-protocol--string hello :directory)))
    (machine--reconcile connection name hello)
    connection))

(-> machine-registry-attach (non-empty-string list) machine)
(defun machine-registry-attach (name command)
  "Launch COMMAND, attach the machine it runs as NAME and reconcile its pending executions.

A machine already attached under NAME is detached first."
  (when (machine-find name)
    (machine-registry-detach name))
  (let ((machine (make-instance 'machine :name name :command command)))
    (setf (gethash name *machines*) machine)
    (handler-case
        (setf (machine-current-connection machine) (machine--connect machine))
      (machine-error (condition)
        (machine-registry-detach name)
        (error condition)))
    machine))

(-> machine-registry-detach (non-empty-string) boolean)
(defun machine-registry-detach (name)
  "Close the connection of the machine called NAME and forget it."
  (let ((machine (machine-find name)))
    (unless machine
      (error 'machine-error :machine name :message (format nil "No machine named ~A is attached." name)))
    (remhash name *machines*)
    (let ((connection (machine-current-connection machine)))
      (when connection
        (machine-connection-close connection)))
    t))


;;;; -- Remote Execution --

(defmethod tool-registry-route ((tool tool) context arguments local-function)
  "Route a machine-affine call that names a machine to it, and every other call to LOCAL-FUNCTION."
  (let ((name (tool-argument arguments "machine")))
    (if (and name (tool-machine-affine-p tool))
        (machine-execute tool context arguments name)
        (funcall local-function))))

(-> machine-execute (tool tool-context json-object t) tool-result)
(defun machine-execute (tool context arguments name)
  "Execute TOOL with ARGUMENTS on the machine called NAME."
  (block nil
    (unless (non-empty-string-p name)
      (return (tool-failure "The machine argument must be a nonempty string."
                            :code ':invalid-arguments)))
    (let ((machine (machine-find name)))
      (unless machine
        (return (tool-failure
                 (format nil "No machine named ~A is attached. Run (machines) to list the attached machines."
                         name)
                 :code    ':unknown-machine
                 :details (list :machine name))))
      (let ((connection (machine-current-connection machine)))
        (unless (machine-connected-p machine)
          (when connection
            (machine-connection-close connection))
          (return (tool-failure (format nil "Machine ~A is not connected. Nothing ran." name)
                                :code    ':machine-unavailable
                                :details (list :machine name))))
          (machine--dispatch :connection connection :tool tool :context context :arguments arguments :machine name)))))

(-> machine--dispatch
    (&key (:connection machine-connection) (:tool tool) (:context tool-context)
          (:arguments json-object) (:machine non-empty-string))
    tool-result)
(defun machine--dispatch (&key connection tool context arguments machine)
  "Authorize TOOL's call on the world and send it to machine MACHINE through CONNECTION."
  (let ((unsupported (machine--unsupported-argument tool arguments)))
    (if unsupported
        (tool-failure (format nil "~A cannot run on machine ~A with the ~A argument. Omit one of them."
                              (tool-canonical-name tool) machine unsupported)
                      :code    ':unsupported-remote-argument
                      :details (list :machine machine))
        (let ((directory (machine--directory connection arguments)))
          (multiple-value-bind (authorization refusal)
              (machine--authorization :tool tool :context context :arguments arguments
                                      :directory directory :machine machine)
            (if refusal
                refusal
                (machine--request :connection connection :tool tool :arguments arguments
                                  :machine machine :directory directory
                                  :authorization authorization)))))))

(-> machine--unsupported-argument (tool json-object) (option string))
(defun machine--unsupported-argument (tool arguments)
  "Return the name of an argument this machine execution cannot honor, or NIL."
  (when (typep tool 'shell-run-tool)
    (cond
      ((tool-boolean-argument arguments "async" :tool-name "shell.run")
       "async")
      ((tool-argument arguments "session")
       "session"))))

(-> machine--directory (machine-connection json-object) pathname)
(defun machine--directory (connection arguments)
  "Return the native directory of this call on CONNECTION's machine."
  (let ((requested (tool-argument arguments "directory"))
        (workspace (machine-connection-directory connection)))
    (if (non-empty-string-p requested)
        (merge-pathnames (uiop:parse-native-namestring requested) workspace)
        workspace)))

(-> machine--authorization
    (&key (:tool tool) (:context tool-context) (:arguments json-object)
          (:directory pathname) (:machine non-empty-string))
    (values (option keyword) (option tool-result)))
(defun machine--authorization (&key tool context arguments directory machine)
  "Return the world's authorization for TOOL's call and the result that refuses it, if any."
  (if (typep tool 'shell-run-tool)
      (let ((command (tool-argument arguments "command" :required t)))
        (unless (non-empty-string-p command)
          (error 'tool-error :message "shell.run requires a non-empty command." :tool-name "shell.run"))
        (handler-case
            (let ((decision (tool-context-authorize-command context command directory)))
              (if (eq decision ':deny)
                  (values nil (machine-protocol--outcome->result
                               (machine-protocol--result->outcome (shell-command-denial-result))
                               machine))
                  (values decision nil)))
          (command-authorization-unavailable (condition)
            (values nil (machine-protocol--outcome->result
                         (machine-protocol--result->outcome
                          (tool-failure (princ-to-string condition) :denied-p t
                                        :details (list :shell-invocation-diagnostic-p t)))
                         machine)))))
      (values nil nil)))

(-> machine--arguments (json-object) json-object)
(defun machine--arguments (arguments)
  "Return ARGUMENTS without the world's machine selector."
  (let ((copy (json-object-copy arguments)))
    (remhash "machine" copy)
    copy))

(-> machine--unknown-result (non-empty-string machine-execution) tool-result)
(defun machine--unknown-result (name execution)
  "Return the typed failure for an execution whose outcome the world does not know."
  (tool-failure
   (format nil "The outcome of ~A execution ~A on machine ~A is unknown. The execution may or may not have run; it was not retried."
           (machine-execution-tool execution) (machine-execution-identifier execution) name)
   :code    ':machine-unknown
   :details (list :machine name :execution-id (machine-execution-identifier execution))))

(-> machine--request
    (&key (:connection machine-connection) (:tool tool) (:arguments json-object)
          (:machine non-empty-string) (:directory pathname)
          (:authorization (option keyword)))
    tool-result)
(defun machine--request (&key connection tool arguments machine directory authorization)
  "Send one execution to machine MACHINE and return the result the world settles."
  (let* ((identifier (make-identifier))
         (execution  (make-instance 'machine-execution
                                    :identifier identifier
                                    :machine    machine
                                    :tool       (tool-canonical-name tool)))
         (request    (machine-protocol--execute-request
                      :id identifier :tool (tool-canonical-name tool)
                      :arguments (machine--arguments arguments)
                      :directory (uiop:native-namestring directory)
                      :authorization authorization)))
    (setf (gethash identifier *machine-executions*) execution)
    (let ((reply (machine-connection-outcome connection request execution)))
      (unless reply
        (return-from machine--request (machine--unknown-result machine execution)))
      (let ((outcome (machine-protocol--reply-outcome reply)))
        (machine-execution-settle execution outcome)
        (if (eq outcome ':unknown)
            (machine--unknown-result machine execution)
            (machine-protocol--outcome->result outcome machine))))))


;;;; -- Machine Commands --

(-> machine--entries () list)
(defun machine--entries ()
  "Return terminal spans listing the attached machines."
  (if (zerop (hash-table-count *machines*))
      (list (terminal-span ':dim "No machine is attached.~%"))
      (loop for name being the hash-keys of *machines*
            for machine = (machine-find name)
            for connection = (machine-current-connection machine)
            collect (terminal-span (if (machine-connected-p machine) ':success ':failure)
                                   (format nil "~A~@[ in ~A~]~%"
                                           name
                                           (and connection
                                                (machine-connection-directory connection)))))))

(define-application-command application--builtin-machines-command
    (:name              "machines"
     :argument          nil
     :description       "list the attached execution machines."
     :tip               "shows the attached machines and their connections"
     :busy-behavior     :inspect
     :terminal-behavior :shared)
  (application)
  (application-present application (machine--entries))
  ':continue)

(define-application-command application--builtin-machine-attach-command
    (:name              "machine-attach"
     :argument          "NAME COMMAND..."
     :description       "attach an execution machine by launching its command."
     :tip               "attaches a machine process the world launches"
     :busy-behavior     :apply
     :terminal-behavior :shared)
  (application &rest command)
  (application-present
   application
   (if (and (rest command) (every #'stringp command))
       (handler-case
            (let ((machine (machine-registry-attach (first command) (rest command))))
             (list (terminal-span ':success (format nil "✓ attached  ~A~%" (machine-name machine)))))
         (machine-error (condition)
           (terminal-failure-line (autolith-error-message condition))))
       (terminal-failure-line "usage: (machine-attach \"NAME\" \"COMMAND\" \"ARGUMENT\" ...).")))
  ':continue)

(define-application-command application--builtin-machine-detach-command
    (:name              "machine-detach"
     :argument          "NAME"
     :description       "detach an execution machine and stop its process."
     :tip               "closes the machine connection and forgets the machine"
     :busy-behavior     :apply
     :terminal-behavior :shared)
  (application &optional name)
  (application-present
   application
   (if (non-empty-string-p name)
       (handler-case
           (progn
              (machine-registry-detach name)
             (list (terminal-span ':success (format nil "✓ detached  ~A~%" name))))
         (machine-error (condition)
           (terminal-failure-line (autolith-error-message condition))))
       (terminal-failure-line "usage: (machine-detach \"NAME\"). Run (machines) to list them.")))
  ':continue)
