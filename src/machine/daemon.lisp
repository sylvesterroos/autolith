(in-package #:autolith)

;;;; -- Machine Journal --

(defclass machine-journal ()
  ((pathname
    :initarg       :pathname
    :reader        machine-journal-pathname
    :type          pathname
    :documentation "The append-only file retaining accepted executions and their outcomes.")
   (accepted
    :initform      (make-hash-table :test #'equal)
    :reader        machine-journal-accepted
    :type          hash-table
    :documentation "The execution identifiers this machine accepted.")
   (outcomes
    :initform      (make-hash-table :test #'equal)
    :reader        machine-journal-outcomes
    :type          hash-table
    :documentation "The retained terminal outcome of each settled execution."))
  (:documentation "The machine's durable record of accepted executions and terminal outcomes."))

(-> machine-journal--append (machine-journal list) null)
(defun machine-journal--append (journal form)
  "Append the readable FORM to JOURNAL's file."
  (let ((pathname (machine-journal-pathname journal)))
    (ensure-directories-exist pathname)
    (with-open-file (stream pathname :direction ':output :if-exists ':append :if-does-not-exist ':create
                            :external-format ':utf-8)
      (let ((*print-readably* t) (*print-pretty* nil))
        (write form :stream stream)
        (terpri stream))))
  nil)

(-> machine-journal--replay (machine-journal t) null)
(defun machine-journal--replay (journal form)
  "Apply one retained FORM to JOURNAL."
  (unless (and (consp form)
               (member (first form) '(:accepted :outcome))
               (non-empty-string-p (getf (rest form) :id)))
    (error 'machine-error
           :message (format nil "The machine journal holds an invalid ~S form."
                            (and (consp form) (first form)))))
  (let ((id (getf (rest form) :id)))
    (case (first form)
      (:accepted
       (setf (gethash id (machine-journal-accepted journal)) t))
      (:outcome
       (setf (gethash id (machine-journal-outcomes journal)) (machine-protocol--reply-outcome form))))
    nil))

(-> machine-journal-load (pathname) machine-journal)
(defun machine-journal-load (pathname)
  "Return the journal retained at PATHNAME, tolerating an incomplete final form."
  (let ((journal (make-instance 'machine-journal :pathname pathname)))
    (when (probe-file pathname)
      (with-open-file (stream pathname :direction ':input :external-format ':utf-8)
        (let ((*read-eval* nil))
          (loop for form = (handler-case (read stream nil stream) (end-of-file () stream))
                until (eq form stream)
                do (machine-journal--replay journal form)))))
    journal))

(-> machine-journal-retained (machine-journal) list)
(defun machine-journal-retained (journal)
  "Return the execution identifiers JOURNAL retains, in lexical order."
  (sort (loop for id being the hash-keys of (machine-journal-accepted journal) collect id) #'string<))

(-> machine-journal-accept (machine-journal non-empty-string) boolean)
(defun machine-journal-accept (journal id)
  "Retain ID as accepted. Return true when this call accepted it for the first time."
  (unless (gethash id (machine-journal-accepted journal))
    (setf (gethash id (machine-journal-accepted journal)) t)
    (machine-journal--append journal (list :accepted :id id))
    t))

(-> machine-journal-settle (machine-journal non-empty-string t) null)
(defun machine-journal-settle (journal id outcome)
  "Retain ID's terminal OUTCOME."
  (setf (gethash id (machine-journal-outcomes journal)) outcome)
  (machine-journal--append journal (machine-protocol--outcome-reply id outcome))
  nil)


;;;; -- Machine Daemon --

(defclass machine-daemon ()
  ((configuration
    :initarg       :configuration
    :reader        machine-daemon-configuration
    :type          configuration
    :documentation "The machine process's own configuration.")
   (registry
    :initarg       :registry
    :reader        machine-daemon-registry
    :type          tool-registry
    :documentation "The registry holding only the tools a machine executes.")
   (journal
    :initarg       :journal
    :reader        machine-daemon-journal
    :type          machine-journal
    :documentation "The journal of accepted executions and terminal outcomes.")
   (directory
    :initarg       :directory
    :reader        machine-daemon-directory
    :type          pathname
    :documentation "The machine's working directory."))
  (:documentation "One running machine daemon."))

(-> machine-daemon--registry (configuration) tool-registry)
(defun machine-daemon--registry (configuration)
  "Return the registry holding only the machine-affine tools."
  (let ((registry (make-instance 'tool-registry)))
    (default-tools--register-shell registry)
    (default-tools--register-search registry (search-worker-create :configuration configuration))
    (tool-registry-restrict registry #'tool-machine-affine-p)))

(-> machine-daemon--tool (machine-daemon non-empty-string) tool)
(defun machine-daemon--tool (daemon name)
  "Return the tool called NAME in the registry of DAEMON."
  (let ((separator (position #\. name)))
    (unless separator
      (error 'machine-error :message (format nil "The machine cannot resolve the tool name ~A." name)))
    (or (tool-registry-find (machine-daemon-registry daemon)
                            (subseq name 0 separator)
                            (subseq name (1+ separator)))
        (error 'machine-error :message (format nil "The machine does not provide the tool ~A." name)))))

(-> machine-daemon--run
    (&key (:daemon machine-daemon) (:tool-name non-empty-string) (:directory string)
          (:arguments t) (:authorization t))
    t)
(defun machine-daemon--run (&key daemon tool-name directory arguments authorization)
  "Run the tool called TOOL-NAME in DIRECTORY and return its portable terminal outcome."
  (let* ((tool      (machine-daemon--tool daemon tool-name))
         (arguments (json-object-copy arguments))
         (context   (make-instance 'tool-context
                                   :configuration (machine-daemon-configuration daemon)
                                   :registry (machine-daemon-registry daemon)
                                   :command-authorization-function
                                   (lambda (command workspace)
                                     (declare (ignore command workspace))
                                     authorization))))
    (when (typep tool 'shell-run-tool)
      (unless (member authorization '(:deny :sandboxed :full-access))
        (error 'machine-error
               :message "A shell request must carry the world's authorization decision.")))
    (setf (gethash "directory" arguments) directory)
    (let ((*workspace-tool-readable-roots* (list (machine-daemon-directory daemon)))
          (*tool-result-overflow-function* nil))
      (machine-protocol--result->outcome
       (handler-case
           (tool-execute tool context arguments)
         (error (condition)
           (tool-registry--failure tool-name condition)))))))

(-> machine-daemon--retained (machine-journal non-empty-string) t)
(defun machine-daemon--retained (journal id)
  "Return ID's retained outcome, or :UNKNOWN."
  (or (gethash id (machine-journal-outcomes journal)) ':unknown))

(-> machine-daemon--execute (machine-daemon list) list)
(defun machine-daemon--execute (daemon request)
  "Execute one request and return its terminal reply."
  (let* ((id        (machine-protocol--string request :id))
         (name      (machine-protocol--string request :tool))
         (journal   (machine-daemon-journal daemon))
         (arguments (machine-protocol--field request :arguments)))
    (unless (json-object-p arguments)
      (error 'machine-error :message "A machine execution request must carry JSON object arguments."))
    (if (machine-journal-accept journal id)
        (let* ((directory     (machine-protocol--string request :directory))
               (authorization (machine-protocol--field request :authorization))
                 (outcome       (machine-daemon--run :daemon daemon :tool-name name :directory directory
                                                     :arguments arguments :authorization authorization)))
          (machine-journal-settle journal id outcome)
          (machine-protocol--outcome-reply id outcome))
        (machine-protocol--outcome-reply id (machine-daemon--retained journal id)))))

(-> machine-daemon--reply (machine-daemon list) list)
(defun machine-daemon--reply (daemon request)
  "Return the reply to REQUEST."
  (case (first request)
    (:hello
     (machine-protocol--hello-reply (uiop:native-namestring (machine-daemon-directory daemon))
                                    (machine-journal-retained (machine-daemon-journal daemon))))
    (:execute
     (machine-daemon--execute daemon request))
    (:outcome
     (machine-protocol--outcome-reply (machine-protocol--string request :id)
                                      (machine-daemon--retained
                                       (machine-daemon-journal daemon)
                                       (machine-protocol--string request :id))))
    (otherwise
     (error 'machine-error
            :message (format nil "The machine received an unknown request ~S." (first request))))))

(-> machine-daemon-serve (machine-daemon &key (:input stream) (:output stream)) null)
(defun machine-daemon-serve (daemon &key input output)
  "Serve world requests on INPUT and OUTPUT until INPUT reaches end of file."
  (loop for request = (world-frame-read input)
        while request
        do (world-frame-write output (machine-daemon--reply daemon request)))
  nil)

(-> machine-daemon--octet-stream (integer keyword) stream)
(defun machine-daemon--octet-stream (descriptor direction)
  "Return an octet stream on the process DESCRIPTOR for DIRECTION."
  (sb-sys:make-fd-stream descriptor
                         :input (eq direction ':input)
                         :output (eq direction ':output)
                         :element-type '(unsigned-byte 8)
                         :buffering ':full))

(-> machine-daemon-main (string) null)
(defun machine-daemon-main (directory)
  "Run the machine daemon for DIRECTORY until standard input reaches end of file."
  (let* ((*standard-output* *error-output*)
         (workspace     (uiop:parse-native-namestring directory))
         (configuration (configuration-create :defer-provider-validation-p t :working-directory workspace)))
    (unless (uiop:directory-exists-p (config :working-directory configuration))
      (error 'configuration-error :message (format nil "The machine directory ~A does not exist." directory)))
    (let ((daemon (make-instance 'machine-daemon
                                 :configuration configuration
                                 :registry      (machine-daemon--registry configuration)
                                 :journal       (machine-journal-load
                                                 (merge-pathnames "machine/executions.sexp"
                                                                  (config :state-root configuration)))
                                 :directory     (config :working-directory configuration))))
      (unwind-protect
           (machine-daemon-serve daemon
                                 :input  (machine-daemon--octet-stream 0 ':input)
                                 :output (machine-daemon--octet-stream 1 ':output))
        (tool-registry-close-runtime-state (machine-daemon-registry daemon)))))
  nil)
