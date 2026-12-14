(in-package #:autolith)

;;;; -- Machine Execution Tests --

(-> machine-tests--call (tool-context string list) tool-result)
(defun machine-tests--call (context name arguments)
  "Execute the tool called NAME with ARGUMENTS through CONTEXT's registry."
  (let ((separator (position #\. name)))
    (test-resource-call (tool-context-registry context) context
                        :namespace (subseq name 0 separator)
                        :name (subseq name (1+ separator))
                        :arguments arguments)))

(-> machine-tests--fff-library () (option pathname))
(defun machine-tests--fff-library ()
  "Return the private fff library this run can load, or NIL."
  (let* ((configuration (configuration-create :source-root (asdf:system-source-directory :autolith)
                                             :working-directory (asdf:system-source-directory :autolith)))
         (configured    (uiop:getenv "AUTOLITH_FFF_LIBRARY"))
         (library       (if (non-empty-string-p configured)
                            (pathname configured)
                            (merge-pathnames (format nil "native/fff/~A" (fff-library-file-name))
                                             (config :data-root configuration)))))
    (and (probe-file library) library)))

(-> machine-tests--environment (pathname &key (:library (option pathname))) list)
(defun machine-tests--environment (root &key library)
  "Return the environment bindings that keep a machine's own roots inside ROOT."
  (append (list (list "AUTOLITH_SOURCE_ROOT" (namestring (asdf:system-source-directory :autolith)))
                (list "XDG_CONFIG_HOME" (namestring (merge-pathnames "machine/config/" root)))
                (list "XDG_DATA_HOME" (namestring (merge-pathnames "machine/data/" root)))
                (list "XDG_STATE_HOME" (namestring (merge-pathnames "machine/state/" root)))
                (list "XDG_CACHE_HOME" (namestring (merge-pathnames "machine/cache/" root))))
          (when library (list (list "AUTOLITH_FFF_LIBRARY" (namestring library))))))

(-> machine-tests--attach
    (configuration pathname non-empty-string &key (:library (option pathname)))
    machine)
(defun machine-tests--attach (configuration root name &key library)
  "Attach a machine daemon for the machine workspace inside ROOT under NAME."
  (test-call-with-environment
   (machine-tests--environment root :library library)
   (lambda ()
     (machine-registry-attach name (active-image-process-command
                                     configuration (list "machine" "--directory"
                                                         (uiop:native-namestring
                                                          (merge-pathnames "machine/" root))))))))

(-> machine-tests--reset () null)
(defun machine-tests--reset ()
  "Detach every machine and forget every execution record."
  (dolist (name (loop for name being the hash-keys of *machines* collect name))
    (machine-registry-detach name))
  (clrhash *machine-executions*)
  nil)

(-> machine-tests--run (function &key (:authorization t) (:library (option pathname))) t)
(defun machine-tests--run (function &key authorization library)
  "Call FUNCTION with an isolated world registry, context and machine workspace.

FUNCTION receives the registry, context, configuration, world, machine and root as keyword arguments."
  (test-call-with-temporary-root
   (lambda (root)
     (let* ((world         (merge-pathnames "world/" root))
            (machine       (merge-pathnames "machine/" root))
            (configuration (configuration-copy (test-configuration) :working-directory world))
            (registry      (make-default-tool-registry))
            (context       (make-instance 'tool-context
                                          :configuration configuration
                                          :registry registry
                                          :command-authorization-function
                                          (lambda (command directory)
                                            (declare (ignore command directory))
                                            authorization))))
       (ensure-directories-exist (merge-pathnames "placeholder" world))
       (ensure-directories-exist (merge-pathnames "placeholder" machine))
       (unwind-protect
            (progn
              (machine-tests--reset)
              (funcall function :registry registry :context context :configuration configuration
                               :world world :machine machine :root root))
         (machine-tests--reset)
         (tool-registry-close-runtime-state registry))))))

(-> machine-tests--append-command (pathname) string)
(defun machine-tests--append-command (pathname)
  "Return a shell command that appends one line to PATHNAME."
  (format nil "echo run >> ~A" (uiop:escape-shell-token (uiop:native-namestring pathname))))

(-> machine-tests--line-count (pathname) integer)
(defun machine-tests--line-count (pathname)
  "Return the number of lines in the file at PATHNAME."
  (count #\Newline (uiop:read-file-string pathname)))


;;;; -- Execution Tests --

(-> test-machine-shell-execution () null)
(defun test-machine-shell-execution ()
  "Test that a separate machine process runs one command in its own workspace."
  (with-test-fixture (':posix-shell "machine shell commands")
    (machine-tests--run
     (lambda (&key registry context configuration world machine root)
       (machine-tests--attach configuration root "build")
       (let* ((sentinel (merge-pathnames "machine-only.txt" machine))
              (result   (machine-tests--call
                         context "shell.run"
                           (list "command" (format nil "echo machine | tee ~A"
                                                  (uiop:escape-shell-token
                                                   (uiop:native-namestring sentinel)))
                                 "machine" "build"))))
         (test-assert (tool-result-success-p result)
                      (format nil "the machine command succeeds: ~A" (tool-result-content result)))
         (test-assert (search "machine" (tool-result-content result))
                      "the world receives the machine's output")
         (test-assert (probe-file sentinel) "the command created its file on the machine")
         (test-assert (not (probe-file (merge-pathnames "machine-only.txt" world)))
                      "the command did not run in the world")
         (test-assert (equal (getf (tool-result-details result) :machine) "build")
                      "the result records the resolved machine")))
     :authorization ':full-access))
  nil)

(-> test-machine-search-execution () null)
(defun test-machine-search-execution ()
  "Test that the search tools return the machine's files rather than the world's."
  (let ((library (machine-tests--fff-library)))
    (unless library
      (return-from test-machine-search-execution
        (test-withheld ':fff-library "machine search tools")))
    (machine-tests--run
     (lambda (&key registry context configuration world machine root)
       (test-write-text (merge-pathnames "docs/world-guide.org" world) "AUTOLITH_WORLD_SENTINEL~%")
       (test-write-text (merge-pathnames "docs/machine-guide.org" machine) "AUTOLITH_MACHINE_SENTINEL~%")
       (machine-tests--attach configuration root "build" :library library)
        (flet ((machine-search (name arguments)
                 (machine-tests--call context name (append arguments (list "machine" "build")))))
          (let ((result (machine-search "search.files" (list "query" "machine guide"))))
            (test-assert (tool-result-success-p result)
                         (format nil "search.files completes on the machine: ~A"
                                 (tool-result-content result)))
            (test-assert (and (search "docs/machine-guide.org" (tool-result-content result))
                              (not (search "world-guide" (tool-result-content result))))
                         "search.files returns the machine's paths"))
          (let ((result (machine-search "search.glob" (list "pattern" "**/*.org"))))
            (test-assert (and (tool-result-success-p result)
                              (search "docs/machine-guide.org" (tool-result-content result))
                              (not (search "world-guide" (tool-result-content result))))
                         "search.glob returns the machine's paths"))
          (let ((result (machine-search "search.content" (list "query" "AUTOLITH_MACHINE_SENTINEL"))))
            (test-assert (and (tool-result-success-p result)
                              (search "docs/machine-guide.org" (tool-result-content result)))
                         "search.content finds the machine's content"))
          (let ((result (machine-search "search.content" (list "query" "AUTOLITH_WORLD_SENTINEL"))))
            (test-assert (and (tool-result-success-p result)
                              (not (search "world-guide" (tool-result-content result))))
                         "search.content does not see the world's content"))))
     :library library))
  nil)

(-> test-machine-command-denial () null)
(defun test-machine-command-denial ()
  "Test that a world-side denial runs nothing on the machine."
  (with-test-fixture (':posix-shell "machine shell commands")
    (machine-tests--run
       (lambda (&key registry context configuration world machine root)
         (declare (ignore world))
         (machine-tests--attach configuration root "build")
       (let* ((sentinel (merge-pathnames "denied.txt" machine))
              (result   (machine-tests--call
                         context "shell.run"
                         (list "command" (format nil "touch ~A"
                                                (uiop:escape-shell-token
                                                 (uiop:native-namestring sentinel)))
                               "machine" "build"))))
         (test-assert (not (tool-result-success-p result)) "the denied command fails")
         (test-assert (tool-result-denied-p result) "the denial is a terminal denial")
         (test-assert (equal (getf (tool-result-details result) :machine) "build")
                      "the denial records the resolved machine")
         (test-assert (not (probe-file sentinel)) "nothing ran on the machine")))
     :authorization ':deny))
  nil)

(-> test-machine-unavailable () null)
(defun test-machine-unavailable ()
  "Test that a machine without a connection fails typed and runs nothing."
  (with-test-fixture (':posix-shell "machine shell commands")
    (machine-tests--run
     (lambda (&key registry context configuration world machine root)
         (machine-tests--attach configuration root "build")
       (let ((process (machine-connection-process
                       (machine-current-connection (machine-find "build")))))
         (uiop:terminate-process process :urgent t)
         (uiop:wait-process process))
       (let* ((command (format nil "touch ~A"
                               (uiop:escape-shell-token
                                (uiop:native-namestring (merge-pathnames "offline.txt" machine)))))
              (result  (machine-tests--call context "shell.run"
                                           (list "command" command "machine" "build"))))
         (test-assert (eq (tool-result-error-code result) ':machine-unavailable)
                      "an offline machine fails typed")
         (test-assert (not (probe-file (merge-pathnames "offline.txt" machine)))
                      "nothing ran on the machine")
         (test-assert (not (probe-file (merge-pathnames "offline.txt" world)))
                      "nothing ran in the world")))))
  nil)

(-> test-machine-duplicate-outcome () null)
(defun test-machine-duplicate-outcome ()
  "Test that a duplicate terminal outcome changes nothing on the world."
  (with-test-fixture (':posix-shell "machine shell commands")
    (machine-tests--run
       (lambda (&key registry context configuration world machine root)
         (declare (ignore world))
         (machine-tests--attach configuration root "build")
       (let* ((log       (merge-pathnames "runs.txt" machine))
              (command   (machine-tests--append-command log))
              (original  #'world-frame-read)
              (replay    nil)
              (duplicate (lambda (stream)
                           (if replay
                               (let ((frame replay))
                                 (setf replay nil)
                                 (values frame 0))
                               (multiple-value-bind (frame size) (funcall original stream)
                                 (when (and frame (eq (first frame) ':outcome))
                                   (setf replay frame))
                                 (values frame size))))))
         (test-call-with-function-replacements
          (list (list 'world-frame-read duplicate))
          (lambda ()
            (let ((first-result (machine-tests--call context "shell.run"
                                                    (list "command" command "machine" "build"))))
              (test-assert (tool-result-success-p first-result) "the first execution settles")
              (let* ((execution (loop for execution being the hash-values of *machine-executions*
                                      when (machine-execution-settled-p execution) return execution))
                     (outcome   (machine-execution-outcome execution)))
                (test-assert (and execution outcome) "the world settled the first execution")
                (let ((second-result (machine-tests--call context "shell.run"
                                                         (list "command" command "machine" "build"))))
                  (test-assert (tool-result-success-p second-result)
                               "the second execution settles after the duplicate outcome")
                  (test-assert (eq (machine-execution-outcome execution) outcome)
                               "the duplicate outcome changed nothing")
                  (test-assert (= 2 (hash-table-count *machine-executions*))
                               "the world holds one record per execution")
                  (test-assert (= 2 (machine-tests--line-count log))
                               "the machine executed each command once"))))))))
     :authorization ':full-access))
  nil)

(-> test-machine-lost-result-reconciliation () null)
(defun test-machine-lost-result-reconciliation ()
  "Test that a result lost with the connection reconciles as completed."
  (with-test-fixture (':posix-shell "machine shell commands")
    (machine-tests--run
       (lambda (&key registry context configuration world machine root)
         (declare (ignore world))
         (machine-tests--attach configuration root "build")
       (let* ((log      (merge-pathnames "runs.txt" machine))
              (command  (machine-tests--append-command log))
              (original #'world-frame-read)
              (dropped  (lambda (stream)
                          (multiple-value-bind (frame size) (funcall original stream)
                            (if (and frame (eq (first frame) ':outcome))
                                (values nil 0)
                                (values frame size))))))
         ;; The pipe drops after the machine finished and retained its outcome.
         (let ((result (test-call-with-function-replacements
                        (list (list 'world-frame-read dropped))
                        (lambda ()
                          (machine-tests--call context "shell.run"
                                               (list "command" command "machine" "build"))))))
           (test-assert (eq (tool-result-error-code result) ':machine-unknown)
                        "a lost connection reports an unknown outcome")
           (test-assert (loop for execution being the hash-values of *machine-executions*
                              thereis (eq (machine-execution-state execution) ':pending))
                        "the execution stays pending for reconciliation"))
         (machine-tests--attach configuration root "build")
         (let ((execution (loop for execution being the hash-values of *machine-executions*
                                return execution)))
           (test-assert (machine-execution-settled-p execution)
                        "re-attachment settles the execution")
           (test-assert (not (eq (machine-execution-outcome execution) ':unknown))
                        "the machine journal retains the completed outcome")
           (test-assert (= 1 (machine-tests--line-count log)) "the command ran only once"))
         (let ((result (machine-tests--call context "shell.run"
                                           (list "command" command "machine" "build"))))
           (test-assert (tool-result-success-p result) "the re-attached machine runs new work")
           (test-assert (= 2 (machine-tests--line-count log))
                        "reconciliation did not repeat the lost execution"))))
     :authorization ':full-access))
  nil)

(-> test-machine-lost-result-unknown () null)
(defun test-machine-lost-result-unknown ()
  "Test that an execution the machine accepted without an outcome reconciles as unknown."
  (with-test-fixture (':posix-shell "machine shell commands")
    (machine-tests--run
       (lambda (&key registry context configuration world machine root)
         (declare (ignore world))
         (machine-tests--attach configuration root "build")
       (let* ((log     (merge-pathnames "runs.txt" machine))
              (process (machine-connection-process
                        (machine-current-connection (machine-find "build"))))
              (command (format nil "~A; kill -9 ~D"
                               (machine-tests--append-command log)
                               (uiop:process-info-pid process)))
              (result  (machine-tests--call context "shell.run"
                                           (list "command" command "machine" "build"))))
         (test-assert (eq (tool-result-error-code result) ':machine-unknown)
                      "the lost connection reports an unknown outcome")
         (machine-tests--attach configuration root "build")
         (let ((execution (loop for execution being the hash-values of *machine-executions*
                                return execution)))
           (test-assert (and (machine-execution-settled-p execution)
                             (eq (machine-execution-outcome execution) ':unknown))
                        "the machine journal reconciles the execution as unknown")
           (test-assert (= 1 (machine-tests--line-count log)) "the command ran only once"))))
     :authorization ':full-access))
  nil)

(-> test-machine-typed-failures () null)
(defun test-machine-typed-failures ()
  "Test typed machine failures and the unchanged local default."
  (machine-tests--run
   (lambda (&key registry context configuration world machine root)
     (let ((result (machine-tests--call context "shell.run"
                                        (list "command" "true" "machine" "missing"))))
       (test-assert (eq (tool-result-error-code result) ':unknown-machine)
                    "an unknown machine name fails typed"))
     (machine-tests--attach configuration root "build")
     (let ((result (machine-tests--call context "shell.run"
                                        (list "command" "true" "async" t "machine" "build"))))
       (test-assert (eq (tool-result-error-code result) ':unsupported-remote-argument)
                    "an asynchronous command cannot run on a machine"))
     (let* ((sentinel (merge-pathnames "local.txt" world))
            (result   (machine-tests--call
                       context "shell.run"
                       (list "command" (format nil "touch ~A"
                                              (uiop:escape-shell-token
                                               (uiop:native-namestring sentinel)))))))
       (test-assert (tool-result-success-p result) "a call without a machine runs locally")
       (test-assert (probe-file sentinel) "the local command ran in the world")
       (test-assert (not (probe-file (merge-pathnames "local.txt" machine)))
                    "the local command did not reach the machine")))
   :authorization ':full-access)
  nil)
