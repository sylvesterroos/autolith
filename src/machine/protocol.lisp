(in-package #:autolith)

;;;; -- Machine Protocol --

(defparameter *machine-protocol-version* 1
  "The version of the frame protocol spoken between the world and a machine.")

(define-condition machine-error (autolith-error)
  ((machine
    :initarg       :machine
    :initform      nil
    :reader        machine-error-machine
    :type          (option non-empty-string)
    :documentation "The machine the failure concerns, when one is known."))
  (:documentation "A machine could not be attached, reached or understood."))


;;;; -- Requests and Replies --

(-> machine-protocol--hello-request () list)
(defun machine-protocol--hello-request ()
  "Return the world's request for a machine's directory and retained executions."
  (list :hello :version *machine-protocol-version*))

(-> machine-protocol--hello-reply (string list) list)
(defun machine-protocol--hello-reply (directory retained)
  "Return the machine's reply naming its working DIRECTORY and RETAINED execution identifiers."
  (list :hello :version *machine-protocol-version* :directory directory :retained retained))

(-> machine-protocol--execute-request
    (&key (:id string) (:tool string) (:arguments json-object) (:directory string)
          (:authorization (option keyword)))
    list)
(defun machine-protocol--execute-request (&key id tool arguments directory authorization)
  "Return the world's request to execute TOOL with ARGUMENTS in DIRECTORY as execution ID."
  (append (list :execute :id id :tool tool :arguments arguments :directory directory)
          (when authorization (list :authorization authorization))))

(-> machine-protocol--outcome-request (string) list)
(defun machine-protocol--outcome-request (id)
  "Return the world's request for the retained outcome of execution ID."
  (list :outcome :id id))

(-> machine-protocol--outcome-reply (string t) list)
(defun machine-protocol--outcome-reply (id outcome)
  "Return the machine's reply carrying execution ID's terminal OUTCOME."
  (if (eq outcome ':unknown)
      (list :outcome :id id :unknown t)
      (list :outcome :id id :result outcome)))


;;;; -- Frame Fields --

(-> machine-protocol--field (list keyword) t)
(defun machine-protocol--field (frame name)
  "Return NAME's value in the frame FRAME."
  (unless (and (consp frame) (keywordp (first frame)))
    (error 'machine-error :message "The machine received a malformed frame."))
  (getf (rest frame) name))

(-> machine-protocol--string (list keyword) non-empty-string)
(defun machine-protocol--string (frame name)
  "Return NAME's nonempty string value in the frame FRAME."
  (let ((value (machine-protocol--field frame name)))
    (unless (non-empty-string-p value)
      (error 'machine-error
             :message (format nil "The machine frame field ~(~A~) must be a nonempty string." name)))
    value))

(-> machine-protocol--reply-outcome (list) t)
(defun machine-protocol--reply-outcome (reply)
  "Return the terminal outcome that the machine's REPLY carries."
  (if (machine-protocol--field reply :unknown)
      ':unknown
      (machine-protocol--field reply :result)))


;;;; -- Portable Outcomes --

(-> machine-protocol--portable-value (t) t)
(defun machine-protocol--portable-value (value)
  "Return VALUE as a world frame value."
  (cond
    ((or (null value) (eq value t) (keywordp value) (stringp value) (numberp value)
         (and (symbolp value) (world-frame-name-p value)))
     value)
    ((pathnamep value)
     (uiop:native-namestring value))
    ((consp value)
     (cons (machine-protocol--portable-value (first value))
           (machine-protocol--portable-value (rest value))))
    ((hash-table-p value)
     (let ((copy (make-hash-table :test #'equal)))
       (maphash (lambda (key member)
                  (setf (gethash key copy) (machine-protocol--portable-value member)))
                value)
       copy))
    ((vectorp value)
     (map 'vector #'machine-protocol--portable-value value))
    (t
     (error 'machine-error
            :message (format nil "The machine result holds a ~A, which cannot cross the connection."
                             (type-of value))))))

(-> machine-protocol--result->outcome (tool-result) list)
(defun machine-protocol--result->outcome (result)
  "Return RESULT as a portable terminal outcome."
  (list :tool-result
        :class      (if (typep result 'shell-command-tool-result)
                        ':shell-command-tool-result
                        ':tool-result)
        :content    (tool-result-content result)
        :details    (machine-protocol--portable-value (tool-result-details result))
        :success-p  (tool-result-success-p result)
        :denied-p   (tool-result-denied-p result)
        :error-code (tool-result-error-code result)))

(-> machine-protocol--world-details (t non-empty-string) list)
(defun machine-protocol--world-details (details machine)
  "Return the world-visible DETAILS of an execution on MACHINE.

The machine's private shell-log references are left out, because the world cannot read them."
  (let ((retained (when (listp details) (copy-list details))))
    (remf retained :shell-logs)
    (append retained (list :machine machine))))

(-> machine-protocol--outcome->result (list non-empty-string) tool-result)
(defun machine-protocol--outcome->result (outcome machine)
  "Return the world tool result for OUTCOME, recording the resolved MACHINE in its details."
  (let ((content   (machine-protocol--field outcome :content))
        (details   (machine-protocol--world-details
                    (machine-protocol--field outcome :details) machine))
        (success-p (machine-protocol--field outcome :success-p))
        (code      (machine-protocol--field outcome :error-code))
        (denied-p  (machine-protocol--field outcome :denied-p)))
    (ecase (machine-protocol--field outcome :class)
      (:tool-result
       (if success-p
           (tool-success content :details details)
           (tool-failure content :code code :denied-p denied-p :details details)))
      (:shell-command-tool-result
       (shell-command-result content details success-p :code code :denied-p denied-p)))))
