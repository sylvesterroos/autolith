(in-package #:autolith)

;;;; -- Kimi Code Regions and Endpoints --

;;; Protocol details follow MoonshotAI/kimi-code commit eebb92b.

(defparameter *kimi-code-oauth-client-id* "17e5f671-d194-4dfb-9706-5516cb48c098"
  "The public OAuth client identifier of the Kimi Code CLI.")

(-> kimi-code-region (&optional (option configuration)) (member :global :mainland-cn))
(defun kimi-code-region (&optional configuration)
  "Return the explicit or most recently authenticated Kimi Code region."
  (flet ((region-name (text)
           (cond ((and text (string-equal text "mainland-cn"))
                  ':mainland-cn)
                 ((and text (string-equal text "global"))
                  ':global)
                 (t
                  nil))))
      (or (region-name (uiop:getenv "KIMI_CODE_REGION"))
          (region-name
           (handler-case
               (string-trim
                *line-whitespace*
                (uiop:read-file-string
                 (if configuration
                     (configuration-kimi-code-region-path configuration)
                     (merge-pathnames "kimi-code-region" (config :state-root)))))
             ((or file-error configuration-missing) ()
              nil)))
          ':global)))

(-> kimi-code--oauth-host-for-region ((member :global :mainland-cn)) string)
(defun kimi-code--oauth-host-for-region (region)
  "Return the OAuth issuer for REGION."
  (if (eq region ':mainland-cn) "https://auth.kimi.com" "https://auth.kimi.ai"))

(-> kimi-code--base-url-for-region ((member :global :mainland-cn)) string)
(defun kimi-code--base-url-for-region (region)
  "Return the Kimi Code API base URL for REGION."
  (if (eq region ':mainland-cn)
      "https://api.kimi.com/coding/v1"
      "https://api.kimi.ai/coding/v1"))

(-> kimi-code-oauth-host (&optional (option configuration)) string)
(defun kimi-code-oauth-host (&optional configuration)
  "Return the OAuth issuer of the configured Kimi Code region."
  (kimi-code--oauth-host-for-region (kimi-code-region configuration)))

(-> kimi-code-base-url (&optional (option configuration)) string)
(defun kimi-code-base-url (&optional configuration)
  "Return the API base URL of the configured Kimi Code region."
  (kimi-code--base-url-for-region (kimi-code-region configuration)))

(-> kimi-code-messages-endpoint (&optional (option configuration)) string)
(defun kimi-code-messages-endpoint (&optional configuration)
  "Return the regional Kimi Code Messages endpoint."
  (concatenate 'string (kimi-code-base-url configuration) "/messages"))

(-> kimi-code-models-endpoint (&optional (option configuration)) string)
(defun kimi-code-models-endpoint (&optional configuration)
  "Return the regional Kimi Code model discovery endpoint."
  (concatenate 'string (kimi-code-base-url configuration) "/models"))


;;;; -- Kimi Code Credential Management --

(defclass kimi-code-credential-manager (oauth-credential-manager)
  ((region
    :initarg       :region
    :initform      ':global
    :reader        kimi-code-credential-manager-region
    :type          (member :global :mainland-cn)
    :documentation "The region that issued this manager's credentials."))
  (:documentation "The OAuth credential manager for the Kimi Code subscription."))

(defmethod credential-manager-provider-label ((manager kimi-code-credential-manager))
  "Name the Kimi Code account service in user-visible failures."
  (declare (ignore manager))
  "Kimi Code")

(defmethod credential-manager-login-hint ((manager kimi-code-credential-manager))
  "Return the Kimi Code login command."
  (declare (ignore manager))
  "run autolith auth kimi-code")

(defmethod credential-manager-token-endpoint ((manager kimi-code-credential-manager))
  "Return the regional Kimi Code OAuth token endpoint."
  (concatenate 'string
               (kimi-code--oauth-host-for-region
                (kimi-code-credential-manager-region manager))
               "/api/oauth/token"))

(defmethod credential-manager-client-id ((manager kimi-code-credential-manager))
  "Return the Kimi Code CLI OAuth client identifier."
  (declare (ignore manager))
  *kimi-code-oauth-client-id*)

(defmethod credential-manager-refreshed-account-ids
    ((manager kimi-code-credential-manager) document)
  "Keep the stored account because Kimi refresh responses have no account claim."
  (declare (ignore manager document))
  nil)

(-> kimi-code-credential-manager-create
    (configuration &key (:region (member :global :mainland-cn)))
    kimi-code-credential-manager)
(defun kimi-code-credential-manager-create
    (configuration &key (region (kimi-code-region configuration)))
  "Create the Kimi Code credential manager for CONFIGURATION and REGION."
  (make-instance
   'kimi-code-credential-manager
   :region region
   :primary-source
   (make-instance 'autolith-credential-source
                  :pathname (configuration-kimi-code-auth-path configuration))))
