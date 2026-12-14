(in-package #:autolith)

;;;; -- Kimi Code Device Authentication Test Support --

(-> kimi-code-device-test--login (kimi-code-device-authentication-client pathname &rest t) t)
(defun kimi-code-device-test--login (client root &rest arguments)
  "Log in with a recording source rooted at ROOT."
  (apply #'device-authentication-login
         client
         (make-instance
          'kimi-code-credential-manager
          :region ':mainland-cn
          :primary-source
          (make-instance 'recording-autolith-credential-source
                         :pathname (merge-pathnames "kimi-code-auth.sexp" root)))
         arguments))

(-> kimi-code-device-test--request-code-response (&key (:expires-in t)) string)
(defun kimi-code-device-test--request-code-response (&key (expires-in 1800))
  "Return a Kimi device authorization response with EXPIRES-IN."
  (json-encode
   (json-object "device_code" "kimi-device-secret"
                "user_code" "KIMI-CODE"
                "verification_uri" "https://auth.kimi.com/device"
                "verification_uri_complete" "https://auth.kimi.com/device?code=KIMI-CODE"
                "expires_in" expires-in
                "interval" 1)))


;;;; -- Kimi Code Device Authentication Tests --

(-> kimi-code-device-test--complete-flow () null)
(defun kimi-code-device-test--complete-flow ()
  "Exercise device approval, opaque-token account identity, and region persistence."
  (test-call-with-temporary-root
   (lambda (root)
     (let ((requests                                       nil)
           (poll-count                                     0)
           (clock                                          0)
           (*device-authentication-test-saved-credentials* nil))
       (flet ((request (&key method url headers content)
                (push (list :method method :url url :headers headers :content content)
                      requests)
                (cond
                  ((uiop:string-suffix-p url "/api/oauth/device_authorization")
                   (values (kimi-code-device-test--request-code-response) 200 nil))
                  ((uiop:string-suffix-p url "/api/oauth/token")
                   (incf poll-count)
                   (if (= poll-count 1)
                       (values (json-encode (json-object "error" "authorization_pending"))
                               400 nil)
                       (values (json-encode
                                (json-object "access_token" "kimi-opaque-access"
                                             "refresh_token" "kimi-refresh"
                                             "expires_in" 900
                                             "token_type" "Bearer"))
                               200 nil)))
                  (t
                   (error "Unexpected Kimi device test URL."))))
              (pause (seconds)
                (incf clock seconds))
              (now ()
                clock))
         (let* ((client
                  (kimi-code-device-authentication-client-create
                   :oauth-host       "https://auth.kimi.com"
                   :request-function #'request
                   :sleep-function   #'pause
                   :clock-function   #'now
                   :browser-function (constantly t)))
                (output (make-string-output-stream)))
           (test-assert
            (eq (kimi-code-device-test--login
                 client root :stream output :open-browser-p nil)
                t)
            "the Kimi device login reports success")
           (let ((credentials *device-authentication-test-saved-credentials*))
             (test-assert
              (and credentials
                   (string= (oauth-credentials-account-id credentials) "kimi-code")
                   (string= (oauth-credentials-access-token credentials) "kimi-opaque-access")
                   (string= (oauth-credentials-refresh-token credentials) "kimi-refresh"))
              "opaque Kimi tokens receive a stable account and remain renewable"))
           (test-assert
            (string= (string-trim
                      *line-whitespace*
                      (uiop:read-file-string (merge-pathnames "kimi-code-region" root)))
                     "mainland-cn")
            "login remembers the region for later token refreshes")
           (let ((displayed (get-output-stream-string output)))
             (test-assert
              (and (search "KIMI-CODE" displayed)
                   (search "https://auth.kimi.com/device?code=KIMI-CODE" displayed)
                   (not (search "kimi-device-secret" displayed)))
              "the display includes only the public verification URL and code"))
           (let ((code-request
                   (device-authentication-test--request
                    requests "/api/oauth/device_authorization")))
             (test-assert
              (and code-request
                   (string= (getf code-request :content)
                            (format nil "client_id=~A" *kimi-code-oauth-client-id*)))
              "the device request uses Kimi's public client without an unsupported scope")))))))
  nil)

(-> kimi-code-device-test--reject-incomplete-authorization () null)
(defun kimi-code-device-test--reject-incomplete-authorization ()
  "Reject a device authorization that omits its expiry."
  (let ((client
          (kimi-code-device-authentication-client-create
           :request-function
           (lambda (&key method url headers content)
             (declare (ignore method url headers content))
             (values (kimi-code-device-test--request-code-response :expires-in nil)
                     200 nil)))))
    (test-assert
     (handler-case
         (progn (device-authentication-request-code client) nil)
       (device-authentication-error (condition)
          (test-object-contains-string-p condition "omitted required fields")))
     "a malformed Kimi device authorization signals a useful authentication error")
   nil))
