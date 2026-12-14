(in-package #:autolith)

;;;; -- Kimi Code Provider Test Support --

(-> kimi-code-provider-test--credentials (pathname) oauth-credentials)
(defun kimi-code-provider-test--credentials (pathname)
  "Return renewable opaque Kimi credentials rooted at PATHNAME."
  (make-instance 'oauth-credentials
                 :access-token  "kimi-access-secret"
                 :refresh-token "kimi-refresh-secret"
                 :id-token      nil
                 :account-id    "kimi-code"
                 :expires-at    nil
                 :source-path   pathname))

(-> kimi-code-provider-test--save-credentials (configuration) oauth-credentials)
(defun kimi-code-provider-test--save-credentials (configuration)
  "Save one Kimi credential record for CONFIGURATION."
  (let* ((manager (kimi-code-credential-manager-create configuration))
         (source  (credential-manager-primary-source manager))
         (credentials
           (kimi-code-provider-test--credentials (credential-source-pathname source))))
    (credential-source-save source credentials)))

(-> kimi-code-provider-test--header-value (string list) (option string))
(defun kimi-code-provider-test--header-value (name headers)
  "Return NAME's case-insensitive value from HEADERS."
  (rest (assoc name headers :test #'string-equal)))


;;;; -- Registration and Discovery --

(-> kimi-code-provider-test--registration-and-discovery () null)
(defun kimi-code-provider-test--registration-and-discovery ()
  "Test built-in construction, regional discovery, context windows, and efforts."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" "global"))
      (let ((registration (provider-registration-find "kimi-code"))
            (requests     nil))
        (test-assert
         (and registration
              (eq (provider-registration-source registration) ':builtin)
              (eq (provider-registration-family registration) ':kimi-code)
              (eq (provider-registration-protocol registration) ':messages)
              (string= (provider-registration-endpoint registration)
                       "https://api.kimi.ai/coding/v1/messages"))
         "Kimi Code is a built-in Messages provider with a global endpoint")
        (let ((provider (provider-authentication-provider configuration "kimi-code")))
          (test-assert
           (and (typep provider 'kimi-code-provider)
                (equal (configuration-kimi-code-auth-path configuration)
                       (credential-source-pathname
                        (credential-manager-primary-source
                         (provider-credential-manager provider)))))
           "authentication constructs the provider before discovering models"))
        (kimi-code-provider-test--save-credentials configuration)
        (test-call-with-function-replacements
         (list
          (list 'dexador:get
                (lambda (url &rest arguments)
                  (push (list :url url :headers (getf arguments :headers)) requests)
                  (values
                   (json-encode
                    (json-object
                     "data"
                     (json-array
                      (json-object
                       "id" "k3.1-pro"
                       "limit" (json-object "context" 1048576)
                       "think_efforts"
                       (json-object "valid_efforts" (json-array "low" "high" "max")))
                      (json-object
                       "id" "kimi-for-coding-highspeed"
                       "limit" (json-object "context" 262144)))))
                   200 nil))))
         (lambda ()
           (let ((models (kimi-code--fetch-models configuration)))
             (test-assert
              (equal models
                     '((:name "k3.1-pro" :context-window 1048576
                        :reasoning-efforts ("low" "high" "max"))
                       (:name "kimi-for-coding-highspeed" :context-window 262144)))
              "discovery preserves independent model metadata and thinking efforts"))))
        (let* ((request (first requests))
               (authorization
                 (kimi-code-provider-test--header-value
                  "Authorization" (getf request :headers))))
          (test-assert
           (and (string= (getf request :url) "https://api.kimi.ai/coding/v1/models")
                (string= authorization "Bearer kimi-access-secret"))
           "discovery authenticates against the configured regional endpoint"))
        (with-test-environment (("KIMI_CODE_REGION" "mainland-cn"))
          (test-assert
           (and (string= (kimi-code-oauth-host configuration) "https://auth.kimi.com")
                (string= (kimi-code-messages-endpoint configuration)
                         "https://api.kimi.com/coding/v1/messages"))
           "mainland selection changes both OAuth and inference hosts")))))
  nil)


;;;; -- Request Projection and Transport --

(-> kimi-code-provider-test--request-and-transport () null)
(defun kimi-code-provider-test--request-and-transport ()
  "Test Kimi thinking fields and authenticated Messages streaming."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" "global"))
      (let* ((configuration
               (configuration-copy configuration
                                   :model            "k3.1-pro"
                                   :model-provider   "kimi-code"
                                   :reasoning-effort "high"))
             (provider     (provider-create configuration))
             (conversation (conversation-create configuration :identifier "kimi-request"))
             (credentials
               (kimi-code-provider-test--credentials
                (configuration-kimi-code-auth-path configuration)))
             (posts        nil))
        (multiple-value-bind (request delivery)
            (provider-request-object provider conversation #())
          (declare (ignore delivery))
          (test-assert
           (and (equal (json-get (json-get request "thinking") "type") "enabled")
                (equal (json-get (json-get request "output_config") "effort") "high"))
           "Kimi requests enable thinking and carry the selected effort")
          (test-call-with-function-replacements
           (list
            (list 'dexador:post
                  (lambda (url &rest arguments)
                    (push (list :url     url
                                :headers (getf arguments :headers)
                                :content (getf arguments :content))
                          posts)
                    (values (make-string-input-stream "") 200 nil))))
           (lambda ()
             (provider-open-response-stream
              provider request :credentials credentials :conversation conversation)))
          (let* ((post    (first posts))
                 (headers (getf post :headers)))
            (test-assert
             (and (string= (getf post :url) "https://api.kimi.ai/coding/v1/messages")
                  (string= (kimi-code-provider-test--header-value "x-api-key" headers)
                           "kimi-access-secret")
                  (string= (kimi-code-provider-test--header-value "anthropic-version" headers)
                           *anthropic-api-version*)
                  (null (kimi-code-provider-test--header-value "Authorization" headers)))
             "Messages streaming uses the regional endpoint and Kimi's x-api-key contract"))))))
  nil)


;;;; -- Web Search and Extraction --

(-> kimi-code-provider-test--web-search-and-extraction () null)
(defun kimi-code-provider-test--web-search-and-extraction ()
  "Test Kimi subscription search, extraction, and rejection of unsupported commands."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" "global"))
      (let* ((configuration (configuration-copy configuration
                                                   :model          "k3.1-pro"
                                                   :model-provider "kimi-code"))
             (provider      (provider-create configuration))
             (posts         nil))
        (kimi-code-provider-test--save-credentials configuration)
        (test-call-with-function-replacements
         (list
          (list 'dexador:post
                (lambda (url &rest arguments)
                  (push (list :url     url
                              :headers (getf arguments :headers)
                              :content (json-decode (getf arguments :content)))
                        posts)
                  (values (json-encode
                           (if (uiop:string-suffix-p url "/search")
                               (json-object
                                "search_results"
                                (json-array
                                 (json-object "title"   "Common Lisp"
                                              "url"     "https://lisp.example/spec"
                                              "snippet" "The language specification.")))
                               (json-object "markdown" "# Extracted")))
                          200 nil))))
         (lambda ()
           (let ((output (provider-web-search
                          provider
                          (json-object "search_query"
                                       (json-array (json-object "q" "common lisp")))
                          :conversation nil)))
             (test-assert
              (and (search "Results for common lisp:" output)
                   (search "1. Common Lisp" output)
                   (search "https://lisp.example/spec" output)
                   (search "The language specification." output))
              "Kimi search returns each result's title, URL, and snippet"))
           (test-assert
            (string= (provider-web-extract provider "https://lisp.example/spec")
                     "# Extracted")
            "Kimi extraction returns the fetched page's Markdown")
           (test-assert
            (handler-case
                (progn
                  (provider-web-search
                   provider (json-object "finance" (json-array)) :conversation nil)
                  nil)
              (tool-error (condition)
                (test-object-contains-string-p condition "finance")))
            "a command the Kimi route cannot run is rejected by name")
           (test-assert
            (handler-case
                (progn (provider-web-search provider (json-object) :conversation nil) nil)
              (tool-error (condition)
                (test-object-contains-string-p condition "search_query")))
            "a missing search query is rejected")))
        (let ((search-post (second posts))
              (fetch-post  (first posts)))
          (test-assert
           (and (string= (getf search-post :url) "https://api.kimi.ai/coding/v1/search")
                (string= (kimi-code-provider-test--header-value
                          "Authorization" (getf search-post :headers))
                         "Bearer kimi-access-secret")
                (equal (json-get (getf search-post :content) "text_query") "common lisp")
                (equal (json-get (getf search-post :content) "search_mode") "links")
                (string= (getf fetch-post :url) "https://api.kimi.ai/coding/v1/fetch")
                (equal (json-get (getf fetch-post :content) "url")
                       "https://lisp.example/spec"))
           "search and extraction use the regional subscription endpoints with bearer auth")))))
  nil)
