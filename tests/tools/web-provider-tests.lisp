(in-package #:autolith)

;;;; -- Independent Web Provider Tests --

(-> web-provider-test--web-run (vector) (option json-object))
(defun web-provider-test--web-run (namespaces)
  "Return the web.run declaration in NAMESPACES, or NIL when it is absent."
  (loop for entry across namespaces
        when (and (json-object-p entry)
                  (json-string= (json-get entry "type") "namespace")
                  (json-string= (json-get entry "name") "web"))
          return (find-if (lambda (tool)
                            (and (json-object-p tool)
                                 (json-string= (json-get tool "name") "run")))
                          (json-get entry "tools"))))

(-> test-web-search-routes () null)
(defun test-web-search-routes ()
  "Test that the web search route is chosen independently of the chat provider."
  (with-test-configuration (configuration)
    (let* ((kimi-configuration
             (configuration-copy configuration :model "k3.1-pro" :model-provider "kimi-code"))
           (routed-configuration
             (configuration-copy kimi-configuration :web-search-provider "openrouter"))
           (registry     (make-default-tool-registry :configuration configuration))
           (schemas      (tool-registry-provider-schemas registry :canonical-names '("web.run")))
           (conversation (conversation-create configuration))
           (posts        nil))
      (api-key-credential-manager-save-key
       (openrouter-credential-manager-create configuration)
       "route-search-key")
      (let ((anthropic (provider-create (configuration-copy configuration
                                                              :model          "claude-fable-5-2"
                                                              :model-provider "anthropic"))))
        (test-assert (not (provider-web-search-available-for-p anthropic))
                     "a chat provider that cannot search does not advertise web.run")
        (test-assert (null (web-provider-test--web-run
                            (provider-request-tool-namespaces anthropic schemas)))
                     "the web.run declaration is omitted when no route can search"))
      (let* ((kimi        (provider-create kimi-configuration))
             (declaration (web-provider-test--web-run
                           (provider-request-tool-namespaces kimi schemas))))
        (test-assert (and (provider-web-search-available-for-p kimi)
                          (equalp (json-decode (json-encode declaration))
                                  (json-decode (json-encode (web-search-provider-schema)))))
                     "a chat provider with its own search declares the provider-independent command"))
      (let* ((kimi        (provider-create routed-configuration))
             (declaration (web-provider-test--web-run
                           (provider-request-tool-namespaces kimi schemas)))
             (properties  (and declaration
                               (json-get (json-get declaration "parameters") "properties"))))
        (test-assert (and (provider-web-search-available-for-p kimi)
                          (json-object-p properties)
                          (= (hash-table-count properties) 1)
                          (gethash "search_query" properties)
                          (not (search "finance" (json-get declaration "description"))))
                     "a configured route advertises web.run with its own search command")
        (test-assert (not (provider-web-search-available-for-p
                           (provider-create
                            (configuration-copy routed-configuration
                                                :web-search-mode ':disabled))))
                     "disabled web search removes web.run from every route"))
      (let* ((codex (provider-family-create
                     ':codex (configuration-copy configuration
                                                 :model "gpt-5.3-codex"
                                                 :model-provider "chatgpt"
                                                 :provider-validation-p nil)))
             (declaration (web-provider-test--web-run
                           (provider-request-tool-namespaces codex schemas))))
        (test-assert (equalp (json-decode (json-encode declaration))
                             (json-decode (json-encode (web-run-provider-schema))))
                     "Codex keeps its complete web.run declaration"))
      (let* ((codex (provider-family-create
                     ':codex (configuration-copy configuration
                                                 :model "gpt-6.1-sol"
                                                 :model-provider "chatgpt"
                                                 :web-search-provider "kimi-code"
                                                 :provider-validation-p nil)))
             (lazy       (web-provider-test--web-run
                          (provider-request-tool-namespaces codex schemas)))
             (output     (provider-answer-tool-search
                          codex
                          (json-object "type" "tool_search_call" "call_id" "web-search"
                                       "execution" "client" "status" "completed"
                                       "arguments" (json-object "query" "web.run"))
                          schemas))
             (discovered (web-provider-test--web-run (json-get output "tools"))))
        (test-assert (and (provider-request--lazy-web-run-p lazy)
                          (null (json-get lazy "parameters"))
                          (equal (json-get lazy "description")
                                 (json-get (web-search-provider-schema) "description"))
                          (equal (json-get discovered "defer_loading") t)
                          (equalp (json-decode (json-encode (json-get discovered "parameters")))
                                  (json-decode (json-encode
                                                (json-get (web-search-provider-schema)
                                                          "parameters")))))
                     "deferred Codex discovers the configured route's declaration"))
      (test-call-with-function-replacements
       (list
        (list 'dexador:post
              (lambda (url &rest arguments)
                (push (list :url url :content (json-decode (getf arguments :content))) posts)
                (values (json-encode
                         (json-object
                          "choices"
                          (json-array
                           (json-object "message" (json-object "content" "Routed answer.")))))
                        200 nil))))
       (lambda ()
         (let ((result (tool-registry-execute-call
                        registry
                        (json-object "namespace" "web" "name" "run"
                                     "arguments" (json-encode
                                                  (json-object
                                                   "search_query"
                                                   (json-array (json-object "q" "lisp")))))
                        (make-instance 'tool-context
                                       :configuration routed-configuration
                                       :worker        nil
                                       :conversation  conversation))))
           (test-assert (and (tool-result-success-p result)
                             (search "Routed answer." (tool-result-content result))
                             (string= (getf (first posts) :url)
                                      *openrouter-chat-completions-endpoint*)
                             (string= (json-get (getf (first posts) :content) "model")
                                      "openrouter/auto"))
                        "web.run executes on the configured route rather than the chat provider"))))
      (test-assert
       (handler-case
           (progn
             (provider-web-search
              (provider-create (configuration-copy configuration
                                                   :model          "claude-fable-5-2"
                                                   :model-provider "anthropic"))
              (json-object) :conversation nil)
             nil)
         (tool-error (condition)
           (test-object-contains-string-p condition "does not support web search")))
       "a provider without a search capability fails explicitly")))
  nil)

(-> test-web-extraction-routes () null)
(defun test-web-extraction-routes ()
  "Test that the web extraction provider is selected independently of the chat provider."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" "global"))
        (let ((fetched nil)
              (routed  nil)
              (posts   nil)
              (url     "https://example.com/page"))
        (kimi-code-provider-test--save-credentials configuration)
        (test-call-with-function-replacements
         (list (list 'fetch-gist:markdown-from-url
                     (lambda (requested)
                       (push requested fetched)
                       "# Local")))
         (lambda ()
           (test-assert (and (string= (web-gist--retrieve url configuration) "# Local")
                             (equal fetched (list url)))
                        "local extraction retrieves the page directly")))
        (test-call-with-function-replacements
         (list (list 'fetch-gist:markdown-from-url
                     (lambda (requested)
                       (push requested routed)
                       "# Local"))
               (list 'dexador:post
                     (lambda (requested &rest arguments)
                       (push (list :url requested :headers (getf arguments :headers)) posts)
                       (values (json-encode (json-object "markdown" "# Kimi")) 200 nil))))
         (lambda ()
           (test-assert
            (and (string= (web-gist--retrieve
                           url (configuration-copy configuration
                                                   :web-extraction-provider "kimi-code"))
                          "# Kimi")
                 (null routed))
            "a configured route extracts without local retrieval")))
        (test-assert
         (and (string= (getf (first posts) :url) "https://api.kimi.ai/coding/v1/fetch")
              (string= (rest (assoc "Authorization" (getf (first posts) :headers)
                                    :test #'string-equal))
                       "Bearer kimi-access-secret"))
         "Kimi extraction uses the regional endpoint with bearer auth"))))
  nil)
