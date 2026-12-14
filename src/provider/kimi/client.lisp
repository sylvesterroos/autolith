(in-package #:autolith)

;;;; -- Kimi Code Provider --

(defclass kimi-code-provider (anthropic-api-key-provider)
  ()
  (:documentation "A Kimi Code subscription client on the Anthropic Messages wire."))

(defmethod provider-account-label ((provider kimi-code-provider))
  "Return the Kimi service name for user-visible errors."
  (declare (ignore provider))
  "Kimi Code")

(defmethod provider-family ((provider kimi-code-provider))
  "Return the Kimi Code conversation family."
  (declare (ignore provider))
  ':kimi-code)

(-> kimi-code-provider-create (configuration) kimi-code-provider)
(defun kimi-code-provider-create (configuration)
  "Create the Kimi Code provider for CONFIGURATION."
  (make-instance 'kimi-code-provider
                 :configuration      configuration
                 :credential-manager (kimi-code-credential-manager-create configuration)
                 :session-id         (make-identifier)))

(defmethod provider-family-create
    ((family (eql ':kimi-code)) (configuration configuration) &key reasoning-summaries-p)
  "Create the Kimi Code subscription provider."
  (declare (ignore family reasoning-summaries-p))
  (kimi-code-provider-create configuration))

(defmethod provider-device-authentication-client ((provider kimi-code-provider))
  "Return a device client for PROVIDER's credential region."
  (kimi-code-device-authentication-client-create
   :oauth-host
   (kimi-code--oauth-host-for-region
    (kimi-code-credential-manager-region (provider-credential-manager provider)))))

(defmethod provider-authenticate ((provider kimi-code-provider) &key stream open-browser-p)
  "Authenticate PROVIDER through Kimi Code's device flow."
  (device-authentication-login
   (provider-device-authentication-client provider)
   (provider-credential-manager provider)
   :stream         (or stream *standard-output*)
   :open-browser-p open-browser-p)
  "Kimi Code authentication was saved by Autolith.")

(defmethod provider-request-object :around
    ((provider kimi-code-provider) (conversation conversation)
     (tool-namespaces vector) &key goal-context compaction-p)
  "Enable Kimi thinking and send its configured effort."
  (declare (ignore goal-context compaction-p))
  (multiple-value-bind (request delivery)
      (call-next-method)
      (setf (gethash "thinking" request) (json-object "type" "enabled"))
    (let ((effort (configuration-wire-effort (provider-configuration provider))))
      (when (member effort '("low" "high" "max") :test #'string=)
        (setf (gethash "output_config" request) (json-object "effort" effort))))
    (values request delivery)))


;;;; -- Model Discovery --

(-> kimi-code--decode-models (string) list)
(defun kimi-code--decode-models (body)
  "Decode Kimi model identifiers, context windows, and supported thinking efforts."
  (let* ((document
           (handler-case (json-decode body)
             (error ()
               (error 'configuration-error
                      :message "The Kimi Code models endpoint returned invalid JSON."))))
         (data (and (json-object-p document) (json-get document "data"))))
    (unless (vectorp data)
      (error 'configuration-error
             :message "The Kimi Code models endpoint returned no model list."))
    (loop for item across data
          for object-p = (json-object-p item)
          for id = (and object-p (json-get item "id"))
          for limit = (and object-p (json-get item "limit"))
          for context = (and (json-object-p limit) (json-get limit "context"))
          for efforts = (and object-p (json-get item "think_efforts"))
          for valid-efforts = (and (json-object-p efforts)
                                   (json-get efforts "valid_efforts"))
          when (and (non-empty-string-p id) (integerp context) (plusp context))
            collect (append (list :name id :context-window context)
                            (when (vectorp valid-efforts)
                              (list :reasoning-efforts (coerce valid-efforts 'list)))))))

(-> kimi-code--fetch-models (configuration) list)
(defun kimi-code--fetch-models (configuration)
  "Discover the subscription's Kimi Code models with their context and efforts."
  (let ((manager (kimi-code-credential-manager-create configuration)))
    (call-with-credentials
     manager
     (lambda (credentials)
       (multiple-value-bind (body status response-headers)
           (handler-case
               (provider-call-with-response-deadline
                30
                (lambda ()
                  (dexador:get
                   (kimi-code-models-endpoint configuration)
                   :headers         (openai-compatible--authenticated-headers
                                     credentials :accept "application/json")
                   :force-string    t
                   :connect-timeout 10
                   :read-timeout    30)))
             (sb-sys:deadline-timeout ()
               (error 'configuration-error
                      :message "The Kimi Code model discovery endpoint could not be reached."))
             (dexador.error:http-request-unauthorized (condition)
               (provider--error-body-text (response-body condition))
               (openai-compatible--signal-model-discovery-status
                "Kimi Code" manager 401))
             (http-request-failed (condition)
               (provider--error-body-text (response-body condition))
               (let ((status (response-status condition)))
                 (if (integerp status)
                     (openai-compatible--signal-model-discovery-status
                      "Kimi Code" manager status)
                     (error 'configuration-error
                            :message "The Kimi Code model discovery endpoint could not be reached."))))
             (error ()
               (error 'configuration-error
                      :message "The Kimi Code model discovery endpoint could not be reached.")))
         (declare (ignore status response-headers))
         (kimi-code--decode-models body))))))


;;;; -- Messages Transport --

(defmethod provider-open-response-stream
    ((provider kimi-code-provider) (request hash-table) &key credentials conversation)
  "Open one streaming Kimi Code Messages request."
  (declare (type oauth-credentials credentials)
           (ignore conversation))
  (handler-case
      (provider-post-event-stream
       (kimi-code-messages-endpoint (provider-configuration provider))
       (json-encode-utf8 request)
       :headers (anthropic--request-headers credentials request))
    (http-request-failed (condition)
      (provider-signal-transport-failure provider condition))))


;;;; -- Web Search and Extraction --

(-> kimi-code--web-request (kimi-code-provider string json-object) t)
(defun kimi-code--web-request (provider path content)
  "POST CONTENT to the regional Kimi Code PATH and return its decoded JSON value."
  (call-with-credentials
   (provider-credential-manager provider)
   (lambda (credentials)
     (json-decode
      (dexador:post (concatenate 'string
                                  (kimi-code-base-url (provider-configuration provider))
                                  path)
                    :headers         (openai-compatible--authenticated-headers
                                      credentials
                                      :accept       "application/json"
                                      :content-type "application/json")
                    :content         (json-encode content)
                    :force-string    t
                    :connect-timeout 10
                    :read-timeout    60)))))

(-> kimi-code--search-field (t string) string)
(defun kimi-code--search-field (result name)
  "Return RESULT's NAME as a string, or an empty string."
  (if (json-object-p result)
      (let ((value (json-get result name)))
        (if (stringp value) value ""))
      ""))

(defmethod provider-web-search-available-p
    ((provider kimi-code-provider) &key hosted-web-search-p)
  "Return true because Kimi Code serves subscription search."
  (declare (ignore provider hosted-web-search-p))
  t)

(defmethod provider-web-search ((provider kimi-code-provider) commands &key conversation)
  "Search through Kimi Code's subscription search endpoint."
  (declare (ignore conversation))
  (with-output-to-string (out)
    (loop for query in (provider--search-queries commands)
          for document = (kimi-code--web-request
                          provider "/search"
                          (json-object "text_query" query "search_mode" "links"))
          for results = (and (json-object-p document) (json-get document "search_results"))
          do (unless (vectorp results)
               (error 'tool-error
                      :message   "Kimi Code search returned no result list."
                      :tool-name "web.run"))
             (format out "~&Results for ~A:~%" query)
             (loop for result across results
                   for index from 1
                   do (format out "~D. ~A~%   ~A~%   ~A~%"
                              index
                              (kimi-code--search-field result "title")
                              (kimi-code--search-field result "url")
                              (kimi-code--search-field result "snippet"))))))

(defmethod provider-web-extract ((provider kimi-code-provider) url)
  "Extract URL through Kimi Code's subscription fetch endpoint."
  (let* ((document (kimi-code--web-request provider "/fetch" (json-object "url" url)))
         (markdown (and (json-object-p document) (json-get document "markdown"))))
    (unless (non-empty-string-p markdown)
      (error 'tool-error
             :message   "Kimi Code extraction returned no Markdown."
             :tool-name "web_extra.gist"))
    markdown))
