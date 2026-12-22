;;; llm-openai.scm - OpenAI provider implementation for llm egg
;;;
;;; BSD-3-Clause License
;;; Copyright (c) 2025, Rolando Abarca

(module llm-openai

(openai-http-client
 openai-base-uri
 openai-call-api
 openai-chat-call-api
 openai-responses-call-api
 openai-chat-provider
 openai-responses-provider
 openai-prepare-message
 openai-build-payload
 openai-parse-response
 openai-format-tool-result
 openai-get-model-pricing
 openai-extract-tool-calls
 openai-responses-prepare-message
 openai-responses-build-payload
 openai-responses-parse-response
 openai-responses-format-tool-result
 openai-responses-extract-tool-calls
 openai-generate-image
 openai-transcribe-audio
 *openai-default-model*
 *openai-default-temperature*
 *openai-default-max-tokens*)

(import
 scheme
 chicken.base
 chicken.condition
 chicken.process-context
 chicken.port
 chicken.io
 chicken.string
 chicken.pathname
 chicken.tcp
 openssl
 http-client
 medea
 intarweb
 uri-common
 srfi-1
 srfi-13
 logger
 llm-provider
 llm-common)

(logger/install LLM-OPENAI)

;;; ================================================================
;;; OpenAI Model Configuration
;;; ================================================================

;; Model configurations with pricing (cost per 1M tokens in USD, Standard tier)
;; See https://platform.openai.com/docs/pricing for current pricing
(define *openai-model-configs*
  '(;; GPT-5.x models
    (gpt-5.4 . ((input-price-per-1m . 1.25)
                (output-price-per-1m . 7.50)))
    (gpt-5.4-mini . ((input-price-per-1m . 0.375)
                     (output-price-per-1m . 2.25)))
    (gpt-5.4-nano . ((input-price-per-1m . 0.10)
                     (output-price-per-1m . 0.625)))
    (gpt-5.2 . ((input-price-per-1m . 1.75)
                (output-price-per-1m . 14.00)))
    (gpt-5.1 . ((input-price-per-1m . 1.25)
                (output-price-per-1m . 10.00)))
    (gpt-5 . ((input-price-per-1m . 1.25)
              (output-price-per-1m . 10.00)))
    (gpt-5-mini . ((input-price-per-1m . 0.25)
                   (output-price-per-1m . 2.00)))
    (gpt-5-nano . ((input-price-per-1m . 0.05)
                   (output-price-per-1m . 0.40)))
    (gpt-5.2-pro . ((input-price-per-1m . 21.00)
                    (output-price-per-1m . 168.00)))
    (gpt-5-pro . ((input-price-per-1m . 15.00)
                  (output-price-per-1m . 120.00)))
    ;; GPT-4.x models
    (gpt-4.1 . ((input-price-per-1m . 2.00)
                (output-price-per-1m . 8.00)))
    (gpt-4.1-mini . ((input-price-per-1m . 0.40)
                     (output-price-per-1m . 1.60)))
    (gpt-4.1-nano . ((input-price-per-1m . 0.10)
                     (output-price-per-1m . 0.40)))
    (gpt-4o . ((input-price-per-1m . 2.50)
               (output-price-per-1m . 10.00)))
    (gpt-4o-mini . ((input-price-per-1m . 0.15)
                    (output-price-per-1m . 0.60)))
    ;; o-series reasoning models
    (o1 . ((input-price-per-1m . 15.00)
           (output-price-per-1m . 60.00)))
    (o1-pro . ((input-price-per-1m . 150.00)
               (output-price-per-1m . 600.00)))
    (o3 . ((input-price-per-1m . 2.00)
           (output-price-per-1m . 8.00)))
    (o3-pro . ((input-price-per-1m . 20.00)
               (output-price-per-1m . 80.00)))
    (o4-mini . ((input-price-per-1m . 1.10)
                (output-price-per-1m . 4.40)))
    (o3-mini . ((input-price-per-1m . 1.10)
                (output-price-per-1m . 4.40)))
    (o1-mini . ((input-price-per-1m . 1.10)
                (output-price-per-1m . 4.40)))))

;; Default settings for OpenAI
(define *openai-default-model* "gpt-5.4-nano")
(define *openai-default-temperature* 1)
(define *openai-default-max-tokens* 4000)

;;; ================================================================
;;; HTTP Client Infrastructure
;;; ================================================================

;; Get OpenAI API key from environment
(define (get-api-key)
  (or (get-environment-variable "OPENAI_API_KEY")
      (error "OPENAI_API_KEY environment variable must be set")))

;; Base URL for the OpenAI-compatible API, including any path prefix
;; (e.g. "/v1"). Override this to target any OpenAI-compatible server such
;; as Ollama ("http://localhost:11434/v1"), vLLM, or LM Studio.
;; Endpoint segments (e.g. "chat/completions") are appended to this URL's path.
(define openai-base-uri (make-parameter "https://api.openai.com/v1"))

;; Drop trailing empty path segments so a base URL with a trailing slash
;; (e.g. ".../v1/") doesn't produce a doubled slash when endpoints are appended.
(define (openai-strip-trailing-empty segments)
  (reverse (drop-while (lambda (s) (equal? s "")) (reverse segments))))

;; Build the request URI for an endpoint by appending its segments to the
;; configured base URL, preserving the base scheme/host/port/path prefix.
(define (openai-endpoint-uri endpoint)
  (let* ((base (uri-reference (openai-base-uri)))
         (base-path (openai-strip-trailing-empty (uri-path base)))
         (endpoint-segments (string-split endpoint "/")))
    (make-uri scheme: (uri-scheme base)
              host: (uri-host base)
              port: (uri-port base)
              path: (append base-path endpoint-segments))))

;; Helper to detect if payload contains multipart form data
(define (multipart-payload? payload)
  (and (list? payload)
       (any (lambda (entry)
              (and (pair? entry)
                   (list? entry)
                   (memq 'file: entry)))
            payload)))

;; Helper to check if response should be text (not JSON)
(define (text-response? payload)
  (and (multipart-payload? payload)
       (let ((response-format (alist-ref 'response_format payload equal?)))
         (equal? response-format "text"))))

;; Default HTTP client implementation using http-client
;; Handles both JSON payloads and multipart form data
(define (default-openai-http-client endpoint payload)
  (let* ((api-key (get-api-key))
         ;; Build the request URI from the configured base URL (defaults to
         ;; api.openai.com/v1; override openai-base-uri for Ollama et al.)
         (uri (openai-endpoint-uri endpoint))
         (is-multipart (multipart-payload? payload))
         (is-text-response (text-response? payload)))
    (condition-case
        (if is-multipart
            ;; For multipart, we need to manually set auth header in the request-vars
            ;; because http-client auto-detects multipart only when using raw URIs
            ;; Use longer timeout for file uploads (10 minutes)
            (let* ((req-headers (headers `((authorization #(,(string-append "Bearer " api-key) raw)))))
                   (req (make-request uri: uri
                                      method: 'POST
                                      headers: req-headers)))
              (let-values (((data req resp) (with-input-from-request req
                                                                     payload
                                                                     (if is-text-response
                                                                         read-string
                                                                         read-json))))
                data))
            ;; For JSON payloads, use the standard approach
            (let* ((req-headers (headers `((content-type application/json)
                                           (authorization #(,(string-append "Bearer " api-key) raw)))))
                   (req (make-request uri: uri
                                      method: 'POST
                                      headers: req-headers)))
              (let-values (((data req resp) (with-input-from-request req
                                                                     (json->string payload)
                                                                     read-json)))
                data)))
      [var (http client-error)
           (let ((resp (get-condition-property var 'client-error 'response))
                 (body (get-condition-property var 'client-error 'body)))
             (e "API Error: " var)
             (e body)
             #f)])))

;; Parameter for dependency injection
;; The http-client should be a procedure that takes (endpoint payload) and returns response alist
(define openai-http-client (make-parameter default-openai-http-client))

;; Helper to make OpenAI API requests using the injected client.
;; Generic 2-arg form is used internally for images/audio helpers.
(define (openai-call-api endpoint payload)
  ((openai-http-client) endpoint payload))

;; 1-arg wrappers bound into provider records (call-api contract is payload-only).
(define (openai-chat-call-api payload)
  (openai-call-api "chat/completions" payload))

(define (openai-responses-call-api payload)
  (openai-call-api "responses" payload))

;;; ================================================================
;;; Provider Interface Implementation
;;; ================================================================

;; Convert a chat message to OpenAI format
;; For cost savings, file attachments are NOT sent to the model by default.
;; Instead, files are described as text annotations.
;;
;; If include-file is #t, the file WILL be embedded
(define (openai-prepare-message msg include-file)
  (let ((role (alist-ref 'role msg))
        (content (alist-ref 'content msg))
        (file-data (alist-ref 'file_data msg))
        (file-type (alist-ref 'file_type msg))
        (file-name (alist-ref 'file_name msg)))
    (cond
     ;; If include-file is false and we have file data, convert to text description
     ((and file-data (not include-file))
      (let ((type-desc (cond
                        ((image-mime-type? file-type) "image")
                        ((pdf-mime-type? file-type) "PDF document")
                        (else "file"))))
        `((role . ,role)
          (content . ,(conc (or content "") "\n[Attached " type-desc ": " (or file-name "file") "]")))))

     ;; PDF with base64 data: use type "file" format
     ((and file-data (pdf-mime-type? file-type))
      (d "Preparing PDF message with existing base64 data")
      `((role . ,role)
        (content . #(((type . "text") (text . ,content))
                     ((type . "file")
                      (file . ((filename . ,file-name)
                               (file_data . ,(string-append "data:application/pdf;base64," file-data)))))))))

     ;; Image with base64 data: use image_url format
     ((and file-data (image-mime-type? file-type))
      `((role . ,role)
        (content . #(((type . "text") (text . ,content))
                     ((type . "image_url")
                      (image_url . ((url . ,(conc "data:" file-type ";base64," file-data)))))))))

     ;; Regular message: pass through unchanged
     (else msg))))

;; Build OpenAI API payload
;; Prepares messages for OpenAI by converting file messages to image_url format
(define (openai-build-payload messages tools model temperature max-tokens)
  (let* (;; Convert file messages to proper OpenAI format (with image_url)
         (prepared-messages (map (lambda (m) (openai-prepare-message m #f)) messages))
         (base `((model . ,(or model *openai-default-model*))
                 (temperature . ,(or temperature *openai-default-temperature*))
                 (max_completion_tokens . ,(or max-tokens *openai-default-max-tokens*))
                 (messages . ,(list->vector prepared-messages)))))
    (if (and tools (> (vector-length tools) 0))
        (append base `((tools . ,tools)
                       (tool_choice . "auto")))
        base)))

;; Parse OpenAI API response
;; Extracts message content, tool calls, and finish reason from response
;; Returns: alist with 'message, 'content, 'tool-calls, 'finish-reason, 'usage
(define (openai-parse-response response-data)
  (if (not response-data)
      `((success . #f)
        (error . "No response from API"))
      (let* ((usage (alist-ref 'usage response-data))
             (prompt-tokens (if usage (alist-ref 'prompt_tokens usage) 0))
             (completion-tokens (if usage (alist-ref 'completion_tokens usage) 0))
             (choices (alist-ref 'choices response-data))
             (first-choice (if (and choices (> (vector-length choices) 0))
                               (vector-ref choices 0)
                               #f)))
        (if (not first-choice)
            `((success . #f)
              (error . "No response in choices")
              (input-tokens . ,(or prompt-tokens 0))
              (output-tokens . ,(or completion-tokens 0)))
            (let* ((message (alist-ref 'message first-choice))
                   (content (alist-ref 'content message))
                   (tool-calls (alist-ref 'tool_calls message))
                   (finish-reason (alist-ref 'finish_reason first-choice)))
              `((success . #t)
                (message . ,message)
                (content . ,content)
                (tool-calls . ,tool-calls)
                (finish-reason . ,finish-reason)
                (input-tokens . ,(or prompt-tokens 0))
                (output-tokens . ,(or completion-tokens 0))))))))

;; Extract tool calls from OpenAI response message
;; Returns: list of alists with 'id, 'name, 'arguments
(define (openai-extract-tool-calls response-message)
  (let ((tool-calls (alist-ref 'tool_calls response-message)))
    (if (and tool-calls (> (vector-length tool-calls) 0))
        (map (lambda (tc)
               (let* ((tool-id (alist-ref 'id tc))
                      (function (alist-ref 'function tc))
                      (tool-name (alist-ref 'name function))
                      (arguments-str (alist-ref 'arguments function)))
                 `((id . ,tool-id)
                   (name . ,tool-name)
                   (arguments . ,arguments-str))))
             (vector->list tool-calls))
        '())))

;; Format tool result message for OpenAI
;; Returns: message alist in OpenAI's tool result format
(define (openai-format-tool-result tool-call-id result)
  `((role . "tool")
    (tool_call_id . ,tool-call-id)
    (content . ,(if (string? result) result (json->string result)))))

;; Get pricing for a model
;; Returns: alist with 'input-price-per-1m and 'output-price-per-1m
(define (openai-get-model-pricing model-name)
  (let* ((model-sym (if (string? model-name)
                        (string->symbol model-name)
                        model-name))
         (config (alist-ref model-sym *openai-model-configs*)))
    (or config
        ;; Fallback pricing if model not found
        '((input-price-per-1m . 1.00)
          (output-price-per-1m . 3.00)))))

;;; ================================================================
;;; Image Generation
;;; ================================================================

;; Generate image using OpenAI's image generation API
;; PROMPT: string - the image description prompt
;; PARAMS: alist of additional parameters
;;   - model: "gpt-image-1" (default) or "dall-e-3" or "dall-e-2"
;;   - size: "1024x1024" (default), "1024x1536", or "1536x1024" for gpt-image-1
;;   - quality: "high" (default), "medium", or "low" for gpt-image-1; "standard" or "hd" for dall-e-3
;;   - output_format: "png" (default) or "jpeg" for gpt-image-1
;;   - n: number of images to generate (default 1)
;; Returns: list of base64-encoded image strings, or #f on failure
(define (openai-generate-image prompt params)
  (let* ((model (or (alist-ref 'model params) "gpt-image-1"))
         (size (or (alist-ref 'size params) "1024x1024"))
         (quality (or (alist-ref 'quality params) "high"))
         (n (or (alist-ref 'n params) 1))
         (output-format (or (alist-ref 'output_format params) "png"))
         ;; Build base payload
         (base-payload `((model . ,model)
                         (prompt . ,prompt)
                         (size . ,size)
                         (quality . ,quality)
                         (n . ,n)))
         ;; gpt-image-1 uses output_format and returns b64 by default
         ;; dall-e models use response_format for b64_json
         (payload (if (string-prefix? "gpt-image" model)
                      (cons `(output_format . ,output-format) base-payload)
                      (cons `(response_format . "b64_json") base-payload))))
    (and-let* ((response (openai-call-api "images/generations" payload))
               (data (alist-ref 'data response))
               ((> (vector-length data) 0)))
      ;; Extract base64 data from response
      ;; gpt-image-1 uses 'b64, dall-e uses 'b64_json
      (map (lambda (img)
             (or (alist-ref 'b64 img)
                 (alist-ref 'b64_json img)))
           (vector->list data)))))

;;; ================================================================
;;; Audio Transcription
;;; ================================================================

;; Transcribe audio using OpenAI's transcription API
;; FILE-PATH: string - path to the audio file to transcribe
;; PARAMS: alist of additional parameters
;;   - model: "gpt-4o-transcribe" (default) or "whisper-1"
;;   - response_format: "text" (default), "json", or "verbose_json"
;;     (srt/vtt/verbose_json are whisper-1 only; the gpt-* transcribe models
;;      accept json/text and reject the rest with a 400)
;;   - language: optional language code (e.g., "en", "es")
;;   - prompt: optional text biasing the decoder toward a vocabulary or style.
;;     Useful for domain terms, product names and acronyms. whisper-1 caps it
;;     at 224 tokens and treats it as a hint, not an instruction.
;; Returns: string (for "text" format) or alist (for "json" formats), #f on failure
(define (openai-transcribe-audio file-path params)
  (let* ((model (or (alist-ref 'model params) "gpt-4o-transcribe"))
         (response-format (or (alist-ref 'response_format params) "text"))
         (language (alist-ref 'language params))
         (prompt (alist-ref 'prompt params))
         ;; Extract just the filename from the path
         (filename (let ((parts (string-split file-path "/")))
                     (last parts)))
         ;; Build multipart form data
         (form-data `((file file: ,file-path filename: ,filename)
                      (model . ,model)
                      (response_format . ,response-format)
                      ,@(if language `((language . ,language)) '())
                      ,@(if prompt `((prompt . ,prompt)) '()))))
    ;; Use longer timeout for file uploads
    (parameterize ((tcp-read-timeout #f)
                   (tcp-write-timeout 600000))
      (openai-call-api "audio/transcriptions" form-data))))

;;; ================================================================
;;; Responses API Implementation (/v1/responses)
;;; ================================================================

;; Convert a single content part from Chat-API format to Responses input format.
;; Handles the fact that history may contain parts built by build-message-content
;; (llm.scm), which emits Chat-style parts.
(define (chat-part->responses-part part text-type)
  (let ((t (alist-ref 'type part)))
    (cond
     ((equal? t "text")
      `((type . ,text-type) (text . ,(alist-ref 'text part))))
     ((equal? t "input_text")
      `((type . ,text-type) (text . ,(alist-ref 'text part))))
     ((equal? t "output_text")
      `((type . "output_text") (text . ,(alist-ref 'text part))))
     ((equal? t "image_url")
      (let ((u (alist-ref 'image_url part)))
        `((type . "input_image")
          (image_url . ,(if (string? u) u (alist-ref 'url u))))))
     ((equal? t "input_image")
      part)
     ((equal? t "file")
      (let ((f (alist-ref 'file part)))
        `((type . "input_file")
          (filename . ,(alist-ref 'filename f))
          (file_data . ,(alist-ref 'file_data f)))))
     ((equal? t "input_file")
      part)
     (else part))))

;; Prepare a user/system/assistant message as a Responses "message" input item.
(define (openai-responses-prepare-message msg include-file)
  (let* ((role (alist-ref 'role msg))
         (content (alist-ref 'content msg))
         (file-data (alist-ref 'file_data msg))
         (file-type (alist-ref 'file_type msg))
         (file-name (alist-ref 'file_name msg))
         (text-type (if (equal? role "assistant") "output_text" "input_text")))
    (cond
     ;; File present but not included: flatten to a text note.
     ((and file-data (not include-file))
      (let ((type-desc (cond ((image-mime-type? file-type) "image")
                             ((pdf-mime-type? file-type) "PDF document")
                             (else "file"))))
        `((type . "message")
          (role . ,role)
          (content . #(((type . ,text-type)
                        (text . ,(conc (or content "") "\n[Attached " type-desc ": " (or file-name "file") "]"))))))))

     ;; PDF as an embedded input_file
     ((and file-data (pdf-mime-type? file-type))
      (d "Preparing PDF input_file (responses)")
      `((type . "message")
        (role . ,role)
        (content . #(((type . "input_text") (text . ,content))
                     ((type . "input_file")
                      (filename . ,file-name)
                      (file_data . ,(string-append "data:application/pdf;base64," file-data)))))))

     ;; Image as input_image
     ((and file-data (image-mime-type? file-type))
      `((type . "message")
        (role . ,role)
        (content . #(((type . "input_text") (text . ,content))
                     ((type . "input_image")
                      (image_url . ,(conc "data:" file-type ";base64," file-data)))))))

     ;; Plain string content
     ((string? content)
      `((type . "message")
        (role . ,role)
        (content . #(((type . ,text-type) (text . ,content))))))

     ;; Vector of content parts (e.g. built by build-message-content)
     ((vector? content)
      `((type . "message")
        (role . ,role)
        (content . ,(list->vector
                     (map (lambda (p) (chat-part->responses-part p text-type))
                          (vector->list content))))))

     ;; Fallback
     (else
      `((type . "message")
        (role . ,role)
        (content . #(((type . ,text-type) (text . ,(conc (or content "")))))))))))

;; Walk a history list and produce the flat input-item list the Responses API wants.
;; Handles three kinds of history entries:
;;   1. tool-result sentinels (role "tool-result") -> function_call_output items
;;   2. assistant entries carrying raw output_items vector -> spliced verbatim
;;      (this preserves reasoning + function_call items across turns)
;;   3. everything else -> delegated to openai-responses-prepare-message
(define (openai-responses-build-input-items messages)
  (let loop ((msgs messages) (acc '()))
    (if (null? msgs)
        (reverse acc)
        (let* ((msg (car msgs))
               (role (alist-ref 'role msg)))
          (cond
           ((equal? role "tool-result")
            (loop (cdr msgs)
                  (cons `((type . "function_call_output")
                          (call_id . ,(alist-ref 'call_id msg))
                          (output . ,(alist-ref 'output msg)))
                        acc)))
           ((and (equal? role "assistant")
                 (alist-ref 'output_items msg))
            (let ((items (vector->list (alist-ref 'output_items msg))))
              (loop (cdr msgs) (append (reverse items) acc))))
           (else
            (loop (cdr msgs)
                  (cons (openai-responses-prepare-message msg #f) acc))))))))

;; Convert Chat-format tool schemas (nested under 'function) to Responses flat form.
(define (openai-responses-flatten-tools tools)
  (if (and tools (> (vector-length tools) 0))
      (list->vector
       (map (lambda (tool)
              (let ((fn (alist-ref 'function tool)))
                `((type . "function")
                  (name . ,(alist-ref 'name fn))
                  (description . ,(alist-ref 'description fn))
                  (parameters . ,(alist-ref 'parameters fn))
                  (strict . #f))))
            (vector->list tools)))
      #f))

;; Build Responses API payload.
;; - store:#f + include reasoning.encrypted_content so reasoning items can be
;;   round-tripped across turns with client-side history (no previous_response_id).
(define (openai-responses-build-payload messages tools model temperature max-tokens)
  (let* ((input-items (openai-responses-build-input-items messages))
         (flat-tools (openai-responses-flatten-tools tools))
         (base `((model . ,(or model *openai-default-model*))
                 (temperature . ,(or temperature *openai-default-temperature*))
                 (max_output_tokens . ,(or max-tokens *openai-default-max-tokens*))
                 (store . #f)
                 (include . #("reasoning.encrypted_content"))
                 (input . ,(list->vector input-items)))))
    (if flat-tools
        (append base `((tools . ,flat-tools)))
        base)))

;; Parse a Responses API response.
;; Produces a normalized alist with the same keys the core expects
;; (message/content/tool-calls/finish-reason/input-tokens/output-tokens).
;; The assistant `message` preserves the raw output vector under 'output_items
;; so subsequent sends can splice reasoning+function_call items back verbatim.
(define (openai-responses-parse-response response-data)
  (if (not response-data)
      `((success . #f)
        (error . "No response from API"))
      (let* ((usage (alist-ref 'usage response-data))
             (input-tokens (if usage (alist-ref 'input_tokens usage) 0))
             (output-tokens (if usage (alist-ref 'output_tokens usage) 0))
             (output (alist-ref 'output response-data))
             (status (alist-ref 'status response-data)))
        (if (not output)
            `((success . #f)
              (error . ,(or (alist-ref 'error response-data) "No output in response"))
              (input-tokens . ,(or input-tokens 0))
              (output-tokens . ,(or output-tokens 0)))
            (let* ((items (vector->list output))
                   (text-parts
                    (apply append
                           (map (lambda (item)
                                  (if (equal? (alist-ref 'type item) "message")
                                      (let ((c (alist-ref 'content item)))
                                        (filter-map
                                         (lambda (part)
                                           (and (equal? (alist-ref 'type part) "output_text")
                                                (alist-ref 'text part)))
                                         (if c (vector->list c) '())))
                                      '()))
                                items)))
                   (text-content (if (null? text-parts) #f (string-join text-parts "")))
                   (fn-calls (filter (lambda (item)
                                       (equal? (alist-ref 'type item) "function_call"))
                                     items))
                   (tool-calls-vec (if (null? fn-calls) #f (list->vector fn-calls)))
                   (finish-reason (if (null? fn-calls)
                                      (or status "completed")
                                      "tool_calls"))
                   (message `((role . "assistant")
                              (content . ,text-content)
                              (output_items . ,output))))
              `((success . #t)
                (message . ,message)
                (content . ,text-content)
                (tool-calls . ,tool-calls-vec)
                (finish-reason . ,finish-reason)
                (input-tokens . ,(or input-tokens 0))
                (output-tokens . ,(or output-tokens 0))))))))

;; Extract tool calls from an assistant message that came from the Responses API.
(define (openai-responses-extract-tool-calls response-message)
  (let ((output-items (alist-ref 'output_items response-message)))
    (if (and output-items (> (vector-length output-items) 0))
        (let ((fn-calls (filter (lambda (item)
                                  (equal? (alist-ref 'type item) "function_call"))
                                (vector->list output-items))))
          (map (lambda (fc)
                 `((id . ,(alist-ref 'call_id fc))
                   (name . ,(alist-ref 'name fc))
                   (arguments . ,(alist-ref 'arguments fc))))
               fn-calls))
        '())))

;; Tool-result message for Responses API. Uses sentinel role "tool-result" so
;; openai-responses-build-input-items can rewrite it into function_call_output.
(define (openai-responses-format-tool-result tool-call-id result)
  `((role . "tool-result")
    (call_id . ,tool-call-id)
    (output . ,(if (string? result) result (json->string result)))))

;;; ================================================================
;;; OpenAI Provider Instances
;;; ================================================================

;; Legacy Chat Completions provider. Exposed as 'openai-chat so users can opt
;; in for OpenAI-compatible backends (Groq, Together, local LLMs) that don't
;; speak /v1/responses yet.
(define openai-chat-provider
  (make-llm-provider
   'openai-chat
   *openai-default-model*
   openai-prepare-message
   openai-build-payload
   openai-chat-call-api
   openai-parse-response
   openai-format-tool-result
   openai-get-model-pricing
   openai-extract-tool-calls
   openai-generate-image
   openai-transcribe-audio))

;; Default OpenAI provider now uses the Responses API.
(define openai-responses-provider
  (make-llm-provider
   'openai
   *openai-default-model*
   openai-responses-prepare-message
   openai-responses-build-payload
   openai-responses-call-api
   openai-responses-parse-response
   openai-responses-format-tool-result
   openai-get-model-pricing
   openai-responses-extract-tool-calls
   openai-generate-image
   openai-transcribe-audio))

(register-provider! openai-chat-provider)
(register-provider! openai-responses-provider)

) ;; end module
