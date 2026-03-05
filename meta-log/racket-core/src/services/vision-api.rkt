#lang racket/base

;; Vision API Service
;; Ported from services/vision-api/main.py

(require web-server/servlet
         web-server/servlet-env
         web-server/http
         net/url
         json
         net/base64
         racket/string
         racket/match
         "../substrate/runtime.rkt")

;; Try to require images/bitmap, but make it optional
(define read-bitmap-available? #f)
(with-handlers ([exn:fail? (lambda (e) #f)])
  (dynamic-require 'images/bitmap 'read-bitmap)
  (set! read-bitmap-available? #t))

(define (read-bitmap port)
  (if read-bitmap-available?
      ((dynamic-require 'images/bitmap 'read-bitmap) port)
      #f))

(provide
 start-vision-api
 load-image-from-uri)

;; Maximum image size (10MB)
(define MAX_IMAGE_SIZE (* 10 1024 1024))

;; Supported image formats
(define SUPPORTED_FORMATS '("image/png" "image/jpeg" "image/jpg" "image/gif" "image/bmp"))

;; Load image from substrate URI with validation and error handling
(define (load-image-from-uri image-uri)
  "Load image from substrate URI with validation.
IMAGE-URI: Substrate URI (mlss://...)
Returns: Image bitmap or #f on error"
  (with-handlers ([exn:fail? (lambda (e) 
                              (printf "Error loading image: ~a\n" (exn-message e))
                              #f)])
    ;; Validate URI format
    (unless (string-prefix? image-uri "mlss://")
      (error "Invalid URI format: must start with mlss://" image-uri))
    
    ;; Parse URI
    (let* ((parts (string-split image-uri "/"))
           (hash-value (if (>= (length parts) 4)
                          (list-ref parts 3)
                          #f)))
      (unless hash-value
        (error "Invalid URI: missing hash value" image-uri))
      
      ;; Validate hash format (should be hex string)
      (unless (regexp-match? #rx"^[0-9a-fA-F]+$" hash-value)
        (error "Invalid hash format" hash-value))
      
      ;; Fetch from substrate API
      (let* ((substrate-api-url (or (getenv "SUBSTRATE_API_URL") "http://localhost:8001"))
             (url (string->url (format "~a/api/v1/substrate/content/~a" substrate-api-url hash-value)))
             (response (with-handlers ([exn:fail:network? (lambda (e)
                                                           (error "Network error connecting to substrate API" (exn-message e)))])
                        (get-pure-port url #:redirections 5))))
        (with-handlers ([exn:fail? (lambda (e)
                                    (close-input-port response)
                                    (error "Error reading response" (exn-message e)))])
          (let ((data (read-json response)))
            (close-input-port response)
            
            ;; Validate response structure
            (unless (hash? data)
              (error "Invalid response format: expected JSON object"))
            
            (let ((cbs-bytes-b64 (hash-ref data 'bytes #f)))
              (unless cbs-bytes-b64
                (error "Missing image data in response"))
              
              ;; Decode base64
              (let ((image-bytes (with-handlers ([exn:fail? (lambda (e)
                                                              (error "Invalid base64 encoding" (exn-message e)))])
                                  (base64-decode (string->bytes/utf-8 cbs-bytes-b64)))))
                
                ;; Validate size
                (when (> (bytes-length image-bytes) MAX_IMAGE_SIZE)
                  (error (format "Image too large: ~a bytes (max: ~a)" 
                                (bytes-length image-bytes) MAX_IMAGE_SIZE)))
                
                ;; Validate format (check magic bytes)
                (let ((format (detect-image-format image-bytes)))
                  (unless format
                    (error "Unsupported image format"))
                  
                  ;; Load bitmap
                  (if read-bitmap-available?
                      (let ((bitmap (read-bitmap (open-input-bytes image-bytes))))
                        (if bitmap
                            bitmap
                            (error "Failed to decode image")))
                      (error "Image support not available: install images/bitmap package")))))))))))

;; Detect image format from magic bytes
(define (detect-image-format image-bytes)
  "Detect image format from magic bytes.
IMAGE-BYTES: Image data as bytes
Returns: Format string or #f if unknown"
  (let ((len (bytes-length image-bytes)))
    (if (< len 4)
        #f
        (let ((header (subbytes image-bytes 0 (min 12 len))))
          (cond
            ;; PNG: 89 50 4E 47
            [(and (>= len 8)
                  (bytes=? (subbytes header 0 4) #"\x89\x50\x4E\x47"))
             "image/png"]
            ;; JPEG: FF D8 FF
            [(and (>= len 3)
                  (bytes=? (subbytes header 0 3) #"\xFF\xD8\xFF"))
             "image/jpeg"]
            ;; GIF: 47 49 46 38
            [(and (>= len 6)
                  (or (bytes=? (subbytes header 0 6) #"GIF87a")
                      (bytes=? (subbytes header 0 6) #"GIF89a")))
             "image/gif"]
            ;; BMP: 42 4D
            [(and (>= len 2)
                  (bytes=? (subbytes header 0 2) #"BM"))
             "image/bmp"]
            [else #f])))))

;; Helper to create JSON response
(require web-server/http)
(define (json-response data [code 200])
  (response/full
   code
   #"OK"
   (current-seconds)
   #"application/json"
   (list (make-header #"Content-Type" #"application/json"))
   (list (string->bytes/utf-8 (jsexpr->string data)))))

;; HTTP API handlers
(define (vision-api-dispatcher req)
  (let ((path (map path/param-path (url-path (request-uri req))))
        (method (request-method req)))
    (with-handlers ([exn:fail? (lambda (e)
                                 (json-response (hash 'success #f 
                                                     'error (exn-message e)) 500))])
      (match (cons method path)
        [(list 'GET "vision" "load")
         ;; Get URI from query string
         (let ((uri (url-query (request-uri req))))
           (let ((uri-str (cond
                           [(assq 'uri uri) => cdr]
                           [else #f])))
             (if uri-str
                 (let ((result (load-image-from-uri uri-str)))
                   (if result
                       (json-response (hash 'success #t 
                                           'image-loaded #t))
                       (json-response (hash 'success #f 
                                           'error "Failed to load image") 404)))
                 (json-response (hash 'error "Missing uri parameter") 400)))))
        [(list 'GET "vision" "load" uri-str)
         ;; URI in path
         (let ((result (load-image-from-uri uri-str)))
           (if result
               (json-response (hash 'success #t 
                                   'image-loaded #t))
               (json-response (hash 'success #f 
                                   'error "Failed to load image") 404)))]
        [(list 'GET "vision" "info")
         (json-response (hash 'service "vision-api"
                            'version "1.0.0"
                            'capabilities (list "load-image-from-uri")
                            'max_image_size MAX_IMAGE_SIZE
                            'supported_formats SUPPORTED_FORMATS
                            'read_bitmap_available read-bitmap-available?))]
        [(list 'GET "vision" "health")
         (json-response (hash 'status "healthy"
                            'service "vision-api"
                            'timestamp (current-seconds)))]
        [_
         (json-response (hash 'error "Not found" 
                            'path path
                            'method (symbol->string method)) 404)]))))

;; Start API server
(define (start-vision-api [port 8002])
  (serve/servlet vision-api-dispatcher
                 #:port port
                 #:servlet-regexp #rx""
                 #:launch-browser? #f))

