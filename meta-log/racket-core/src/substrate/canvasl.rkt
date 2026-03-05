#lang racket/base

;; CanvasL Integration
;; Meta-Log Substrate System - Racket Implementation

(require json
         racket/string
         "runtime.rkt")

(provide
 canvasl-parse-file
 canvasl-write-file
 canvasl-to-cbs
 cbs-to-canvasl
 canvasl-create-memory
 canvasl-get-memory)

;; CanvasL file structure
(struct canvasl-file (version schema dimension branch includes nodes edges metadata) #:transparent)

;; Parse CanvasL file (JSONL format with @directives)
(define (canvasl-parse-file filename)
  (let* ((port (open-input-file filename))
         (directives (make-hash))
         (objects '()))
    (let loop ((line (read-line port)))
      (cond
        ((eof-object? line)
         (close-input-port port)
         (list directives (reverse objects)))
        ((string-prefix? "@" line)
         ;; Parse directive: @key value
         (let* ((parts (string-split line #px"\\s+" 2))
                (key (if (> (length parts) 0)
                         (string-trim (substring (list-ref parts 0) 1))
                         ""))
                (value (if (> (length parts) 1)
                           (list-ref parts 1)
                           "")))
           (when (not (string=? key ""))
             (hash-set! directives key value))
           (loop (read-line port))))
        ((and (> (string-length line) 0)
              (not (string-prefix? ";" line))
              (not (string-prefix? "#" line)))
         ;; Parse JSON object
         (with-handlers ([exn:fail? (lambda (e) (void))])
           (let ((obj (string->jsexpr line)))
             (set! objects (cons obj objects))))
         (loop (read-line port)))
        (else
         (loop (read-line port)))))))

;; Write CanvasL file
(define (canvasl-write-file filename directives objects)
  (let ((port (open-output-file filename #:exists 'replace)))
    ;; Write directives
    (for ([(key value) (in-hash directives)])
      (fprintf port "@~a ~a\n" key value))
    ;; Write objects
    (for ([obj objects])
      (fprintf port "~a\n" (jsexpr->string obj)))
    (close-output-port port)))

;; Convert CanvasL data to CBS
(define (canvasl-to-cbs canvasl-data)
  (let* ((json-str (jsexpr->string canvasl-data))
         (bytes (string->bytes/utf-8 json-str))
         (meta `((encoding . "canvasl")
                 (content-type . "canvasl")
                 (source . "canvasl"))))
    (substrate-create-memory bytes meta)))

;; Convert CBS back to CanvasL
(define (cbs-to-canvasl mem-obj)
  (let ((encoding (hash-ref (memory-object-meta mem-obj) 'encoding #f)))
    (if (equal? encoding "canvasl")
        (let ((bytes (memory-object-data mem-obj)))
          (string->jsexpr (bytes->string/utf-8 bytes)))
        (error "CBS is not CanvasL encoded" mem-obj))))

;; Create memory from CanvasL data
(define (canvasl-create-memory canvasl-data)
  (canvasl-to-cbs canvasl-data))

;; Get CanvasL data from memory
(define (canvasl-get-memory uri)
  (let ((mem-obj (substrate-get-memory uri)))
    (if mem-obj
        (cbs-to-canvasl mem-obj)
        #f)))

