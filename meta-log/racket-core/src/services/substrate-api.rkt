#lang racket/base

;; Substrate API Service
;; Ported from services/substrate-api/app.py + storage.py

(require db
         json
         web-server/servlet
         web-server/servlet-env
         net/base64
         "substrate/runtime.rkt"
         "substrate/binary.rkt")

(provide
 start-substrate-api
 init-db
 store-cbs
 get-cbs
 get-cbs-bytes)

;; Database path
(define db-path (make-parameter (or (getenv "MLSS_DB_PATH") "/tmp/mlss_substrate.db")))

;; Initialize database
(define (init-db)
  (let ((conn (sqlite3-connect #:database (db-path) #:mode 'create)))
    (query-exec conn
                "CREATE TABLE IF NOT EXISTS content_store (
                    hash TEXT PRIMARY KEY,
                    cbs_data BLOB NOT NULL,
                    meta_data TEXT NOT NULL,
                    created_at TEXT NOT NULL,
                    updated_at TEXT NOT NULL
                )")
    (query-exec conn
                "CREATE INDEX IF NOT EXISTS idx_content_store_hash 
                 ON content_store(hash)")
    (disconnect conn)))

;; Store CBS object
(define (store-cbs hash cbs-data meta)
  (let ((conn (sqlite3-connect #:database (db-path)))
        (now (date->string (current-date) #t))
        (meta-json (jsexpr->string meta)))
    (with-handlers ([exn:fail? (lambda (e) #f)])
      (query-exec conn
                  "INSERT OR REPLACE INTO content_store 
                   (hash, cbs_data, meta_data, created_at, updated_at)
                   VALUES (?, ?, ?, 
                       COALESCE((SELECT created_at FROM content_store WHERE hash = ?), ?),
                       ?)"
                  hash cbs-data meta-json hash now now)
      (disconnect conn)
      #t)))

;; Get CBS object
(define (get-cbs hash)
  (let ((conn (sqlite3-connect #:database (db-path))))
    (with-handlers ([exn:fail? (lambda (e) #f)])
      (let ((result (query-maybe-row conn
                                     "SELECT cbs_data, meta_data FROM content_store
                                      WHERE hash = ?"
                                     hash)))
        (disconnect conn)
        (if result
            (let ((cbs-data (vector-ref result 0))
                  (meta-json (vector-ref result 1)))
            (hash 'bytes (base64-encode cbs-data)
                  'meta (string->jsexpr meta-json)))
            #f)))))

;; Get CBS bytes
(define (get-cbs-bytes hash)
  (let ((conn (sqlite3-connect #:database (db-path))))
    (with-handlers ([exn:fail? (lambda (e) #f)])
      (let ((result (query-maybe-value conn
                                       "SELECT cbs_data FROM content_store
                                        WHERE hash = ?"
                                       hash)))
        (disconnect conn)
        result))))

;; SHA-256 hashing (placeholder for SHA3-256)
(require openssl/sha1)

;; Convert bytes to hex string
(define (bytes->hex-string bs)
  (apply string-append
         (map (lambda (b)
                (format "~02x" b))
              (bytes->list bs))))

;; SHA-256 using openssl/sha1 (placeholder - should use SHA3-256)
(define (sha3-256-hash data)
  (let ((port (open-input-bytes data)))
    (bytes->hex-string (sha1 port))))

;; HTTP API handlers

(define (api-store-cbs req)
  (let ((body (request-post-data/raw req)))
    (if body
        (let ((json-data (string->jsexpr (bytes->string/utf-8 body)))
              (hash (hash-ref json-data 'hash #f))
              (cbs-data-b64 (hash-ref json-data 'cbs_data #f))
              (meta (hash-ref json-data 'meta (hash))))
          (if (and hash cbs-data-b64)
              (let ((cbs-data (base64-decode (string->bytes/utf-8 cbs-data-b64))))
                (if (store-cbs hash cbs-data meta)
                    (response/json (hash 'success #t))
                    (response/json (hash 'success #f 'error "Failed to store") #:code 500)))
              (response/json (hash 'success #f 'error "Missing hash or cbs_data") #:code 400)))
        (response/json (hash 'success #f 'error "No body") #:code 400))))

(define (api-get-cbs req hash)
  (let ((result (get-cbs hash)))
    (if result
        (response/json result)
        (response/json (hash 'error "Not found") #:code 404))))

(define (api-hash req)
  (let ((body (request-post-data/raw req)))
    (if body
        (let ((data (bytes->string/utf-8 body)))
          (response/json (hash 'hash (sha3-256-hash (string->bytes/utf-8 data)))))
        (response/json (hash 'error "No body") #:code 400))))

;; Main dispatcher
(define (substrate-api-dispatcher req)
  (let ((path (map path/param-path (url-path (request-uri req)))))
    (match path
      [(list "store")
       (api-store-cbs req)]
      [(list "get" hash)
       (api-get-cbs req hash)]
      [(list "hash")
       (api-hash req)]
      [_
       (response/json (hash 'error "Not found") #:code 404)])))

;; Start API server
(define (start-substrate-api [port 8001])
  (init-db)
  (serve/servlet substrate-api-dispatcher
                 #:port port
                 #:servlet-regexp #rx""
                 #:launch-browser? #f))

