#lang racket/base

;; Weyl Point DHT (Distributed Hash Table)
;; Meta-Log Substrate System - Racket Implementation
;;
;; Kademlia-style DHT for decentralized mapping of Weyl points (E8 lattice points)
;; Maps BIP32 paths and waveform hashes to E8 points with Weyl orbit metadata

(require racket/list
         racket/vector
         racket/hash
         racket/match
         racket/string
         openssl/sha1
         "../services/e8-api.rkt"
         "../substrate/runtime.rkt")

(provide
 make-weyl-dht
 dht-store
 dht-lookup
 dht-query
 dht-compute-on-demand
 weyl-dht-entry?
 weyl-dht-entry
 weyl-dht-entry-bip32-path
 weyl-dht-entry-e8-point-coords
 weyl-dht-entry-weyl-orbit-size
 weyl-dht-entry-weyl-orbit-hash
 weyl-dht-entry-timestamp
 weyl-dht-node?)

;; ============================================================================
;; Data Structures
;; ============================================================================

;; DHT Entry: Stores BIP32 path → E8 point mapping with metadata
(struct weyl-dht-entry
  (bip32-path
   e8-point-coords
   weyl-orbit-size
   weyl-orbit-hash
   timestamp)
  #:transparent)

;; DHT Node: Represents a node in the Kademlia DHT
(struct weyl-dht-node
  (node-id
   buckets
   local-store)
  #:transparent)

;; ============================================================================
;; Helper Functions
;; ============================================================================

;; Generate 256-bit node ID from random bytes
(define (generate-node-id)
  (let ((bytes (make-bytes 32)))
    (for ([i (in-range 32)])
      (bytes-set! bytes i (random 256)))
    bytes))

;; SHA-256 hash (using SHA1 as fallback - should use proper SHA256 in production)
(define (sha256-hash data)
  "Hash data to 256-bit key.
DATA: String or bytes
Returns: Bytes of length 32"
  (let* ((hash-str (if (string? data)
                      (let ((port (open-input-bytes (string->bytes/utf-8 data))))
                        (sha1 port))
                      (let ((port (open-input-bytes data)))
                        (sha1 port))))
         (hash-bytes (hex-string->bytes hash-str)))
    ;; Pad or truncate to 32 bytes
    (if (>= (bytes-length hash-bytes) 32)
        (subbytes hash-bytes 0 32)
        (let ((padded (make-bytes 32 0)))
          (bytes-copy! padded 0 hash-bytes)
          padded))))

;; Convert hex string to bytes
(define (hex-string->bytes hex-str)
  "Convert hex string to bytes.
HEX-STR: String of hex digits
Returns: Bytes"
  (let* ((len (string-length hex-str))
         (byte-count (quotient len 2))
         (result (make-bytes byte-count)))
    (for ([i (in-range byte-count)])
      (let ((hex-pair (substring hex-str (* i 2) (+ (* i 2) 2))))
        (bytes-set! result i (string->number hex-pair 16))))
    result))

;; Compute XOR distance between two 256-bit keys
(define (xor-distance key1 key2)
  (let ((result (make-bytes 32)))
    (for ([i (in-range 32)])
      (bytes-set! result i (bitwise-xor (bytes-ref key1 i) (bytes-ref key2 i))))
    result))

;; Compute bucket index from XOR distance
(define (bucket-index distance)
  "Compute bucket index (0-255) from XOR distance.
DISTANCE: Bytes of length 32
Returns: Integer bucket index"
  (let loop ((byte-idx 0))
    (cond
      [(>= byte-idx 32) 255]  ; Max bucket
      [(not (zero? (bytes-ref distance byte-idx)))
       (let ((byte-val (bytes-ref distance byte-idx)))
         ;; Find first set bit
         (let ((bit-pos (for/first ([j (in-range 7 -1 -1)]
                                    #:when (not (zero? (bitwise-and byte-val (arithmetic-shift 1 j)))))
                          (- 7 j))))
           (if bit-pos
               (+ (* byte-idx 8) bit-pos)
               (loop (add1 byte-idx)))))]
      [else (loop (add1 byte-idx))])))

;; Hash Weyl orbit for storage efficiency
(define (hash-orbit orbit)
  (if (null? orbit)
      (make-bytes 32 0)
      (let* ((sorted-points (sort orbit (lambda (a b) (< (car a) (car b)))))
             (orbit-str (string-join (map (lambda (p) (string-join (map number->string p) ",")) sorted-points) "|"))
             (orbit-bytes (string->bytes/utf-8 orbit-str)))
        (sha256-hash orbit-bytes))))

;; ============================================================================
;; DHT Operations
;; ============================================================================

;; Create new DHT instance
(define (make-weyl-dht [node-id #f])
  "Create a new Weyl Point DHT instance.
NODE-ID: Optional 256-bit node identifier (bytes of length 32)
Returns: weyl-dht-node struct"
  (let ((id (or node-id (generate-node-id)))
        (buckets (make-vector 256 (make-hash)))  ; 256 buckets
        (local-store (make-hash)))  ; Local cache
    (weyl-dht-node id buckets local-store)))

;; Store BIP32 path → E8 point mapping in DHT
(define (dht-store dht bip32-path e8-point [weyl-orbit #f])
  "Store BIP32 path → E8 point mapping in DHT.
DHT: weyl-dht-node instance
BIP32-PATH: String BIP32 path
E8-POINT: Vector or list of 8 coordinates
WEYL-ORBIT: Optional list of E8 points in Weyl orbit
Returns: Hash with stored entry"
  (let* ((dht-key (sha256-hash bip32-path))
         (e8-coords (if (vector? e8-point)
                        (vector->list e8-point)
                        e8-point))
         (orbit-size (if weyl-orbit (length weyl-orbit) #f))
         (orbit-hash (if weyl-orbit (hash-orbit weyl-orbit) #f))
         (timestamp (current-seconds))
         (entry (weyl-dht-entry bip32-path e8-coords orbit-size orbit-hash timestamp))
         (bucket-idx (bucket-index (xor-distance dht-key (weyl-dht-node-node-id dht)))))
    ;; Store in local cache
    (hash-set! (weyl-dht-node-local-store dht) dht-key entry)
    ;; Store in appropriate bucket
    (let ((bucket (vector-ref (weyl-dht-node-buckets dht) bucket-idx)))
      (hash-set! bucket dht-key entry))
    (hash 'status "stored"
          'key (bytes->hex-string dht-key)
          'bucket bucket-idx
          'entry entry)))

;; Lookup E8 point for BIP32 path
(define (dht-lookup dht bip32-path)
  "Lookup E8 point for BIP32 path.
DHT: weyl-dht-node instance
BIP32-PATH: String BIP32 path
Returns: Hash with E8 point and metadata, or #f if not found"
  (let ((dht-key (sha256-hash bip32-path)))
    ;; Check local cache first
    (let ((cached (hash-ref (weyl-dht-node-local-store dht) dht-key #f)))
      (if cached
          (hash 'found #t
                'bip32-path (weyl-dht-entry-bip32-path cached)
                'e8-point (weyl-dht-entry-e8-point-coords cached)
                'weyl-orbit-size (weyl-dht-entry-weyl-orbit-size cached)
                'timestamp (weyl-dht-entry-timestamp cached))
          ;; Not found - return #f (in full implementation, would query DHT network)
          #f))))

;; Query DHT by key (256-bit hash)
(define (dht-query dht dht-key)
  "Query DHT by 256-bit key.
DHT: weyl-dht-node instance
DHT-KEY: Bytes of length 32 (256-bit key)
Returns: Hash with entry or #f if not found"
  (let ((entry (hash-ref (weyl-dht-node-local-store dht) dht-key #f)))
    (if entry
        (hash 'found #t
              'bip32-path (weyl-dht-entry-bip32-path entry)
              'e8-point (weyl-dht-entry-e8-point-coords entry)
              'weyl-orbit-size (weyl-dht-entry-weyl-orbit-size entry)
              'timestamp (weyl-dht-entry-timestamp entry))
        #f)))

;; Compute E8 point on-demand and cache in DHT
(define (dht-compute-on-demand dht bip32-path)
  "Compute E8 point on-demand from BIP32 path and store in DHT.
DHT: weyl-dht-node instance
BIP32-PATH: String BIP32 path
Returns: Hash with computed E8 point and metadata"
  ;; Check if already cached
  (let ((cached (dht-lookup dht bip32-path)))
    (if cached
        cached
        ;; Compute using E8 API
        (let* ((e8-result (e8-bip32-to-e8 bip32-path))
               (e8-point (hash-ref e8-result 'point))
               (e8-vector (list->vector e8-point)))
          ;; Store in DHT
          (dht-store dht bip32-path e8-vector)
          ;; Return result
          (hash 'found #t
                'bip32-path bip32-path
                'e8-point e8-point
                'computed #t
                'timestamp (current-seconds))))))


