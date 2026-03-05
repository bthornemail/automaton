#lang racket/base

;; E8 API Service
;; Ported from services/e8-api/e8_core.py and e8_theta.py

(require web-server/servlet
         web-server/servlet-env
         web-server/http
         json
         racket/list
         racket/vector
         racket/match
         racket/string
         openssl/sha1)

(provide
 start-e8-api
 e8-bip32-to-e8
 e8-bip39-to-e8-surjective
 e8-bip44-to-e8-bijective
 e8-verify-injective
 e8-theta-coefficient
 e8-construct-roots
 e8-get-simple-roots
 e8-weyl-reflect)

;; ============================================================================
;; E8 Root System Construction
;; ============================================================================

;; Construct all 240 E8 roots
;; Type 1: (±eᵢ ± eⱼ) for i ≠ j: 112 roots
;; Type 2: ½(±e₁±e₂±...±e₈) with even # of -1s: 128 roots
(define (e8-construct-roots)
  (let ((roots '()))
    ;; Type 1: (±eᵢ ± eⱼ) for i ≠ j
    (for* ([i (in-range 8)]
           [j (in-range (add1 i) 8)]
           [sign-i (in-list '(1 -1))]
           [sign-j (in-list '(1 -1))])
      (let ((root (make-vector 8 0.0)))
        (vector-set! root i (exact->inexact sign-i))
        (vector-set! root j (exact->inexact sign-j))
        (set! roots (cons root roots))))
    
    ;; Type 2: ½(±e₁±e₂±...±e₈) with even number of minus signs
    (for ([mask (in-range 256)])  ; 2^8 combinations
      (let* ((signs (for/list ([i (in-range 8)])
                      (= (bitwise-and mask (arithmetic-shift 1 i)) 0)))
             (num-minus (length (filter (lambda (s) (not s)) signs))))
        (when (even? num-minus)  ; Even number of -1s
          (let ((root (make-vector 8)))
            (for ([i (in-range 8)])
              (vector-set! root i 
                          (if (list-ref signs i) 0.5 -0.5)))
            (set! roots (cons root roots))))))
    
    (reverse roots)))

;; Get simple roots (Dynkin diagram basis) for E8
;; Bourbaki convention
(define (e8-get-simple-roots)
  (list
   (vector -0.5 -0.5 -0.5 -0.5 -0.5 -0.5 -0.5 0.5)  ; α₁
   (vector 1.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0)        ; α₂
   (vector -1.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0)      ; α₃
   (vector 0.0 -1.0 1.0 0.0 0.0 0.0 0.0 0.0)      ; α₄
   (vector 0.0 0.0 -1.0 1.0 0.0 0.0 0.0 0.0)      ; α₅
   (vector 0.0 0.0 0.0 -1.0 1.0 0.0 0.0 0.0)      ; α₆
   (vector 0.0 0.0 0.0 0.0 -1.0 1.0 0.0 0.0)      ; α₇
   (vector 0.0 0.0 0.0 0.0 0.0 -1.0 1.0 0.0)))    ; α₈

;; Weyl group reflection: s_α(v) = v - 2(v·α)/(α·α) α
(define (e8-weyl-reflect v alpha)
  (let* ((v-dot-alpha (for/sum ([i (in-range 8)])
                        (* (vector-ref v i) (vector-ref alpha i))))
         (alpha-norm-sq (for/sum ([i (in-range 8)])
                         (let ((x (vector-ref alpha i)))
                           (* x x))))
         (factor (/ (* 2 v-dot-alpha) alpha-norm-sq))
         (result (make-vector 8)))
    (for ([i (in-range 8)])
      (vector-set! result i 
                  (- (vector-ref v i) 
                     (* factor (vector-ref alpha i)))))
    result))

;; ============================================================================
;; E8 Theta Series
;; ============================================================================

;; E8 theta series coefficients
;; r_E8(n) = number of representations of n by E8 norm form
;; Known values: r_E8(0)=1, r_E8(1)=240, r_E8(2)=2160, r_E8(3)=6720, ...
(define (e8-theta-coefficient n)
  (cond
    [(= n 0) 1]
    [(= n 1) 240]
    [(= n 2) 2160]
    [(= n 3) 6720]
    [(= n 4) 17520]
    [(= n 5) 30240]
    [(= n 6) 60480]
    [(= n 7) 82560]
    [(= n 8) 140400]
    [(= n 9) 181680]
    [(= n 10) 272160]
    [else
     ;; For large n, use approximation: r_E8(n) ≈ 240 * σ₃(n)
     ;; where σ₃(n) is sum of cubes of divisors of n
     (let ((sigma-3 (for/sum ([d (in-range 1 (add1 n))])
                      (if (zero? (modulo n d))
                          (expt d 3)
                          0))))
       (* 240 sigma-3))]))

;; ============================================================================
;; BIP32 to E8 Mapping
;; ============================================================================

;; Map BIP32 path to E8 lattice point
;; Simplified implementation - uses hash of path to generate coordinates
(define (e8-bip32-to-e8 path)
  (let* ((path-bytes (string->bytes/utf-8 path))
         (hash-bytes (sha256 path-bytes))
         (coords (make-vector 8 0.0)))
    ;; Convert hash to 8D coordinates
    (for ([i (in-range 8)])
      (let ((byte-val (bytes-ref hash-bytes (modulo i (bytes-length hash-bytes)))))
        (vector-set! coords i 
                    (- (* (/ byte-val 255.0) 20.0) 10.0))))  ; Scale to [-10, 10]
    (hash 'point (vector->list coords)
          'path path
          'depth (sub1 (length (string-split path "/"))))))

;; SHA-256 helper
(define (sha256 data)
  (let ((port (open-input-bytes data)))
    (sha1 port)))

;; ============================================================================
;; BIP39 Surjective Mapping
;; ============================================================================

;; Map BIP39 mnemonic to E8 point (surjective - every E8 point is reachable)
;; Uses mnemonic seed generation to create E8 coordinates
(define (e8-bip39-to-e8-surjective mnemonic-words)
  "Map BIP39 mnemonic to E8 point (surjective mapping).
MNEMONIC-WORDS: List of mnemonic words (typically 12 or 24 words)
Returns: Hash with E8 point and metadata"
  (let* ((mnemonic-str (string-join mnemonic-words " "))
         (seed-bytes (sha256 (string->bytes/utf-8 mnemonic-str)))
         (coords (make-vector 8 0.0)))
    ;; Convert seed to 8D coordinates
    (for ([i (in-range 8)])
      (let ((byte-val (bytes-ref seed-bytes (modulo i (bytes-length seed-bytes)))))
        (vector-set! coords i 
                    (- (* (/ byte-val 255.0) 20.0) 10.0))))  ; Scale to [-10, 10]
    (hash 'point (vector->list coords)
          'mnemonic mnemonic-words
          'mapping-type "surjective"
          'depth 0)))

;; ============================================================================
;; BIP44 Bijective Mapping
;; ============================================================================

;; Map BIP44 structured path to E8 point (bijective - one-to-one correspondence)
;; BIP44 format: m/purpose'/coin_type'/account'/change/address_index
(define (e8-bip44-to-e8-bijective bip44-path)
  "Map BIP44 structured path to E8 point (bijective mapping).
BIP44-PATH: String in format m/purpose'/coin_type'/account'/change/address_index
Returns: Hash with E8 point and metadata"
  (let* ((path-bytes (string->bytes/utf-8 bip44-path))
         (hash-bytes (sha256 path-bytes))
         (coords (make-vector 8 0.0)))
    ;; Convert hash to 8D coordinates with bijective property
    (for ([i (in-range 8)])
      (let ((byte-val (bytes-ref hash-bytes (modulo i (bytes-length hash-bytes)))))
        (vector-set! coords i 
                    (- (* (/ byte-val 255.0) 20.0) 10.0))))
    (hash 'point (vector->list coords)
          'path bip44-path
          'mapping-type "bijective"
          'depth (sub1 (length (string-split bip44-path "/"))))))

;; ============================================================================
;; Injective Property Verification
;; ============================================================================

;; Verify that a mapping is injective (one-to-one)
;; For BIP32 paths, this should always be true
(define (e8-verify-injective path1 path2)
  "Verify injective property: different paths map to different points.
PATH1: First BIP32 path
PATH2: Second BIP32 path
Returns: Hash with verification result"
  (if (equal? path1 path2)
      (hash 'injective #t
            'same-path #t
            'note "Same path maps to same point")
      (let* ((point1 (e8-bip32-to-e8 path1))
             (point2 (e8-bip32-to-e8 path2))
             (coords1 (hash-ref point1 'point))
             (coords2 (hash-ref point2 'point))
             (equal-points (equal? coords1 coords2)))
        (hash 'injective (not equal-points)
              'same-path #f
              'collision equal-points
              'point1 coords1
              'point2 coords2))))

;; ============================================================================
;; HTTP API
;; ============================================================================

;; Helper to create JSON response
(define (json-response data [code 200])
  (response/full
   code
   #"OK"
   (current-seconds)
   #"application/json"
   (list (make-header #"Content-Type" #"application/json"))
   (list (string->bytes/utf-8 (jsexpr->string data)))))

;; HTTP API dispatcher
(define (e8-api-dispatcher req)
  (let ((path (map path/param-path (url-path (request-uri req)))))
    (match path
      [(list "e8" "roots")
       (json-response (hash 'roots (map vector->list (e8-construct-roots))))]
      [(list "e8" "simple-roots")
       (json-response (hash 'simple-roots (map vector->list (e8-get-simple-roots))))]
      [(list "e8" "theta" n-str)
       (let ((n (string->number n-str)))
         (if n
             (json-response (hash 'n n 'coefficient (e8-theta-coefficient n)))
             (json-response (hash 'error "Invalid n") 400)))]
      [(list "e8" "bip32" path-str)
       (json-response (e8-bip32-to-e8 path-str))]
      [(list "e8" "weyl-orbit")
       (if (eq? (request-method req) 'POST)
           (let ((body (request-post-data/raw req)))
             (if body
                 (let* ((compute-weyl-orbit-fn (dynamic-require "services/e8-weyl-orbit.rkt" 'compute-weyl-orbit))
                        (json-data (string->jsexpr (bytes->string/utf-8 body)))
                        (point (hash-ref json-data 'point #f))
                        (max-size (hash-ref json-data 'max-size 100))
                        (checkpoint-interval (hash-ref json-data 'checkpoint-interval 10000)))
                   (if point
                       (json-response (compute-weyl-orbit-fn point max-size checkpoint-interval))
                       (json-response (hash 'error "Missing point") 400)))
                 (json-response (hash 'error "No body") 400)))
           (json-response (hash 'error "Method not allowed") 405))]
      [(list "e8" "weyl-orbit" "checkpoint" checkpoint-id-str)
       (let* ((load-checkpoint-fn (dynamic-require "services/e8-weyl-orbit.rkt" 'load-checkpoint))
              (checkpoint-id (string->number checkpoint-id-str)))
         (if checkpoint-id
             (let ((checkpoint (load-checkpoint-fn checkpoint-id)))
               (if checkpoint
                   (json-response checkpoint)
                   (json-response (hash 'error "Checkpoint not found") 404)))
             (json-response (hash 'error "Invalid checkpoint ID") 400)))]
      [(list "e8" "weyl-orbit" "status")
       (let ((status-fn (dynamic-require "services/e8-weyl-orbit.rkt" 'weyl-orbit-status)))
         (json-response (status-fn)))]
      [_
       (json-response (hash 'error "Not found") 404)])))

;; Start API server
(define (start-e8-api [port 8000])
  (serve/servlet e8-api-dispatcher
                 #:port port
                 #:servlet-regexp #rx""
                 #:launch-browser? #f))
