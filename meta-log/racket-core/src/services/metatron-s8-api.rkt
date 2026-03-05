#lang racket/base

;; Metatron S^8 API Service
;; Meta-Log Substrate System - Racket Implementation
;;
;; Metatron's Cube = E8 Lattice (240 roots)
;; S^8 is the base space of octonionic Hopf fibration S⁷ → S¹⁵ → S⁸
;; This service provides operations on S^8 (Metatron base space)

(require web-server/servlet
         web-server/servlet-env
         web-server/http
         json
         racket/list
         racket/vector
         racket/match
         racket/string
         racket/math
         "../topology/hopf.rkt"
         "e8-api.rkt")

(provide
 start-metatron-s8-api
 metatron-s8-project
 metatron-s8-boundary
 metatron-s8-e8-to-s8
 metatron-s8-extract-platonic
 metatron-s8-dispatcher)

;; ============================================================================
;; S^8 Point Projection (Metatron Base Space)
;; ============================================================================

;; Project S¹⁵ point to S^8 via octonionic Hopf fibration
(define (metatron-s8-project point-s15)
  "Project S¹⁵ point to S^8 (Metatron base space).
POINT-S15: List of 16 coordinates on S¹⁵
Returns: List of 9 coordinates on S^8"
  (let* ((point-len (length point-s15))
         ;; Extract first 8 coordinates (S⁷ component)
         (point-s7 (take point-s15 (min 8 point-len))))
    ;; Use existing Hopf fibration
    (let ((result (hopf-fibration-s7-s15-s8 point-s7)))
      (cadr result))))  ; Return S^8 point

;; ============================================================================
;; S⁷ Boundary Mapping (Merkaba Space)
;; ============================================================================

;; Map E8 lattice point to S⁷ boundary (Merkaba operational space)
(define (metatron-s8-boundary e8-point)
  "Map E8 point to S⁷ boundary via stereographic projection.
E8-POINT: Vector of 8 coordinates (E8/Metatron's Cube coordinates)
Returns: List of 8 coordinates on S⁷ boundary"
  (let* ((coords (if (vector? e8-point)
                     (vector->list e8-point)
                     e8-point))
         (norm (sqrt (apply + (map sqr coords)))))
    (if (> norm 0.0001)
        ;; Normalize to unit sphere (S⁷ boundary)
        (map (lambda (x) (/ x norm)) coords)
        ;; Default point if at origin
        (list 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0))))

;; ============================================================================
;; E8/Metatron Integration
;; ============================================================================

;; Convert E8 point (Metatron's Cube coordinates) to S^8 representation
(define (metatron-s8-e8-to-s8 e8-point)
  "Convert E8 point to S^8 representation.
E8-POINT: Vector or list of 8 coordinates
Returns: Hash with S^8 coordinates and metadata"
  (let* ((s7-boundary (metatron-s8-boundary e8-point))
         (s8-point (metatron-s8-project (append s7-boundary (make-list 8 0.0)))))
    (hash 'e8-point (if (vector? e8-point)
                        (vector->list e8-point)
                        e8-point)
          's7-boundary s7-boundary
          's8-point s8-point
          'metatron-cube #t)))

;; ============================================================================
;; Metatron's Cube Extraction (Platonic Solids)
;; ============================================================================

;; Extract Platonic solid structures from E8/Metatron coordinates
;; Based on the 13-sphere configuration of Metatron's Cube
(define (metatron-s8-extract-platonic e8-point)
  "Extract Platonic solid structures from E8 point.
E8-POINT: Vector or list of 8 coordinates
Returns: Hash with extracted geometric structures"
  (let* ((coords (if (vector? e8-point)
                     (vector->list e8-point)
                     e8-point))
         (norm (sqrt (apply + (map sqr coords))))
         ;; Extract tetrahedron (4 vertices from first 4 coordinates)
         (tetrahedron (take coords (min 4 (length coords))))
         ;; Extract cube (8 vertices = all 8 coordinates)
         (cube coords)
         ;; Extract octahedron (6 vertices from coordinate pairs)
         (octahedron (list (list-ref coords 0) (list-ref coords 1)
                          (list-ref coords 2) (list-ref coords 3)
                          (list-ref coords 4) (list-ref coords 5))))
    (hash 'tetrahedron tetrahedron
          'cube cube
          'octahedron octahedron
          'norm norm
          'metatron-cube #t)))

;; ============================================================================
;; HTTP API Dispatcher
;; ============================================================================

;; Helper for JSON responses
(define (json-response data #:code [code 200])
  (response/full
   code #"OK"
   (current-seconds)
   (list (string->bytes/utf-8 "Content-Type") (string->bytes/utf-8 "application/json"))
   (open-input-bytes (string->bytes/utf-8 (jsexpr->string data)))))

;; HTTP API dispatcher
(define (metatron-s8-dispatcher req)
  (let ((path (map path/param-path (url-path (request-uri req)))))
    (match path
      [(list "project")
       (let ((body (request-post-data/raw req)))
         (if body
             (let ((json-data (string->jsexpr (bytes->string/utf-8 body))))
               (let ((point-s15 (hash-ref json-data 'point-s15 #f)))
                 (if point-s15
                     (json-response (hash 's8-point (metatron-s8-project point-s15)
                                          'status "success"))
                     (json-response (hash 'error "Missing point-s15") #:code 400))))
             (json-response (hash 'error "No body") #:code 400)))]
      
      [(list "boundary")
       (let ((body (request-post-data/raw req)))
         (if body
             (let ((json-data (string->jsexpr (bytes->string/utf-8 body))))
               (let ((e8-point (hash-ref json-data 'e8-point #f)))
                 (if e8-point
                     (json-response (hash 's7-boundary (metatron-s8-boundary e8-point)
                                          'status "success"))
                     (json-response (hash 'error "Missing e8-point") #:code 400))))
             (json-response (hash 'error "No body") #:code 400)))]
      
      [(list "e8-to-s8")
       (let ((body (request-post-data/raw req)))
         (if body
             (let ((json-data (string->jsexpr (bytes->string/utf-8 body))))
               (let ((e8-point (hash-ref json-data 'e8-point #f)))
                 (if e8-point
                     (json-response (metatron-s8-e8-to-s8 e8-point))
                     (json-response (hash 'error "Missing e8-point") #:code 400))))
             (json-response (hash 'error "No body") #:code 400)))]
      
      [(list "extract-platonic")
       (let ((body (request-post-data/raw req)))
         (if body
             (let ((json-data (string->jsexpr (bytes->string/utf-8 body))))
               (let ((e8-point (hash-ref json-data 'e8-point #f)))
                 (if e8-point
                     (json-response (metatron-s8-extract-platonic e8-point))
                     (json-response (hash 'error "Missing e8-point") #:code 400))))
             (json-response (hash 'error "No body") #:code 400)))]
      
      [(list "info")
       (json-response (hash 'service "Metatron S^8 API"
                           'description "S^8 operations for Metatron's Cube (E8 Lattice)"
                           'version "1.0.0"
                           'endpoints (list "/project" "/boundary" "/e8-to-s8" "/extract-platonic" "/info")))]
      
      [_
       (json-response (hash 'error "Not found") #:code 404)])))

;; Start API server
(define (start-metatron-s8-api [port 8005])
  "Start Metatron S^8 API server on PORT (default 8005)"
  (serve/servlet metatron-s8-dispatcher
                 #:port port
                 #:servlet-regexp #rx""
                 #:launch-browser? #f))

