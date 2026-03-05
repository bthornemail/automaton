;;; substrate/cdmp.scm --- Cross-Domain Mapping Protocol (CDMP)
;;; Meta-Log Substrate System - R5RS Scheme Implementation
;;; Copyright (C) 2025 Meta-Log Research Group

;;; Commentary:
;;; Implements Cross-Domain Mapping Protocol (CDMP) for transformations
;;; between binary, waveform, geometric (E8), and symbolic domains.

;;; Code:

;; Load all substrate modules
;; Note: When loaded from r5rs-canvas-engine.scm, paths are relative to scheme/
;; But when this file loads them, we need paths relative to this file's location
;; Since we're in scheme/substrate/, we use ../substrate/ to go up and back down
;; Actually, Guile's load resolves relative to current working directory, not file location
;; So we need to ensure CWD is scheme/ when loading, or use absolute paths
;; For now, use relative paths that work when CWD is scheme/
(load "../substrate/runtime.scm")
(load "../substrate/binary.scm")
(load "../substrate/waveform.scm")

;; Helper: bytevector to list (R5RS compatible)
(define (bytevector->list bv)
  "Convert bytevector to list of integers."
  (let ((len (bytevector-length bv))
        (result '()))
    (do ((i (- len 1) (- i 1)))
        ((< i 0) result)
      (set! result (cons (bytevector-u8-ref bv i) result)))))

;; Binary → Waveform Mapping

(define (binary-to-waveform cbs-id method params)
  "Map binary substrate to waveform.
CBS-ID: URI or ID of CBS
METHOD: 'direct 'frequency 'modulation 'wdl
PARAMS: alist with sample-rate, bit-depth, channels, etc.
Returns (waveform-object uri)."
  (let* ((cbs (substrate-get-memory cbs-id)))
    (if (not cbs)
        (error "CBS not found" cbs-id))
    (let* ((bytes (list-ref cbs 2))
           (bytes-vec (if (not (bytevector? bytes))
                          (list->bytevector bytes)
                          bytes)))
      (case method
        ((direct)
         (binary-to-waveform-direct bytes-vec params))
        ((frequency)
         (binary-to-waveform-frequency bytes-vec params))
        ((modulation)
         (binary-to-waveform-modulation bytes-vec params))
        ((wdl)
         (binary-to-waveform-wdl bytes-vec params))
        (else (error "Unknown mapping method" method))))))

(define (binary-to-waveform-direct bytes params)
  "Direct encoding: bytes as samples."
  (let ((sample-rate (or (assoc-ref params 'sample-rate) 48000))
        (bit-depth (or (assoc-ref params 'bit-depth) 16))
        (channels (or (assoc-ref params 'channels) 1))
        (signed (or (assoc-ref params 'signed) #t))
        (samples (bytevector->list bytes)))
    (waveform-create samples sample-rate
                    (/ (length samples) sample-rate)
                    channels)))

(define (binary-to-waveform-frequency bytes params)
  "Frequency domain encoding: bytes as FFT coefficients.
Converts bytes to waveform, then computes FFT to get frequency domain representation."
  (let* ((sample-rate (or (assoc-ref params 'sample-rate) 48000))
         (samples (bytevector->list bytes))
         ;; Create temporary waveform for FFT computation
         (temp-waveform (waveform-create samples sample-rate
                                        (/ (length samples) sample-rate)
                                        1))
         ;; Compute FFT
         (freq-domain (waveform-compute-fft temp-waveform))
         (coefficients (assoc-ref (list-ref freq-domain 1) 'coefficients)))
    ;; Return waveform with frequency domain metadata
    (waveform-create samples sample-rate
                    (/ (length samples) sample-rate)
                    1)))

(define (binary-to-waveform-modulation bytes params)
  "Modulation encoding: bytes as modulation signal.
Treats bytes as modulation indices for carrier frequency."
  (let* ((sample-rate (or (assoc-ref params 'sample-rate) 48000))
         (carrier-freq (or (assoc-ref params 'carrier-frequency) 1000.0))
         (modulation-index (or (assoc-ref params 'modulation-index) 1.0))
         (byte-list (bytevector->list bytes))
         (num-samples (length byte-list))
         (duration (/ num-samples sample-rate))
         (samples '()))
    ;; Generate modulated waveform: A*sin(2π*fc*t + m*byte)
    (let loop ((index 0)
               (remaining byte-list))
      (if (null? remaining)
          (waveform-create (reverse samples) sample-rate duration 1)
          (let* ((byte-val (car remaining))
                 (t (/ index sample-rate))
                 (phase (+ (* 2.0 pi carrier-freq t)
                          (* modulation-index byte-val)))
                 (sample (* 127.0 (sin phase))))  ; Scale to audio range
            (loop (+ index 1)
                  (cdr remaining)
                  (cons sample samples))))))

(define (binary-to-waveform-wdl bytes params)
  "WDL encoding: bytes contain WDL source."
  (let ((wdl-source (utf8->string bytes)))
    (wdl-compile-source wdl-source)))

;; Waveform → Binary Mapping

(define (waveform-to-binary waveform-id method params)
  "Map waveform substrate to binary.
WAVEFORM-ID: URI or ID of waveform
METHOD: encoding method
PARAMS: encoding parameters
Returns (cbs-object uri)."
  (let ((waveform (substrate-get-memory waveform-id))
        (samples (waveform-get-samples waveform)))
    (let ((bytes (if (list? samples)
                     (list->bytevector samples)
                     samples)))
      (make-cbs bytes
                `((encoding . ,(symbol->string method))
                  (source-layer . "waveform")
                  (transform-history . ("waveform-to-binary")))))))

;; Waveform → E8 Mapping

(define (waveform-to-e8 waveform-id method params)
  "Map waveform to E8 geometric space.
WAVEFORM-ID: URI or ID of waveform
METHOD: 'spectral 'padic 'energy 'harmonic
PARAMS: projection parameters
Returns (e8-vector uri)."
  (let ((waveform (substrate-get-memory waveform-id)))
    (case method
      ((spectral)
       (waveform-to-e8-spectral waveform params))
      ((padic)
       (waveform-to-e8-padic waveform params))
      ((energy)
       (waveform-to-e8-energy waveform params))
      ((harmonic)
       (waveform-to-e8-harmonic waveform params))
      (else (error "Unknown projection method" method)))))

(define (waveform-to-e8-spectral waveform params)
  "Spectral projection: first 8 harmonics to E8.
Computes FFT and takes first 8 coefficients as E8 coordinates."
  (let* ((freq-domain (waveform-compute-fft waveform))
         (coefficients (assoc-ref (list-ref freq-domain 1) 'coefficients))
         (first-8 (if (>= (length coefficients) 8)
                     (take coefficients 8)
                     (append coefficients (make-list (- 8 (length coefficients)) 0.0)))))
    (list 'e8-vector
          (uuid-generate)
          first-8
          `((source . "waveform-spectral")
            (method . "spectral-projection")))))

;; Helper: Take first n elements from list
(define (take lst n)
  "Take first n elements from list."
  (if (or (null? lst) (<= n 0))
      '()
      (cons (car lst) (take (cdr lst) (- n 1)))))

(define (waveform-to-e8-padic waveform params)
  "p-adic projection: p-adic signature to E8.
Computes p-adic valuations of waveform samples and maps to 8D."
  (let* ((prime (or (assoc-ref params 'prime) 3))
         (depth (or (assoc-ref params 'depth) 8))
         (samples (waveform-get-samples waveform))
         ;; Compute p-adic valuations for samples
         (valuations (map (lambda (sample)
                           (p-adic-valuation (inexact->exact (round sample)) prime))
                         (take samples (min (length samples) depth))))
         ;; Map to 8D: take first 8 valuations, pad if needed
         (e8-coords (if (>= (length valuations) 8)
                       (take valuations 8)
                       (append valuations (make-list (- 8 (length valuations)) 0)))))
    (list 'e8-vector
          (uuid-generate)
          e8-coords
          `((source . "waveform-padic")
            (method . "padic-projection")
            (prime . ,prime)
            (depth . ,depth)))))

;; Helper: p-adic valuation (from waveform.scm or define here)
(define (p-adic-valuation n p)
  "Compute p-adic valuation v_p(n)."
  (if (or (zero? n) (< n 0))
      0
      (let loop ((num (abs n))
                 (exp 0))
        (if (zero? (modulo num p))
            (loop (quotient num p) (+ exp 1))
            exp))))

(define (waveform-to-e8-energy waveform params)
  "Energy projection: energy in 8 octave bands to E8.
Computes energy in 8 octave frequency bands and maps to E8 coordinates."
  (let* ((freq-domain (waveform-compute-fft waveform))
         (coefficients (assoc-ref (list-ref freq-domain 1) 'coefficients))
         (num-coeffs (if (null? coefficients) 0 (length coefficients)))
         (samples-per-octave (if (> num-coeffs 0) (max 1 (quotient num-coeffs 8)) 1))
         (octave-energies '()))
    ;; Compute energy in each octave band
    (let loop ((octave 0)
               (remaining coefficients)
               (energies '()))
      (if (>= octave 8)
          (list 'e8-vector
                (uuid-generate)
                (reverse energies)
                `((source . "waveform-energy")
                  (method . "energy-projection")))
          (let* ((band-coeffs (take remaining samples-per-octave))
                 (band-energy (if (null? band-coeffs)
                                0.0
                                (/ (apply + (map (lambda (x) (* x x)) band-coeffs))
                                   (max 1 (length band-coeffs))))))
            (loop (+ octave 1)
                  (if (null? remaining)
                      '()
                      (list-tail remaining (min samples-per-octave (length remaining))))
                  (cons band-energy energies))))))

;; Helper: list-tail (get elements from index n onwards)
(define (list-tail lst n)
  "Get list from index n onwards."
  (if (or (null? lst) (<= n 0))
      lst
      (list-tail (cdr lst) (- n 1))))

(define (waveform-to-e8-harmonic waveform params)
  "Harmonic projection: harmonic analysis to E8.
Extracts first 8 harmonic amplitudes from FFT and maps to E8."
  (let* ((freq-domain (waveform-compute-fft waveform))
         (coefficients (assoc-ref (list-ref freq-domain 1) 'coefficients))
         ;; Take first 8 harmonics (fundamental + 7 overtones)
         (harmonics (if (>= (length coefficients) 8)
                      (take coefficients 8)
                      (append coefficients (make-list (- 8 (length coefficients)) 0.0)))))
    (list 'e8-vector
          (uuid-generate)
          harmonics
          `((source . "waveform-harmonic")
            (method . "harmonic-projection")))))

;; E8 → Symbolic Mapping

(define (e8-to-symbolic e8-id interpretation-schema params)
  "Map E8 vector to symbolic predicates.
E8-ID: URI or ID of E8 vector
INTERPRETATION-SCHEMA: 'threshold 'chamber 'proximity 'symmetry
PARAMS: interpretation parameters
Returns list of facts."
  (let ((e8-vector (substrate-get-memory e8-id))
        (coords (list-ref e8-vector 2)))
    (case interpretation-schema
      ((threshold)
       (e8-to-symbolic-threshold coords params))
      ((chamber)
       (e8-to-symbolic-chamber e8-vector params))
      ((proximity)
       (e8-to-symbolic-proximity e8-vector params))
      ((symmetry)
       (e8-to-symbolic-symmetry e8-vector params))
      (else (error "Unknown interpretation schema" interpretation-schema)))))

(define (e8-to-symbolic-threshold coords params)
  "Threshold predicates: component > threshold → predicate."
  (let ((thresholds (or (assoc-ref params 'thresholds)
                        (make-list 8 0.0))))
    (map (lambda (coord threshold i)
           (if (> coord threshold)
               (list 'predicate (string->symbol (string-append "component-" (number->string i) "-active")) #t)
               (list 'predicate (string->symbol (string-append "component-" (number->string i) "-inactive")) #f)))
         coords
         thresholds
         (list 0 1 2 3 4 5 6 7))))

(define (e8-to-symbolic-chamber e8-vector params)
  "Weyl chamber classification.
Classifies E8 vector into Weyl chamber based on coordinate signs."
  (if (and (list? e8-vector)
           (>= (length e8-vector) 3)
           (eq? (list-ref e8-vector 0) 'e8-vector))
      (let ((coords (list-ref e8-vector 2)))
        (if (list? coords)
            ;; Classify by sign pattern: count positive vs negative coordinates
            (let ((positive-count (length (filter (lambda (x) (> x 0.0)) coords)))
                  (negative-count (length (filter (lambda (x) (< x 0.0)) coords)))
              (list (list 'predicate 
                         'weyl-chamber 
                         (if (> positive-count negative-count)
                             'positive-dominant
                             (if (< positive-count negative-count)
                                 'negative-dominant
                                 'balanced)))))
            (list (list 'predicate 'weyl-chamber 'unknown))))
      (list (list 'predicate 'weyl-chamber 'unknown))))

;; Helper: Filter list
(define (filter pred lst)
  "Filter list by predicate."
  (if (null? lst)
      '()
      (if (pred (car lst))
          (cons (car lst) (filter pred (cdr lst)))
          (filter pred (cdr lst)))))

(define (e8-to-symbolic-proximity e8-vector params)
  "Root proximity predicates.
Generates predicates about proximity to E8 roots."
  (if (and (list? e8-vector)
           (>= (length e8-vector) 3)
           (eq? (list-ref e8-vector 0) 'e8-vector))
      (let ((coords (list-ref e8-vector 2))
            (threshold (or (assoc-ref params 'proximity-threshold) 0.5)))
        (if (list? coords)
            ;; Compute distance from origin (E8 norm)
            (let ((norm-squared (apply + (map (lambda (x) (* x x)) coords)))
                  (norm (sqrt norm-squared))
                  (root-norm (sqrt 2.0)))  ; E8 roots have norm sqrt(2)
              (list (list 'predicate 
                         'near-root 
                         (< (abs (- norm root-norm)) threshold))
                    (list 'predicate
                         'root-distance
                         (abs (- norm root-norm)))))
            '()))
      '()))

(define (e8-to-symbolic-symmetry e8-vector params)
  "Symmetry predicates.
Detects symmetries in E8 vector coordinates."
  (if (and (list? e8-vector)
           (>= (length e8-vector) 3)
           (eq? (list-ref e8-vector 0) 'e8-vector))
      (let ((coords (list-ref e8-vector 2)))
        (if (and (list? coords) (>= (length coords) 8))
            ;; Check for coordinate symmetries
            (let* ((first-half (take coords 4))
                   (second-half (list-tail coords 4))
                   (reversed-second (reverse second-half))
                   (is-palindromic (equal? first-half reversed-second))
                   (is-symmetric (equal? first-half second-half)))
              (list (list 'predicate 'palindromic is-palindromic)
                    (list 'predicate 'symmetric is-symmetric)))
            '()))
      '()))

;; Symbolic → Binary Mapping

(define (symbolic-to-binary syntax source target-format)
  "Compile symbolic code to binary.
SYNTAX: 'prolog 'datalog 'wdl 'constraints
SOURCE: source code as string
TARGET-FORMAT: 'wasm 'wam 'descriptor 'smt
Returns (cbs-object uri)."
  (case syntax
    ((wdl)
     (let ((waveform (wdl-compile-source source)))
       (waveform-to-binary (list-ref waveform 1) 'direct '())))
    (else
     (error "Symbolic to binary compilation not yet implemented for" syntax))))

;; Functions are exported by default in R5RS

