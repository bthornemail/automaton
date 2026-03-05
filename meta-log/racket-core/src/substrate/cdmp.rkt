#lang racket/base

;; Cross-Domain Mapping Protocol (CDMP)
;; Meta-Log Substrate System - Racket Implementation

(require "runtime.rkt"
         "binary.rkt"
         "waveform.rkt")

(provide
 binary-to-waveform
 waveform-to-binary
 waveform-to-e8
 e8-to-symbolic-chamber
 e8-to-symbolic-proximity
 e8-to-symbolic-symmetry
 waveform-to-e8-spectral
 waveform-to-e8-padic
 waveform-to-e8-energy
 waveform-to-e8-harmonic)

;; Binary → Waveform
(define (binary-to-waveform cbs-id method params)
  (let ((cbs (substrate-get-memory cbs-id)))
    (if (not cbs)
        (error "CBS not found" cbs-id)
        (let ((bytes (memory-object-data cbs)))
          (case method
            [(direct) (binary-to-waveform-direct bytes params)]
            [(frequency) (binary-to-waveform-frequency bytes params)]
            [(modulation) (binary-to-waveform-modulation bytes params)]
            [(wdl) (binary-to-waveform-wdl bytes params)]
            [else (error "Unknown mapping method" method)])))))

(define (binary-to-waveform-direct bytes params)
  (let ((sample-rate (hash-ref params 'sample-rate 48000))
        (samples (bytes->list bytes)))
    (make-waveform samples sample-rate
                  (/ (length samples) sample-rate)
                  (hash-ref params 'channels 1))))

(define (binary-to-waveform-frequency bytes params)
  (let* ((sample-rate (hash-ref params 'sample-rate 48000))
         (samples (bytes->list bytes))
         (temp-waveform (make-waveform samples sample-rate
                                      (/ (length samples) sample-rate)
                                      1))
         (freq-domain (waveform-compute-fft temp-waveform)))
    (hash-ref freq-domain 'coefficients '())))

(define (binary-to-waveform-modulation bytes params)
  (let* ((sample-rate (hash-ref params 'sample-rate 48000))
         (carrier-freq (hash-ref params 'carrier-frequency 1000.0))
         (mod-index (hash-ref params 'modulation-index 1.0))
         (byte-list (bytes->list bytes))
         (samples '()))
    (for ([byte-val byte-list]
          [i (in-naturals)])
      (let ((t (/ i sample-rate))
            (phase (+ (* 2.0 pi carrier-freq t)
                     (* mod-index byte-val)))
            (sample (* 127.0 (sin phase))))
        (set! samples (cons sample samples))))
    (make-waveform (reverse samples) sample-rate
                  (/ (length byte-list) sample-rate)
                  1)))

(define (binary-to-waveform-wdl bytes params)
  (let ((wdl-source (bytes->string/utf-8 bytes)))
    (dynamic-require "wdl.rkt" 'wdl-compile-source)
    ((dynamic-require "wdl.rkt" 'wdl-compile-source) wdl-source)))

;; Waveform → E8 mappings
(define (waveform-to-e8 waveform-id method params)
  (case method
    [(spectral) (waveform-to-e8-spectral waveform-id params)]
    [(padic) (waveform-to-e8-padic waveform-id params)]
    [(energy) (waveform-to-e8-energy waveform-id params)]
    [(harmonic) (waveform-to-e8-harmonic waveform-id params)]
    [else (error "Unknown projection method" method)]))

(define (waveform-to-e8-spectral waveform-id params)
  (let ((wf (substrate-get-memory waveform-id)))
    (if wf
        (let* ((freq-domain (waveform-compute-fft (dynamic-require "waveform.rkt" 'make-waveform)))
               (coeffs (hash-ref freq-domain 'coefficients '()))
               (first-8 (if (>= (length coeffs) 8)
                           (take coeffs 8)
                           (append coeffs (make-list (- 8 (length coeffs)) 0.0)))))
          (hash 'e8-vector first-8
                'source "waveform-spectral"
                'method "spectral-projection"))
        (error "Waveform not found" waveform-id))))

(define (waveform-to-e8-padic waveform-id params)
  (hash 'e8-vector (make-list 8 0.0) 'method "padic"))

(define (waveform-to-e8-energy waveform-id params)
  (hash 'e8-vector (make-list 8 0.0) 'method "energy"))

(define (waveform-to-e8-harmonic waveform-id params)
  (hash 'e8-vector (make-list 8 0.0) 'method "harmonic"))

;; E8 → Symbolic mappings
(define (e8-to-symbolic-chamber e8-vector)
  (hash 'chamber (list-ref e8-vector 0)))

(define (e8-to-symbolic-proximity e8-vector)
  (hash 'proximity (list-ref e8-vector 1)))

(define (e8-to-symbolic-symmetry e8-vector)
  (hash 'symmetry (list-ref e8-vector 2)))

