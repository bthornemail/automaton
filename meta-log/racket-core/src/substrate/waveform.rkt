#lang racket/base

;; Waveform Layer Protocol (WLP)
;; Meta-Log Substrate System - Racket Implementation

(require "runtime.rkt"
         "binary.rkt"
         racket/math)

(provide
 make-waveform
 waveform?
 waveform-samples
 waveform-sample-rate
 waveform-duration
 waveform-channels
 waveform-compute-fft)

;; Waveform Structure
(struct waveform (samples sample-rate duration channels) #:transparent)

;; Create waveform
(define (make-waveform samples sample-rate duration channels)
  (waveform samples sample-rate duration channels))

;; Compute FFT
;; Try to use math/fft if available, otherwise use simple DFT
(define fft-available? #f)
(define fft-func #f)
(with-handlers ([exn:fail? (lambda (e) #f)])
  (set! fft-func (dynamic-require 'math/fft 'fft))
  (set! fft-available? #t))

(define (waveform-compute-fft wf)
  (let* ((samples-list (waveform-samples wf))
         (samples (if (list? samples-list)
                     samples-list
                     (if (vector? samples-list)
                         (vector->list samples-list)
                         '())))
        (sample-rate (waveform-sample-rate wf))
        (n (length samples)))
    (if (and fft-available? fft-func)
        ;; Use math/fft if available
        (let ((fft-result (fft-func (list->vector samples))))
          (hash 'coefficients (vector->list fft-result)
                'frequencies (for/list ([i (in-range n)])
                              (/ (* i sample-rate) n))
                'method "math/fft"))
        ;; Simple DFT fallback (O(n²) - use only for small signals)
        (let ((coeffs (for/list ([k (in-range n)])
                        (let ((real-sum 0.0)
                              (imag-sum 0.0))
                          (for ([j (in-range n)])
                            (let ((angle (* -2.0 pi k j (/ 1.0 n)))
                                  (sample (if (list? samples)
                                            (list-ref samples j)
                                            (if (vector? samples)
                                              (vector-ref samples j)
                                              0.0))))
                              (set! real-sum (+ real-sum (* sample (cos angle))))
                              (set! imag-sum (+ imag-sum (* sample (sin angle))))))
                          (+ real-sum (* 0+1i imag-sum))))))
          (hash 'coefficients coeffs
                'frequencies (for/list ([i (in-range n)])
                              (/ (* i sample-rate) n))
                'method "simple-dft"
                'note "Using simple DFT - install math/fft for better performance")))))

