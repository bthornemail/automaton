#lang racket/base

;; Waveform Description Language (WDL)
;; Meta-Log Substrate System - Racket Implementation

(require "waveform.rkt")

(provide
 wdl-compile-source
 wdl-parse)

;; WDL parser (basic implementation)
;; WDL syntax: frequency amplitude phase duration
;; Example: "440 1.0 0.0 1.0" = 440Hz, amplitude 1.0, phase 0, duration 1s
(define (wdl-parse source)
  (let ((lines (string-split source "\n")))
    (for/list ([line lines])
      (let ((parts (string-split (string-trim line))))
        (if (>= (length parts) 4)
            (hash 'frequency (string->number (list-ref parts 0))
                  'amplitude (string->number (list-ref parts 1))
                  'phase (string->number (list-ref parts 2))
                  'duration (string->number (list-ref parts 3)))
            (hash 'error "Invalid WDL format"))))))

;; Compile WDL source to waveform
(define (wdl-compile-source source)
  (let ((parsed (wdl-parse source))
        (sample-rate 48000)
        (samples '()))
    (for ([component parsed])
      (if (hash-has-key? component 'error)
          (error "WDL parse error" component)
          (let* ((freq (hash-ref component 'frequency 440.0))
                 (amp (hash-ref component 'amplitude 1.0))
                 (phase (hash-ref component 'phase 0.0))
                 (duration (hash-ref component 'duration 1.0))
                 (n-samples (exact-floor (* sample-rate duration))))
            (for ([i (in-range n-samples)])
              (let ((t (/ i sample-rate)))
                (set! samples (cons (* amp (sin (+ phase (* 2.0 pi freq t)))) samples)))))))
    (make-waveform (reverse samples) sample-rate
                  (apply + (map (lambda (c) (hash-ref c 'duration 0.0)) parsed))
                  1)))

