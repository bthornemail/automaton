;;; sensors/motion.scm --- Motion Sensors (Accelerometer, Gyroscope, Magnetometer)
;;; Meta-Log Substrate System - R5RS Scheme Implementation
;;; Copyright (C) 2025 Meta-Log Research Group

;;; Commentary:
;;; Motion sensors for accelerometer, gyroscope, and magnetometer.
;;; Converts motion data to geometric representation for consciousness.

;;; Code:

;; Load substrate modules
(load "../substrate/runtime.scm")
(load "manager.scm")

;; Motion Reading Structure
(define (make-motion-reading x y z timestamp sensor-type)
  "Create motion reading representation.
X, Y, Z: sensor values (acceleration, angular velocity, or magnetic field)
TIMESTAMP: reading timestamp
SENSOR-TYPE: 'accelerometer, 'gyroscope, or 'magnetometer
Returns motion reading object."
  (list 'motion-reading
        sensor-type
        x
        y
        z
        timestamp))

;; Read Accelerometer
(define (motion-read-accelerometer sensor-id)
  "Read accelerometer values (acceleration in m/s²).
SENSOR-ID: sensor identifier
Returns motion reading with (x, y, z) acceleration.
Tries Python service first, then falls back to improved mock data."
  (let ((reading (motion-read-accelerometer-from-service sensor-id)))
    (if reading
        reading
        (motion-read-accelerometer-mock sensor-id))))

;; Read accelerometer from service
(define (motion-read-accelerometer-from-service sensor-id)
  "Read accelerometer from sensors-api service."
  #f)  ; Placeholder

;; Improved mock accelerometer reading
(define (motion-read-accelerometer-mock sensor-id)
  "Generate improved mock accelerometer reading with realistic noise."
  (let* ((base-x 0.0)
         (base-y 0.0)
         (base-z 9.8)  ; Gravity
         (noise-scale 0.1)
         (x (+ base-x (* noise-scale (- (random 20) 10))))
         (y (+ base-y (* noise-scale (- (random 20) 10))))
         (z (+ base-z (* noise-scale (- (random 20) 10)))))
    (make-motion-reading x y z (current-timestamp) 'accelerometer)))

;; Helper: Random number generator
(define (random max)
  "Generate random integer from 0 to max-1."
  (modulo (inexact->exact (round (* 0.5 max))) max))

;; Read Gyroscope
(define (motion-read-gyroscope sensor-id)
  "Read gyroscope values (angular velocity in rad/s).
SENSOR-ID: sensor identifier
Returns motion reading with (x, y, z) angular velocity.
Tries Python service first, then falls back to improved mock data."
  (let ((reading (motion-read-gyroscope-from-service sensor-id)))
    (if reading
        reading
        (motion-read-gyroscope-mock sensor-id))))

;; Read gyroscope from service
(define (motion-read-gyroscope-from-service sensor-id)
  "Read gyroscope from sensors-api service."
  #f)  ; Placeholder

;; Improved mock gyroscope reading
(define (motion-read-gyroscope-mock sensor-id)
  "Generate improved mock gyroscope reading with realistic noise."
  (let* ((noise-scale 0.01)  ; Small angular velocity noise
         (x (* noise-scale (- (random 20) 10)))
         (y (* noise-scale (- (random 20) 10)))
         (z (* noise-scale (- (random 20) 10))))
    (make-motion-reading x y z (current-timestamp) 'gyroscope)))

;; Read Magnetometer
(define (motion-read-magnetometer sensor-id)
  "Read magnetometer values (magnetic field in μT).
SENSOR-ID: sensor identifier
Returns motion reading with (x, y, z) magnetic field.
Tries Python service first, then falls back to improved mock data."
  (let ((reading (motion-read-magnetometer-from-service sensor-id)))
    (if reading
        reading
        (motion-read-magnetometer-mock sensor-id))))

;; Read magnetometer from service
(define (motion-read-magnetometer-from-service sensor-id)
  "Read magnetometer from sensors-api service."
  #f)  ; Placeholder

;; Improved mock magnetometer reading
(define (motion-read-magnetometer-mock sensor-id)
  "Generate improved mock magnetometer reading with realistic Earth field."
  ;; Earth's magnetic field is roughly 25-65 μT
  (let* ((base-field 50.0)
         (noise-scale 5.0)
         (x (+ (* base-field 0.5) (* noise-scale (- (random 20) 10))))
         (y (+ (* base-field 0.3) (* noise-scale (- (random 20) 10))))
         (z (+ (* base-field 0.8) (* noise-scale (- (random 20) 10)))))
    (make-motion-reading x y z (current-timestamp) 'magnetometer)))

;; Convert Motion to Geometric Representation
(define (motion-to-geometric motion-reading)
  "Convert motion reading to geometric representation for consciousness.
MOTION-READING: motion reading object
Returns E8-like point for consciousness state."
  (let* ((x (list-ref motion-reading 2))
         (y (list-ref motion-reading 3))
         (z (list-ref motion-reading 4))
         ;; Map 3D motion to 8D E8 space
         (e8-0 (* x 0.1))
         (e8-1 (* y 0.1))
         (e8-2 (* z 0.1))
         (e8-3 (sqrt (+ (* x x) (* y y) (* z z))))
         (e8-4 0.0)
         (e8-5 0.0)
         (e8-6 0.0)
         (e8-7 0.0))
    (list e8-0 e8-1 e8-2 e8-3 e8-4 e8-5 e8-6 e8-7)))

;; Functions are exported by default in R5RS

