#lang racket/base

;; Sensors API Service
;; Ported from services/sensors-api/main.py

(require web-server/servlet
         web-server/servlet-env
         web-server/http
         json
         racket/match
         racket/process
         racket/file)

(provide
 start-sensors-api
 get-sensor-data)

;; Platform detection
(define (detect-platform)
  "Detect current platform.
Returns: Platform string (android, ios, linux, windows, macos, termux, unknown)"
  (cond
    [(file-exists? "/data/data/com.termux") "termux"]
    [(getenv "ANDROID_ROOT") "android"]
    [(getenv "IOS_SIMULATOR_ROOT") "ios"]
    [(eq? (system-type) 'unix) "linux"]
    [(eq? (system-type) 'windows) "windows"]
    [(eq? (system-type) 'macosx) "macos"]
    [else "unknown"]))

;; Check if sensor is available on platform
(define (sensor-available? sensor-type platform)
  "Check if sensor is available on platform.
SENSOR-TYPE: Symbol (gps, wifi, ble, motion)
PLATFORM: Platform string
Returns: Boolean"
  (case sensor-type
    [(gps) (member platform '("android" "ios" "termux" "macos" "linux"))]
    [(wifi) (member platform '("android" "ios" "linux" "macos" "windows"))]
    [(ble) (member platform '("android" "ios" "linux" "macos"))]
    [(motion) (member platform '("android" "ios"))]
    [else #f]))

;; Helper to create JSON response
(define (json-response data [code 200])
  (response/full
   code
   #"OK"
   (current-seconds)
   #"application/json"
   (list (make-header #"Content-Type" #"application/json"))
   (list (string->bytes/utf-8 (jsexpr->string data)))))

;; Get real GPS data (platform-specific)
(define (get-gps-data platform)
  "Get GPS data from platform.
PLATFORM: Platform string
Returns: GPS data hash or #f if unavailable"
  (case platform
    [(termux android)
     ;; Try to get GPS from Android/Termux
     ;; In production, would use termux-location or Android location services
     #f]  ; Not implemented yet
    [(linux)
     ;; Try to get GPS from gpsd or other Linux GPS services
     #f]  ; Not implemented yet
    [(macos)
     ;; Try to get GPS from macOS CoreLocation
     #f]  ; Not implemented yet
    [else #f]))

;; Get real WiFi data (platform-specific)
(define (get-wifi-data platform)
  "Get WiFi data from platform.
PLATFORM: Platform string
Returns: WiFi data hash or #f if unavailable"
  (case platform
    [(linux)
     ;; Try to scan WiFi using iw/iwlist
     (with-handlers ([exn:fail? (lambda (e) #f)])
       (let ((result (process/bytes #"iwlist scan 2>/dev/null")))
         (if (and result (> (bytes-length result) 0))
             (hash 'ssid "detected"
                  'rssi -50
                  'bssid "00:00:00:00:00:00"
                  'frequency 2450
                  'source "iwlist")
             #f)))]
    [(macos)
     ;; Try to scan WiFi using airport command
     (with-handlers ([exn:fail? (lambda (e) #f)])
       (let ((result (process/bytes #"/System/Library/PrivateFrameworks/Apple80211.framework/Versions/Current/Resources/airport -s 2>/dev/null")))
         (if (and result (> (bytes-length result) 0))
             (hash 'ssid "detected"
                  'rssi -50
                  'bssid "00:00:00:00:00:00"
                  'frequency 2450
                  'source "airport")
             #f)))]
    [else #f]))

;; Get real BLE data (platform-specific)
(define (get-ble-data platform)
  "Get BLE data from platform.
PLATFORM: Platform string
Returns: BLE data hash or #f if unavailable"
  ;; BLE requires specialized libraries (BlueZ on Linux, CoreBluetooth on macOS)
  ;; For now, return #f to indicate not implemented
  #f)

;; Get real motion sensor data (platform-specific)
(define (get-motion-data platform)
  "Get motion sensor data from platform.
PLATFORM: Platform string
Returns: Motion data hash or #f if unavailable"
  ;; Motion sensors require platform-specific APIs
  ;; For now, return #f to indicate not implemented
  #f)

;; Helper to run shell command and get output
(define (process/bytes command)
  "Run shell command and return output as bytes.
COMMAND: Command string
Returns: Command output as bytes or empty bytes on error"
  (with-handlers ([exn:fail? (lambda (e) #"")])
    (let-values ([(stdout stdin pid stderr control)
                  (process* "/bin/sh" "-c" command)])
      (close-output-port stdin)
      (let ((output (port->bytes stdout)))
        (close-input-port stdout)
        (close-input-port stderr)
        output))))

;; Get sensor data with platform-specific implementations and graceful degradation
(define (get-sensor-data sensor-type)
  "Get sensor data with platform detection and graceful degradation.
SENSOR-TYPE: Symbol (gps, wifi, ble, motion)
Returns: Sensor data hash with source indicator"
  (let ((platform (detect-platform))
        (available (sensor-available? sensor-type platform)))
    (case sensor-type
      [(gps)
       (let ((real-data (if available (get-gps-data platform) #f)))
         (if real-data
             (hash-set real-data 'source "real")
             ;; Fall back to mock
             (hash 'latitude 37.7749 
                  'longitude -122.4194 
                  'altitude 0.0
                  'accuracy 10.0
                  'timestamp (current-seconds)
                  'source "mock"
                  'note (if available
                           "GPS available but not implemented yet"
                           (format "GPS not available on ~a" platform)))))]
      [(wifi)
       (let ((real-data (if available (get-wifi-data platform) #f)))
         (if real-data
             (hash-set real-data 'source "real")
             ;; Fall back to mock
             (hash 'ssid "mock-wifi" 
                  'rssi -50
                  'bssid "00:00:00:00:00:00"
                  'frequency 2450
                  'source "mock"
                  'note (if available
                           "WiFi available but scanning not implemented yet"
                           (format "WiFi scanning not available on ~a" platform)))))]
      [(ble)
       (let ((real-data (if available (get-ble-data platform) #f)))
         (if real-data
             (hash-set real-data 'source "real")
             ;; Fall back to mock
             (hash 'devices '()
                  'scanning #f
                  'source "mock"
                  'note (if available
                           "BLE available but scanning not implemented yet"
                           (format "BLE not available on ~a" platform)))))]
      [(motion)
       (let ((real-data (if available (get-motion-data platform) #f)))
         (if real-data
             (hash-set real-data 'source "real")
             ;; Fall back to mock
             (hash 'accel-x 0.0 
                  'accel-y 0.0 
                  'accel-z 9.8
                  'gyro-x 0.0
                  'gyro-y 0.0
                  'gyro-z 0.0
                  'timestamp (current-seconds)
                  'source "mock"
                  'note (if available
                           "Motion sensors available but not implemented yet"
                           (format "Motion sensors not available on ~a" platform)))))]
      [else (hash 'error "Unknown sensor type" 
                 'available-types (list "gps" "wifi" "ble" "motion"))])))

;; HTTP API dispatcher
(define (sensors-api-dispatcher req)
  (let ((path (map path/param-path (url-path (request-uri req)))))
    (match path
      [(list "sensors" sensor-type)
       (json-response (get-sensor-data (string->symbol sensor-type)))]
      [(list "sensors" "platform")
       (json-response (hash 'platform (detect-platform)))]
      [(list "sensors" "info")
       (let ((platform (detect-platform)))
         (json-response (hash 'service "sensors-api"
                            'version "1.0.0"
                            'platform platform
                            'available-sensors (list "gps" "wifi" "ble" "motion")
                            'sensor-availability (hash 'gps (sensor-available? 'gps platform)
                                                     'wifi (sensor-available? 'wifi platform)
                                                     'ble (sensor-available? 'ble platform)
                                                     'motion (sensor-available? 'motion platform))
                            'note "Some sensors may use mock data if real implementation not available")))]
      [(list "sensors" "health")
       (json-response (hash 'status "healthy"
                          'service "sensors-api"
                          'platform (detect-platform)
                          'timestamp (current-seconds)))]
      [_
       (json-response (hash 'error "Not found" 'path path) 404)])))

;; Start API server
(define (start-sensors-api [port 8003])
  (serve/servlet sensors-api-dispatcher
                 #:port port
                 #:servlet-regexp #rx""
                 #:launch-browser? #f))

