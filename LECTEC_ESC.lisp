; Version 5.0 - ESC STM32

(import "pkg@://vesc_packages/lib_code_server/code_server.vescpkg" 'code-server)
(read-eval-program code-server)

; The script below is used to communicate the power button double press event
; to the VESC Express to initiate the pairing process.

; Pin state variables
(def pin-hw-1-state 0)
(def pin-hw-1-prev-state 0)
(def gpio-config-success nil)

; Button press detection variables
(def button-pressed nil)
(def first-press-time 0)
(def double-press-timeout 1.0) ; seconds
(def waiting-for-second-press nil)

; Triple press detection variables
(def press-sequence-count 0)
(def third-press-window 0.8) ; seconds to wait for third press after second

; VESC Express communication variables
(def express-can-id nil)
(def code-server-enabled nil)

; Throttle ramping state variables
(def throttle-ramped 0.0)
(def last-throttle-time 0)

; Function to find VESC Express on CAN bus - look for hw-express specifically
(defun find-vesc-express ()
  (let ((device-info nil) (hw-type nil) (fallback-can-id nil))
    (progn
      (loopforeach can-id (can-scan)
        (if (eq (type-of can-id) 'type-i)
            (progn
              ; Check hardware type to identify VESC Express
              (setq device-info (trap (rcode-run can-id 1.0 '(sysinfo 'hw-type))))
              (if (and (eq (type-of device-info) 'type-list) (eq (first device-info) 'exit-ok))
                  (setq hw-type (second device-info))
                  (setq hw-type device-info))
              
              ; Check if this is a VESC Express
              (if (eq hw-type 'hw-express)
                  (progn
                    (setq express-can-id can-id)
                    (setq code-server-enabled t)
                    (print (str-from-n can-id "Found VESC Express at CAN ID %d"))
                    (break t))
                  (progn
                    ; Store first device as fallback
                    (if (not fallback-can-id)
                        (setq fallback-can-id can-id)))))))
      
      ; If no VESC Express found, use fallback
      (if (not code-server-enabled)
          (if fallback-can-id
              (progn
                (setq express-can-id fallback-can-id)
                (setq code-server-enabled t)
                (print (str-from-n fallback-can-id "Using first CAN device (ID %d) as fallback")))
              (print "No CAN devices found"))))))

; Send double-press event to VESC Express
(defun send-double-press-to-express ()
  (if (and code-server-enabled express-can-id)
      (progn
        (trap (rcode-run-noret express-can-id 
               (list 'setq 'remote-double-press-detected t)))
        (print (str-merge "*** DOUBLE PRESS DETECTED - Sent to VESC Express (CAN ID: " (str-from-n express-can-id "%d") ") ***")))
      (print "*** DOUBLE PRESS DETECTED - No VESC Express connected ***")))

; Reset press sequence state variables
(defun reset-press-sequence ()
  (setq press-sequence-count 0)
  (setq waiting-for-second-press nil)
  (setq first-press-time 0)
  (setq button-pressed nil))

; Throttle ramping function (identical to ESC implementation)
(defun update-throttle-ramping (throttle speed-mode-current)
  (let ((current-time (secs-since 0))
        (delta-time 0.0)
        (ramp-up-time 1.0)
        (ramp-down-time 0.5)
        (ramp-release-time 0.3)
        (effective-ramp-time 1.0))
    (progn
      ; Clamp input throttle FIRST to prevent analog drift/overshoot after long holds
      (if (> throttle 1.0) (setq throttle 1.0))
      (if (< throttle -1.0) (setq throttle -1.0))

      ; Calculate time delta (existing pattern)
      (setq delta-time (if (> last-throttle-time 0)
                          (- current-time last-throttle-time)
                          0.0))

      ; Mode-specific times (existing cond pattern)
      (setq ramp-up-time (cond ((= speed-mode-current 0) 2.0)  ; Kid-safe
                               ((= speed-mode-current 1) 1.5)
                               ((= speed-mode-current 2) 1.0)
                               ((= speed-mode-current 3) 0.5)  ; Performance
                               (t 1.0)))
      (setq ramp-down-time (cond ((= speed-mode-current 0) 1.0) ; Responsive braking
                                 ((= speed-mode-current 1) 0.8)
                                 ((= speed-mode-current 2) 0.6)
                                 ((= speed-mode-current 3) 0.3) ; Very responsive
                                 (t 0.5)))
      (setq ramp-release-time (cond ((= speed-mode-current 0) 0.4)  ; Gentle release
                                    ((= speed-mode-current 1) 0.3)
                                    ((= speed-mode-current 2) 0.2)
                                    ((= speed-mode-current 3) 0.1)  ; Quick release
                                    (t 0.25)))

      ; Select ramp time (input is now clamped, so safe to compare)
      ; Increased deadzone to 0.15 to handle remote calibration drift
      (setq effective-ramp-time
            (if (< (abs throttle) 0.15)                               ; Near zero - release
                ramp-release-time
                (if (> throttle 0.05)                                 ; Positive throttle
                    (if (> throttle throttle-ramped)                  ; Increasing
                        ramp-up-time                                  ; Accelerate
                        ramp-release-time)                            ; Releasing
                    ramp-down-time)))                                 ; Negative throttle (braking)

      ; Apply rate limiting
      (if (> delta-time 0.0)
          (let ((max-change (* delta-time (/ 2.0 effective-ramp-time)))
                (needed-change (- throttle throttle-ramped)))
            (if (> (abs needed-change) max-change)
                (if (> needed-change 0.0)
                    (setq throttle-ramped (+ throttle-ramped max-change))
                    (setq throttle-ramped (- throttle-ramped max-change)))
                (setq throttle-ramped throttle)))
          (setq throttle-ramped throttle))  ; First run safety

      ; Safety clamps (existing pattern)
      (if (> throttle-ramped 1.0) (setq throttle-ramped 1.0))
      (if (< throttle-ramped -1.0) (setq throttle-ramped -1.0))
      (setq last-throttle-time current-time))))

; Function called from ESC via CAN - receives raw throttle, ramps it, applies to motor
(defun update-throttle-and-apply (throttle speed-mode-current direction)
  (progn
    (update-throttle-ramping throttle speed-mode-current)
    ; Apply ramped throttle to VESC Remote app (called locally, not via CAN)
    (set-remote-state throttle-ramped 0 0 0 direction)))

; Run FOC motor detection on triple press
(defun run-foc-detection ()
  (if (and code-server-enabled express-can-id)
      (progn
        (print "*** TRIPLE PRESS DETECTED - Starting FOC Motor Detection ***")

        ; Override LEDs to show FOC detection mode (orange)
        (rcode-run-noret express-can-id '(setq led-override-color array-orange))

        (if (< (abs (get-rpm)) 10)
            (let ((foc-result (trap (conf-detect-foc 0 50 -20 50 800 2500))))
              (print "*** FOC Detection Complete - Result: " foc-result " ***"))
            (print "*** FOC BLOCKED - Motor Running ***"))

        ; Clear LED override - return to normal operation
        (rcode-run-noret express-can-id '(setq led-override-color nil))

        (reset-press-sequence))
      (progn
        (print "*** TRIPLE PRESS DETECTED - FOC Detection Unavailable ***")
        (reset-press-sequence))))

; Detect button presses and handle triple/double-press logic
(defun detect-button-presses ()
  (progn
    (if gpio-config-success
        (progn
          (setq pin-hw-1-state (gpio-read 'pin-hw-1))
          
          ; Detect button press (0->1 transition) and release (1->0 transition)
          (if (not (= pin-hw-1-state pin-hw-1-prev-state))
              (progn
                (if (= pin-hw-1-state 1)
                    ; Button pressed down
                    (setq button-pressed t)
                    ; Button released - handle sequence logic
                    (if button-pressed
                        (progn
                          (setq button-pressed nil)
                          (let ((current-time (secs-since 0)))
                            (cond
                              ; First press in sequence
                              ((= press-sequence-count 0)
                               (progn
                                 (print "Button press 1 detected - waiting for sequence...")
                                 (setq press-sequence-count 1)
                                 (setq first-press-time current-time)
                                 (setq waiting-for-second-press t)))
                              ; Second press in sequence
                              ((and (= press-sequence-count 1) waiting-for-second-press)
                               (progn
                                 (print "Button press 2 detected - waiting for third press...")
                                 (setq press-sequence-count 2)
                                 (setq waiting-for-second-press nil)))
                              ; Third press in sequence - trigger FOC detection
                              ((= press-sequence-count 2)
                               (progn
                                 (run-foc-detection)))
                              ; Ignore presses beyond third
                              (t nil))))))
                (setq pin-hw-1-prev-state pin-hw-1-state)))
          
          ; Handle timeouts
          (let ((current-time (secs-since 0)))
            (cond
              ; Total sequence timeout - reset everything
              ((and (> press-sequence-count 0) 
                    (> (- current-time first-press-time) (+ double-press-timeout third-press-window)))
               (progn
                 (print "Press sequence timeout expired - resetting")
                 (reset-press-sequence)))
              ; Third press timeout after second press - trigger double press
              ((and (= press-sequence-count 2)
                    (> (- current-time first-press-time) double-press-timeout))
               (progn
                 (send-double-press-to-express)
                 (reset-press-sequence))))))
        (if (not gpio-config-success)
            (print "GPIO configuration failed - cannot read pin-hw-1")))))

; Main monitoring loop with high frequency polling
(defun pin-monitoring-loop ()
  (loopwhile t
    (progn
      (detect-button-presses)
      (sleep 0.02)))) ; 50Hz polling for fast button detection

; Main function - Initialize GPIO, code server, find VESC Express, and start monitoring
(defun main ()
  (progn
    ; Configure pin-hw-1 as basic input
    (setq gpio-config-success (trap (gpio-configure 'pin-hw-1 'pin-mode-in)))
    
    (if gpio-config-success
        (progn
          ; Start code server for CAN communication
          (start-code-server)
          (print "ESC: Code server started - Searching for VESC Express...")
          
          ; Find VESC Express on CAN bus and set up communication
          (find-vesc-express)
          
          (if code-server-enabled
              (progn
                ; Initialize pin state and start 50Hz monitoring loop
                (setq pin-hw-1-state (gpio-read 'pin-hw-1))
                (setq pin-hw-1-prev-state pin-hw-1-state)
                (pin-monitoring-loop))
              (progn
                (print "No VESC devices found - monitoring button presses only")
                (pin-monitoring-loop))))
        (print "ERROR: Could not configure pin-hw-1 as input"))))

(main)