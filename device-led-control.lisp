; ============================================================================
; LED Hardware Buffers
; ============================================================================

(def strip-pin3 (rgbled-buffer num-leds 0))
(def strip-pin10 (rgbled-buffer num-leds 0))
(def led-brightness 0.4)

; CAN data variables (exposed for LED loop and future use)
(def local-rpm 0.0)
(def local-battery-voltage 0.0)
(def local-esc-temp 0.0)
(def local-battery-current 0.0)
(def local-motor-current 0.0)

; Track current LED state to prevent redundant updates (stops flickering)
(def current-color-state nil)

; ============================================================================
; Pre-allocated Color Arrays 
; ============================================================================

; Solid color arrays
(def array-white (map (lambda (i) 0x00FFFFFFu32) (range num-leds)))
(def array-red (map (lambda (i) 0x00FF0000u32) (range num-leds)))
(def array-orange (map (lambda (i) 0x00FF8000u32) (range num-leds)))
(def array-yellow (map (lambda (i) 0x00FFFF00u32) (range num-leds)))
(def array-green (map (lambda (i) 0x0000FF00u32) (range num-leds)))
(def array-cyan (map (lambda (i) 0x0000FFFFu32) (range num-leds)))
(def array-blue (map (lambda (i) 0x000000FFu32) (range num-leds)))
(def array-purple (map (lambda (i) 0x008000FFu32) (range num-leds)))
(def array-magenta (map (lambda (i) 0x00FF00FFu32) (range num-leds)))

; Rainbow color sequence
(def rainbow-colors (list 0x00225BF2u32 0x00225BF2u32 0x00225BF2u32 0x00225BF2u32
                          0x00225BF2u32 0x00225BF2u32 0x001B49C2u32 0x001840AAu32))

; Pre-allocate all 8 rainbow patterns (rotating offsets 0-7)
(def rainbow-0 (map (lambda (i) (ix rainbow-colors (mod i 8))) (range num-leds)))
(def rainbow-1 (map (lambda (i) (ix rainbow-colors (mod (+ i 1) 8))) (range num-leds)))
(def rainbow-2 (map (lambda (i) (ix rainbow-colors (mod (+ i 2) 8))) (range num-leds)))
(def rainbow-3 (map (lambda (i) (ix rainbow-colors (mod (+ i 3) 8))) (range num-leds)))
(def rainbow-4 (map (lambda (i) (ix rainbow-colors (mod (+ i 4) 8))) (range num-leds)))
(def rainbow-5 (map (lambda (i) (ix rainbow-colors (mod (+ i 5) 8))) (range num-leds)))
(def rainbow-6 (map (lambda (i) (ix rainbow-colors (mod (+ i 6) 8))) (range num-leds)))
(def rainbow-7 (map (lambda (i) (ix rainbow-colors (mod (+ i 7) 8))) (range num-leds)))

(def rainbow-patterns (list rainbow-0 rainbow-1 rainbow-2 rainbow-3
                            rainbow-4 rainbow-5 rainbow-6 rainbow-7))

; ============================================================================
; LED Update Functions
; ============================================================================

(defun update-leds (color-array)
  (progn
    (rgbled-color strip-pin10 0 color-array led-brightness)
    (rgbled-init 10)
    (rgbled-update strip-pin10)

    (sleep 0.001)  ; 1ms delay ensures first update completes

    (rgbled-color strip-pin3 0 color-array led-brightness)
    (rgbled-init 3)
    (rgbled-update strip-pin3)))

; Only update LEDs if state has changed (prevents flickering)
(defun set-color-state (state-symbol color-array)
  (if (not (eq current-color-state state-symbol))
      (progn
        (setq current-color-state state-symbol)
        (update-leds color-array))))

; ============================================================================
; Loop 1: LED Rendering
; ============================================================================

(defun led-update-loop ()
  (let ((rainbow-index 0))
    (loopwhile t
      (progn
        ; Check for LED override first (button events have priority)
        (if led-override-color
            ; Override active - show override color
            (set-color-state 'override led-override-color)

            ; Normal operation - read global variables only (no CAN calls!)
            (progn
              (if throttle
                  ; Throttle received from remote - check conditions
                  (cond
                    ; Braking - only update if state changed
                    ((< throttle -0.1)
                     (set-color-state 'red array-red))

                    ; Stopped/Idle - show rotating rainbow (always update for animation)
                    ((< local-rpm 50)
                     (progn
                       (setq current-color-state 'rainbow)
                       (update-leds (ix rainbow-patterns rainbow-index))
                       (setq rainbow-index (mod (+ rainbow-index 1) 8))))

                    ; RPM-based colors - only update if state changed
                    ((< local-rpm 7600)
                     (set-color-state 'purple array-green))
                    ((< local-rpm 12000)
                     (set-color-state 'blue array-blue))
                    ((< local-rpm 14800)
                     (set-color-state 'yellow array-yellow))
                    (t
                     (set-color-state 'green array-orange)))

                  ; No throttle data yet - show rainbow (always update for animation)
                  (progn
                    (setq current-color-state 'rainbow)
                    (update-leds (ix rainbow-patterns rainbow-index))
                    (setq rainbow-index (mod (+ rainbow-index 1) 8))))))

        (sleep 0.1)))))

; ============================================================================
; Loop 2: CAN Data Fetching (Non-blocking)
; ============================================================================

(defun rpm-update-loop ()
  (loopwhile t
    (progn
      ; Fetch all CAN data from firmware buffer (instant, never blocks)

      ; RPM
      (let ((rpm-result (canget-rpm can-id-controller)))
        (if (eq (type-of rpm-result) 'type-float)
            (setq local-rpm rpm-result)
            (setq local-rpm 0.0)))

      ; Currently RPM is the only value needed for the LED loop, if you want to use other values, uncomment the block
      
      ; Battery voltage
      ;(let ((voltage-result (canget-vin can-id-controller)))
      ;  (if (eq (type-of voltage-result) 'type-float)
      ;      (setq local-battery-voltage voltage-result)
      ;      (setq local-battery-voltage 0.0)))

      ; ESC temperature (FET temp)
      ;(let ((temp-result (canget-temp-fet can-id-controller)))
      ;  (if (eq (type-of temp-result) 'type-float)
      ;      (setq local-esc-temp temp-result)
      ;      (setq local-esc-temp 0.0)))

      ; Battery current (input current)
      ;(let ((current-in-result (canget-current-in can-id-controller)))
      ;  (if (eq (type-of current-in-result) 'type-float)
      ;      (setq local-battery-current current-in-result)
      ;      (setq local-battery-current 0.0)))

      ; Motor current
      ;(let ((current-result (canget-current can-id-controller)))
      ;  (if (eq (type-of current-result) 'type-float)
      ;      (setq local-motor-current current-result)
      ;      (setq local-motor-current 0.0)))

      (sleep 0.1))))
