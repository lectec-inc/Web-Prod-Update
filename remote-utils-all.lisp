;; ============================================================================
;; REMOTE UTILITIES - COMBINED MODULE
;; ============================================================================
;; This file combines all utility modules for the electric skateboard remote:
;; - utils.lisp: EEPROM MAC address utilities
;; - pairing-utils.lisp: ESP-NOW pairing protocol
;; - remote-utils.lisp: LED control and GPIO utilities
;; - button-events.lisp: Button debouncing and event detection
;; - speed-mode-manager.lisp: Speed mode selection and timeout handling
;; - skate-control.lisp: Throttle monitoring and battery requests
;; - remote-power-control.lisp: Power management and initialization
;; ============================================================================

;; ============================================================================
;; SECTION 1: EEPROM UTILITIES (utils.lisp)
;; ============================================================================

(defun eeprom-store-mac (src)
;; The source list (src) is used to extract each byte of the MAC address,
;; which is then saved in the corresponding EEPROM positions (pair0_add to pair5_add).
;; After storing the MAC address, it marks the EEPROM as written by setting the
;; test_pairing_memory_position to 1.
(progn
  (eeprom-store-i pair0_add (ix src 0))
  (eeprom-store-i pair1_add (ix src 1))
  (eeprom-store-i pair2_add (ix src 2))
  (eeprom-store-i pair3_add (ix src 3))
  (eeprom-store-i pair4_add (ix src 4))
  (eeprom-store-i pair5_add (ix src 5))
  (eeprom-store-i test_pairing_memory_position 1)))

(defun eeprom-init-mac ()
;; Checks if the EEPROM memory has a value loaded. It does this by reading the value at position 32
;; (test_pairing_memory_position). If the value is 0, it indicates that the EEPROM has not been
;; initialized
;; before. In this case, the function initializes the EEPROM by storing zeros in the corresponding
;; positions
;; for the MAC address, ensuring the memory is prepared to store a valid value in the future.
(progn
        (eeprom-store-i pair0_add 0)
        (eeprom-store-i pair1_add 0)
        (eeprom-store-i pair2_add 0)
        (eeprom-store-i pair3_add 0)
        (eeprom-store-i pair4_add 0)
        (eeprom-store-i pair5_add 0)
        (eeprom-store-i test_pairing_memory_position 0) ; Mark EEPROM as not written
        ))


(defun eeprom-read-mac ()
  ;; Reads the MAC address from the EEPROM by fetching the values stored at positions 0 to 5.
  ;; The raw data is converted into integers using the to-i function and returned as a list.
  (let ((mac (list (to-i (eeprom-read-i 0))
                  (to-i (eeprom-read-i 1))
                  (to-i (eeprom-read-i 2))
                  (to-i (eeprom-read-i 3))
                  (to-i (eeprom-read-i 4))
                  (to-i (eeprom-read-i 5)))))
    mac))

;; ============================================================================
;; SECTION 2: PAIRING UTILITIES (pairing-utils.lisp)
;; ============================================================================

(defun compare-mac (src_0 src_1)
;; Compares two MAC addresses (src_0 and src_1).
;; Returns the numeric result from `str-cmp` (0 when they match, non-zero otherwise).
  (str-cmp (to-str src_0) (to-str src_1)))

(defun pairing-utils-get-best-pairing-response (src rssi)
;; Updates the best pairing response by comparing the received RSSI value with the current best RSSI.
;; Stores the MAC address of the best source if the new RSSI is higher.
    (progn
        (if (= pairing-key-R pairing-key)                 ;; `current_best_pairing-key_R` stores the pairing key
            (if (> rssi current_best_rssi)                ;; received from an external message.
                (progn
                    (setq current_best_rssi rssi)
                    (setq current-best-src src))))))      ;; Store in `current-best-src` the MAC address
                                                          ;; of the nearest skateboard.

(defun message-pairing (mac_add)
;; Sends a pairing message to the MAC address (broadcast MAC address).
  (let ((pairing_buff (bufcreate 8)))
    (progn
      (trap (progn
        (bufset-f32 pairing_buff 0 0.00001)
        (bufset-i8 pairing_buff position-message-pairing-key (to-i pairing-key)) ; Send pairing request
        (esp-now-add-peer mac_add)
        (esp-now-send mac_add pairing_buff)))
      (free pairing_buff))))

(defun store-mac-and-ack-esc ()
;; Stores the MAC address of the best source, sends an acknowledgment, and initiates the process of
;; querying the skateboard's battery status.
    (progn
            (progn
                (eeprom-store-mac current-best-src)
                (message-pairing current-best-src)
                (setq send-ack-esc (+ send-ack-esc 1))
                (setq mac_rx current-best-src)
                (sleep 0.01)
                (setq pairing-key 0)
                (skate-control-read-battery-skateboard))))

(defun pairing-utils-reset-pairing-state ()
;; Resets cached pairing candidate data so each pairing attempt starts clean.
    (progn
        (setq current_best_rssi -200)
        (setq current-best-src pairing-zero-mac)
        (setq pairing-key-R 0)
        (setq send-ack-esc 0)))

(defun pairing-utils-start-pairing (mac_add)
;; Initiates a pairing process by sending a pairing message.
    (progn
        (pairing-utils-reset-pairing-state)
        (message-pairing mac_add)))

(defun send-pairing-request (mac data)
;; Sends a pairing request with specified data to the given MAC address.
  (let ((pairing_buff (bufcreate 8)))
    (progn
      (trap (progn
        (bufset-f32 pairing_buff 0 0.00001)
        (bufset-i8 pairing_buff position_message_pairing_key (to-i data)) ; Send pairing request
        (esp-now-add-peer mac)
        (esp-now-send mac pairing_buff)))
      (free pairing_buff))))

(defun pairing-utils-handle-pairing-timer ()
 ;; Handles the pairing process timer. Manages retries, stores MAC addresses, and finalizes pairing.
  (if (> pairing-timer max-pairing-timer)
      (progn
        (if (not (= (compare-mac current-best-src pairing-zero-mac) 0))
            (if (< send-ack-esc 3)
                (store-mac-and-ack-esc)
                (progn
                  (eeprom-init-mac)
                  (gpio-write pin_connection 1)
                  (setq blink-connection-led-for-pairing nil)
                  (setq send-ack-esc 0)
                  (setq pairing_attempts 0)
                  (setq is_pairing 0)))
            (progn
              (if (< pairing_attempts 3)
                  (progn
                    (pairing-utils-start-pairing broadcast_add)
                    (setq pairing_attempts (+ pairing_attempts 1)))
                  (progn
                    (gpio-write pin_connection 1)
                    (setq blink-connection-led-for-pairing nil)
                    (setq pairing_attempts 0)
                    (setq is_pairing 0)))))
        (setq pairing-timer 0))
      (setq pairing-timer (+ pairing-timer 1))))

;(defun pairing-utils-restarting-pairing ()
;  (progn
;    (setq button1 (button-events-read-button pin_button_on 0.05))
;    (setq button2 (button-events-read-button pin_button_function 0.05))
;    (if (and (= button1 1) (= button2 0))
;        (progn
;            (eeprom-store-i test_pairing_memory_position 0)
 ;           (starting_pairing)))))

;; ============================================================================
;; SECTION 3: REMOTE UTILITIES (remote-utils.lisp)
;; ============================================================================

(defun remote-utils-map (x in-min in-max out-min out-max)
  (/ (* (- in-max x) (- out-max out-min)) (- in-max in-min)))


(defun remote-utils-off-all-the-lights ()
(progn
    (gpio-write led_chg_status 1)
    (gpio-write battery_pin_25 1)
    (gpio-write battery_pin_50 1)
    (gpio-write battery_pin_75 1)
    (gpio-write battery_pin_100 1)
    (gpio-write pin_connection 1)))

(defun remote-utils-gpio-init ()
(progn
    (gpio-configure led_chg_status 'pin-mode-out)
    (gpio-configure pin_chg_status 'pin-mode-in)
;    (gpio-configure pin_button_on 'pin-mode-in )
    (gpio-configure pin_button_function 'pin-mode-in )
    (gpio-configure pin_connection 'pin-mode-out)
    (gpio-configure battery_pin_25 'pin-mode-out)
    (gpio-configure battery_pin_50 'pin-mode-out)
    (gpio-configure battery_pin_75 'pin-mode-out)
    (gpio-configure battery_pin_100 'pin-mode-out)
;    (gpio-configure pin_latch 'pin-mode-out)

    (remote-utils-off-all-the-lights)))

(defun remote-utils-toggle-led (pin)
(progn
  (setq current-state (gpio-read pin))
  (if (= current-state 1)
      (gpio-write pin 0)
      (gpio-write pin 1))))

(def slow-toggle-counter 0)

(defun remote-utils-check-charge-status (pin_chg_status led_chg_status)
  (progn
    (if (or (>= (get-adc 1) (* V_USB coef)) (= (gpio-read pin_chg_status) 0))
        ;; USB plugged
        (if (< (get-adc 1) (* 4.0 coef))
            ;; Charging → slow blink
            (progn
              (setq slow-toggle-counter (+ slow-toggle-counter 1))
              (if (>= slow-toggle-counter 5)
                  (progn
                    (remote-utils-toggle-led led_chg_status)
                    (setq slow-toggle-counter 0))))
            ;; Fully charged → solid ON
            (gpio-write led_chg_status 0))
        ;; USB not plugged → solid ON
        (gpio-write led_chg_status 0))))


(defun remote-utils-connection-led ()
    (progn
        (if (= direction 1) (remote-utils-toggle-led pin_connection)
            (if (and (= data_receiver 1) (= is_pairing 0)) (gpio-write pin_connection 0) (gpio-write pin_connection 1)))))

(defun remote-utils-update-battery-leds (battery_percentage_value)
(let ((led_25_state)
        (led_50_state)
        (led_75_state)
        (led_100_state))
    (progn
    (if (> (to-i battery_percentage_value) 25) (setq led_25_state 0) (setq led_25_state 1))
    (if (> (to-i battery_percentage_value) 50) (setq led_50_state 0) (setq led_50_state 1))
    (if (> (to-i battery_percentage_value) 75) (setq led_75_state 0) (setq led_75_state 1))
    (if (> (to-i battery_percentage_value) 90) (setq led_100_state 0) (setq led_100_state 1))
    (gpio-write battery_pin_25 led_25_state)
    (gpio-write battery_pin_50 led_50_state)
    (gpio-write battery_pin_75 led_75_state)
    (gpio-write battery_pin_100 led_100_state))))

(defun remote-utils-update-speed-mode-lights (speed-mode-current)
(progn
  (if (eq speed-mode-current nil)  ;; Initial mode or nil
      (progn
        (remote-utils-toggle-led battery_pin_25)
        (gpio-write battery_pin_50 1)
        (gpio-write battery_pin_75 1)
        (gpio-write battery_pin_100 1))

    (if (= speed-mode-current 0)  ;; LO mode
        (progn
          (remote-utils-toggle-led battery_pin_25)
          (gpio-write battery_pin_50 1)
          (gpio-write battery_pin_75 1)
          (gpio-write battery_pin_100 1))

      (if (= speed-mode-current 1)  ;; MI mode
          (progn
            (gpio-write battery_pin_25 0)
            (remote-utils-toggle-led battery_pin_50)
            (gpio-write battery_pin_75 1)
            (gpio-write battery_pin_100 1))

        (if (= speed-mode-current 2)  ;; HI mode
            (progn
              (gpio-write battery_pin_25 0)
              (gpio-write battery_pin_50 0)
              (remote-utils-toggle-led battery_pin_75)
              (gpio-write battery_pin_100 1))

          (if (= speed-mode-current 3)  ;; PRO mode
              (progn
                (gpio-write battery_pin_25 0)
                (gpio-write battery_pin_50 0)
                (gpio-write battery_pin_75 0)
                (remote-utils-toggle-led battery_pin_100))

            ;; Default to mode 0 display on invalid value (prevents thread crash)
            (progn
              (gpio-write battery_pin_25 0)
              (gpio-write battery_pin_50 1)
              (gpio-write battery_pin_75 1)
              (gpio-write battery_pin_100 1)))))))))

(defun remote-utils-off-battery-lights ()
(progn
    (gpio-write battery_pin_25 1)
    (gpio-write battery_pin_50 1)
    (gpio-write battery_pin_75 1)
    (gpio-write battery_pin_100 1)))

;; ============================================================================
;; SECTION 4: BUTTON EVENTS (button-events.lisp)
;; ============================================================================

 (def tries 0)
(def max-tries 5)
(def stable nil)
(def initial-state)
(def final-state)

(defun button-events-debounce-read (pin debounce-time)
  (progn
    (setq tries 0)
    (setq max-tries 5)
    (setq stable nil)
    (loopwhile (and (< tries max-tries) (not stable)) {
        (setq initial-state (gpio-read pin))
        (sleep debounce-time)
        (setq final-state (gpio-read pin))
        (if (= initial-state final-state)
            (setq stable t)
            (setq tries (+ tries 1)))
    })
    final-state))

(defun button-events-read-button (pin time)
  (button-events-debounce-read pin time))  ;; 50 ms de tiempo de debounce


(defun button-events-get-button-event (pin state-pressed double-press-time longer-press-time debounce-time)
  ;; This function detects the type of event triggered by a button interaction.
  ;; Parameters:
  ;;    pin: The GPIO pin number connected to the button.
  ;;    state-pressed: The logical state indicating the button is pressed.
  ;;    double-press-time: The maximum time (in milliseconds) to detect a double press.
  ;;    longer-press-time: The minimum time (in milliseconds) required to register a long press.
  ;;    debounce-time: The debounce delay (in milliseconds) to filter out noise or accidental triggers.
  ;; Returns:
  ;;    An integer representing the button event type:
  ;;      - 0: NO PRESS
  ;;      - 1: SINGLE PRESS
  ;;      - 2: LONG PRESS
  ;;      - 3: DOUBLE PRESS

    (let ((state (button-events-read-button pin debounce-time)) (state-not-pressed (if (= state-pressed 1) 0 1))
        (button-event 0)(now (secs-since startime)))
        (progn

            (if (not (= button-down state))
                (progn
                    (setq button-down state)
                    (if (= button-down state-pressed)
                        (progn
                        (setq button-down-ts (secs-since startime)) )
                        (progn
                            (setq button-up-ts (secs-since startime))
                            (if double-pending (progn
                                (setq button-event 3)
                                (setq double-pending nil))
                                (setq double-pending t))
                         (setq long-press-pending nil))
                   )
             ))

            (if (and (= state state-not-pressed) double-pending (> (- now button-up-ts) double-press-time))
                (progn
                    (setq double-pending nil)
                    (if (> (- now longer-press-ts) min-between-long-simple-press) (setq button-event 1)))
                (progn
                    (if (and (eq long-press-pending nil) (= state state-pressed) (> (- now button-down-ts) longer-press-time)) (progn
                        (if (> (- now longer-press-ts) min-long-press-gap) (progn
                            (setq button-event 2)
                            (setq longer-press-ts (secs-since startime))))
                        (setq long-press-pending nil)
                        (setq double-pending nil)))))


        button-event)

    ))
(defun button-events-manage-simultaneous-press ()
    (progn
        (if (> (- (secs-since startime) simultaneous-press-time) max-simultaneous-press-time)
                    (progn
                        (setq simultaneous-press-time nil)
                        (if (= is_pairing 0)
                            (progn
                                (if (eq activate-handle-speed-mode nil)
                                    (progn
                                        (setq activate-handle-speed-mode t)
                                        (setq first-time-handle-speed-mode t)))
                                (setq button-function-down nil))
                            (progn ;(setq is_pairing 0)
                            (setq button-function-down nil)))))))

;; ============================================================================
;; SECTION 5: SPEED MODE MANAGER (speed-mode-manager.lisp)
;; ============================================================================

 (defun speed-mode-manager-handle-speed-mode ()
  ;; The `speed-mode-manager-handle-speed-mode` function is responsible for managing the selection of
  ;; speed mode in response to button presses. It includes logic for both entering the
  ;; menu for the first time and activating the timeout, as well as for subsequent mode changes.

  (progn
    (if (eq first-time-handle-speed-mode t) (setq first-time-handle-speed-mode nil))
    (setq loop-counter 0)
    (if (not speed-mode-timeout)
        (progn
          ;; First button press: enter menu and start timeout
          (setq speed-mode-timeout 0)  ;; Activate timeout counter
          (setq speed-mode-active 1)
          (setq speed-mode-current (eeprom-read-i position-speed-mode))
          (if (or (eq speed-mode-current nil) (< speed-mode-current 0) (> speed-mode-current 3))
              (progn
                (setq speed-mode-current 0)
                (eeprom-store-i position-speed-mode 0)))
          (remote-utils-update-speed-mode-lights speed-mode-current))
        (progn
          ;; Subsequent button presses: change speed mode
          (setq speed-mode-current (eeprom-read-i position-speed-mode))
          (if (or (eq speed-mode-current nil) (< speed-mode-current 0) (> speed-mode-current 3))
              (setq speed-mode-current 0))
          (if (= speed-mode-current 3)
              (setq speed-mode-current 0)
              (setq speed-mode-current (+ speed-mode-current 1)))
          (eeprom-store-i position-speed-mode speed-mode-current)
          (remote-utils-update-speed-mode-lights speed-mode-current)
          )) ;(skate-control-update-torque speed-mode-current)
    ;; Reset the timeout counter on button press
    (setq speed-mode-timeout 0)))

(defun speed-mode-manager-handle-speed-mode-timeout ()
    ;; It manages the timeout behavior for the speed mode, including updating lights,
    ;; deactivating the menu, and resetting the timeout counter.

    (progn
        (setq speed-mode-timeout (+ speed-mode-timeout 1))
        (remote-utils-update-speed-mode-lights speed-mode-current)

        (if (= speed-mode-timeout 50)  ;; Example timeout limit
            (progn
              (setq speed-mode-active 0)
              (setq speed-mode-timeout nil)
              (setq activate-handle-speed-mode nil)
              (remote-utils-off-battery-lights)
              (remote-utils-update-battery-leds battery_percentage_value)

              ;; Reset skateboard battery check counter
              (setq skateboard-battery-check-counter 10)))))

;; ============================================================================
;; SECTION 6: SKATE CONTROL (skate-control.lisp)
;; ============================================================================

(def adc-sum 0.0)
(def difference 0.0)
(def adaptative_alpha 0.0)
(def alpha 0.0)
(def previous_adc_value 0.0)
(def ema_filter 0.0)
(def alpha_max 1.0) ; with this value the response is fast, from stop to full throttle
(def alpha_min 0.3); 0 to astern
(def alpha_thres 0.02)

(defun skate-control-read-battery-skateboard ()
  (progn
    (bufset-f32 batt-buf 0 0.00001)
    (bufset-i8 batt-buf position_message_code message_code_battery)
    (bufset-i8 batt-buf position-message-pairing-key (to-i pairing-key)) ; Send pairing request
    (esp-now-send mac_rx batt-buf)
    (setq ask_for_battery (+ ask_for_battery 1))))

(defun skate-control-send-throttle-value ()
  (progn
    (bufset-f32 thr-buf 0 0.00001)
    (bufset-i8 thr-buf position_message_code message_code_throttle)
    (bufset-i8 thr-buf position_direction direction)
    (bufset-f32 thr-buf position_message_data throttle-value)
    (bufset-i8 thr-buf position_speed_mode_buf speed-mode-current)
    (bufset-i8 thr-buf position-message-pairing-key (to-i pairing-key)) ; Send pairing request
    (esp-now-send mac_rx thr-buf)))

(defun skate-control-monitor-throttle () {
    (loopwhile-thd 100 t {

    (if (and (= break_flag 0) (not charging-mode-active)) {
        (setq  adc-value (get-adc 0))
        (setq adc-value (EMA_filter_apply adc-value previous_adc_value))
        (setq previous_adc_value adc-value)
    (if (or (< adc-value adc-min) (> adc-value adc-max))
        (progn
          (skate-control-map-adc-to-range adc-value adc-throttle-value-med adc-throttle-value-max adc-throttle-value-min)
          (skate-control-send-throttle-value)
         ;(if (and (= speed-mode-active 0)(= is_pairing 0)) {; wanna check the ESC's battery status even when throttle is applied
         ;(skate-control-read-battery-skateboard)})
          (setq loop-counter 0)
          (setq was-prev-state-num 1))
        (progn
            (if (= was-prev-state-num 1)
                (progn
                    (skate-control-map-adc-to-range adc-value adc-throttle-value-med adc-throttle-value-max adc-throttle-value-min)
                    (setq loop-counter 0)
                    (setq zero-counter (+ zero-counter 1))
                    (skate-control-send-throttle-value)
                    (if (> zero-counter 5) (progn
                      (setq was-prev-state-num 0)
                      (setq zero-counter 0)))))))
                      })
                      (sleep 0.01)})})

;(defun skate-control-map-adc-to-range (adc-value adc-throttle-value-med adc-throttle-value-max adc-throttle-value-min)
;  (progn
;   (if (< adc-value adc-throttle-value-med)
;                (progn
;                (setq throttle-value (remote-utils-map adc-value adc-throttle-value-med adc-throttle-value-max 0.0 1.0)) ; (* torque)
;                (print throttle-value)
;                (if (> throttle-value 1) (setq throttle-value 1)))
;                (progn
;                    (setq throttle-value (remote-utils-map adc-value adc-throttle-value-med adc-throttle-value-min 0.0 1.0)) ;(* -torque)
;                    (print throttle-value)
;                    (if (< throttle-value -1) (setq throttle-value -1)))
;            )))

(defun skate-control-map-adc-to-range (adc-value adc-throttle-value-med adc-throttle-value-max adc-throttle-value-min)
  (progn
   (if (< adc-value adc-throttle-value-med)
                (progn
                (setq throttle-value (remote-utils-map adc-value adc-throttle-value-max adc-throttle-value-med  0.0 1.0)) ; (* torque)
                (if (> throttle-value 1) (setq throttle-value 1)))
                (progn
                    (setq throttle-value (remote-utils-map adc-value adc-throttle-value-min adc-throttle-value-med 0.0 -1.0)) ;(* -torque)
                    (if (< throttle-value -1) (setq throttle-value -1)))
            )))

;(defun skate-control-update-torque (speed-mode-current)
;    (setq torque
;          (cond
;            ((or (eq speed-mode-current nil) (= speed-mode-current 0)) 0.25)
;            ((= speed-mode-current 1) 0.5)
;            ((= speed-mode-current 2) 0.75)
;            ((= speed-mode-current 3) 1)
;            (t 0.25))))

(defun skate-control-init-adc ()
  (let ((adc-sum 0.0))
    (progn

    (loopfor i 0 (< i 100) (+ i 1)
      (setq adc-sum (+ adc-sum (get-adc 0))))

    (setq adc-value (/ adc-sum 100.0))
    (setq adc-throttle-value-med adc-value)

    (setq adc-min (+ adc-value (* -0.01 adc-value)))
    (setq adc-max (+ adc-value (*  0.03 adc-value))))))

; according to the difference between the actual and the previous adc value
; will be used to determine the alpha value.

(defunret adaptative_alpha_calculate (value previous_value) {
    (setq difference (- value previous_value))
    (setq adaptative_alpha alpha_max)

    (if (> difference alpha_thres)(setq adaptative_alpha alpha_max) (setq adaptative_alpha alpha_min))

    (return adaptative_alpha)
        }
    )

(defunret EMA_filter_apply (value previous_value) {
    (setq alpha (adaptative_alpha_calculate value previous_value))
    (setq  ema_filter (+ (* alpha value) (* (- 1 alpha) ema_filter)))
    (return ema_filter)
    })

;; ============================================================================
;; SECTION 7: REMOTE POWER CONTROL (remote-power-control.lisp)
;; ============================================================================

 (defun remote-power-control-init()
    (progn
    (print "Self MAC:" (get-mac-addr))
    (esp-now-start)
    (setq test_value (to-i(eeprom-read-i test_pairing_memory_position)))
    (if (not (= test_value 1))
        (progn
            (print "EEPROM not initialized, writing default values")
            (eeprom-init-mac)))
    (remote-utils-gpio-init)
    (skate-control-init-adc)
    (if (not remote-event-handler-registered)
        (progn
            (event-register-handler (spawn event-handler))
            (setq remote-event-handler-registered t)))
    (event-enable 'event-esp-now-rx)
    (setq mac_rx (eeprom-read-mac))
    (if (not (eq mac_rx '(0 0 0 0 0 0))) (progn
        (esp-now-add-peer mac_rx)
        (setq pairing-key 0))
        (eeprom-store-i position-speed-mode 0))
    (setq blink-connection-led-for-pairing nil)
    (setq remote-battery-check-counter 0)
    (setq skateboard-battery-check-counter 0)
    (setq speed-mode-current (eeprom-read-i position-speed-mode))
    ;(skate-control-update-torque speed-mode-current)
    (setq speed-mode-timeout nil)
    (setq speed-mode-active 0)))

(defun remote-power-control-off()
    (progn
        (setq power-latch-released 1)
        (gpio-configure pin_usb_1 'pin-mode-out)
        (gpio-configure pin_usb_2 'pin-mode-out)
        (gpio-write pin_latch 0)
        (gpio-write pin_usb_1 0)
        (gpio-write pin_usb_2 0)))

(defun remote-power-control-on-sequence ()
    (progn
        (if (= power-latch-released 1)
            (gpio-write pin_latch 1))
        (setq power-latch-released 0)
        (remote-power-control-init)
        (skate-control-read-battery-skateboard)
        (setq break_flag 0)
        (setq power-latch-awaiting-release nil)
        (setq last-state 1)
        (gpio-write led_chg_status 0)))

(defun remote-power-control-off-sequence ()
    (progn
        (setq data_receiver 0)
        (remote-utils-off-all-the-lights)
        (setq break_flag 1)
        (setq power-latch-awaiting-release t)
        (setq power-latch-released 1)
        (setq blink-connection-led-for-pairing nil)
        (setq loop-counter 0); reset flag counter to avoid undesired led light on
        (remote-power-control-off)))

;; ============================================================================
;; END OF REMOTE UTILITIES - COMBINED MODULE
;; ============================================================================
