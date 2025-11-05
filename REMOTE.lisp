; Version 5.0 - Remote

;; ============================================================================
;; Follow these steps to upload:
;; 1. Click the '+ New Tab' button to the upper right
;; 2. Select the file remote-utils-all.lisp
;; 3. Select the tab REMOTE.lisp (main)
;; 4. Click the Upload button
;; ============================================================================


(def broadcast_add '(255 255 255 255 255 255))
(def pairing-zero-mac '(0 0 0 0 0 0))
(def mac_rx '())
(def mac_stored '())
(def is_data_received 0.0)
(def cont 0)
(def pairing_status 1)
(def pairing-key 0)
(def signal_level 0)
(def pair0_add 0)
(def pair1_add 1)
(def pair2_add 2)
(def pair3_add 3)
(def pair4_add 4)
(def pair5_add 5)
(def mac_0 0)
(def mac_1 0)
(def mac_2 0)
(def mac_3 0)
(def mac_4 0)
(def mac_5 0)
(def pair_source)
(def eeprom_value)
(def test_value)
(def is_pairing 0) ; Flag to indicate if pairing is in process
(def test_pairing_memory_position 32)
(def message_code)
(def position_message_code 4)
(def position-message-pairing-key 6)
(def position_message_data 7)
(def position_speed_mode_buf 11)
(def message_code_battery 66)
(def message_code_throttle 84)
(def counter-only-one 0)
(def pairing-key-R 0)
(def current_best_rssi -200)
(def current-best-src pairing-zero-mac)
(def pairing-timer 0)
(def max-pairing-timer 50)
(def send-ack-esc 0)
(def pairing_attempts 0)
(def blink-connection-led-for-pairing nil)
(def is_mac_eq 0)

(def chg_status)
(def is_remote_control_low_battery 0)
(def min_battery 3.2)
(def V_USB 4.2)
(def coef 0.25)
(def led_chg_status 2)
(def pin_chg_status 10)
(def loop-counter 0)
(def slow-toggle-counter 0)

(def pin_button_function 3)
(def pin_button_on 4)
(def pin_connection 9)
(def button1 0)
(def button2 0)
(def initial-state)
(def final-state)
(def current-state)
(def state)
(def last-state 1)
(def button-on-state 4)

(def data_receiver 0)
(def position_data_receiver 5)
(def battery_percentage_value)
(def battery_pin_25 5)
(def battery_pin_50 6)
(def battery_pin_75 7)
(def battery_pin_100 8)

(def throttle-value)
(def adc-throttle-value-max 0.83)
(def adc-throttle-value-min 2.56)
(def adc-throttle-value-med)
(def adc-value)
(def adc-min 1.75)
(def adc-max 1.77)

(def direction 0)
(def position_direction 5)
(def is-reverse 0)
(def was-prev-state-num 0)
(def zero-counter 0)

(def remote-battery-check-counter 0)
(def skateboard-battery-check-counter 0)
(def skateboard-battery-request-counter 0)

(def startime 0)
(def button-down-ts 0)
(def button-up-ts 0)
(def longer-press-ts 0)
(def double-pending nil)
(def long-press-pending nil)
(def double-press-time 0.2); 0.5
(def longer-press-time 1)
(def min-long-press-gap 2)
(def min-between-long-simple-press 2)
(def debounce-time 0.05)
(def button-down 0)
(def button-function-down nil)
(def simultaneous-press-time nil)
(def max-simultaneous-press-time 1)

(def ask_for_battery 0)

(def speed-mode-timeout)
(def speed-mode-active 0)
(def speed-mode-current)
(def position-speed-mode 6)
(def torque)
(def activate-handle-speed-mode nil)
(def first-time-handle-speed-mode nil)

(def button_on_press_counter 0)

(def break_flag 1)
(def power-latch-released 1)
(def power-latch-awaiting-release nil)
(def remote-event-handler-registered nil)
(def pin_latch 20)
(def pin_usb_1 18)
(def pin_usb_2 19)
(def pin_enable 2)
(def on_count 0)
(def off_count 0)
(def time-init 0)
(def now 0)
(def charging-mode-active nil)
(def runtime-threads-started nil)
(def usb-present nil)

; Pre-allocated buffers to prevent memory leaks on ESP-NOW send failures
(def batt-buf (bufcreate 8))
(def thr-buf (bufcreate 12))

; ============================================================================
; IMPORTS - Using combined utilities file
; ============================================================================
(import "/home/web_user/remote-utils-all.lisp" 'remote-utils-all)
(read-eval-program remote-utils-all)

(defun proc-data (src des data rssi)
  (progn
    ; (print (list "src:" src "des:" des "data:" data "rssi:" rssi))
    (setq is_data_received 1.0) ; To ensure that when data is received, the ESP starts sending
    (setq signal_level rssi)

    (setq mac_stored (eeprom-read-mac))
    (if (not (= (compare-mac src mac_stored) 0))(setq is_mac_eq 0)(setq is_mac_eq 1))

    (if (= is_pairing 1)
        (progn
            (setq pairing-key-R (bufget-i8 data position-message-pairing-key))
            (pairing-utils-get-best-pairing-response src rssi)))

    (setq message_code (bufget-i8 data position_message_code))
    (setq data_receiver (bufget-i8 data position_data_receiver))

    (if (and (= message_code message_code_battery)(= is_mac_eq 1))
      (progn
        (if (= is_pairing 1) (progn
            (setq is_pairing 0)
            (setq send-ack-esc 0)
            (setq blink-connection-led-for-pairing nil)
            (gpio-write pin_connection 0)))
        (setq battery_percentage_value (bufget-i8 data position_message_data))
        (if (= data_receiver 1) (progn
        (remote-utils-update-battery-leds battery_percentage_value)
        (setq ask_for_battery 0)))))))

(defun event-handler ()
  (loopwhile t
    (recv
     ((event-esp-now-rx (? src) (? des) (? data) (? rssi)) (proc-data src des data rssi))
     (_ nil))))

(defun remote-runtime-start () {
    (if (not runtime-threads-started)
        (progn
            (main)
            (skate-control-monitor-throttle)
            (function-remote-leds)
            (setq runtime-threads-started t)))
    })

(defun remote-power-control-begin () {
    (remote-power-control-on-sequence)
    (remote-runtime-start)
    })

(defun enter-charging-mode () {
    (remote-power-control-begin)
    (setq blink-connection-led-for-pairing nil)
    (setq charging-mode-active t)
    })

(defun start-up-functions () {
    (remote-power-control-begin)
    (setq charging-mode-active nil)
    })

(defun usb-power-present-p () {
    (if (>= (get-adc 1)  (* V_USB coef))
        t
        (if (= (gpio-read pin_chg_status) 0)
            t
            nil))
    })

(defun main () {
    (loopwhile-thd 100 t {

        (setq button-on-state (button-events-get-button-event pin_button_on 1 double-press-time longer-press-time debounce-time))

        (cond

            ;; button-on-state = 1 --> "SINGLE PRESS"
            ;; button-on-state = 2 --> "LONG PRESS"
            ;; button-on-state = 3 --> "DOUBLE PRESS"

            ((= button-on-state 2)
                (if charging-mode-active
                    (progn
                        (setq charging-mode-active nil)
                        (setq loop-counter 0))
                    (if (= break_flag 0)
                        (progn
                            (setq charging-mode-active nil)
                            (setq usb-present nil)
                            (remote-power-control-off-sequence)
                            (setq longer-press-ts (secs-since startime)))
                        (if (and (= power-latch-released 1)
                                 (not power-latch-awaiting-release))
                            (progn
                                (remote-power-control-on-sequence)
                                (setq charging-mode-active nil)))))))

        (if (and power-latch-awaiting-release (= button-down 0))
            (setq power-latch-awaiting-release nil))

        (if (and (= break_flag 0) (not charging-mode-active))

        (progn
        ; (print "thread main")

        (cond
            ((= button-on-state 1)  (if simultaneous-press-time (progn
                (print "Pairing process...")
                (eeprom-init-mac)
                (pairing-utils-reset-pairing-state)
                (setq pairing_attempts 0)
                (setq pairing-timer 0)
                (setq pairing-key (mod (rand) 100))
                (pairing-utils-start-pairing broadcast_add)
                (setq is_pairing 1)
                (setq blink-connection-led-for-pairing t))))
            ((= button-on-state 3) (progn
                (setq loop-counter 0)
                (if (= direction 0) (setq direction 1) (setq direction 0)))))

            (if (= (button-events-read-button pin_button_function debounce-time) 0) (progn (if (eq simultaneous-press-time nil)
                (setq simultaneous-press-time (secs-since startime)))
                (setq button-function-down t)))

            (if button-function-down (button-events-manage-simultaneous-press))

            (if activate-handle-speed-mode
                (progn
                    (if first-time-handle-speed-mode (speed-mode-manager-handle-speed-mode)
                        (if (= (button-events-read-button pin_button_function debounce-time) 0)
                        (speed-mode-manager-handle-speed-mode)))))

            ;(skate-control-monitor-throttle)

            (if (= is_mac_eq 1) (remote-utils-connection-led))

            ;(pairing-utils-restarting-pairing)
        ))
        (sleep 0.05)
    })}); 0.02

(defun function-remote-leds () { ; check this thread as it crash sometimes
    (loopwhile-thd 100 t {
        ; Yield to prevent race conditions with button thread
        (yield 100)

        (if (= break_flag 0) {

           (setq loop-counter (+ loop-counter 1))
           (if (not charging-mode-active)
               (progn
                   (cond
                       ((>= loop-counter 3440)
                            (progn
                                (remote-utils-off-all-the-lights)
                                (remote-power-control-off)))
                       ((= (mod loop-counter 20) 0)
                            (progn
                                (if (= speed-mode-active 0)
                                    (if (= is_pairing 0) (skate-control-read-battery-skateboard)))
                                (if (>= (get-adc 1)  (* V_USB coef)) (setq loop-counter 0))))
                       ((= (mod loop-counter 10) 0) ; 10
                            (if (> ask_for_battery 1)
                                (progn
                                    (setq data_receiver 0)
                                    (remote-utils-off-battery-lights))))))
               (setq loop-counter 0))

           ; loop counter give the delay for the toggle pin
           (setq chg_status (get-adc 1))
           ;(print chg_status)
           (if (<= chg_status  (* min_battery coef)) (setq is_remote_control_low_battery 1)
                (setq is_remote_control_low_battery 0))
           (if (and (not charging-mode-active) blink-connection-led-for-pairing)
                (remote-utils-toggle-led pin_connection))
           (remote-utils-check-charge-status pin_chg_status led_chg_status)

            (if (and (not charging-mode-active) (= is_pairing 1))
                (pairing-utils-handle-pairing-timer))

            ;(if (= is_remote_control_low_battery 1) (remote-utils-toggle-led led_chg_status))

           ; (if (= direction 1)  (remote-utils-toggle-led pin_connection)) ; removed to let the led blink when the motor is in reverse mode

            (if (and (not charging-mode-active) speed-mode-timeout) (speed-mode-manager-handle-speed-mode-timeout))
            })

            (sleep 0.09) ; 0.05
    })})

(gpio-configure pin_latch 'pin-mode-out)
(gpio-configure pin_button_on 'pin-mode-in )
(gpio-configure pin_chg_status 'pin-mode-in)
(gpio-write pin_latch 0)
(setq time-init (secs-since startime))

(loopwhile (and (not (= button-on-state 2)) (<= (- now time-init) 3)) {
    ; (print button-on-state)
    (setq button-on-state (button-events-get-button-event pin_button_on 1 double-press-time longer-press-time debounce-time))
    (setq now (secs-since startime))
}) ; check this loopwhile when startup the remote

(setq usb-present (usb-power-present-p))

(if (= button-on-state 2)
    (start-up-functions)
    (if usb-present
        (progn
            (enter-charging-mode)
            (loopwhile charging-mode-active {
                (if (usb-power-present-p)
                    (sleep 0.1)
                    (progn
                        (setq charging-mode-active nil)
                        (setq usb-present nil)
                        (remote-power-control-off-sequence)))
            })
        )
        (progn
            (setq charging-mode-active nil)
            (setq usb-present nil)
            (remote-power-control-off-sequence))))
