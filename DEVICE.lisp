; Version 5.0 - ESC ESP32 Receiver

;; ============================================================================
;; Follow these steps to upload:
;; 1. Click the '+ New Tab' button to the upper right
;; 2. Select the file device-led-control.lisp
;; 3. Select the tab LECTEC_ESC.lisp (main)
;; 4. Click the Upload button
;; ============================================================================


(import "pkg@://vesc_packages/lib_code_server/code_server.vescpkg" 'code-server)
(read-eval-program code-server)

; Variable to store double-press detection from controller
(def remote-double-press-detected nil)

; LED override for button events (nil = normal operation, set to color array to override)
(def led-override-color nil)

; Remote connection monitoring variables
(def remote-connected nil) ; Track if remote is currently connected
(def last-remote-message-time 0) ; Timestamp of last message from remote
(def remote-timeout 3.0) ; 3 seconds without messages = disconnected

(def exit-pairing nil)
(def broadcast_add '(255 255 255 255 255 255))
(def pairing-zero-mac '(0 0 0 0 0 0))
(def pairing_key 0)
(def mac_tx '())
(def pairing_done 0)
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
(def can-id-controller nil)
(def test_value)
(def pairing_buff)
(def stored_mac nil)
(def src_count 0)
(def msg_count 0)
(def startime 0)
(def time_current)
(def time_result)
(def msg_hold 1.0)
(def is_pairing 0)
(def message_code)
(def position_message_code 4)
(def position_message_data 7)
(def position_speed_mode 11)
(def position_message_pairing_key 6)
(def message_code_battery 66)
(def message_code_throttle 84)
(def test_pairing_memory_position 32)
(def pairing-start-timer 0) ; Timer for when pairing window starts (via double-press)
(def pairing-time-limit 10) ; seconds
(def pairing-request nil)
(def now 0)


(def controller-name "LECTEC_ESC")

(def battery-level)
(def data_receiver 0)
(def position_data_receiver 5)

(def throttle)
(def direction)
(def position_direction 5)
(def speed-mode 0)
(def speed-mode-current 0)
(def max-speed-kmh)

(def torque-val 0)
(def torque-mode 0)

(def num-leds 15)
(def strip (rgbled-buffer num-leds 0))
(def breaking 0)
(def count-breaking 0)
(def get-speed-mps)
(def current)
(def speed)

(def is-canbus-busy nil)
(def program-evaluation-result nil)

; PRODUCTION - New optimized LED control system
(import "/home/web_user/device-led-control.lisp" 'led-stripe-control)

(setq program-evaluation-result
        (match (trap (read-eval-program led-stripe-control))
          ((exit-error (? err))
           (progn
             (print "Error while evaluating LED control program.")
             nil))
          ((exit-ok (? value))
           (progn
             (print "LED control program loaded successfully.")
             t))))

;; ============================================================================
;; Utility Functions (formerly in utils.lisp)
;; ============================================================================

(defun eeprom-store-mac (src)

(progn
  (eeprom-store-i pair0_add (ix src 0))
  (eeprom-store-i pair1_add (ix src 1))
  (eeprom-store-i pair2_add (ix src 2))
  (eeprom-store-i pair3_add (ix src 3))
  (eeprom-store-i pair4_add (ix src 4))
  (eeprom-store-i pair5_add (ix src 5))
  (eeprom-store-i test_pairing_memory_position 1)))

(defun eeprom-init-mac ()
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
;; Pairing Utility Functions (formerly in pairing-utils.lisp)
;; ============================================================================

(defun compare-mac (src_0 src_1)
;; Compares two MAC addresses (src_0 and src_1).
;; Returns the numeric result from `str-cmp` (0 when they match, non-zero otherwise).
  (str-cmp (to-str src_0) (to-str src_1)))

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

;; ============================================================================
;; Main ESC Functions
;; ============================================================================

(defun get-can-id ()
    (let ((max-attempts 3)
        (attempt 0)
        (hw-name-canbus-node nil))
    (loopwhile (and (not (eq (type-of can-id-controller) 'type-i)) (< attempt max-attempts)) {
      (setq attempt (+ attempt 1))
      (loopforeach can-id (can-scan) {
          (if (eq (type-of can-id) 'type-i)
              (progn
                (setq hw-name-canbus-node (str-to-upper (rcode-run can-id 0.5 '(sysinfo 'hw-name))))

                (if (= (str-cmp hw-name-canbus-node controller-name) 0)
                    (setq can-id-controller can-id))))})
})))

(defun get-battery-percentage ()
  (let ((measurement-battery-level 0) (pairing_buff (bufcreate 8)))
    (progn
        (if can-id-controller
            (if (eq is-canbus-busy 'nil) (progn
                (setq is-canbus-busy t)
                (trap (setq battery-level (rcode-run can-id-controller 0.5 '(get-batt)))))))
        (setq is-canbus-busy nil)
        (if (eq (type-of battery-level) 'type-float) (trap(setq measurement-battery-level (to-i (round (* battery-level 100))))))
    (setq data_receiver 1)
    (bufset-f32 pairing_buff 0 0.00001)
    (bufset-i8 pairing_buff position_message_code message_code)
    (bufset-i8 pairing_buff position_data_receiver data_receiver)
    (bufset-i8 pairing_buff position_message_pairing_key pairing_key)
    (bufset-i8 pairing_buff position_message_data measurement-battery-level)

    (esp-now-send mac_tx pairing_buff)

    (setq data_receiver 0)

    (free pairing_buff))))

(defun update-speed-mode ()
  (if (not (= speed-mode-current speed-mode))
      (progn
        (setq speed-mode speed-mode-current)
        (setq max-speed-kmh
              (cond ((= speed-mode 0) 6)
                    ((= speed-mode 1) 9)
                    ((= speed-mode 2) 12)
                    ((= speed-mode 3) 15)))
        (if (eq is-canbus-busy 'nil) (progn
            (setq is-canbus-busy t)
            (trap (can-cmd can-id-controller (str-from-n (/ max-speed-kmh 3.6) "(conf-set 'max-speed %.3f)")))))
        (setq is-canbus-busy nil))))

(defun update-torque-mode () {
  (if (not (= speed-mode-current torque-mode)) {
      (setq torque-mode speed-mode-current)
      (setq torque-val
              (cond ((= torque-mode 0) 0.60)
                    ((= torque-mode 1) 0.70)
                    ((= torque-mode 2) 0.80)
                    ((= torque-mode 3) 1.0)))
      (if (eq is-canbus-busy 'nil) (progn
            (setq is-canbus-busy t)
            (trap (can-cmd can-id-controller (str-from-n (to-float torque-val) "(conf-set 'l-current-max-scale %.2f)")))))
            (setq is-canbus-busy nil)
    })})

; Function to process received data
(defun proc-data (src des data rssi)
  (progn
    ;(print (list "src:" src "des:" des "data:" data "rssi:" rssi))
    (setq pairing_key (bufget-i8 data position_message_pairing_key))
    (if (not (= pairing_key 0))(progn
        (print (str-merge "Pairing request received from remote (key: " (str-from-n pairing_key "%d") ")"))
        (setq now (secs-since 0))
        (if (and (< (- now pairing-start-timer) pairing-time-limit)(= pairing_done 0)(not (= pairing-start-timer 0)))
            (if (eq pairing-request nil)  (progn
                (print "Pair Found - Responding with pairing key and closing pairing window")
                (send-pairing-request src pairing_key)
                (setq is_pairing 1)
                (setq pairing-request t)
                (setq mac_tx src)  ; Store the remote MAC for the handshake
                ; Close pairing window to prevent other remotes from interfering
                (setq pairing-start-timer 0)) (progn
                    (print "Pairing handshake - Storing remote MAC address")
                    (setq mac_tx src)
                    (setq pairing-request nil)))
            (print "Pairing request REJECTED - No active pairing window")))
        (progn
            (if (= (compare-mac mac_tx src) 0) (progn
                (if (= is_pairing 1) (progn
                    (print "*** PAIRING SUCCESSFUL - Remote MAC stored in EEPROM ***")
                    (eeprom-store-mac src)
                    (setq is_pairing 0)
                    (setq pairing_done 1)
                    ; Clear LED override - return to normal operation
                    (setq led-override-color nil)
                    ))
                
                ; Update connection status - we received a message from paired remote
                (if (not remote-connected)
                    (progn
                      (setq remote-connected t)
                      (print "*** REMOTE CONNECTED ***")))
                (setq last-remote-message-time (secs-since 0))
                
                (setq message_code (to-i (bufget-i8 data position_message_code)))
                (if (= message_code message_code_battery) (get-battery-percentage))
                (if (= message_code message_code_throttle)
                    (progn
                        (setq throttle (bufget-f32 data position_message_data))
                        (setq speed-mode-current (bufget-i8 data position_speed_mode))
                        (update-speed-mode)
                        (update-torque-mode)
                        (if (or (< throttle 0) (= throttle 0)) (setq breaking 1))
                        (setq direction (bufget-i8 data position_direction))
                        ; Send RAW throttle to STM for ramping and application
                        (if (eq is-canbus-busy 'nil) (progn
                            (setq is-canbus-busy t)
                            (trap (rcode-run-noret can-id-controller (list 'update-throttle-and-apply throttle speed-mode-current direction)))))
                        (setq is-canbus-busy nil)))))))))

; Event handler to receive data
(defun event-handler ()
  (loopwhile t
    (recv
      ((event-esp-now-rx (? src) (? des) (? data) (? rssi)) (proc-data src des data rssi))
      (_ nil))))
@const-end

; Function to monitor remote events
(defun monitor-remote-events ()
  (let ((pairing-was-active nil) (last-countdown-print 0))
    (loopwhile t
      (progn
        ; Check for remote disconnection
        (if (and remote-connected
                 (> (- (secs-since 0) last-remote-message-time) remote-timeout))
            (progn
              (setq remote-connected nil)
              (print "*** REMOTE DISCONNECTED - STOPPING MOTOR ***")
              ; Send zero throttle to STM immediately
              (if (and can-id-controller (eq is-canbus-busy 'nil))
                  (progn
                    (setq is-canbus-busy t)
                    (trap (rcode-run-noret can-id-controller (list 'update-throttle-and-apply 0.0 speed-mode-current 0)))
                    (setq is-canbus-busy nil)))))
        ; Check for double-press events
        (if remote-double-press-detected
            (progn
              (print "*** DOUBLE PRESS RECEIVED - PAIRING WINDOW ACTIVATED (10 seconds) ***")

              ; Override LEDs to show pairing mode (magenta)
              (setq led-override-color array-white)

              ; Reset the flag after processing
              (setq remote-double-press-detected nil)
              ; Start/restart the 10-second pairing window
              (setq pairing-start-timer (secs-since 0))
              (setq pairing-was-active t)
              (setq last-countdown-print 0)
              ; Reset pairing state to allow new pairing
              (setq pairing_done 0)
              (setq pairing-request nil)
              (setq is_pairing 0))) ; Reset countdown print timer
        
        ; Print countdown every 2 seconds during pairing window
        (if (and pairing-was-active 
                 (not (= pairing-start-timer 0)))
            (let ((elapsed (- (secs-since 0) pairing-start-timer))
                  (remaining (- pairing-time-limit (- (secs-since 0) pairing-start-timer))))
              (progn
                ; Print countdown every 2 seconds (at 2, 4, 6, 8 seconds elapsed)
                (if (and (>= elapsed (+ last-countdown-print 2))
                         (> remaining 0))
                    (progn
                      (setq last-countdown-print (* (to-i (/ elapsed 2)) 2))
                      (print (str-merge "Pairing Active - Searching for remote... (" 
                                       (str-from-n (+ (to-i remaining) 1) "%d") 
                                       " sec remaining)"))))
                
                ; Check if pairing window has expired
                (if (>= elapsed pairing-time-limit)
                    (progn
                      (print "Pairing Window Expired")
                      (setq pairing-was-active nil)
                      ; Clear LED override - return to normal operation
                      (setq led-override-color nil)))))
            ; Check if pairing window was closed early (pairing-start-timer reset to 0)
            (if (and pairing-was-active (= pairing-start-timer 0))
                (progn
                  (setq pairing-was-active nil)
                  ; Clear LED override when pairing closes early
                  (setq led-override-color nil))))

        (sleep 0.1))))) ; Check every 100ms for events

; Main function
(defun main ()
  (progn
    (print "Self MAC:" (get-mac-addr))
    (rgbled-init 3)
    
    ; Start code server to listen for remote commands
    (start-code-server)
    (print "VESC Express: Code server started")
    
    ;; ; FOR TESTING - Clear pairing on boot - force fresh pairing requirement
    ;; (print "*** CLEARING PAIRING ON BOOT - FRESH PAIRING REQUIRED ***")
    ;; (eeprom-init-mac)
    
    (setq test_value (to-i(eeprom-read-i test_pairing_memory_position)))
    (if (not (= test_value 1))
        (progn
            (print "EEPROM not initialized, writing default values")
            (eeprom-init-mac)))
    (esp-now-start)
    (esp-now-add-peer broadcast_add)
    (get-can-id)
    (setq mac_tx (eeprom-read-mac))
    (if (not (= (compare-mac mac_tx '(0 0 0 0 0 0)) 0)) (progn
        (esp-now-add-peer mac_tx)
        (setq message_code 66)
        (get-battery-percentage)))
    ; Spawn LED control loops if program loaded successfully
    (if (eq program-evaluation-result t)
        (progn
          (spawn led-update-loop)      ; Loop 1: LED rendering (never blocks)
          (spawn rpm-update-loop)))    ; Loop 2: RPM fetching (non-blocking)
    
    ; Start remote event monitoring
    (spawn monitor-remote-events)
    
    (event-register-handler (spawn event-handler))
    (event-enable 'event-esp-now-rx)
    (print "Listening for data...")))

; Start the program
(main)
