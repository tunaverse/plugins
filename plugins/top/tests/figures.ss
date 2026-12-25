#!tuna
(import (tuna) (test) (top figures))

(define KiB 1024)
(define MiB (* 1024 KiB))
(define GiB (* 1024 MiB))

(test "bytes show three digits and their unit"
  (check-equal? '("0 B" "512 B" "0.98 KiB" "1.00 KiB" "99.5 KiB" "0.98 MiB" "5.50 MiB" "33.3 GiB" "937 GiB")
    (map bytes-text (list 0 512 1000 1024 101888 (* 1000 KiB) (* 5.5 MiB) (* 33.3 GiB) (* 937 GiB))))
  (check-equal? "701 KiB/s" (rate-text (* 701 KiB))))

(test "a figure that rounds up to a digit more drops a decimal"
  (check-equal? '("10.0 KiB" "100 KiB") (map bytes-text (list 10239 (* 99.96 KiB)))))

(test "short bytes show one letter, and a decimal only under ten"
  (check-equal? '("0B" "9.5M" "10M" "736M" "1.2G") (map short-bytes-text (list 0 (* 9.5 MiB) (* 9.96 MiB) (* 736 MiB) (* 1.21 GiB)))))

(test "two sizes that show the same short figure sort as the same"
  (check-equal? (short-byte-size (* 736.1 MiB)) (short-byte-size (* 736.4 MiB)))
  (check (< (short-byte-size (* 999 MiB)) (short-byte-size (* 1 GiB)))))

(test "a process's share shows a tenth of a percent under a hundred"
  (check-equal? '("0.0" "7.4" "47.5" "99.9" "100" "1234") (map share-text '(0 0.074 0.475 0.9994 0.9996 12.34))))

(test "a small share shows a tenth of a percent under ten"
  (check-equal? '("0%" "0.1%" "5.5%" "12%" "100%") (map small-share-text '(0.0004 0.0006 0.0551 0.123 1))))

(test "durations show hours, minutes and seconds, and from a day no seconds"
  (check-equal? '("00:00:07" "00:12:05" "03:00:09" "2d 04:05") (map duration-text '(7.9 725 10809 187500)))
  (check-equal? '("00:12" "06:03" "56d 06:03") (map uptime-text '(720 21780 4860180))))

(define (scale peak) (let-values ([(top unit) (rate-scale peak)]) (list top (rate-scale-text top unit))))

(test "a scale of bytes per second has a round top of a unit, half of which reads as well"
  (check-equal? (list (list KiB "1K") (list (* 3/2 KiB) "1.5K") (list (* 40 MiB) "40M") (list (* 1000 KiB) "1000K") (list MiB "1M"))
    (map scale (list 0 1500 (* 38 MiB) (* 999 KiB) (* 1000 KiB))))
  (let-values ([(top unit) (rate-scale (* 1.2 MiB))]) (check-equal? "0.75M" (rate-scale-text (/ top 2) unit))))

(test "other figures"
  (check-equal? '("800 MHz" "4.5 GHz") (map frequency-text '(800e6 4491399000.0)))
  (check-equal? "93\x202F;°C" (degrees-text 92.5001))
  (check-equal? '("9.20\x202F;W" "44.8\x202F;W") (map watts-text '(9.2 44.81)))
  (check-equal? '("48%" "0%") (map percent-text '(0.4775 0.004)))
  (check-equal? '("188" "9999" "12K") (map count-text '(188 9999 12345)))
  (check-equal? '("12.85" "0.07" "-1.50" "3") (map decimal-text '(12.849 0.07 -1.5 3.2) '(2 2 2 0))))

(test "a processor's name keeps what tells it from others"
  (check-equal? '("Ryzen 9 7940HS" "Core i7-8650U" "Ryzen Threadripper 3970X" "Cortex-A72")
    (map processor-name '("AMD Ryzen 9 7940HS w/ Radeon 780M Graphics" "Intel(R) Core(TM) i7-8650U CPU @ 1.90GHz"
                          "AMD Ryzen Threadripper 3970X 32-Core Processor" "Cortex-A72"))))
