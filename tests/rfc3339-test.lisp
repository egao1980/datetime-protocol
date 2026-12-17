(in-package #:datetime-protocol/tests)

;;;; Strict RFC 3339 / RFC 9557 date-time, full-time and RFC 3339 App. A
;;;; durations (datetime-protocol#19). Cases from JSON-Schema-Test-Suite
;;;; e2a68a15, validation/tests/format-{date-time,time,duration}.json and
;;;; validation/tests/optional/format-time.json.

(defun %bengali (template)
  "TEMPLATE with @ as a Bengali 4 (U+09EA) and % as a Bengali 2 (U+09E8)."
  (substitute (code-char #x09EA) #\@ (substitute (code-char #x09E8) #\% template)))

(defun %nl (string) (concatenate 'string string (string #\Newline)))

(defun %parses-p (fn string &rest args)
  (handler-case (progn (apply fn string args) t)
    (datetime-parse-error () nil)))

(defparameter *date-time-valid*
  '("1963-06-19T08:30:06.283185Z" "1963-06-19T08:30:06Z" "1937-01-01T12:00:27.87+00:20"
    "1990-12-31T15:59:50.123-08:00" "1998-12-31T23:59:60Z" "1998-12-31T15:59:60.123-08:00"
    "1963-06-19t08:30:06.283185z" "1985-04-12T00:59:59.999999999999999Z"
    "2021-02-28T00:00:00Z" "2020-02-29T00:00:00Z" "0400-02-29T00:00:00Z"
    "2022-07-08T00:14:07Z[Europe/London]" "2022-07-08T00:14:07+01:00[Europe/Paris]"
    "2022-07-08T00:14:07Z[!Europe/London]" "2022-07-08T00:14:07Z[u-ca=chinese]"
    "2022-07-08T00:14:07+01:00[+01:00]" "2022-07-08T00:14:07Z[!u-ca=chinese]"
    "2022-07-08T00:14:07Z[Europe/London][u-ca=chinese][x-foo=bar-baz]"
    "2022-07-08T00:14:07Z[America/Argentina/ComodRivadavia]"))

(defparameter *date-time-invalid*
  (list "1998-12-31T23:59:61Z" "1998-12-31T23:58:60Z" "1998-12-31T22:59:60Z"
        "1990-02-31T15:59:59.123-08:00" "1990-12-31T15:59:59-24:00"
        "1963-06-19T08:30:06.28123+01:00Z" "1990-12-31T24:00:00Z" "1990-12-31T15:60:00Z"
        "1990-12-31T10:00:00+10:60" "06/19/1963 08:30:06 PST" "2013-350T01:01:01"
        "1963-6-19T08:30:06.283185Z" "1963-06-1T08:30:06.283185Z"
        (%bengali "1963-06-1@T00:00:00Z") (%bengali "1963-06-11T0@:00:00Z")
        "+11963-06-19T08:30:06.283185Z" "1985-04-12T23:20:50+01"
        "2016-12-31T24:59:60+01:00" (%nl "1985-04-12T23:20:50Z") "1985-04-12T23:20Z"
        "1985-04-12T23:20:50Ztail" "1985-04-12T23:60:00+00:01" "2020-02-30T00:00:00Z"
        "2021-02-29T00:00:00Z" "0100-02-29T00:00:00Z" "2100-02-29T00:00:00Z"
        "1985-04-12T23:20:50.Z" "1985-04-12T23:20:50,5Z" " 1985-04-12T23:20:50Z"
        "1985-04-12T23:20:50Z " "2022-07-08T00:14:07Z[]" "2022-07-08T00:14:07Z[Europe/London"
        "2022-07-08T00:14:07Z[America/Argentina/ComodRivadaviaX]"
        "2022-07-08T00:14:07Z[Europe/.]" "2022-07-08T00:14:07Z[U-CA=chinese]"
        "2022-07-08T00:14:07Z[Europe/London][Europe/Paris]"
        "2022-07-08T00:14:07Z[u-ca=chinese][Europe/London]"
        "2022-02-30T00:14:07Z[Europe/London]"
        ;; strict profile only: ISO 8601 basic offset, space or no separator
        "2024-10-27T08:00:00+0200" "2024-10-27 08:00:00Z" "2024-10-2708:00:00Z"))

(deftest rfc3339-strict-date-time-suite
  (dolist (s *date-time-valid*)
    (ok (%parses-p #'parse-rfc3339 s :strict t) s))
  (dolist (s *date-time-invalid*)
    (ok (not (%parses-p #'parse-rfc3339 s :strict t)) s)))

(deftest rfc3339-lenient-profile-kept
  ;; Without :STRICT the ISO 8601 basic offset and a space separator still read.
  (ok (= 7200 (zoned-moment-offset-seconds (parse-rfc3339 "2024-10-27T08:00:00+0200"))))
  (ok (= 0 (zoned-moment-offset-seconds (parse-rfc3339 "2024-10-27 08:00:00Z")))))

(deftest rfc3339-suffix-tags
  (multiple-value-bind (zm tags)
      (parse-rfc3339 "2022-07-08T00:14:07Z[Europe/London][u-ca=chinese][!x-foo=bar-baz]"
                     :strict t)
    (ok (string= "Europe/London" (zone-name (zoned-moment-zone zm))))
    (ok (equal '(("u-ca" "chinese" nil) ("x-foo" "bar-baz" t)) tags)))
  (let ((zm (parse-rfc3339 "2022-07-08T00:14:07+01:00[+01:00]")))
    (ok (= 3600 (zone-offset-seconds (zoned-moment-zone zm)))))
  (ok (null (nth-value 1 (parse-rfc3339 "2022-07-08T00:14:07Z")))))

(deftest rfc3339-critical-zone-must-match-offset
  ;; Paris is +02:00 in July: elective suffix keeps the offset, critical one fails.
  (ok (= 3600 (zoned-moment-offset-seconds
               (parse-rfc3339 "2022-07-08T00:14:07+01:00[Europe/Paris]"))))
  (ok (parse-rfc3339 "2022-07-08T00:14:07+02:00[!Europe/Paris]"))
  (ok (signals (parse-rfc3339 "2022-07-08T00:14:07+01:00[!Europe/Paris]")
               'datetime-parse-error)))

(deftest rfc3339-unknown-zone-restart
  (ok (signals (parse-rfc3339 "2022-07-08T00:14:07+01:00[Mars/Olympus_Mons]")
               'zone-not-found))
  (let ((zm (handler-bind ((zone-not-found #'use-offset-zone))
              (parse-rfc3339 "2022-07-08T00:14:07+01:00[Mars/Olympus_Mons]"))))
    (ok (= 3600 (zone-offset-seconds (zoned-moment-zone zm))))))

;;; --- full-time --------------------------------------------------------------

(defparameter *time-valid*
  '("08:30:06Z" "23:20:50.52Z" "08:30:06.283185Z" "08:30:06+00:20" "08:30:06-08:00"
    "12:34:56-00:00" "08:30:06z" "00:59:59.999999999999999Z"
    ;; leap seconds (optional/format-time.json)
    "23:59:60Z" "23:59:60+00:00" "01:29:60+01:30" "23:29:60+23:30" "15:59:60-08:00"
    "00:29:60-23:30"))

(defparameter *time-invalid*
  (list "008:030:006Z" "8:3:6Z" "8:0030:6Z" "08:30:06-8:000" "24:00:00Z" "00:60:00Z"
        "00:00:61Z" "01:02:03+24:00" "01:02:03+00:60" "01:02:03Z+00:30" "08:30:06 PST"
        "01:01:01,1111" "12:00:00" "12:00:00.52" (%bengali "1%:00:00Z") "08:30:06#00:20"
        "ab:cd:ef" "2020-11-28T23:55:45Z" "08:30:06+0130" "08:30:06+01" (%nl "08:30:06Z")
        "24:59:00+01:00" "23:60:00+00:01" "08:30:06.Z" "12:00Z" "08:30:06,5Z" " 08:30:06Z"
        "08:30:06Z " "22:59:60Z" "23:58:60Z" "22:59:60+00:00" "23:58:60+00:00"
        "23:59:60+01:00" "23:59:60+00:30" "23:59:60-01:00" "23:59:60-00:30"))

(deftest rfc3339-full-time-suite
  (dolist (s *time-valid*)
    (ok (%parses-p #'parse-rfc3339-time s) s))
  (dolist (s *time-invalid*)
    (ok (not (%parses-p #'parse-rfc3339-time s)) s)))

(deftest rfc3339-full-time-values
  (multiple-value-bind (tod offset) (parse-rfc3339-time "08:30:06.25-08:00")
    (ok (value= (make-time-of-day 8 30 6 250000000) tod))
    (ok (= -28800 offset)))
  ;; a leap second reads as :59
  (multiple-value-bind (tod offset) (parse-rfc3339-time "01:29:60+01:30")
    (ok (value= (make-time-of-day 1 29 59) tod))
    (ok (= 5400 offset)))
  ;; :LEAP-SECONDS NIL (JSON Schema 2020-12+ `time`) refuses :60 outright
  (dolist (s '("23:59:60Z" "01:29:60+01:30" "15:59:60-08:00"))
    (ok (not (%parses-p #'parse-rfc3339-time s :leap-seconds nil)) s)))

;;; --- durations -------------------------------------------------------------

(defparameter *duration-valid*
  '("P4DT12H30M5S" "P4Y" "PT0S" "P0D" "P1M" "PT1M" "PT36H" "P1DT12H" "P2W"
    "P1Y2M3DT4H5M6S" "P1Y2M3D" "PT1H2M3S" "P1M2D" "PT1H30M" "P10Y10M10DT10H10M10S"
    "P1Y2M" "PT1H2M" "PT1M2S" "P01D"
    "P999999999999999999999999999999999999999999999999999999999999999999999999999999D"))

(defparameter *duration-invalid*
  (list "PT1D" "4DT12H30M5S" "P" "P1YT" "PT" "P2D1Y" "P1D2H" "P2S" "P1Y2W"
        (%bengali "P%Y") "P1" "PT0.5S" " P1D" "P1D " "" "P1Y2D" "PT1H2S" "-P1D"
        "P1D2T3H" "P1e2D" (%nl "P1D") "P1WT1H" "P0Y1W" "PT0,5S" "P-1D"))

(deftest iso-duration-strict-suite
  (dolist (s *duration-valid*)
    (ok (%parses-p #'parse-iso-duration s :strict t) s))
  (dolist (s *duration-invalid*)
    (ok (not (%parses-p #'parse-iso-duration s :strict t)) s)))

(deftest iso-duration-values
  (multiple-value-bind (p d) (parse-iso-duration "P1Y2M3DT4H5M6S" :strict t)
    (ok (value= (make-period :years 1 :months 2 :days 3) p))
    (ok (value= (make-duration 14706) d)))
  (ok (= 14 (period-days (parse-iso-duration "P2W"))))
  (ok (value= (make-duration 129600) (nth-value 1 (parse-iso-duration "PT36H")))))

(deftest iso-duration-lenient
  ;; ISO 8601 beyond RFC 3339 App. A: fractional seconds, a sign, skipped units.
  (ok (value= (make-duration 0 500000000) (nth-value 1 (parse-iso-duration "PT0.5S"))))
  (ok (value= (make-duration 0 500000000) (nth-value 1 (parse-iso-duration "PT0,5S"))))
  (multiple-value-bind (p d) (parse-iso-duration "-P1DT2H")
    (ok (= -1 (period-days p)))
    (ok (value= (make-duration -7200) d)))
  (ok (= 2 (period-days (parse-iso-duration "P1Y2D"))))
  (ok (= 17 (period-days (parse-iso-duration "P2W3D"))))
  (dolist (s (list "P" "PT" "P1YT" "P2D1Y" "PT1D" "P1" "P2S" "P1.5D" (%bengali "P%Y")))
    (ok (signals (parse-iso-duration s) 'datetime-parse-error) s)))

(defun %elapsed-seconds (thunk)
  (let ((t0 (get-internal-real-time)))
    (funcall thunk)
    (/ (- (get-internal-real-time) t0) internal-time-units-per-second 1.0)))

(deftest iso-duration-linear-time
  "#28: an 80 KB input fails fast, strict or not."
  (let ((repeated (with-output-to-string (o)
                    (write-string "PT" o)
                    (dotimes (i 20000) (write-string "1,1S" o))))
        (long-number (concatenate 'string "PT" (make-string 80000 :initial-element #\1) "S")))
    (dolist (s (list repeated long-number))
      (dolist (strict '(t nil))
        (let ((elapsed (%elapsed-seconds
                        (lambda ()
                          (ok (signals (parse-iso-duration s :strict strict)
                                       'datetime-parse-error))))))
          (ok (< elapsed 0.25) (format nil "~,3f s (strict ~a)" elapsed strict)))))))
