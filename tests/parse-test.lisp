(in-package #:datetime-protocol/tests)

;;;; ISO 8601 / RFC 3339 / RFC 7231 parse+print roundtrips.

(deftest parse-print-iso-date
  (ok (value= (make-date 2024 3 15) (parse-iso-date "2024-03-15")))
  (ok (string= "2024-03-15" (print-iso-date (make-date 2024 3 15))))
  (ok (signals (parse-iso-date "2024-03-15X") 'datetime-parse-error))
  (ok (signals (parse-iso-date "2024/03/15") 'datetime-parse-error)))

(deftest parse-print-iso-time
  (ok (value= (make-time-of-day 8 49 37) (parse-iso-time "08:49:37")))
  (ok (string= "08:49:37" (print-iso-time (make-time-of-day 8 49 37))))
  (ok (value= (make-time-of-day 8 49 37 500000000) (parse-iso-time "08:49:37.5")))
  (ok (string= "08:49:37.5" (print-iso-time (make-time-of-day 8 49 37 500000000))))
  (ok (value= (make-time-of-day 8 49 37 123000000) (parse-iso-time "08:49:37.123"))))

(deftest parse-moment-roundtrip
  (let ((m (make-moment (make-date 2024 10 27) (make-time-of-day 8 0 0))))
    (ok (value= m (parse-moment "2024-10-27T08:00:00")))
    (ok (value= m (parse-moment "2024-10-27 08:00:00")))))

(deftest parse-print-rfc3339-utc
  (let ((zm (parse-rfc3339 "2024-10-27T08:00:00Z")))
    (ok (value= (make-date 2024 10 27) (zoned-moment-date zm)))
    (ok (= 0 (zoned-moment-offset-seconds zm)))
    (ok (string= "2024-10-27T08:00:00Z" (print-rfc3339 zm)))))

(deftest parse-print-rfc3339-offset
  (let ((zm (parse-rfc3339 "2024-10-27T08:00:00-04:00")))
    (ok (= -14400 (zoned-moment-offset-seconds zm)))
    (ok (string= "2024-10-27T08:00:00-04:00" (print-rfc3339 zm)))))

(deftest parse-rfc3339-basic-offset-no-colon
  (let ((zm (parse-rfc3339 "2024-10-27T08:00:00+0200")))
    (ok (= 7200 (zoned-moment-offset-seconds zm)))))

(deftest parse-rfc3339-fraction-and-offset
  (let ((zm (parse-rfc3339 "2024-10-27T08:00:00.250Z")))
    (ok (= 250000000 (time-of-day-nano (zoned-moment-time zm))))))

(deftest print-rfc3339-instant-roundtrip
  (let* ((i (make-instant 1730016000))
         (printed (print-rfc3339 i))
         (zm (parse-rfc3339 printed)))
    (ok (value= i (zoned-moment-to-instant zm)))))

(deftest print-rfc3339-fraction-digits
  (let ((i (make-instant 1795262401 250000000)))
    (ok (string= "2026-11-21T12:00:01.25Z" (print-rfc3339 i)))
    (ok (string= "2026-11-21T12:00:01.250Z" (print-rfc3339 i :fraction-digits 3)))
    (ok (string= "2026-11-21T12:00:01.2Z" (print-rfc3339 i :fraction-digits 1)))
    (ok (string= "2026-11-21T12:00:01Z" (print-rfc3339 i :fraction-digits 0)))
    (ok (string= "2026-11-21T12:00:01.000Z"
                 (print-rfc3339 (make-instant 1795262401) :fraction-digits 3)))
    (ok (string= "2026-11-21T14:00:01.250+02:00"
                 (print-rfc3339 (parse-rfc3339 "2026-11-21T14:00:01.25+02:00")
                                :fraction-digits 3)))))

(deftest local-offset-zone-prints-an-offset
  (let* ((i (make-instant 1795262401))
         (zone (local-offset-zone i))
         (offset (zone-offset-for-instant zone i))
         (text (print-rfc3339 (instant-in-zone i zone))))
    (ok (zerop (mod offset 60)))
    (ok (<= (* -18 3600) offset (* 18 3600)))
    (ok (value= i (zoned-moment-to-instant (parse-rfc3339 text))) text)))

(deftest parse-rfc3339-invalid-signals
  (ok (signals (parse-rfc3339 "2024-10-27T08:00:00") 'datetime-parse-error))
  (ok (signals (parse-rfc3339 "not-a-date") 'datetime-parse-error)))

(deftest parse-rfc3339-rejects-bad-fields
  ;; JSON-Schema-Test-Suite format date-time cases (datetime-protocol#19).
  (dolist (bad '("1990-02-31T15:59:59.123-08:00" "2020-02-30T00:00:00Z"
                 "2021-02-29T00:00:00Z" "0100-02-29T00:00:00Z" "2100-02-29T00:00:00Z"
                 "1998-13-01T00:00:00Z" "2024-00-15T00:00:00Z" "2024-01-00T00:00:00Z"
                 "1990-12-31T15:59:59-24:00" "1990-12-31T15:60:00Z"
                 "1990-12-31T10:00:00+10:60" "1990-12-31T24:00:00Z"
                 "1998-12-31T23:58:60Z" "1998-12-31T22:59:60Z"
                 "1985-04-12T23:20:50.Z" "2024-+1-01T00:00:00Z"
                 #.(format nil "1963-06-1~cT00:00:00Z" (code-char #x09EA))
                 #.(format nil "1963-06-11T0~c:00:00Z" (code-char #x09EA))))
    (ok (signals (parse-rfc3339 bad) 'datetime-parse-error) bad)))

(deftest parse-rfc3339-leap-second
  ;; Valid only at 23:59:60 UTC; reads as 23:59:59 of the same instant.
  (ok (value= (zoned-moment-to-instant (parse-rfc3339 "1998-12-31T23:59:59Z"))
              (zoned-moment-to-instant (parse-rfc3339 "1998-12-31T23:59:60Z"))))
  (ok (parse-rfc3339 "1998-12-31T15:59:60.123-08:00"))
  (ok (signals (parse-moment "1998-12-31T23:59:60") 'datetime-parse-error)))

(deftest parse-iso-date-time-ranges
  (ok (value= (make-date 2024 2 29) (parse-iso-date "2024-02-29")))
  (ok (value= (make-date 2000 2 29) (parse-iso-date "2000-02-29")))
  (dolist (bad '("2021-02-29" "2020-04-31" "2020-12-32" "1998-13-01" "2024-01-00"))
    (ok (signals (parse-iso-date bad) 'datetime-parse-error) bad))
  (dolist (bad '("24:00:00" "00:60:00" "00:00:60" "08:30:06."))
    (ok (signals (parse-iso-time bad) 'datetime-parse-error) bad)))

(deftest print-parse-http-date-roundtrip
  ;; RFC 7231 example date, 1994-11-06 is a Sunday.
  (let ((i (zoned-moment-to-instant
            (moment-in-zone (make-moment (make-date 1994 11 6) (make-time-of-day 8 49 37)) +utc+))))
    (ok (string= "Sun, 06 Nov 1994 08:49:37 GMT" (print-http-date i)))
    (ok (value= i (parse-http-date "Sun, 06 Nov 1994 08:49:37 GMT"))))
  (dolist (s (list "Thu, 01 Jan 1970 00:00:00 GMT" "Tue, 29 Feb 2000 23:59:59 GMT"
                   "Fri, 31 Dec 9999 23:59:59 GMT" "Mon, 23 Nov 2026 21:04:05 GMT"))
    (ok (string= s (print-http-date (parse-http-date s))) s)))

(defparameter *bad-http-dates*
  (list "Sun, 06 Nov 1994 08:49:37 PST" "Sun, 06 Nov 1994 08:49:37 +0500"
        "Sun, 06 Nov 1994 08:49:37" "Sun, 06 Nov 1994 08:49:37 GMT "
        "Sun, 31 Feb 1994 08:49:37 GMT" "Sun, 00 Nov 1994 08:49:37 GMT"
        "Xyz, 06 Nov 1994 08:49:37 GMT" "Mon, 06 Nov 1994 08:49:37 GMT"
        "Sun, 06 Nov 1994 08:49:37junk GMT" "06 Nov 1994 08:49:37 GMT"
        "Sun, +6 Nov -1994 08:49:37 GMT" "Sun, 6 Nov 1994 08:49:37 GMT"
        "Sun, 06 Nov 94 08:49:37 GMT" "Sun, 06 Nov 01994 08:49:37 GMT"
        "Sun, 06 Xyz 1994 08:49:37 GMT" "Sun, 06 Nov 1994 24:00:00 GMT"
        "Sun, 06 Nov 1994 08:60:00 GMT" "Sun, 06 Nov 1994 8:49:37 GMT"
        "Sun,  06 Nov 1994 08:49:37 GMT" ""
        (concatenate 'string "Sun, " (string (code-char #x666)) (string (code-char #x666))
                     " Nov 1994 08:49:37 GMT")
        "Sun, 06 Nov 12345678901234567890123 08:49:37 GMT")
  "#29: each signals DATETIME-PARSE-ERROR (RFC 9110 IMF-fixdate only).")

(deftest parse-http-date-rejects-malformed
  (dolist (s *bad-http-dates*)
    (ok (signals (parse-http-date s) 'datetime-parse-error) s)))
