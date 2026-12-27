(in-package #:datetime-protocol/tests)

(deftest resolve-zone-id-unknown-signals
  ;; tzdata's CANONICAL-ZONE-ID echoes unknown ids; RESOLVE-ZONE-ID must not.
  (ok (signals (resolve-zone-id "Mars/Olympus_Mons") 'zone-not-found)))

;;;; Timezone protocol. +UTC+ / fixed-offset zones are always exercised;
;;;; named-zone / DST gap-overlap tests are skipped when cl-stack-tzdata is
;;;; not loaded in this image (it is a soft dependency of datetime-protocol).

(deftest utc-is-fixed-offset-zero
  (ok (zone-id-p +utc+))
  (ok (= 0 (zone-offset-for-instant +utc+ (make-instant 0)))))

(deftest fixed-offset-zone-roundtrip
  (let* ((zone (make-fixed-offset-zone -18000)) ; -05:00
         (m (make-moment (make-date 2024 6 1) (make-time-of-day 12 0 0)))
         (zm (moment-in-zone m zone)))
    (ok (= -18000 (zoned-moment-offset-seconds zm)))
    (ok (value= m (zoned-moment-moment zm)))
    (let ((back (instant-in-zone (zoned-moment-to-instant zm) zone)))
      (ok (value= m (zoned-moment-moment back))))))

(deftest instant-in-zone-utc
  (let* ((i (make-instant 1000000000))
         (zm (instant-in-zone i +utc+)))
    (ok (= 0 (zoned-moment-offset-seconds zm)))
    (ok (value= i (zoned-moment-to-instant zm)))))

(deftest minimal-repository-without-tzdata
  ;; Independent of whether tzdata happens to be loaded in this image: a
  ;; fresh MINIMAL-TZ-REPOSITORY always resolves "UTC" and rejects others.
  ;; REPOSITORY-RESOLVE-ID is an internal protocol generic (not exported);
  ;; this white-box test reaches it via the home package.
  (let ((repo (make-instance 'datetime-protocol::minimal-tz-repository)))
    (ok (string= "UTC" (datetime-protocol::repository-resolve-id repo "UTC")))
    (ok (signals (datetime-protocol::repository-resolve-id repo "America/New_York") 'zone-not-found))))

(deftest zone-not-found-without-tzdata-name
  (unless (tzdata-available-p)
    (ok (signals (resolve-zone-id "America/New_York") 'zone-not-found))))

;;; --- named-zone / DST tests: only meaningful when cl-stack-tzdata is loaded ---

(deftest named-zone-offset-new-york-winter
  (when (tzdata-available-p)
    (let ((zone (resolve-zone-id "America/New_York")))
      ;; 2024-01-15 is EST (UTC-5), not DST.
      (ok (= -18000 (zone-offset-for-instant
                      zone (zoned-moment-to-instant
                            (moment-in-zone (make-moment (make-date 2024 1 15) (make-time-of-day 12 0 0))
                                             +utc+))))))))

(deftest named-zone-offset-new-york-summer
  (when (tzdata-available-p)
    (let ((zone (resolve-zone-id "America/New_York")))
      ;; 2024-07-15 is EDT (UTC-4).
      (ok (= -14400 (zone-offset-for-instant
                      zone (zoned-moment-to-instant
                            (moment-in-zone (make-moment (make-date 2024 7 15) (make-time-of-day 12 0 0))
                                             +utc+))))))))

(deftest dst-spring-forward-gap
  (when (tzdata-available-p)
    ;; America/New_York: 2024-03-10 02:30 local does not exist (clocks jump
    ;; from 02:00 EST straight to 03:00 EDT). The result is normalised: its
    ;; fields agree with the zone at its instant.
    (let* ((zone (resolve-zone-id "America/New_York"))
           (m (make-moment (make-date 2024 3 10) (make-time-of-day 2 30 0))))
      (ok (eq :gap (zone-local-info zone m)))
      (ok (signals (moment-in-zone m zone :on-gap :strict) 'nonexistent-local-time))
      ;; :earlier = offset before the gap (java.time, zoneinfo fold=0): 03:30 EDT.
      (ok (string= "2024-03-10T03:30:00-04:00"
                   (print-rfc3339 (moment-in-zone m zone :on-gap :earlier))))
      ;; :later = offset after the gap (zoneinfo fold=1): 01:30 EST.
      (ok (string= "2024-03-10T01:30:00-05:00"
                   (print-rfc3339 (moment-in-zone m zone :on-gap :later))))
      ;; Default = :earlier.
      (ok (string= "2024-03-10T03:30:00-04:00" (print-rfc3339 (moment-in-zone m zone)))))))

(deftest dst-gap-result-round-trips
  "#30: a gap result agrees with its zone, so later operations keep it."
  (when (tzdata-available-p)
    (let* ((ny (resolve-zone-id "America/New_York"))
           (zm (moment-in-zone (parse-moment "2026-03-08T02:30:00") ny))
           (day-before (moment-in-zone (parse-moment "2026-03-07T02:30:00") ny)))
      (ok (string= "2026-03-08T03:30:00-04:00" (print-rfc3339 zm)))
      (ok (string= (print-rfc3339 zm)
                   (print-rfc3339 (instant-in-zone (zoned-moment-to-instant zm) ny))))
      (let ((next (+ day-before (days 1))))
        (ok (string= "2026-03-08T03:30:00-04:00" (print-rfc3339 next)))
        (ok (string= "2026-03-08T03:30:00-04:00" (print-rfc3339 (+ next (seconds 0))))))
      (ok (string= "2026-03-08T03:30:00-04:00"
                   (print-rfc3339 (with-fields day-before :day 8)))))))

(defparameter *zone-gap-gold*
  (with-open-file (in (merge-pathnames "data/tests/zone-gap-gold.sexp"
                                       (asdf:system-source-directory "datetime-protocol")))
    (let ((*read-eval* nil))
      (getf (read in) :cases)))
  "java.time ZonedDateTime.of results for gaps, overlaps and a normal time;
scripts/GenerateZoneGapGold.java, cross-checked by check_zone_gap_gold.py.")

(deftest zone-gap-overlap-java-gold
  (when (tzdata-available-p)
    (dolist (c *zone-gap-gold*)
      (destructuring-bind (&key zone local kind result epoch) c
        (let ((zm (moment-in-zone (parse-moment local) (resolve-zone-id zone))))
          (ok (and (= epoch (instant-seconds (zoned-moment-to-instant zm)))
                   (string= result (print-rfc3339 zm)))
              (format nil "~a ~a (~(~a~)): java ~a, got ~a"
                      zone local kind result (print-rfc3339 zm))))))))

(defparameter *skipped-date-gold*
  (with-open-file (in (merge-pathnames "data/tests/skipped-date-gold.sexp"
                                       (asdf:system-source-directory "datetime-protocol")))
    (let ((*read-eval* nil))
      (read in)))
  "Every date a zone left out (:SKIPPED), and dates whose midnight falls into a
gap but which have a later time (:KEPT), from java.time;
scripts/GenerateSkippedDateGold.java, cross-checked by check_skipped_date_gold.py.")

(deftest local-date-exists-samoa
  "#21: Samoa went from 29 to 31 December 2011."
  (ok (local-date-exists-p (make-date 2011 12 30) +utc+))
  (ok (local-date-exists-p (make-date 2011 12 30) (make-fixed-offset-zone (* 14 3600))))
  (when (tzdata-available-p)
    (let ((apia (resolve-zone-id "Pacific/Apia")))
      (ok (not (local-date-exists-p (make-date 2011 12 30) apia)))
      (ok (local-date-exists-p (make-date 2011 12 29) apia))
      (ok (local-date-exists-p (make-date 2011 12 31) apia)))
    ;; Next door, the date was an ordinary Friday.
    (ok (local-date-exists-p (make-date 2011 12 30) (resolve-zone-id "Pacific/Pago_Pago")))
    ;; A date that happened twice exists: Kwajalein, 30 September 1969.
    (ok (local-date-exists-p (make-date 1969 9 30) (resolve-zone-id "Pacific/Kwajalein")))))

(deftest local-date-exists-java-gold
  (when (tzdata-available-p)
    (flet ((exists-p (zone date)
             (local-date-exists-p date (resolve-zone-id zone))))
      (loop for (zone text) in (getf *skipped-date-gold* :skipped)
            for date = (parse-iso-date text)
            do (ok (and (exists-p zone (- date (days 1)))
                        (not (exists-p zone date))
                        (exists-p zone (+ date (days 1))))
                   (format nil "~a skipped ~a, and only that day" zone text)))
      (loop for (zone text) in (getf *skipped-date-gold* :kept)
            do (ok (exists-p zone (parse-iso-date text))
                   (format nil "~a had a part of ~a" zone text))))))

(deftest dst-fall-back-overlap
  (when (tzdata-available-p)
    ;; America/New_York: 2024-11-03 01:30 local happens twice (EDT then EST).
    (let* ((zone (resolve-zone-id "America/New_York"))
           (m (make-moment (make-date 2024 11 3) (make-time-of-day 1 30 0))))
      (ok (eq :overlap (zone-local-info zone m)))
      (ok (signals (moment-in-zone m zone :on-overlap :strict) 'ambiguous-local-time))
      (ok (= -14400 (zoned-moment-offset-seconds (moment-in-zone m zone :on-overlap :earlier))))
      (ok (= -18000 (zoned-moment-offset-seconds (moment-in-zone m zone :on-overlap :later)))))))

(deftest named-zone-alias-resolution
  (when (tzdata-available-p)
    ;; "US/Eastern" is a historical alias for "America/New_York".
    (let ((zone (resolve-zone-id "US/Eastern")))
      (ok (string= "America/New_York" (zone-name zone))))))

(deftest zoned-moment-arithmetic-across-dst
  (when (tzdata-available-p)
    (let* ((zone (resolve-zone-id "America/New_York"))
           (before (moment-in-zone (make-moment (make-date 2024 3 9) (make-time-of-day 12 0 0)) zone)))
      ;; Adding 1 day (a PERIOD) re-resolves wall-clock time in the zone,
      ;; landing on the same 12:00 local time even though DST changed.
      (let ((after (+ before (days 1))))
        (ok (value= (make-date 2024 3 10) (zoned-moment-date after)))
        (ok (value= (make-time-of-day 12 0 0) (zoned-moment-time after)))
        (ok (= -14400 (zoned-moment-offset-seconds after))))
      ;; Adding a 24h DURATION instead tracks the exact instant, so wall-clock
      ;; time shifts by the 1-hour DST jump.
      (let ((after (+ before (hours 24))))
        (ok (value= (make-time-of-day 13 0 0) (zoned-moment-time after)))))))
