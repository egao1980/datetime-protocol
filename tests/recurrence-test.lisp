(in-package #:datetime-protocol/tests)

;;;; Date-level recurrence + EVENT-SCHEDULE (solar / computus).

(defun %d (y m d) (make-date y m d))

(defun %dates= (a b)
  (and (= (length a) (length b)) (every #'value= a b)))

;;; --- constructors / RFC 5545 ---------------------------------------------

(deftest daily-count
  (let* ((s (daily :from (%d 2024 1 1) :count 5))
         (got (occurrences s)))
    (ok (= 5 (length got)))
    (ok (value= (%d 2024 1 1) (first got)))
    (ok (value= (%d 2024 1 5) (car (last got))))
    (ok (occurrence-p s (%d 2024 1 3)))
    (ng (occurrence-p s (%d 2023 12 31)))))

(deftest weekly-mo-we-interval-2
  "FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,WE — DTSTART included (RFC, not dateutil)."
  (let* ((start (%d 2024 1 1))                         ; Monday
         (s (weekly :on '(:monday :wednesday) :every 2 :from start))
         (got (occurrences s :to (%d 2024 1 22))))
    (ok (%dates= (list (%d 2024 1 1) (%d 2024 1 3)
                       (%d 2024 1 15) (%d 2024 1 17))
                 got))))

(deftest weekly-dtstart-wednesday-skips-prior-monday
  (let* ((s (weekly :on '(:monday :wednesday) :from (%d 2024 1 3)))
         (got (occurrences s :count 3)))
    (ok (value= (%d 2024 1 3) (first got)))
    (ok (value= (%d 2024 1 8) (second got)))
    (ng (occurrence-p s (%d 2024 1 1)))))

(deftest monthly-last-friday
  (let* ((s (monthly :on '(:nth -1 :friday) :from (%d 2024 1 1)))
         (got (occurrences s :count 3)))
    (ok (value= (%d 2024 1 26) (first got)))
    (ok (value= (%d 2024 2 23) (second got)))
    (ok (value= (%d 2024 3 29) (third got)))))

(deftest yearly-thanksgiving
  "4th Thursday of November."
  (let ((s (yearly :on '(:month 11 :weekday :thursday :nth 4)
                   :from (%d 2023 1 1))))
    (ok (value= (%d 2023 11 23) (next-occurrence s (%d 2023 1 1) :inclusive t)))
    (ok (value= (%d 2024 11 28) (next-occurrence s (%d 2024 1 1) :inclusive t)))
    (ok (occurrence-p s (%d 2024 11 28)))
    (ng (occurrence-p s (%d 2024 11 21)))))

(deftest yearly-byday-is-nth-of-year
  "FREQ=YEARLY;BYDAY=2FR = 2nd Friday of the year (errata 3779), not of DTSTART's month."
  (let ((from-jan (parse-rrule "FREQ=YEARLY;BYDAY=2FR" :from (%d 2024 1 1)))
        (from-aug (parse-rrule "FREQ=YEARLY;BYDAY=2FR" :from (%d 2024 8 1))))
    (ok (value= (%d 2024 1 12) (next-occurrence from-jan (%d 2024 1 1) :inclusive t)))
    (ok (occurrence-p from-jan (%d 2024 1 12)))
    (ng (occurrence-p from-aug (%d 2024 8 9)))
    (ok (value= (%d 2025 1 10) (next-occurrence from-aug (%d 2024 8 1) :inclusive t)))))

(deftest parse-rrule-roundtrip
  (let* ((text "FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,WE")
         (s (parse-rrule text :from (%d 2024 1 1))))
    (ok (string= text (print-rrule s)))
    (ok (%dates= (occurrences s :count 4)
                 (occurrences (parse-rrule (print-rrule s) :from (%d 2024 1 1))
                              :count 4)))))

(deftest print-rrule-constructor-counts
  (let ((start (%d 2026 1 1)))
    (dolist (constructor (list #'daily #'weekly #'monthly #'yearly))
      (let ((empty (funcall constructor :from start :count 0)))
        (ok (null (occurrences empty)))
        (ok (signals (print-rrule empty) 'datetime-arithmetic-error)))
      (let* ((rule (funcall constructor :from start :count 2))
             (text (print-rrule rule))
             (parsed (parse-rrule text :from start)))
        (ok (string= text (print-rrule parsed)))
        (ok (%dates= (occurrences rule) (occurrences parsed :count 3)))))))

(deftest parse-rrule-dtstart-block
  (let ((s (parse-rrule (format nil "DTSTART:20240101~%RRULE:FREQ=DAILY;COUNT=3"))))
    (ok (value= (%d 2024 1 1) (schedule-origin s)))
    (ok (= 3 (length (occurrences s))))))

(deftest parse-rrule-count-xor-until
  (ok (signals (parse-rrule "FREQ=DAILY;COUNT=3;UNTIL=20240110"
                            :from (%d 2024 1 1))
               'datetime-arithmetic-error))
  (ok (signals (daily :from (%d 2024 1 1) :count 3 :until (%d 2024 1 10))
               'datetime-arithmetic-error)))

(deftest parse-rrule-unsupported-hourly
  (ok (signals (parse-rrule "FREQ=HOURLY" :from (%d 2024 1 1))
               'unsupported-recurrence))
  (ok (signals (parse-rrule "FREQ=DAILY;BYHOUR=9" :from (%d 2024 1 1))
               'unsupported-recurrence)))

(deftest unbounded-schedule-signals
  (ok (signals (occurrences (daily :from (%d 2024 1 1)))
               'unbounded-schedule)))

(deftest query-window-half-open
  (let ((s (daily :from (%d 2024 1 1))))
    (ok (%dates= (list (%d 2024 1 1) (%d 2024 1 2))
                 (occurrences s :from (%d 2024 1 1) :to (%d 2024 1 3))))))

(deftest rule-count-from-dtstart
  "COUNT is from DTSTART; query :count is N in the window."
  (let ((s (daily :from (%d 2024 1 1) :count 5)))
    (ok (%dates= (list (%d 2024 1 4) (%d 2024 1 5))
                 (occurrences s :from (%d 2024 1 4))))))

(deftest query-count-zero
  (let* ((start (%d 2026 1 1))
         (end (%d 2026 1 4))
         (r (daily :from start)))
    (dolist (s (list r (date-set start) (schedule-union r)))
      (let ((calls 0))
        (map-occurrences (lambda (d) (declare (ignore d)) (incf calls))
                         s :to end :count 0)
        (ok (zerop calls)))
      (ok (null (occurrences s :count 0)))
      (ok (%dates= (list start) (occurrences s :to end :count 1))))))

(deftest rule-count-must-be-positive
  "#27: COUNT=0 or below never ended the walk."
  (let ((d0 (%d 2026 1 1)))
    (ok (signals (parse-rrule "FREQ=DAILY;COUNT=0" :from d0) 'datetime-parse-error))
    (ok (signals (parse-rrule "FREQ=DAILY;COUNT=-1" :from d0) 'datetime-parse-error))
    (ok (null (occurrences (daily :from d0 :count 0))))
    (ok (null (occurrences (monthly :from d0 :count 0) :to (%d 2027 1 1))))
    (ok (signals (daily :from d0 :count -1) 'type-error))))

(defparameter *bad-rrules*
  (list "FREQ=DAILY;INTERVAL=abc" "FREQ=DAILY;INTERVAL=0" "FREQ=DAILY;INTERVAL=-2"
        "FREQ=DAILY;COUNT=abc" "FREQ=DAILY;COUNT=+3" "FREQ=DAILY;COUNT=1234567890123"
        "FREQ=MONTHLY;BYDAY=+MO" "FREQ=MONTHLY;BYDAY=0MO" "FREQ=MONTHLY;BYDAY=6MO"
        "FREQ=YEARLY;BYDAY=54MO" "FREQ=MONTHLY;BYDAY=XX"
        (format nil "DTSTART 20260101~%RRULE:FREQ=DAILY;COUNT=2")
        "FREQ=YEARLY;BYMONTH=13;BYMONTHDAY=1;COUNT=2" "FREQ=YEARLY;BYMONTH=0"
        "FREQ=MONTHLY;BYMONTHDAY=0" "FREQ=MONTHLY;BYMONTHDAY=32" "FREQ=MONTHLY;BYMONTHDAY=-32"
        "FREQ=MONTHLY;BYMONTHDAY=1;BYSETPOS=0" "FREQ=MONTHLY;BYMONTHDAY=1,"
        "FREQ=DAILY;UNTIL=garbage" "FREQ=DAILY;UNTIL=20261350" "FREQ=DAILY;UNTIL=2026010"
        "FREQ=DAILY;UNTIL=20260101T250000Z" "FREQ=DAILY;DTSTART=20260231"
        (format nil "DTSTART:20260231~%RRULE:FREQ=DAILY;COUNT=2")
        "FREQ=DAILY;WKST=XX")
  "#31: each signals DATETIME-PARSE-ERROR.")

(deftest parse-rrule-rejects-bad-fields
  (dolist (s *bad-rrules*)
    (ok (signals (parse-rrule s :from (%d 2026 1 1)) 'datetime-parse-error) s)))

(deftest parse-rrule-duplicate-by-values
  (ok (%dates= (list (%d 2026 1 1) (%d 2026 2 1) (%d 2026 3 1))
               (occurrences (parse-rrule "FREQ=MONTHLY;BYMONTHDAY=1,1,1;COUNT=3"
                                         :from (%d 2026 1 1)))))
  (ok (string= "FREQ=DAILY;UNTIL=20260110"
               (print-rrule (parse-rrule "FREQ=DAILY;UNTIL=20260110T120000Z"
                                         :from (%d 2026 1 1))))))

;;; --- combinators ---------------------------------------------------------

(deftest schedule-union-and-except
  (let* ((a (date-set (%d 2024 1 1) (%d 2024 1 3) (%d 2024 1 5)))
         (b (date-set (%d 2024 1 3) (%d 2024 1 7)))
         (u (schedule-union a b))
         (e (schedule-except a b)))
    (ok (%dates= (list (%d 2024 1 1) (%d 2024 1 3) (%d 2024 1 5) (%d 2024 1 7))
                 (occurrences u :from (%d 2024 1 1) :to (%d 2024 1 10))))
    (ok (%dates= (list (%d 2024 1 1) (%d 2024 1 5))
                 (occurrences e :from (%d 2024 1 1) :to (%d 2024 1 10))))))

(deftest exclusions-honor-rule-count
  (let* ((a (%d 2026 1 1)) (b (%d 2026 1 2)) (c (%d 2026 1 3))
         (d (%d 2026 1 4)) (all (daily :from a))
         (once (daily :from a :count 1))
         (s (schedule-except all once)))
    (ok (occurrence-p once b) "standalone membership still ignores COUNT")
    (ok (%dates= (list b c) (occurrences s :to d)))
    (ok (%dates= (list b c) (occurrences s :from b :to d)))
    (ok (%dates= (occurrences (schedule-except all (date-set a)) :count 2)
                 (occurrences s :count 2)))))

(deftest offset-schedule-good-friday
  (let ((gf (offset-schedule (event-schedule :computus :easter-western) -2)))
    (ok (value= (%d 2024 3 29) (next-occurrence gf (%d 2024 1 1) :inclusive t)))
    (ok (occurrence-p gf (%d 2024 3 29)))
    (ng (occurrence-p gf (%d 2024 3 31)))))

(deftest annual-date-as-schedule
  (let ((ad (make-annual-date 2 29)))
    (ok (occurrence-p ad (%d 2024 2 29)))
    (ok (%dates= (list (%d 2024 2 29) (%d 2028 2 29))
                 (occurrences ad :from (%d 2024 1 1) :to (%d 2029 1 1))))))

(deftest register-event-extension
  (unwind-protect
       (progn
         (register-event :solstice
                         (lambda (source &key)
                           (declare (ignore source))
                           (yearly :on '(:month 6 :day 21)))
                         :source t)
         (let ((s (event-schedule t :solstice)))
           (ok (occurrence-p s (%d 2024 6 21)))))
    (remhash (cons t :solstice) datetime-protocol::*event-schedule-registry*)))

(deftest unknown-event-signals
  (ok (signals (event-schedule t :not-a-real-event) 'unknown-event)))

(deftest predicate-schedule-next
  (let ((s (predicate-schedule (lambda (d) (cl:= 5 (date-day-of-week d))))))
    (ok (value= (%d 2024 1 5) (next-occurrence s (%d 2024 1 1) :inclusive t)))
    (ok (occurrence-p s (%d 2024 1 5)))))

;;; --- solar / ritual ------------------------------------------------------

(deftest tokyo-sunrise-sunset-schedule
  (let* ((rise (event-schedule +tokyo+ :sunrise))
         (set (event-schedule +tokyo+ :sunset))
         (d (%d 2026 3 20))
         (sr (next-occurrence rise d :inclusive t))
         (ss (next-occurrence set d :inclusive t)))
    (ok (momentp sr))
    (ok (momentp ss))
    (ok (value= d (occurrence-date sr)))
    (ok (value= d (occurrence-date ss)))
    (ok (occurrence-p rise d))
    (ok (< (time-of-day-nanos-of-day (moment-time sr))
           (time-of-day-nanos-of-day (moment-time ss))))
    (let ((delhi (next-occurrence (event-schedule +delhi+ :sunrise) d :inclusive t)))
      (ng (= (time-of-day-nanos-of-day (moment-time sr))
             (time-of-day-nanos-of-day (moment-time delhi)))))))

(deftest solar-window-yields-moments
  (let* ((s (event-schedule +tokyo+ :sunset))
         (got (occurrences s :from (%d 2026 3 20) :to (%d 2026 3 23))))
    (ok (= 3 (length got)))
    (ok (every #'momentp got))
    (ok (equal (list 20 21 22)
               (mapcar (lambda (m) (date-day (occurrence-date m))) got)))))

(deftest dawn-dusk-depression
  (let* ((d (%d 2026 3 20))
         (civil (next-occurrence (event-schedule +tokyo+ :dawn) d :inclusive t))
         (naut (next-occurrence (event-schedule +tokyo+ :dawn :depression 12d0)
                                d :inclusive t))
         (dusk (next-occurrence (event-schedule +tokyo+ :dusk) d :inclusive t)))
    (ok (momentp civil))
    (ok (momentp naut))
    (ok (< (time-of-day-nanos-of-day (moment-time naut))
           (time-of-day-nanos-of-day (moment-time civil))))
    (ok (< (time-of-day-nanos-of-day (moment-time civil))
           (time-of-day-nanos-of-day (moment-time dusk))))))

(deftest polar-night-skipped
  (let* ((arctic (location 78.2d0 15.6d0 :zone 1 :name "Longyearbyen"))
         (s (event-schedule arctic :sunrise))
         (midwinter (%d 2026 1 15)))
    (ng (occurrence-p s midwinter))
    (ok (null (sunrise (date-rd midwinter) arctic)))
    (let ((next (next-occurrence s midwinter :inclusive t)))
      (ok next)
      (ok (momentp next))
      (ok (> (date-rd (occurrence-date next)) (date-rd midwinter))))))

(deftest midday-and-ritual-solar
  (let ((d (%d 2026 3 20)))
    (ok (momentp (next-occurrence (event-schedule +tokyo+ :midday) d :inclusive t)))
    (ok (momentp (next-occurrence (event-schedule +jerusalem+ :jewish-sunset)
                                  d :inclusive t)))
    (ok (momentp (next-occurrence (event-schedule +jerusalem+ :jewish-nightfall)
                                  d :inclusive t)))
    (ok (momentp (next-occurrence (event-schedule +mecca+ :islamic-maghrib)
                                  d :inclusive t)))
    (ok (momentp (next-occurrence (event-schedule +mecca+ :islamic-fajr)
                                  d :inclusive t)))
    (ok (momentp (next-occurrence (event-schedule +mecca+ :islamic-isha)
                                  d :inclusive t)))
    (let ((fajr (next-occurrence (event-schedule +mecca+ :islamic-fajr) d :inclusive t))
          (maghrib (next-occurrence (event-schedule +mecca+ :islamic-maghrib)
                                    d :inclusive t)))
      (ok (< (time-of-day-nanos-of-day (moment-time fajr))
             (time-of-day-nanos-of-day (moment-time maghrib)))))))

(deftest previous-sunset
  (let* ((s (event-schedule +tokyo+ :sunset))
         (d (%d 2026 3 20))
         (prev (previous-occurrence s d :inclusive t)))
    (ok (momentp prev))
    (ok (value= d (occurrence-date prev)))
    (ok (value= (%d 2026 3 19)
                (occurrence-date (previous-occurrence s d))))))

;;; --- computus / civil events ---------------------------------------------

(deftest easter-and-equinox-schedules
  (ok (value= (%d 2024 3 31)
              (next-occurrence (event-schedule :computus :easter-western)
                               (%d 2024 1 1) :inclusive t)))
  (ok (value= (%d 2024 5 5)
              (next-occurrence (event-schedule :computus :easter-orthodox)
                               (%d 2024 1 1) :inclusive t)))
  (ok (value= (%d 2024 3 20)
              (next-occurrence (event-schedule +tokyo+ :spring-equinox)
                               (%d 2024 1 1) :inclusive t)))
  (ok (value= (%d 2024 4 4)
              (next-occurrence (event-schedule +beijing+ :qingming)
                               (%d 2024 1 1) :inclusive t)))
  (ok (value= (%d 2024 2 10)
              (next-occurrence (event-schedule +beijing+ :chinese-new-year)
                               (%d 2024 1 1) :inclusive t))))

(deftest hebrew-islamic-schedules
  (ok (value= (%d 2024 10 3)
              (next-occurrence (event-schedule :computus :rosh-hashanah)
                               (%d 2024 1 1) :inclusive t)))
  (ok (value= (%d 2024 4 23)
              (next-occurrence (event-schedule :computus :passover)
                               (%d 2024 1 1) :inclusive t)))
  (ok (value= (eid-al-fitr 2024)
              (next-occurrence (event-schedule :computus :eid-al-fitr)
                               (%d 2024 1 1) :inclusive t)))
  (ok (value= (%d 2024 1 1)
              (next-occurrence (event-schedule t :new-year)
                               (%d 2024 1 1) :inclusive t))))

;;; --- #16: NEXT-OCCURRENCE past 400 days (gold: python-dateutil rrule.after) --

(deftest next-occurrence-multi-year
  (testing "biennial"
    (let ((s (yearly :every 2 :from (%d 2024 1 1))))
      (ok (value= (%d 2026 1 1) (next-occurrence s (%d 2024 1 1))))))
  (testing "monthly every 18, day 31"
    (let ((s (monthly :on 31 :every 18 :from (%d 2024 1 31))))
      (ok (value= (%d 2025 7 31) (next-occurrence s (%d 2024 2 1))))))
  (testing "weekly every 60"
    (let ((s (weekly :on :monday :every 60 :from (%d 2024 1 1))))
      (ok (value= (%d 2025 2 24) (next-occurrence s (%d 2024 1 1)))))))

(deftest next-occurrence-leap-day
  (let ((s (yearly :on '(:month 2 :day 29) :from (%d 2024 2 29)))
        (s2096 (yearly :on '(:month 2 :day 29) :from (%d 2096 2 29))))
    (ok (value= (%d 2028 2 29) (next-occurrence s (%d 2024 3 1))))
    (ok (value= (%d 2104 2 29) (next-occurrence s2096 (%d 2096 3 1))) "2100 is not leap")))

(deftest next-occurrence-exhausted-and-empty
  (ok (null (next-occurrence (yearly :every 2 :count 2 :from (%d 2024 1 1)) (%d 2026 1 1)))
      "COUNT exhausted")
  (ok (null (next-occurrence (yearly :every 2 :until (%d 2027 1 1) :from (%d 2024 1 1))
                             (%d 2026 1 1)))
      "past UNTIL")
  (ok (null (next-occurrence (yearly :on '(:month 2 :day 29) :every 4 :from (%d 2025 2 28))
                             (%d 2025 1 1)))
      "never matches: terminates with NIL"))

(deftest next-occurrence-wrappers-past-400-days
  (let ((biennial (yearly :every 2 :from (%d 2024 1 1))))
    (ok (value= (%d 2026 1 1) (next-occurrence (date-set (%d 2024 1 1) (%d 2026 1 1)) (%d 2024 1 1))))
    (ok (value= (%d 2025 12 31) (next-occurrence (offset-schedule biennial -1) (%d 2024 1 1))))
    (ok (value= (%d 2026 1 1) (next-occurrence (schedule-union biennial) (%d 2024 1 1))))))

;;; --- #17: count-bounded union / except (gold: python-dateutil rruleset) ---

(deftest union-count-without-to
  (testing "duplicate dates count once"
    (let ((u (schedule-union (daily :from (%d 2024 1 1)) (daily :from (%d 2024 1 1)))))
      (ok (%dates= (list (%d 2024 1 1) (%d 2024 1 2)) (occurrences u :count 2)))))
  (testing "exclusions remove the first candidates"
    (let ((e (schedule-except (daily :from (%d 2024 1 1))
                              (date-set (%d 2024 1 1) (%d 2024 1 2)))))
      (ok (%dates= (list (%d 2024 1 3) (%d 2024 1 4)) (occurrences e :count 2)))))
  (testing "mixed intervals merge in order"
    (let ((u (schedule-union (yearly :every 2 :from (%d 2024 1 1))
                             (monthly :on 15 :every 5 :from (%d 2024 1 15)))))
      (ok (%dates= (list (%d 2024 1 1) (%d 2024 1 15) (%d 2024 6 15) (%d 2024 11 15))
                   (occurrences u :count 4)))))
  (testing ":from and :count"
    (let ((u (schedule-union (daily :from (%d 2024 1 1)) (daily :from (%d 2024 1 1)))))
      (ok (%dates= (list (%d 2024 3 1) (%d 2024 3 2)) (occurrences u :from (%d 2024 3 1) :count 2)))))
  (testing "everything excluded: terminates"
    (ok (null (occurrences (schedule-except (yearly :every 2 :count 3 :from (%d 2024 1 1))
                                            (yearly :from (%d 2024 1 1)))
                           :count 1)))))

(deftest annual-date-leap-day-count
  (ok (%dates= (list (%d 2028 2 29) (%d 2032 2 29))
               (occurrences (make-annual-date 2 29) :from (%d 2025 1 1) :count 2)))
  (ok (%dates= (list (%d 2104 2 29))
               (occurrences (make-annual-date 2 29) :from (%d 2097 1 1) :count 1))))

(deftest never-matching-count-rule-terminates
  (let ((s (yearly :on '(:month 2 :day 29) :every 4 :count 3 :from (%d 2025 2 28))))
    (ok (null (occurrences s)) "silence cap")
    (ok (null (occurrences s :to (%d 2030 1 1))) "stops at :to despite rule COUNT")))

(deftest sparse-and-silent-schedules
  (flet ((feb-29-p (date) (and (= 2 (date-month date)) (= 29 (date-day date)))))
    (let ((s (predicate-schedule #'feb-29-p)))
      (ok (value= (%d 2028 2 29) (next-occurrence s (%d 2026 1 1))))
      (ok (value= (%d 2104 2 29) (next-occurrence s (%d 2096 3 1))))
      (ok (value= (%d 2096 2 29) (previous-occurrence s (%d 2104 2 29)))))
    (let ((s (function-schedule
              (lambda (from to) (occurrences (predicate-schedule #'feb-29-p)
                                             :from from :to to)))))
      (ok (value= (%d 2028 2 29) (next-occurrence s (%d 2026 1 1))))))
  (let ((never (predicate-schedule (constantly nil)))
        (pole (event-schedule (location 90d0 0d0 :zone 0 :name "North Pole") :sunrise)))
    (ok (null (occurrences never :from (%d 2026 1 1) :count 3)))
    (ok (null (next-occurrence never (%d 2026 1 1))))
    (ok (null (previous-occurrence never (%d 2026 1 1))))
    (ok (null (occurrences pole :from (%d 2026 1 1) :count 3)))
    (ok (null (next-occurrence pole (%d 2026 1 1))))))

;;; --- #41: a MOMENT argument keeps its time

(deftest next-and-previous-from-a-moment
  ;; Sunrise 2026-01-01T06:34:05 in Jerusalem.
  (let* ((day (%d 2026 1 1))
         (one (make-moment day (make-time-of-day 1)))
         (two-pm (make-moment day (make-time-of-day 14)))
         (rise (event-schedule +jerusalem+ :sunrise))
         (today (next-occurrence rise day :inclusive t))
         (tomorrow (next-occurrence rise day))
         (yesterday (previous-occurrence rise day)))
    (flet ((check (schedule)
             (ok (value= today (next-occurrence schedule one)))
             (ok (value= tomorrow (next-occurrence schedule two-pm :inclusive t)))
             (ok (value= today (previous-occurrence schedule two-pm)))
             (ok (value= yesterday (previous-occurrence schedule one :inclusive t)))
             (ok (value= tomorrow (next-occurrence schedule today)) "strictly after")
             (ok (value= today (next-occurrence schedule today :inclusive t)))
             (ok (value= yesterday (previous-occurrence schedule today)))
             (ok (value= today (previous-occurrence schedule today :inclusive t)))))
      (testing "solar" (check rise))
      (testing "function-schedule of moments"
        (check (function-schedule
                (lambda (from to) (occurrences rise :from from :to to)))))
      (testing "union" (check (schedule-union rise))))
    (testing "DATE occurrences keep the day rule"
      (let ((s (daily :from (%d 2025 1 1))))
        (ok (value= (%d 2026 1 2) (next-occurrence s one)))
        (ok (value= day (next-occurrence s two-pm :inclusive t)))
        (ok (value= (%d 2025 12 31) (previous-occurrence s two-pm)))
        (ok (value= day (previous-occurrence s one :inclusive t)))))))

;;; --- #42: annual-date is a schedule

(deftest annual-date-schedule-protocol
  (let ((feb-28 (make-annual-date 2 28))
        (feb-29 (make-annual-date 2 29))
        (d (%d 2026 6 1)))
    (ok (schedulep feb-28))
    (ok (null (schedule-origin feb-28)))
    (ok (value= (%d 2027 2 28) (next-occurrence feb-28 d)))
    (ok (value= (%d 2026 2 28) (previous-occurrence feb-28 d)))
    (ok (value= (%d 2027 3 1) (next-occurrence (offset-schedule feb-28 1) d)))
    (ok (value= (%d 2104 2 29) (next-occurrence feb-29 (%d 2096 3 1))))
    (ok (value= (%d 2096 2 29) (previous-occurrence feb-29 (%d 2104 2 29))))
    (ok (value= (%d 2027 2 28) (next-occurrence (schedule-union feb-29 feb-28) d)))
    (ok (%dates= (list (%d 2025 2 28)) (occurrences feb-28 :to (%d 2026 1 1)))
        "only :to: the year before")
    (ok (signals (occurrences feb-28 :from d) 'unbounded-schedule))))

;;; --- #43: a list of yearly clauses keeps each month with its day

(deftest yearly-with-several-clauses
  (let ((d (%d 2026 1 1)) (to (%d 2027 1 1)))
    (flet ((dates (on) (occurrences (yearly :on on :from d) :to to)))
      (ok (%dates= (list (%d 2026 1 5) (%d 2026 3 20))
                   (dates '((:month 1 :day 5) (:month 3 :day 20)))))
      (ok (%dates= (list (%d 2026 1 5) (%d 2026 3 20))
                   (dates (list (make-annual-date 1 5) (make-annual-date 3 20)))))
      ;; 3rd Monday of January, last Monday of May
      (ok (%dates= (list (%d 2026 1 19) (%d 2026 5 25))
                   (dates '((:month 1 :weekday :monday :nth 3)
                            (:month 5 :weekday :monday :nth -1)))))
      (ok (%dates= (list (%d 2026 1 19) (%d 2026 3 20))
                   (dates '((:month 1 :weekday :monday :nth 3) (:month 3 :day 20))))))
    (testing "every combination of the values stays one rule"
      (dolist (on '(((:month 1 :day 5) (:month 3 :day 5))
                    ((:month 1 :day 5) (:month 1 :day 20))
                    ((:month 1 :day 5) (:month 1 :day 20) (:month 3 :day 5) (:month 3 :day 20))
                    ((:month 1 :day 5) (:month 1 :day 5))))
        (ok (recurrencep (yearly :on on :from d :count 3)))))
    (testing "rule limits need one rule"
      (let ((on '((:month 1 :day 5) (:month 3 :day 20))))
        (ok (signals (yearly :on on :from d :count 3) 'datetime-arithmetic-error))
        (ok (signals (yearly :on on :from d :until to) 'datetime-arithmetic-error))
        (ok (signals (yearly :on on :from d :setpos 1) 'datetime-arithmetic-error))))
    (ok (signals (yearly :on '(5 20) :from d) 'datetime-arithmetic-error))))

;;; --- #47: RRULE dates against python-dateutil

(defparameter *rrule-gold*
  (with-open-file (in (asdf:system-relative-pathname "datetime-protocol"
                                                     "data/tests/rrule-gold.sexp")
                      :external-format :utf-8)
    (let ((*read-eval* nil))
      (read in))))

(deftest rrule-dates-match-gold
  (loop for (rule start . rows) in *rrule-gold*
        for schedule = (parse-rrule rule :from (apply #'make-date start))
        for expected = (mapcar (lambda (row) (apply #'make-date row)) rows)
        do (ok (%dates= expected (occurrences schedule :count (length rows)))
               (format nil "~a from ~a" rule start))
           (ok (every (lambda (d) (occurrence-p schedule d)) expected)
               (format nil "~a from ~a: occurrence-p" rule start))))

(deftest rrule-plain-and-numbered-weekdays
  ;; RFC 5545: the BYDAY list is a list of alternatives; each date comes once.
  (ok (%dates= (list (%d 2026 1 5) (%d 2026 1 12) (%d 2026 1 19) (%d 2026 1 26)
                     (%d 2026 1 30) (%d 2026 2 2))
               (occurrences (parse-rrule "FREQ=MONTHLY;BYDAY=MO,2MO,-1FR"
                                         :from (%d 2026 1 1))
                            :count 6)))
  (ok (%dates= (list (%d 2026 1 7) (%d 2026 1 9) (%d 2026 1 14))
               (occurrences (parse-rrule "FREQ=YEARLY;BYDAY=WE,2FR" :from (%d 2026 1 1))
                            :count 3))))

;;; --- #40: COUNT without TO ends at COUNT or a long silence

(deftest count-without-to-is-honoured
  (let ((d (%d 2026 1 1))
        (easter (event-schedule :computus :easter-western)))
    (flet ((n (schedule count)
             (length (occurrences schedule :from d :count count))))
      (ok (= 25 (n easter 25)) "yearly event")
      (ok (= 25 (n (offset-schedule easter -2) 25)) "offset over a yearly event")
      (ok (= 25 (n (schedule-union easter) 25)))
      (ok (= 500 (n (event-schedule +jerusalem+ :sunrise) 500)) "solar")
      (ok (= 1000 (n (predicate-schedule (constantly t)) 1000)) "predicate")
      (ok (= 500 (n (function-schedule
                     (lambda (from to) (occurrences (daily) :from from :to to)))
                    500))
          "function"))))
