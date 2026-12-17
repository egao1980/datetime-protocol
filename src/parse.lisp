(in-package #:datetime-protocol)

;;;; ISO 8601 / RFC 3339 parsing and printing, plus RFC 7231 HTTP-date.
;;;; Hand-rolled fixed-width field parsing — no regex dependency.

;;; --- small parsing helpers -------------------------------------------------

(defun %require-char (string pos ch)
  (unless (and (cl:< pos (length string)) (char= (char string pos) ch))
    (error 'datetime-parse-error :input string
           :message (format nil "expected ~c at position ~d" ch pos)))
  (cl:1+ pos))

(defun %ascii-digit-p (ch) (char<= #\0 ch #\9))

(defun %parse-fixed-int (string pos width)
  "Parse WIDTH ASCII decimal digits starting at POS. Returns (values int new-pos).
No sign, no non-ASCII digits (PARSE-INTEGER takes both)."
  (let ((end (cl:+ pos width)))
    (unless (cl:<= end (length string))
      (error 'datetime-parse-error :input string :message "unexpected end of input"))
    (loop for i from pos below end
          unless (%ascii-digit-p (char string i))
            do (error 'datetime-parse-error :input string
                      :message (format nil "expected a digit at position ~d" i)))
    (values (parse-integer string :start pos :end end) end)))

(defun %check-field (string name value low high)
  (unless (cl:<= low value high)
    (error 'datetime-parse-error :input string
           :message (format nil "~a ~d out of range ~d..~d" name value low high))))

(defun %check-date-fields (string year month day)
  (%check-field string "month" month 1 12)
  (%check-field string "day" day 1 (days-in-gregorian-month year month)))

(defun %parse-fraction-nanos (string pos &optional comma)
  "Parse an optional '.' (or, when COMMA, ',') + digits fractional-second at
POS. Returns (values nanos new-pos); nanos is 0 and new-pos = pos when there
is none. Digits past the ninth are read and dropped."
  (if (and (cl:< pos (length string))
           (or (char= (char string pos) #\.)
               (and comma (char= (char string pos) #\,))))
      (let* ((start (cl:1+ pos))
             (end (or (position-if-not #'%ascii-digit-p string :start start)
                      (length string))))
        (when (cl:= end start)
          (error 'datetime-parse-error :input string
                                       :message "fraction needs at least one digit after the separator"))
        (let ((digits (cl:min 9 (cl:- end start))))
          (values (cl:* (parse-integer string :start start :end (cl:+ start digits))
                        (expt 10 (cl:- 9 digits)))
                  end)))
      (values 0 pos)))

(defun %parse-offset (string pos &optional strict)
  "Parse \"Z\" or \"+HH:MM\"/\"-HH:MM\", and unless STRICT the ISO 8601 basic
\"+HHMM\". Returns (values offset-seconds new-pos)."
  (cond
    ((and (cl:< pos (length string)) (member (char string pos) '(#\Z #\z)))
     (values 0 (cl:1+ pos)))
    ((and (cl:< pos (length string)) (member (char string pos) '(#\+ #\-)))
     (let ((sign (if (char= (char string pos) #\-) -1 1)))
       (multiple-value-bind (hh p2) (%parse-fixed-int string (cl:1+ pos) 2)
         (let ((p3 (cond ((and (cl:< p2 (length string)) (char= (char string p2) #\:)) (cl:1+ p2))
                         (strict (%require-char string p2 #\:))
                         (t p2))))
           (multiple-value-bind (mm p4) (%parse-fixed-int string p3 2)
             (%check-field string "offset hour" hh 0 23)
             (%check-field string "offset minute" mm 0 59)
             (values (cl:* sign (cl:+ (cl:* hh 3600) (cl:* mm 60))) p4))))))
    (t (error 'datetime-parse-error :input string :message "expected an offset (Z or +/-HH:MM)"))))

;;; RFC 9557 suffixes: [critical-flag time-zone] *[critical-flag key=value]

(defun %ascii-alpha-p (ch) (or (char<= #\a ch #\z) (char<= #\A ch #\Z)))

(defun %time-zone-part-p (part)
  "RFC 9557 time-zone-part: (ALPHA / . / _) then up to 13 of those, DIGIT, - or +;
not \".\" or \"..\"."
  (flet ((initial-p (ch) (or (%ascii-alpha-p ch) (char= ch #\.) (char= ch #\_))))
    (and (cl:<= 1 (length part) 14)
         (initial-p (char part 0))
         (every (lambda (ch) (or (initial-p ch) (%ascii-digit-p ch) (char= ch #\-) (char= ch #\+)))
                part)
         (not (member part '("." "..") :test #'string=)))))

(defun %time-zone-name-p (name)
  (loop with start = 0
        for slash = (position #\/ name :start start)
        always (%time-zone-part-p (subseq name start (or slash (length name))))
        while slash
        do (setf start (cl:1+ slash))))

(defun %suffix-key-p (key)
  (flet ((initial-p (ch) (or (char<= #\a ch #\z) (char= ch #\_))))
    (and (cl:plusp (length key))
         (initial-p (char key 0))
         (every (lambda (ch) (or (initial-p ch) (%ascii-digit-p ch) (char= ch #\-))) key))))

(defun %suffix-values-p (value)
  (loop with start = 0
        for dash = (position #\- value :start start)
        for part = (subseq value start (or dash (length value)))
        always (and (cl:plusp (length part))
                    (every (lambda (ch) (or (%ascii-alpha-p ch) (%ascii-digit-p ch))) part))
        while dash
        do (setf start (cl:1+ dash))))

(defun %parse-suffixes (string pos)
  "Parse RFC 9557 suffixes from POS to the end of STRING. Returns (values zone
critical-p tags): ZONE is NIL, a zone-name string or an offset in seconds;
TAGS a list of (key value critical-p)."
  (let ((zone nil) (zone-critical nil) (tags '()))
    (loop while (cl:< pos (length string))
          do (unless (char= (char string pos) #\[)
               (error 'datetime-parse-error :input string :message "trailing characters"))
             (let* ((close (or (position #\] string :start pos)
                               (error 'datetime-parse-error :input string
                                                            :message "unterminated [suffix]")))
                    (critical (and (cl:< (cl:1+ pos) close) (char= (char string (cl:1+ pos)) #\!)))
                    (body (subseq string (if critical (cl:+ pos 2) (cl:1+ pos)) close))
                    (eq (position #\= body)))
               (cond
                 (eq
                  (let ((key (subseq body 0 eq)) (value (subseq body (cl:1+ eq))))
                    (unless (and (%suffix-key-p key) (%suffix-values-p value))
                      (error 'datetime-parse-error :input string
                                                   :message (format nil "bad suffix tag [~a]" body)))
                    (push (list key value critical) tags)))
                 ((or zone tags)
                  (error 'datetime-parse-error :input string
                                               :message "a time-zone suffix must come first and only once"))
                 ((and (cl:plusp (length body)) (member (char body 0) '(#\+ #\-)))
                  (multiple-value-bind (offset end) (%parse-offset body 0 t)
                    (unless (cl:= end (length body))
                      (error 'datetime-parse-error :input string
                                                   :message (format nil "bad offset suffix [~a]" body)))
                    (setf zone offset zone-critical critical)))
                 ((%time-zone-name-p body)
                  (setf zone body zone-critical critical))
                 (t (error 'datetime-parse-error :input string
                                                 :message (format nil "bad time-zone suffix [~a]" body))))
               (setf pos (cl:1+ close))))
    (values zone zone-critical (nreverse tags))))

(defun %resolve-suffix-zone (string name offset)
  "Resolve zone NAME, signalling ZONE-SUFFIX-NOT-FOUND (restart USE-OFFSET-ZONE)
when it is unknown."
  (handler-case (resolve-zone-id name)
    (zone-not-found (e)
      (restart-case
          (error 'zone-suffix-not-found :input string :zone-id name
                                        :message (datetime-error-message e))
        (use-offset-zone ()
          :report "Use a fixed-offset zone for the parsed offset."
          (make-fixed-offset-zone offset))))))

(defun %parse-partial-time (string pos)
  "Parse \"HH:MM:SS[.fraction]\" at POS. Returns (values time-of-day new-pos
leap-second-p); second 60 reads as 59."
  (multiple-value-bind (hour p1) (%parse-fixed-int string pos 2)
    (let ((p2 (%require-char string p1 #\:)))
      (multiple-value-bind (minute p3) (%parse-fixed-int string p2 2)
        (let ((p4 (%require-char string p3 #\:)))
          (multiple-value-bind (second p5) (%parse-fixed-int string p4 2)
            (multiple-value-bind (nano p6) (%parse-fraction-nanos string p5)
              (%check-field string "hour" hour 0 23)
              (%check-field string "minute" minute 0 59)
              (%check-field string "second" second 0 60)
              (values (make-time-of-day hour minute (min second 59) nano) p6 (cl:= second 60)))))))))

(defun %parse-date-time-prefix (string &optional strict)
  "Parse \"YYYY-MM-DD[T ]HH:MM:SS[.fraction]\". Returns (values moment new-pos
leap-second-p). Fields are range-checked; second 60 (a leap second) comes back
as second 59 with LEAP-SECOND-P true, and the caller decides if it is allowed.
STRICT requires the T separator (either case)."
  (multiple-value-bind (year p1) (%parse-fixed-int string 0 4)
    (let ((p2 (%require-char string p1 #\-)))
      (multiple-value-bind (month p3) (%parse-fixed-int string p2 2)
        (let ((p4 (%require-char string p3 #\-)))
          (multiple-value-bind (day p5) (%parse-fixed-int string p4 2)
            (let ((p6 (cond ((and (cl:< p5 (length string))
                                  (member (char string p5) (if strict '(#\T #\t) '(#\T #\t #\Space))))
                             (cl:1+ p5))
                            (strict (error 'datetime-parse-error :input string
                                                                 :message (format nil "expected T at position ~d" p5)))
                            (t p5))))
              (multiple-value-bind (tod p7 leap-p) (%parse-partial-time string p6)
                (%check-date-fields string year month day)
                (values (make-moment (make-date year month day) tod) p7 leap-p)))))))))

(defun %check-leap-second (string tod offset-seconds)
  "A leap second is only valid at 23:59:60 UTC. TOD is the local time of day."
  (let ((utc-minute (mod (cl:- (cl:+ (cl:* 60 (time-of-day-hour tod)) (time-of-day-minute tod))
                               (floor offset-seconds 60))
                         1440)))
    (unless (cl:= utc-minute 1439)
      (error 'datetime-parse-error :input string
                                   :message "leap second (:60) is only valid at 23:59 UTC"))))

;;; --- ISO 8601 -------------------------------------------------------------

(defun parse-iso-date (string)
  "Parse \"YYYY-MM-DD\"."
  (%wrap-parse-errors (string)
    (multiple-value-bind (year p1) (%parse-fixed-int string 0 4)
      (let ((p2 (%require-char string p1 #\-)))
        (multiple-value-bind (month p3) (%parse-fixed-int string p2 2)
          (let ((p4 (%require-char string p3 #\-)))
            (multiple-value-bind (day p5) (%parse-fixed-int string p4 2)
              (unless (cl:= p5 (length string))
                (error 'datetime-parse-error :input string :message "trailing characters"))
              (%check-date-fields string year month day)
              (make-date year month day))))))))

(defun parse-iso-time (string)
  "Parse \"HH:MM:SS[.fraction]\"."
  (%wrap-parse-errors (string)
    (multiple-value-bind (hour p1) (%parse-fixed-int string 0 2)
      (let ((p2 (%require-char string p1 #\:)))
        (multiple-value-bind (minute p3) (%parse-fixed-int string p2 2)
          (let ((p4 (%require-char string p3 #\:)))
            (multiple-value-bind (second p5) (%parse-fixed-int string p4 2)
              (multiple-value-bind (nano p6) (%parse-fraction-nanos string p5)
                (unless (cl:= p6 (length string))
                  (error 'datetime-parse-error :input string :message "trailing characters"))
                (%check-field string "hour" hour 0 23)
                (%check-field string "minute" minute 0 59)
                (%check-field string "second" second 0 59)
                (make-time-of-day hour minute second nano)))))))))

(defun parse-moment (string)
  "Parse a zone-naive \"YYYY-MM-DDTHH:MM:SS[.fraction]\"."
  (%wrap-parse-errors (string)
    (multiple-value-bind (moment pos leap-p) (%parse-date-time-prefix string)
      (unless (cl:= pos (length string))
        (error 'datetime-parse-error :input string :message "trailing characters"))
      (when leap-p
        (error 'datetime-parse-error :input string
               :message "leap second (:60) needs an offset"))
      moment)))

(defun parse-rfc3339 (string &key strict)
  "Parse an RFC 3339 / ISO 8601 date-time with an explicit offset (\"Z\" or
+/-HH:MM), returning (values zoned-moment suffix-tags).

RFC 9557 suffixes may follow: first an optional time zone, \"[Europe/Paris]\"
or \"[+01:00]\", then any number of tags, \"[u-ca=chinese]\"; a leading \"!\"
marks one critical. A zone name attaches a history-aware NAMED-ZONE (resolved
through tzdata's alias table when cl-stack-tzdata is loaded); an unknown one
signals ZONE-SUFFIX-NOT-FOUND with restart USE-OFFSET-ZONE. A critical zone
must agree with a numeric offset. SUFFIX-TAGS is a list of (key value
critical-p); acting on them, critical ones included, is the caller's job.

Fields are range-checked (month, day of month, hour, minute, offset). A leap
second is accepted only at 23:59:60 UTC and reads as 23:59:59 (as Java's
Instant.parse does).

STRICT follows the RFC 3339 grammar exactly: the T separator (no space) and a
colon in the offset (no ISO 8601 basic \"+0200\")."
  (%wrap-parse-errors (string)
    (multiple-value-bind (moment p1 leap-p) (%parse-date-time-prefix string strict)
      (multiple-value-bind (offset p2) (%parse-offset string p1 strict)
        (when leap-p (%check-leap-second string (moment-time moment) offset))
        (multiple-value-bind (zone critical tags) (%parse-suffixes string p2)
          (let* ((numeric-offset-p (not (member (char string (cl:1- p2)) '(#\Z #\z))))
                 (zone-id (etypecase zone
                            (null (make-fixed-offset-zone offset))
                            (integer (make-fixed-offset-zone zone))
                            (string (%resolve-suffix-zone string zone offset))))
                 (zm (make-zoned-moment moment offset zone-id)))
            (when (and zone critical numeric-offset-p
                       (cl:/= offset (zone-offset-for-instant zone-id (zoned-moment-to-instant zm))))
              (error 'datetime-parse-error :input string
                                           :message "offset disagrees with the critical time-zone suffix"))
            (values zm tags)))))))

(defun parse-rfc3339-time (string &key (leap-seconds t))
  "Parse an RFC 3339 full-time, \"HH:MM:SS[.fraction]\" plus \"Z\" or
\"+/-HH:MM\" (colon required). Returns (values time-of-day offset-seconds).
A leap second (:60) is valid only at 23:59 UTC and reads as :59;
LEAP-SECONDS NIL refuses it outright (JSON Schema 2020-12+ `time`)."
  (%wrap-parse-errors (string)
    (multiple-value-bind (tod p1 leap-p) (%parse-partial-time string 0)
      (multiple-value-bind (offset p2) (%parse-offset string p1 t)
        (unless (cl:= p2 (length string))
          (error 'datetime-parse-error :input string :message "trailing characters"))
        (when leap-p
          (unless leap-seconds
            (error 'datetime-parse-error :input string :message "leap second (:60) not allowed"))
          (%check-leap-second string tod offset))
        (values tod offset)))))

;;; --- ISO 8601 / RFC 3339 App. A durations --------------------------------

(defun parse-iso-duration (string &key strict)
  "Parse an ISO 8601 duration, \"P1Y2M3DT4H5M6S\" or \"P2W\". Returns (values
period duration): years, months, weeks (as 7 days) and days go to the PERIOD;
hours, minutes and seconds to the exact DURATION.

STRICT is the RFC 3339 Appendix A grammar (JSON Schema `duration`): units in
a run with no gap (no \"P1Y2D\"), weeks alone, no fraction, no sign. Without
it: any units in order, weeks with days, a leading sign, and a fraction on
the seconds (\"PT0.5S\", \"PT0,5S\"). A number has at most 100 digits. One
pass: the first bad unit fails, so the time is linear in the input."
  (%wrap-parse-errors (string)
    (flet ((fail (message) (error 'datetime-parse-error :input string :message message)))
      (let ((pos 0) (sign 1) (len (length string)))
        (when (and (not strict) (cl:< pos len) (member (char string pos) '(#\+ #\-)))
          (when (char= (char string pos) #\-) (setf sign -1))
          (incf pos))
        (unless (and (cl:< pos len) (char= (char string pos) #\P))
          (fail "a duration starts with P"))
        (incf pos)
        (let ((in-time nil) (date-seen '()) (time-seen '())
              (fields (list :y 0 :m 0 :w 0 :d 0 :h 0 :tm 0 :s 0))
              (nanos 0))
          (loop while (cl:< pos len)
                do (if (char= (char string pos) #\T)
                       (progn
                         (when in-time (fail "a second T"))
                         (setf in-time t)
                         (incf pos)
                         (unless (and (cl:< pos len) (%ascii-digit-p (char string pos)))
                           (fail "T needs a time component")))
                       (let* ((start pos)
                              (end (or (position-if-not #'%ascii-digit-p string :start start) len))
                              (frac nil))
                         (when (cl:= end start)
                           (fail (format nil "expected a digit at position ~d" start)))
                         (when (cl:> (cl:- end start) 100)
                           ;; PARSE-INTEGER is quadratic in the digit count.
                           (fail "a number has more than 100 digits"))
                         (setf pos end)
                         (when (and (cl:< pos len) (member (char string pos) '(#\. #\,)))
                           (multiple-value-setq (frac pos) (%parse-fraction-nanos string pos t)))
                         (when (cl:>= pos len) (fail "a number needs a unit"))
                         (let* ((unit (char string pos))
                                (index (or (position unit (if in-time "HMS" "YMWD"))
                                           (fail (format nil "unit ~a not allowed ~:[before~;after~] T"
                                                         unit in-time))))
                                (last (first (if in-time time-seen date-seen))))
                           (when (and last (cl:<= index last)) (fail "units out of order"))
                           ;; RFC 3339 runs: Y M D (W apart) and H M S, no gap.
                           (when (and strict last (cl:/= index (cl:1+ last))
                                      (not (and (not in-time) (cl:= last 1) (cl:= index 3))))
                             (fail "RFC 3339 durations take units in a run with no gap"))
                           (when frac
                             (when strict (fail "RFC 3339 durations take no fraction"))
                             (unless (and in-time (char= unit #\S)) (fail "only seconds take a fraction"))
                             (setf nanos frac))
                           (if in-time (push index time-seen) (push index date-seen))
                           (setf (getf fields (nth index (if in-time '(:h :tm :s) '(:y :m :w :d))))
                                 (parse-integer string :start start :end end))
                           (incf pos)))))
          (unless (or date-seen time-seen) (fail "no components"))
          (when (and strict (member 2 date-seen) (or time-seen (cl:> (length date-seen) 1)))
            (fail "RFC 3339 weeks stand alone"))
          (destructuring-bind (&key y m w d h tm s) fields
            (values (make-period :years (cl:* sign y) :months (cl:* sign m)
                                 :days (cl:* sign (cl:+ d (cl:* 7 w))))
                    (make-duration (cl:* sign (cl:+ (cl:* 3600 h) (cl:* 60 tm) s))
                                   (cl:* sign nanos)))))))))

(defun %format-fraction-nanos (nano)
  (if (cl:zerop nano)
      ""
      (concatenate 'string "." (string-right-trim "0" (format nil "~9,'0d" nano)))))

(defun print-iso-date (date)
  (multiple-value-bind (y m d) (date-from-fixed +gregorian+ (date-rd date))
    (format nil "~4,'0d-~2,'0d-~2,'0d" y m d)))

(defun print-iso-time (tod)
  (format nil "~2,'0d:~2,'0d:~2,'0d~a"
          (time-of-day-hour tod) (time-of-day-minute tod) (time-of-day-second tod)
          (%format-fraction-nanos (time-of-day-nano tod))))

(defun print-iso-moment (moment)
  (format nil "~aT~a" (print-iso-date (moment-date moment)) (print-iso-time (moment-time moment))))

(defgeneric print-rfc3339 (value &key fraction-digits)
  (:documentation "Print VALUE (an INSTANT or ZONED-MOMENT) as RFC 3339.
FRACTION-DIGITS NIL (default) prints the fraction with trailing zeros dropped
and none for whole seconds; an integer 0..9 prints exactly that many digits,
truncated (3 = milliseconds, \"...T12:00:01.250Z\")."))

(defmethod print-rfc3339 ((value instant) &key fraction-digits)
  (print-rfc3339 (instant-in-zone value +utc+) :fraction-digits fraction-digits))

(defmethod print-rfc3339 ((value zoned-moment) &key fraction-digits)
  (check-type fraction-digits (or null (integer 0 9)))
  (let* ((offset (zoned-moment-offset-seconds value))
         (moment (zoned-moment-moment value))
         (tod (moment-time moment)))
    (format nil "~aT~2,'0d:~2,'0d:~2,'0d~a~a"
            (print-iso-date (moment-date moment))
            (time-of-day-hour tod) (time-of-day-minute tod) (time-of-day-second tod)
            (if fraction-digits
                (if (cl:zerop fraction-digits)
                    ""
                    (format nil ".~v,'0d" fraction-digits
                            (floor (time-of-day-nano tod) (expt 10 (cl:- 9 fraction-digits)))))
                (%format-fraction-nanos (time-of-day-nano tod)))
            (if (cl:zerop offset) "Z" (%format-offset offset)))))

;;; --- RFC 7231 HTTP-date ----------------------------------------------------

(defparameter +http-day-names+ #("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
(defparameter +http-month-names+
  #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defun print-http-date (instant)
  "Print INSTANT as an RFC 7231 IMF-fixdate, e.g. \"Sun, 06 Nov 1994 08:49:37 GMT\"."
  (let* ((zm (instant-in-zone instant +utc+))
         (date (zoned-moment-date zm))
         (tod (zoned-moment-time zm)))
    (format nil "~a, ~2,'0d ~a ~4,'0d ~2,'0d:~2,'0d:~2,'0d GMT"
            (aref +http-day-names+ (cl:1- (date-day-of-week date)))
            (date-day date) (aref +http-month-names+ (cl:1- (date-month date))) (date-year date)
            (time-of-day-hour tod) (time-of-day-minute tod) (time-of-day-second tod))))

(defun parse-http-date (string)
  "Parse an RFC 9110 (RFC 7231) IMF-fixdate, \"Sun, 06 Nov 1994 08:49:37 GMT\",
returning an INSTANT. Exactly that shape: a day name that matches the date,
a two-digit day, a month name, a four-digit year, HH:MM:SS and GMT; names
match in any case. Second 60 (a leap second) is read at 23:59 only, as :59.
The obsolete RFC 850 and asctime() formats are not supported. Anything else
signals DATETIME-PARSE-ERROR."
  (%wrap-parse-errors (string)
    (flet ((fail (message) (error 'datetime-parse-error :input string :message message))
           (name-at (names pos)
             (position-if (lambda (name) (string-equal name string :start2 pos :end2 (cl:+ pos 3)))
                          names)))
      (unless (cl:= (length string) 29)
        (fail "an IMF-fixdate is 29 characters, \"Sun, 06 Nov 1994 08:49:37 GMT\""))
      (loop for (pos ch) on '(3 #\, 4 #\Space 7 #\Space 11 #\Space 16 #\Space
                              19 #\: 22 #\: 25 #\Space)
            by #'cddr
            do (%require-char string pos ch))
      (let ((day-name (or (name-at +http-day-names+ 0) (fail "unknown day name")))
            (day (%parse-fixed-int string 5 2))
            (month (cl:1+ (or (name-at +http-month-names+ 8) (fail "unknown month name"))))
            (year (%parse-fixed-int string 12 4))
            (hour (%parse-fixed-int string 17 2))
            (minute (%parse-fixed-int string 20 2))
            (second (%parse-fixed-int string 23 2)))
        (unless (string-equal "GMT" string :start2 26)
          (fail "the zone must be GMT"))
        (%check-date-fields string year month day)
        (%check-field string "hour" hour 0 23)
        (%check-field string "minute" minute 0 59)
        (%check-field string "second" second 0 60)
        (when (and (cl:= second 60) (not (and (cl:= hour 23) (cl:= minute 59))))
          (fail "leap second (:60) is only valid at 23:59"))
        (let ((date (make-date year month day)))
          (unless (cl:= (cl:1+ day-name) (date-day-of-week date))
            (fail "day name does not match the date"))
          (zoned-moment-to-instant
           (make-zoned-moment (make-moment date (make-time-of-day hour minute (cl:min second 59)))
                              0 +utc+)))))))
