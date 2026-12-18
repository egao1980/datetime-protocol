(in-package #:datetime-protocol)

(define-condition datetime-error (error)
  ((message :initarg :message :reader datetime-error-message :initform nil))
  (:report (lambda (c s)
             (format s "datetime error~@[: ~a~]" (datetime-error-message c)))))

(define-condition datetime-parse-error (datetime-error)
  ((input :initarg :input :reader datetime-parse-error-input :initform nil))
  (:report (lambda (c s)
             (format s "datetime parse error~@[: ~a~]~@[ (input ~s)~]"
                     (datetime-error-message c) (datetime-parse-error-input c)))))

(defmacro %wrap-parse-errors ((input) &body body)
  "Turn any other error in BODY into a DATETIME-PARSE-ERROR. HANDLER-BIND, so
restarts set up in BODY stay live for outer handlers."
  `(handler-bind ((error (lambda (e)
                           (unless (typep e 'datetime-parse-error)
                             (error 'datetime-parse-error :input ,input
                                                          :message (princ-to-string e))))))
     ,@body))

(define-condition datetime-arithmetic-error (datetime-error) ()
  (:report (lambda (c s)
             (format s "datetime arithmetic error~@[: ~a~]" (datetime-error-message c)))))

(define-condition invalid-date (datetime-arithmetic-error)
  ((year :initarg :year :reader invalid-date-year)
   (month :initarg :month :reader invalid-date-month)
   (day :initarg :day :reader invalid-date-day))
  (:report (lambda (c stream)
             (format stream "Invalid Gregorian date ~D-~2,'0D-~2,'0D"
                     (invalid-date-year c) (invalid-date-month c) (invalid-date-day c)))))

(define-condition zone-not-found (datetime-error)
  ((zone-id :initarg :zone-id :reader zone-not-found-zone-id :initform nil))
  (:report (lambda (c s)
             (format s "time zone not found: ~s~@[ (~a)~]"
                     (zone-not-found-zone-id c) (datetime-error-message c)))))

(define-condition zone-suffix-not-found (datetime-parse-error zone-not-found) ()
  (:documentation "An RFC 9557 \"[Zone/Name]\" suffix names no known zone.
Restart USE-OFFSET-ZONE keeps the parsed offset as a fixed-offset zone.")
  (:report (lambda (c s)
             (format s "unknown time-zone suffix ~s~@[ (~a)~]~@[ in ~s~]"
                     (zone-not-found-zone-id c) (datetime-error-message c)
                     (datetime-parse-error-input c)))))

(defun use-offset-zone (&optional condition)
  "Invoke restart USE-OFFSET-ZONE: read an unknown zone suffix as the fixed
offset in the text."
  (let ((restart (find-restart 'use-offset-zone condition)))
    (when restart (invoke-restart restart))))

(define-condition ambiguous-zone-abbreviation (datetime-error)
  ((abbreviation :initarg :abbreviation :reader ambiguous-zone-abbreviation-abbreviation)
   (candidates :initarg :candidates :reader ambiguous-zone-abbreviation-candidates :initform nil))
  (:report (lambda (c s)
             (format s "ambiguous zone abbreviation ~s; candidates: ~s"
                     (ambiguous-zone-abbreviation-abbreviation c)
                     (ambiguous-zone-abbreviation-candidates c)))))

(define-condition ambiguous-local-time (datetime-error)
  ((moment :initarg :moment :reader ambiguous-local-time-moment)
   (earlier-offset :initarg :earlier-offset :reader ambiguous-local-time-earlier-offset :initform nil)
   (later-offset :initarg :later-offset :reader ambiguous-local-time-later-offset :initform nil))
  (:report (lambda (c s)
             (format s "ambiguous local time ~a (offsets ~s / ~s) — pass :on-overlap :earlier/:later"
                     (ambiguous-local-time-moment c)
                     (ambiguous-local-time-earlier-offset c)
                     (ambiguous-local-time-later-offset c)))))

(define-condition nonexistent-local-time (datetime-error)
  ((moment :initarg :moment :reader nonexistent-local-time-moment))
  (:report (lambda (c s)
             (format s "local time ~a falls in a zone gap — pass :on-gap :earlier/:later"
                     (nonexistent-local-time-moment c)))))

(define-condition invalid-lunisolar-date (datetime-error)
  ((year :initarg :year :reader invalid-lunisolar-date-year)
   (month :initarg :month :reader invalid-lunisolar-date-month)
   (day :initarg :day :reader invalid-lunisolar-date-day)
   (leap :initarg :leap :initform nil :reader invalid-lunisolar-date-leap))
  (:report (lambda (c s)
             (format s "no lunisolar date ~d/~:[~;leap ~]~d/~d~@[: ~a~]"
                     (invalid-lunisolar-date-year c)
                     (invalid-lunisolar-date-leap c)
                     (invalid-lunisolar-date-month c)
                     (invalid-lunisolar-date-day c)
                     (datetime-error-message c)))))
