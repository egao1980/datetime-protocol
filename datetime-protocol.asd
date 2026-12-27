(defsystem "datetime-protocol"
  :version "0.11.0"
  :description "CLOS datetime protocol for cl-stack (instant/duration/period, chronology, clock, timezone, ISO 8601/RFC 3339/RFC 7231, relative time ranges)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "locale-protocol" "0.3.0"))
  :properties (:cl-repo (:ci (:with ("cl-stack-tzdata") :load-before-test ("cl-stack-tzdata"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "chronology")
               (:file "types")
               (:file "dates")
               (:file "operators")
               (:file "recurrence")
               (:file "timezone")
               (:file "clock")
               (:file "parse")
               (:file "relative"))
  :in-order-to ((test-op (test-op "datetime-protocol/tests"))))

(defsystem "datetime-protocol/calendars"
  :version "0.8.0"
  :description "Easter, Hebrew, Islamic, Solar Hijri (Persian, astronomical), Ethiopian, solar and lunar astronomy, and East Asian lunisolar (Chinese, Korean, Vietnamese) calendars"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "datetime-protocol" "0.11.0"))
  :pathname "src"
  :serial t
  :components ((:file "calendars")
               (:file "astronomy")
               (:file "persian")
               (:file "ethiopic")
               (:file "chinese")
               (:file "event-schedules")))

(defsystem "datetime-protocol/tests"
  :depends-on ("datetime-protocol" "datetime-protocol/calendars" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "chronology-test")
               (:file "operators-test")
               (:file "parse-test")
               (:file "rfc3339-test")
               (:file "timezone-test")
               (:file "calendars-test")
               (:file "chrono-gold-test")
               (:file "lunisolar-gold-test")
               (:file "ethiopic-gold-test")
               (:file "persian-gold-test")
               (:file "lunar-longitude-test")
               (:file "recurrence-test")
               (:file "relative-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
