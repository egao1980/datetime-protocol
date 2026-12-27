(defpackage #:datetime-protocol
  (:nicknames #:stack-datetime)
  (:use #:cl)
  (:shadow #:+ #:- #:< #:<= #:> #:>= #:= #:/= #:min #:max)
  (:export
   ;; conditions
   #:datetime-error
   #:datetime-error-message
   #:datetime-parse-error
   #:datetime-parse-error-input
   #:datetime-arithmetic-error
   #:invalid-date
   #:invalid-date-year
   #:invalid-date-month
   #:invalid-date-day
   #:normalize-date
   #:zone-not-found
   #:zone-not-found-zone-id
   #:ambiguous-zone-abbreviation
   #:ambiguous-zone-abbreviation-abbreviation
   #:ambiguous-zone-abbreviation-candidates
   #:ambiguous-local-time
   #:ambiguous-local-time-moment
   #:ambiguous-local-time-earlier-offset
   #:ambiguous-local-time-later-offset
   #:nonexistent-local-time
   #:nonexistent-local-time-moment
   #:invalid-lunisolar-date
   #:invalid-lunisolar-date-year
   #:invalid-lunisolar-date-month
   #:invalid-lunisolar-date-day
   #:invalid-lunisolar-date-leap

   ;; types
   #:instant
   #:instantp
   #:make-instant
   #:instant-seconds
   #:instant-nanos
   #:duration
   #:durationp
   #:make-duration
   #:duration-seconds
   #:duration-nanos
   #:duration-zero-p
   #:duration-negative-p
   #:duration-total-nanos
   #:period
   #:periodp
   #:make-period
   #:period-years
   #:period-months
   #:period-days
   #:period-zero-p
   #:date
   #:datep
   #:make-date
   #:date-from-rd
   #:date-rd
   #:date-year
   #:date-month
   #:date-day
   #:date-day-of-week
   #:date-leap-year-p
   #:time-of-day
   #:time-of-day-p
   #:make-time-of-day
   #:time-of-day-from-nanos
   #:time-of-day-nanos-of-day
   #:time-of-day-hour
   #:time-of-day-minute
   #:time-of-day-second
   #:time-of-day-nano
   #:+midnight+
   #:moment
   #:momentp
   #:make-moment
   #:moment-date
   #:moment-time
   #:zoned-moment
   #:zoned-moment-p
   #:make-zoned-moment
   #:zoned-moment-moment
   #:zoned-moment-offset-seconds
   #:zoned-moment-zone
   #:zoned-moment-date
   #:zoned-moment-time
   #:calendar-month
   #:calendar-month-p
   #:make-calendar-month
   #:calendar-month-year
   #:calendar-month-month
   #:calendar-month-length
   #:calendar-month-first-date
   #:calendar-month-last-date
   #:annual-date
   #:annual-date-p
   #:make-annual-date
   #:annual-date-month
   #:annual-date-day
   #:annual-date-in-year
   #:interval
   #:intervalp
   #:make-interval
   #:interval-start
   #:interval-end
   #:interval-duration
   #:interval-contains-p
   #:interval-overlaps-p

   ;; operators (shadowed)
   #:+
   #:-
   #:<
   #:<=
   #:>
   #:>=
   #:=
   #:/=
   #:min
   #:max

   ;; named generic functions backing the operators
   #:plus
   #:minus
   #:negate
   #:less
   #:less-or-equal
   #:greater
   #:greater-or-equal
   #:value=
   #:value/=
   #:date+
   #:date-

   ;; unit constructors
   #:years
   #:months
   #:weeks
   #:days
   #:hours
   #:minutes
   #:seconds
   #:nanos

   ;; chronology protocol
   #:chronology
   #:chronology-id
   #:+gregorian+
   #:+julian+
   #:+iso-week+
   #:fixed-from-date
   #:date-from-fixed
   #:date-field
   #:date-add
   #:date-diff
   #:with-field
   #:with-fields
   #:days-in-gregorian-month
   #:days-in-julian-month

   ;; clock protocol
   #:clock
   #:clock-now
   #:*clock*
   #:now
   #:local-offset-zone
   #:today
   #:system-clock
   #:fixed-clock
   #:fixed-clock-instant
   #:make-fixed-clock
   #:with-fixed-clock

   ;; timezone protocol
   #:tz-repository
   #:*tz-repository*
   #:default-tz-repository
   #:tzdata-available-p
   #:zone-id
   #:zone-id-p
   #:fixed-offset-zone
   #:make-fixed-offset-zone
   #:named-zone
   #:make-named-zone
   #:zone-offset-seconds
   #:zone-name
   #:+utc+
   #:zone-offset-for-instant
   #:zone-local-info
   #:moment-in-zone
   #:local-date-exists-p
   #:zoned-moment-to-instant
   #:instant-in-zone
   #:resolve-zone-id
   #:zone-abbreviation-for-instant

   ;; parsing / printing
   #:print-iso-date
   #:print-iso-time
   #:print-rfc3339
   #:print-http-date
   #:parse-iso-date
   #:parse-iso-time
   #:parse-rfc3339
   #:parse-http-date
   #:parse-moment
   #:parse-time-range

   ;; calendars (base package also hosts the reexports for /calendars subsystem)
   #:easter-western
   #:easter-orthodox
   #:hebrew-date
   #:hebrew-date-p
   #:make-hebrew-date
   #:hebrew-date-year
   #:hebrew-date-month
   #:hebrew-date-day
   #:hebrew-date-from-fixed
   #:fixed-from-hebrew-date
   #:hebrew-date-to-rd
   #:hebrew-date-from-date
   #:hebrew-year-length
   #:hebrew-leap-year-p
   #:hebrew-nisan-month
   #:rosh-hashanah
   #:passover
   #:islamic-date
   #:islamic-date-p
   #:make-islamic-date
   #:islamic-date-year
   #:islamic-date-month
   #:islamic-date-day
   #:islamic-date-from-fixed
   #:fixed-from-islamic-date
   #:islamic-date-to-rd
   #:islamic-date-from-date
   #:islamic-leap-year-p
   #:islamic-year-length
   #:islamic-date-in-gregorian-year
   #:islamic-dates-in-gregorian-year
   #:eid-al-fitr
   #:eid-al-adha
   #:islamic-new-year-date
   #:mawlid-date

   ;; astronomy (Meeus) / locations / Chinese lunisolar
   #:astro-location
   #:astro-location-p
   #:make-astro-location
   #:location
   #:location-latitude
   #:location-longitude
   #:location-elevation
   #:location-zone
   #:location-name
   #:+beijing+
   #:+tokyo+
   #:+seoul+
   #:+hanoi+
   #:+delhi+
   #:+ujjain+
   #:+jerusalem+
   #:+mecca+
   #:standard-from-universal
   #:universal-from-standard
   #:civil-date-at
   #:solar-longitude
   #:solar-longitude-after
   #:solar-longitude-date
   #:solar-declination
   #:lunar-longitude
   #:nutation-in-longitude
   #:equation-of-time
   #:spring-equinox-date
   #:autumn-equinox-date
   #:qingming-date
   #:sunrise
   #:sunset
   #:dawn
   #:dusk
   #:midday-ut
   #:+jewish-dusk-vilna+
   #:+jewish-dusk-8.5+
   #:+islamic-fajr-angle-mwl+
   #:+islamic-fajr-angle-egypt+
   #:+islamic-fajr-angle-isna+
   #:jewish-sunset
   #:jewish-nightfall
   #:jewish-day-begins
   #:jewish-shabbat-interval
   #:jewish-melacha-forbidden-p
   #:islamic-maghrib
   #:islamic-fajr
   #:islamic-isha
   #:islamic-fasting-interval
   #:islamic-fasting-p
   #:nth-new-moon
   #:new-moon-at-or-after
   #:new-moon-before
   #:chinese-new-year-date
   #:chinese-new-year-eve-date
   #:chinese-new-year-rd
   #:chinese-lunar-date
   #:duanwu-date
   #:zhongqiu-date
   #:chinese-new-year-on-or-before-rd
   #:lunisolar-from-fixed
   #:fixed-from-lunisolar
   #:lunisolar-zone
   #:lunisolar-zone-p
   #:make-lunisolar-zone
   #:lunisolar-zone-name
   #:lunisolar-zone-periods
   #:lunisolar-zone-offset
   #:+china-lunisolar-zone+
   #:+korea-lunisolar-zone+
   #:+vietnam-lunisolar-zone+

   ;; Recurrence / event schedules
   #:schedule #:schedulep
   #:occurrence-p #:map-occurrences
   #:next-occurrence #:previous-occurrence
   #:schedule-origin #:occurrence-date #:occurrences #:do-occurrences
   #:event-schedule #:register-event
   #:unknown-event #:unknown-event-source #:unknown-event-event
   #:unbounded-schedule #:unbounded-schedule-schedule
   #:unsupported-recurrence
   #:recurrence #:recurrencep
   #:daily #:weekly #:monthly #:yearly
   #:date-set #:schedule-union #:schedule-except
   #:predicate-schedule #:function-schedule #:offset-schedule
   #:parse-rrule #:print-rrule
   #:use-count #:use-until #:+tehran+ #:*persian-reference-location* #:persian-new-year-on-or-before #:persian-leap-year-p #:persian-month-length #:fixed-from-persian #:persian-from-fixed #:persian-new-year-date #:persian-dates-in-gregorian-year #:ethiopic-leap-year-p #:ethiopic-month-length #:fixed-from-ethiopic #:ethiopic-from-fixed #:ethiopic-dates-in-gregorian-year #:ethiopic-new-year-date #:+ethiopic-epoch-rd+ #:zone-suffix-not-found #:use-offset-zone #:parse-rfc3339-time #:parse-iso-duration))
(in-package #:datetime-protocol)
