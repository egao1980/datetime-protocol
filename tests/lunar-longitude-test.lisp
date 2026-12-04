(in-package #:datetime-protocol/tests)

;;; Moon's longitude (Meeus, Astronomical Algorithms 2nd ed., ch. 47).

(defun %angle-close-p (a b tolerance)
  "True when angles A and B (degrees) are within TOLERANCE, across 0/360."
  (cl:<= (abs (cl:- (mod (cl:+ (cl:- a b) 180d0) 360d0) 180d0)) tolerance))

(deftest lunar-longitude-meeus-example-47a
  ;; Example 47.a: 1992 April 12, 0h TD (JDE 2448724.5).
  (let ((tee (float (date-rd (make-date 1992 4 12)) 0d0)))
    (testing "geometric longitude λ = 133.162655° (Σl = −1127527)"
      (ok (%angle-close-p (datetime-protocol::%geometric-lunar-longitude tee)
                          133.162655d0 1d-6)))
    (testing "apparent longitude λ + Δψ = 133.167265° (Δψ = +0.004610°)"
      (let ((moment (datetime-protocol::universal-from-dynamical tee)))
        (ok (%angle-close-p (nutation-in-longitude moment) 0.004610d0 2d-4))
        (ok (%angle-close-p (lunar-longitude moment) 133.167265d0 2d-4))))))

(deftest-parametrize lunar-longitude-de421
    ;; Apparent ecliptic longitude of date from JPL DE421 (Skyfield 1.x,
    ;; earth.at(t).observe(moon).apparent(), ecliptic_frame) at UT1 Y-M-D H:00.
    ;; Meeus ch. 47 is good to ~10″; the slack covers the simplified ΔT.
    ((y m d h expected)
     (1900 1 1 0 272.41633d0)
     (1950 6 15 0 75.94456d0)
     (1987 4 10 0 150.27552d0)
     (2000 1 1 12 223.32375d0)
     (2024 1 25 1 116.61505d0)
     (2026 2 1 1 120.50899d0)
     (2050 12 31 0 132.44003d0))
  (let ((moment (cl:+ (date-rd (make-date y m d)) (/ h 24d0))))
    (ok (%angle-close-p (lunar-longitude moment) expected 0.01d0)
        (format nil "~d-~2,'0d-~2,'0d ~2,'0dh UT: ~,5f vs ~,5f"
                y m d h (lunar-longitude moment) expected))))

(deftest lunar-longitude-range-and-motion
  ;; The Moon moves 11.8°–15.4° a day; the result is always in [0, 360).
  (let ((bad (loop for rd from (date-rd (make-date 2024 1 1))
                     below (date-rd (make-date 2025 1 1))
                   for a = (lunar-longitude (float rd 0d0))
                   for step = (mod (cl:- (lunar-longitude (cl:+ rd 1d0)) a) 360d0)
                   unless (and (cl:<= 0d0 a) (cl:< a 360d0) (cl:< 11.5d0 step 15.5d0))
                     collect (list rd a step))))
    (ok (null bad) (format nil "daily motion within 11.5°–15.5° in 2024: ~s" bad))))
