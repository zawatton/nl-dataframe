;;; nl-dataframe-time-test.el --- tests of dates and periods  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-dataframe)
(require 'nl-dataframe-time)

(defun nl-dataframe-time-test--d (s) (nl-dataframe-date s))

(defun nl-dataframe-time-test--dates (vec)
  (mapcar #'nl-dataframe-date-string (append vec nil)))

(defun nl-dataframe-time-test--col (frame name)
  (append (nl-dataframe-column frame name) nil))

(ert-deftest nl-dataframe-time-test-parts ()
  (let ((d (nl-dataframe-time-test--d "2024-12-31")))
    (should (equal (mapcar (lambda (p) (nl-dataframe-date-part d p))
                           '(year month day weekday yearday week iso-year quarter
                                  fiscal-year fiscal-quarter fiscal-month
                                  days-in-month month-end leap-year))
                   '(2024 12 31 1 366 1 2025 4 2024 3 9 31 t t)))
    (should (= (nl-dataframe-date-part (nl-dataframe-time-test--d "2027-03-31") 'fiscal-year) 2026))
    (should (= (nl-dataframe-date-part (nl-dataframe-time-test--d "2027-03-31") 'fiscal-year
                                       :first-month 1)
               2027))
    (should (= (nl-dataframe-date-part (nl-dataframe-datetime "1969-12-31T23:59:58.5") 'second
                                       :type 'datetime)
               58))
    (should-not (nl-dataframe-date-part nil 'year))
    (should-error (nl-dataframe-date-part d 'fortnight) :type 'nl-dataframe-error)
    (should-error (nl-dataframe-date-part "2024-12-31" 'year) :type 'nl-dataframe-error)))

(ert-deftest nl-dataframe-time-test-truncate ()
  (let* ((d (nl-dataframe-time-test--d "2026-02-18"))
         (cut (lambda (unit &rest keys)
                (nl-dataframe-date-string (apply #'nl-dataframe-truncate-date d unit keys)))))
    (should (equal (mapcar cut '(year half quarter month week day fiscal-year fiscal-half
                                      fiscal-quarter))
                   '("2026-01-01" "2026-01-01" "2026-01-01" "2026-02-01" "2026-02-16" "2026-02-18"
                     "2025-04-01" "2025-10-01" "2026-01-01")))
    (should (equal (funcall cut 'week :week-start 6) "2026-02-15"))
    (should (equal (funcall cut 'fiscal-year :first-month 10) "2025-10-01"))
    (should (equal (nl-dataframe-datetime-string
                    (nl-dataframe-truncate-date (nl-dataframe-datetime "1969-12-31T23:59:59")
                                                'hour :type 'datetime))
                   "1969-12-31T23:00:00"))))

(ert-deftest nl-dataframe-time-test-months-and-ranges ()
  (let ((move (lambda (s n &rest keys)
                (nl-dataframe-date-string
                 (apply #'nl-dataframe-add-months (nl-dataframe-time-test--d s) n keys)))))
    (should (equal (funcall move "2026-01-31" 1) "2026-02-28"))
    (should (equal (funcall move "2024-01-31" 1) "2024-02-29"))
    (should (equal (funcall move "2026-02-28" 1) "2026-03-28"))
    (should (equal (funcall move "2026-02-28" 1 :keep-end t) "2026-03-31"))
    (should (equal (funcall move "2026-01-15" -13) "2024-12-15")))
  (should (equal (nl-dataframe-time-test--dates
                  (nl-dataframe-date-range "2026-01-31" "2026-04-30" :unit 'month))
                 '("2026-01-31" "2026-02-28" "2026-03-31" "2026-04-30")))
  (should (equal (nl-dataframe-time-test--dates
                  (nl-dataframe-date-range "2026-01-03" "2026-01-01" :step -1))
                 '("2026-01-03" "2026-01-02" "2026-01-01")))
  (should (= (length (nl-dataframe-date-range "2026-01-01" nil :periods 5 :unit 'week)) 5))
  (should (equal (append (nl-dataframe-date-range "2026-01-01T00:00" "2026-01-01T02:00"
                                                  :unit 'hour)
                         nil)
                 (list (nl-dataframe-datetime "2026-01-01T00:00")
                       (nl-dataframe-datetime "2026-01-01T01:00")
                       (nl-dataframe-datetime "2026-01-01T02:00"))))
  (should-error (nl-dataframe-date-range "2026-01-01") :type 'nl-dataframe-error))

(ert-deftest nl-dataframe-time-test-resample ()
  (let* ((f (nl-dataframe-make "who" '("a" "a" "b" "a" "b")
                               "when" '("2026-01-05" "2026-03-07" "2026-02-01" "2026-01-20" nil)
                               "n" '(1 2 3 4 5)
                               :types '(("when" . date))))
         (r (nl-dataframe-resample f "when" 'month
                                   '(("sum" sum "n") ("mean" mean "n") ("rows" size))
                                   :keys "who"))
         (g (nl-dataframe-group-by-period f "when" 'quarter '(("sum" sum "n")))))
    (should (equal (nl-dataframe-time-test--col r "who") '("a" "a" "a" "b")))
    (should (equal (nl-dataframe-time-test--dates (nl-dataframe-column r "when"))
                   '("2026-01-01" "2026-02-01" "2026-03-01" "2026-02-01")))
    (should (equal (nl-dataframe-time-test--col r "sum") '(5 0 2 3)))
    (should (equal (nl-dataframe-time-test--col r "mean") '(2.5 nil 2.0 3.0)))
    (should (equal (nl-dataframe-time-test--col r "rows") '(2 0 1 1)))
    (should (equal (nl-dataframe-time-test--col g "sum") '(10 5)))
    (let ((w (nl-dataframe-resample f "when" 'month '(("sum" sum "n"))
                                    :start "2025-12-01" :end "2026-02-28")))
      (should (equal (nl-dataframe-time-test--col w "sum") '(0 5 3))))
    (should (= (nl-dataframe-row-count
                (nl-dataframe-resample (nl-dataframe-head f 0) "when" 'day '(("s" size))))
               0))))

(ert-deftest nl-dataframe-time-test-wareki ()
  (let ((w (lambda (s &optional style) (nl-dataframe-wareki (nl-dataframe-time-test--d s) style))))
    (should (equal (funcall w "2019-05-01") "令和元年5月1日"))
    (should (equal (funcall w "2019-04-30") "平成31年4月30日"))
    (should (equal (funcall w "1989-01-07") "昭和64年1月7日"))
    (should (equal (funcall w "1926-12-25") "昭和元年12月25日"))
    (should (equal (funcall w "1912-07-29") "明治45年7月29日"))
    (should (equal (funcall w "1873-01-01") "明治6年1月1日"))
    (should (equal (funcall w "2026-12-31" 'short) "R8.12.31"))
    (should (equal (funcall w "2026-12-31" 'month) "令和8年12月"))
    (should (equal (funcall w "2019-12-31" 'year) "令和元年"))
    (should-error (funcall w "1872-12-31") :type 'nl-dataframe-error))
  (dolist (pair '(("令和元年5月1日" . "2019-05-01") ("R8.12.31" . "2026-12-31")
                  ("H31/4/30" . "2019-04-30") (" 昭和６４年１月７日 " . "1989-01-07")
                  ("大正元年7月30日" . "1912-07-30") ("M6-1-1" . "1873-01-01")))
    (should (equal (nl-dataframe-date-string (nl-dataframe-parse-wareki (car pair)))
                   (cdr pair))))
  (dolist (bad '("平成31年5月1日" "令和元年4月30日" "明治5年12月1日" "令和8年2月29日"
                 "令和0年1月1日" "r8.1.1" "2026-12-31" "" nil))
    (should-not (nl-dataframe-parse-wareki bad)))
  (let* ((f (nl-dataframe-make "t" '("R8.1.1" nil "x")))
         (g (nl-dataframe-with-wareki-date f "d" "t" :on-error 'missing)))
    (should (equal (nl-dataframe-type g "d") 'date))
    (should (equal (nl-dataframe-time-test--col (nl-dataframe-with-wareki g "w" "d") "w")
                   '("令和8年1月1日" nil nil)))
    (should-error (nl-dataframe-with-wareki-date f "d" "t") :type 'nl-dataframe-error)))

;;; nl-dataframe-time-test.el ends here
