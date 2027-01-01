;;; nl-dataframe-time.el --- dates, periods and Japanese eras  -*- lexical-binding: t; -*-

;;; Commentary:

;; Date parts, truncation, grouping and resampling by period, fiscal
;; years, adding months, ranges and Japanese eras.  A date is a day
;; number and a datetime milliseconds since 1970-01-01, as everywhere in
;; nl-dataframe.  A fiscal year has the number of the calendar year in
;; which it starts; the first month is April unless :first-month says
;; otherwise.

;;; Code:

(require 'cl-lib)
(require 'nl-dataframe)
(require 'nl-dataframe-group)

(defconst nl-dataframe-time--day-ms 86400000)

(defun nl-dataframe-time--leap-p (y)
  "Non-nil when Y is a leap year."
  (and (= 0 (mod y 4)) (or (/= 0 (mod y 100)) (= 0 (mod y 400)))))

(defun nl-dataframe-time--month-days (y m)
  "Number of days of month M of year Y."
  (cond ((= m 2) (if (nl-dataframe-time--leap-p y) 29 28))
        ((or (= m 4) (= m 6) (= m 9) (= m 11)) 30)
        (t 31)))

(defun nl-dataframe-time--type (value type fn)
  "TYPE, or `date' when it is nil; VALUE is checked for FN."
  (unless (integerp value)
    (nl-dataframe--fail fn "not a date or datetime value: " value))
  (unless (memq type '(nil date datetime))
    (nl-dataframe--fail fn "not a date or datetime type: " type))
  (or type 'date))

(defun nl-dataframe-time--day (value type)
  "Day number of VALUE of TYPE."
  (if (eq type 'datetime) (floor value nl-dataframe-time--day-ms) value))

(defun nl-dataframe-time--rest (value type)
  "Milliseconds since midnight of VALUE of TYPE."
  (if (eq type 'datetime) (mod value nl-dataframe-time--day-ms) 0))

(defun nl-dataframe-time--check-first (first fn)
  "The first month FIRST of a fiscal year, April when nil; FN for errors."
  (let ((first (or first 4)))
    (unless (and (integerp first) (>= first 1) (<= first 12))
      (nl-dataframe--fail fn "the first month is not from 1 to 12: " first))
    first))

;;;; Parts

(defconst nl-dataframe-time--parts
  '(year month day hour minute second millisecond weekday yearday week iso-year
         quarter fiscal-year fiscal-quarter fiscal-month days-in-month
         month-start month-end leap-year))

(defun nl-dataframe-time--part (value type part first)
  "PART of VALUE of TYPE; FIRST is the first month of the fiscal year."
  (let* ((day (nl-dataframe-time--day value type))
         (rest (nl-dataframe-time--rest value type)))
    (cond
     ((eq part 'hour) (/ rest 3600000))
     ((eq part 'minute) (% (/ rest 60000) 60))
     ((eq part 'second) (% (/ rest 1000) 60))
     ((eq part 'millisecond) (% rest 1000))
     ((eq part 'weekday) (mod (+ day 3) 7))
     ((or (eq part 'week) (eq part 'iso-year))
      (let* ((thursday (+ (- day (mod (+ day 3) 7)) 3))
             (y (car (nl-dataframe--civil-from-days thursday))))
        (if (eq part 'iso-year)
            y
          (1+ (/ (- thursday (nl-dataframe--days-from-civil y 1 1)) 7)))))
     (t
      (let* ((c (nl-dataframe--civil-from-days day))
             (y (car c))
             (m (cadr c))
             (d (nth 2 c)))
        (pcase part
          ('year y)
          ('month m)
          ('day d)
          ('yearday (1+ (- day (nl-dataframe--days-from-civil y 1 1))))
          ('quarter (1+ (/ (1- m) 3)))
          ('fiscal-year (if (>= m first) y (1- y)))
          ('fiscal-quarter (1+ (/ (mod (- m first) 12) 3)))
          ('fiscal-month (1+ (mod (- m first) 12)))
          ('days-in-month (nl-dataframe-time--month-days y m))
          ('month-start (if (= d 1) t :false))
          ('month-end (if (= d (nl-dataframe-time--month-days y m)) t :false))
          ('leap-year (if (nl-dataframe-time--leap-p y) t :false))))))))

(cl-defun nl-dataframe-date-part (value part &key type first-month)
  "PART of the date VALUE, or of a datetime with :type `datetime'.
PART is one of year month day hour minute second millisecond weekday
\(Monday is 0) yearday week iso-year (ISO 8601 weeks) quarter fiscal-year
fiscal-quarter fiscal-month days-in-month month-start month-end
leap-year.  FIRST-MONTH starts the fiscal year, April by default.
nil gives nil."
  (let ((fn 'nl-dataframe-date-part))
    (unless (memq part nl-dataframe-time--parts)
      (nl-dataframe--fail fn "unknown part " part))
    (and value
         (nl-dataframe-time--part value (nl-dataframe-time--type value type fn) part
                                  (nl-dataframe-time--check-first first-month fn)))))

(defun nl-dataframe-time--column (frame column fn)
  "Return (TYPE . VECTOR) of the date column COLUMN of FRAME, for FN."
  (let ((type (nl-dataframe--type-of frame column fn))
        (vec (nl-dataframe--col frame column fn)))
    (unless (or (memq type '(date datetime))
                ;; A column with no value at all has no date type.
                (cl-every #'null vec))
      (nl-dataframe--fail fn "column " (nl-dataframe--quote column) " is of type "
                          (symbol-name type) ", not date or datetime"))
    (cons (if (eq type 'datetime) 'datetime 'date) vec)))

(defun nl-dataframe-time--map (vec function)
  "A new vector of FUNCTION of the values of VEC; missing stays missing."
  (let* ((n (length vec))
         (out (make-vector n nil))
         (i 0))
    (while (< i n)
      (let ((x (aref vec i)))
        (when x (aset out i (funcall function x))))
      (setq i (1+ i)))
    out))

(cl-defun nl-dataframe-with-part (frame new column part &key first-month)
  "FRAME with column NEW holding PART of the date column COLUMN.
PART and FIRST-MONTH are those of `nl-dataframe-date-part'."
  (let* ((fn 'nl-dataframe-with-part)
         (col (nl-dataframe-time--column frame column fn))
         (type (car col))
         (first (nl-dataframe-time--check-first first-month fn)))
    (unless (memq part nl-dataframe-time--parts)
      (nl-dataframe--fail fn "unknown part " part))
    (nl-dataframe--set-column
     frame new (if (memq part '(month-start month-end leap-year)) 'bool 'int)
     (nl-dataframe-time--map (cdr col)
                             (lambda (x) (nl-dataframe-time--part x type part first))))))

;;;; Periods

(defconst nl-dataframe-time--units
  '(year half quarter month week day hour minute second fiscal-year
         fiscal-half fiscal-quarter))

(defun nl-dataframe-time--truncate (value type unit first week-start)
  "Start of the UNIT that holds VALUE of TYPE.
FIRST is the first month of the fiscal year, WEEK-START the first
weekday of a week, Monday 0."
  (let ((day (nl-dataframe-time--day value type)))
    (cond
     ((memq unit '(hour minute second))
      (if (eq type 'datetime)
          (let ((size (cond ((eq unit 'hour) 3600000) ((eq unit 'minute) 60000) (t 1000))))
            (- value (mod value size)))
        value))
     (t
      (let ((start
             (cond
              ((eq unit 'day) day)
              ((eq unit 'week) (- day (mod (- (mod (+ day 3) 7) week-start) 7)))
              (t
               (let* ((c (nl-dataframe--civil-from-days day))
                      (y (car c))
                      (m (cadr c))
                      (size (cond ((eq unit 'month) 1)
                                  ((memq unit '(quarter fiscal-quarter)) 3)
                                  ((memq unit '(half fiscal-half)) 6)
                                  (t 12)))
                      (origin (if (memq unit '(fiscal-year fiscal-half fiscal-quarter))
                                  (1- first)
                                0))
                      (total (+ (* y 12) (1- m)))
                      (begin (- total (mod (- total origin) size))))
                 (nl-dataframe--days-from-civil (floor begin 12) (1+ (mod begin 12)) 1))))))
        (if (eq type 'datetime) (* start nl-dataframe-time--day-ms) start))))))

(defun nl-dataframe-time--unit-args (unit first week-start fn)
  "Check UNIT, FIRST and WEEK-START for FN; return (FIRST . WEEK-START)."
  (unless (memq unit nl-dataframe-time--units)
    (nl-dataframe--fail fn "unknown unit " unit))
  (let ((week-start (or week-start 0)))
    (unless (and (integerp week-start) (>= week-start 0) (< week-start 7))
      (nl-dataframe--fail fn "the week start is not from 0 (Monday) to 6: " week-start))
    (cons (nl-dataframe-time--check-first first fn) week-start)))

(cl-defun nl-dataframe-truncate-date (value unit &key type first-month week-start)
  "The start of the UNIT that holds the date VALUE, as a date.
With :type `datetime' VALUE and the result are datetimes.  UNIT is year
half quarter month week day hour minute second fiscal-year fiscal-half
or fiscal-quarter.  nil gives nil."
  (let* ((fn 'nl-dataframe-truncate-date)
         (args (nl-dataframe-time--unit-args unit first-month week-start fn)))
    (and value
         (nl-dataframe-time--truncate value (nl-dataframe-time--type value type fn)
                                      unit (car args) (cdr args)))))

(cl-defun nl-dataframe-with-period (frame new column unit &key first-month week-start)
  "FRAME with column NEW holding the start of the UNIT of date column COLUMN.
The arguments are those of `nl-dataframe-truncate-date'."
  (let* ((fn 'nl-dataframe-with-period)
         (col (nl-dataframe-time--column frame column fn))
         (type (car col))
         (args (nl-dataframe-time--unit-args unit first-month week-start fn)))
    (nl-dataframe--set-column
     frame new type
     (nl-dataframe-time--map (cdr col)
                             (lambda (x) (nl-dataframe-time--truncate
                                          x type unit (car args) (cdr args)))))))

(cl-defun nl-dataframe-group-by-period (frame column unit aggs &key keys first-month
                                              week-start (skip-missing t))
  "Group FRAME by KEYS and by the UNIT of the date column COLUMN.
AGGS are those of `nl-dataframe-group-by'.  The result has the keys, the
column COLUMN with the start of each period and the aggregates, sorted
by keys and period.  Only periods with rows appear; see
`nl-dataframe-resample' for the empty ones."
  (let ((keys (append (nl-dataframe--name-list keys) (list column))))
    (nl-dataframe-group-by
     (nl-dataframe-with-period frame column column unit
                               :first-month first-month :week-start week-start)
     keys aggs :sort t :skip-missing skip-missing)))

;;;; Months and ranges

(defun nl-dataframe-time--add-months (value type n keep-end)
  "VALUE of TYPE moved by N months.
The day stays, or becomes the last of a shorter month.  With KEEP-END
the last day of a month becomes the last day."
  (let* ((c (nl-dataframe--civil-from-days (nl-dataframe-time--day value type)))
         (y (car c))
         (m (cadr c))
         (d (nth 2 c))
         (total (+ (* y 12) (1- m) n))
         (ny (floor total 12))
         (nm (1+ (mod total 12)))
         (last (nl-dataframe-time--month-days ny nm))
         (nd (if (and keep-end (= d (nl-dataframe-time--month-days y m)))
                 last
               (min d last)))
         (day (nl-dataframe--days-from-civil ny nm nd)))
    (if (eq type 'datetime)
        (+ (* day nl-dataframe-time--day-ms) (nl-dataframe-time--rest value type))
      day)))

(cl-defun nl-dataframe-add-months (value months &key type keep-end)
  "The date VALUE moved by MONTHS months (negative: back).
A day that the new month lacks becomes its last day: 01-31 and one month
is the end of February.  With KEEP-END the last day of a month stays the
last day.  With :type `datetime' VALUE is a datetime.  nil gives nil."
  (let ((fn 'nl-dataframe-add-months))
    (unless (integerp months)
      (nl-dataframe--fail fn "not a whole number of months: " months))
    (and value
         (nl-dataframe-time--add-months value (nl-dataframe-time--type value type fn)
                                        months keep-end))))

(cl-defun nl-dataframe-with-months (frame new column months &key keep-end)
  "FRAME with column NEW: the date column COLUMN moved by MONTHS months.
KEEP-END is that of `nl-dataframe-add-months'."
  (let* ((fn 'nl-dataframe-with-months)
         (col (nl-dataframe-time--column frame column fn))
         (type (car col)))
    (unless (integerp months)
      (nl-dataframe--fail fn "not a whole number of months: " months))
    (nl-dataframe--set-column
     frame new type
     (nl-dataframe-time--map (cdr col)
                             (lambda (x) (nl-dataframe-time--add-months x type months keep-end))))))

(defun nl-dataframe-time--step (start type unit n)
  "The value N units of UNIT after START of TYPE.
Months are counted from START, so 01-31 gives 02-28 and then 03-31."
  (let ((size (pcase unit
                ('day nl-dataframe-time--day-ms)
                ('week (* 7 nl-dataframe-time--day-ms))
                ('hour 3600000)
                ('minute 60000)
                ('second 1000))))
    (cond
     (size (+ start (if (eq type 'datetime) (* n size) (* n (/ size nl-dataframe-time--day-ms)))))
     (t (nl-dataframe-time--add-months
         start type
         (* n (cond ((eq unit 'month) 1)
                    ((memq unit '(quarter fiscal-quarter)) 3)
                    ((memq unit '(half fiscal-half)) 6)
                    (t 12)))
         nil)))))

(cl-defun nl-dataframe-date-range (start &optional end &key periods (unit 'day) (step 1) type)
  "A vector of dates from START, up to END or PERIODS long.
START and END are ISO strings or numbers.  Each value is STEP times UNIT
after the one before, counted from START; UNIT is day week month
quarter half year hour minute or second.  The result holds datetimes
when UNIT is shorter than a day, START is a datetime string or TYPE says
so.  END is included when the steps reach it; STEP may be negative."
  (let ((fn 'nl-dataframe-date-range))
    (unless (memq unit nl-dataframe-time--units)
      (nl-dataframe--fail fn "unknown unit " unit))
    (unless (and (integerp step) (/= step 0))
      (nl-dataframe--fail fn "the step is not a whole number other than 0: " step))
    (unless (if periods (and (not end) (integerp periods) (>= periods 0)) end)
      (nl-dataframe--fail fn "give an end or a number of periods"))
    (unless type
      (setq type (if (or (memq unit '(hour minute second))
                         (and (stringp start) (> (length start) 10)))
                     'datetime 'date)))
    (let ((value (lambda (x)
                   (cond ((integerp x) x)
                         ((eq type 'datetime) (nl-dataframe-datetime x))
                         (t (nl-dataframe-date x))))))
      (setq start (funcall value start))
      (when end (setq end (funcall value end))))
    (let ((out nil)
          (i 0)
          (more t))
      (while more
        (let ((x (nl-dataframe-time--step start type unit (* i step))))
          (if (if periods
                  (>= i periods)
                (if (> step 0) (> x end) (< x end)))
              (setq more nil)
            (push x out)
            (setq i (1+ i)))))
      (vconcat (nreverse out)))))

;;;; Resampling

(cl-defun nl-dataframe-resample (frame column unit aggs &key keys first-month week-start
                                       start end (skip-missing t))
  "One row for every UNIT of the date column COLUMN, also the empty ones.
AGGS are those of `nl-dataframe-group-by'; an empty period has count and
sum 0, mean, min and max missing.  With KEYS each group of keys gets the
periods from its own first to its own last; START and END (ISO strings
or numbers) widen or narrow that.  Rows without a date are dropped.
The result is sorted by keys and period."
  (let* ((fn 'nl-dataframe-resample)
         (keys (nl-dataframe--name-list keys))
         (col (nl-dataframe-time--column frame column fn))
         (type (car col))
         (args (nl-dataframe-time--unit-args unit first-month week-start fn))
         (vec (cdr col))
         (present nil))
    (dotimes (i (length vec))
      (when (aref vec i) (push i present)))
    (let* ((rows (nl-dataframe--take-rows frame (vconcat (nreverse present))))
           (f (nl-dataframe-with-period rows column column unit
                                        :first-month first-month :week-start week-start))
           (f (if (= (nl-dataframe-row-count f) 0)
                  f
                (apply #'nl-dataframe-sort f (append keys (list column)))))
           (n (nl-dataframe-row-count f))
           (periods (nl-dataframe--col f column fn))
           (found (nl-dataframe--group-ids f keys fn))
           (ids (car found))
           (groups (if (= n 0) 0 (cdr found)))
           (first (make-vector groups nil))
           (last (make-vector groups nil))
           (offset (make-vector groups 0))
           (grid (make-vector groups nil))
           (limit (lambda (x)
                    (and x (nl-dataframe-time--truncate
                            (cond ((integerp x) x)
                                  ((eq type 'datetime) (nl-dataframe-datetime x))
                                  (t (nl-dataframe-date x)))
                            type unit (car args) (cdr args)))))
           (from (funcall limit start))
           (to (funcall limit end))
           (total 0)
           (keep nil)
           (out-rows nil)
           (out-periods nil))
      (dotimes (i n)
        (let ((g (aref ids i)))
          (unless (aref first g) (aset first g i))
          (aset last g i)))
      (dotimes (g groups)
        (let ((p (or from (aref periods (aref first g))))
              (stop (or to (aref periods (aref last g))))
              (table (make-hash-table :test 'eql)))
          (aset offset g total)
          (while (<= p stop)
            (puthash p total table)
            (push (aref first g) out-rows)
            (push p out-periods)
            (setq total (1+ total)
                  p (nl-dataframe-time--step p type unit 1)))
          (aset grid g table)))
      (dotimes (i n)
        (let ((cell (gethash (aref periods i) (aref grid (aref ids i)))))
          (when cell
            (push (cons i cell) keep))))
      (setq keep (nreverse keep))
      (let* ((used (nl-dataframe--take-rows f (vconcat (mapcar #'car keep))))
             (layout (nl-dataframe--layout (vconcat (mapcar #'cdr keep)) total))
             (out-rows (vconcat (nreverse out-rows)))
             (names nil)
             (types nil)
             (cols nil))
        (dolist (key keys)
          (push key names)
          (push (nl-dataframe--type-of f key fn) types)
          (push (nl-dataframe--gather (nl-dataframe--col f key fn) out-rows) cols))
        (push column names)
        (push type types)
        (push (vconcat (nreverse out-periods)) cols)
        (dolist (spec aggs)
          (let ((done (nl-dataframe--aggregate used spec layout total skip-missing fn)))
            (push (car done) names)
            (push (cadr done) types)
            (push (cddr done) cols)))
        (nl-dataframe--build (nl-dataframe--check-names (vconcat (nreverse names)) fn)
                             (vconcat (nreverse types))
                             (vconcat (nreverse cols))
                             total)))))

;;;; Japanese eras

;; Japan took the Gregorian calendar on 1873-01-01, the first day of
;; Meiji 6; earlier dates of the lunisolar calendar are not handled.
(defconst nl-dataframe-time--eras
  '(("令和" "R" 2019 5 1)
    ("平成" "H" 1989 1 8)
    ("昭和" "S" 1926 12 25)
    ("大正" "T" 1912 7 30)
    ("明治" "M" 1868 1 1))
  "Eras, newest first: name, letter and first day.")

(defconst nl-dataframe-time--era-re
  (concat "\\`\\(令和\\|平成\\|昭和\\|大正\\|明治\\|[MTSHR]\\) ?"
          "\\(元\\|[0-9]+\\) ?\\(?:年\\|[./-]\\) ?"
          "\\([0-9]+\\) ?\\(?:月\\|[./-]\\) ?\\([0-9]+\\) ?日?\\'"))

(defun nl-dataframe-time--first-era-day ()
  "Day number of 1873-01-01."
  (nl-dataframe--days-from-civil 1873 1 1))

(cl-defun nl-dataframe-wareki (value &optional style &key type)
  "The Japanese era text of the date VALUE, nil for nil.
STYLE is `long' (令和8年12月31日), `short' (R8.12.31), `month'
\(令和8年12月) or `year' (令和8年).  The first year of an era is written
元年 (short: 1).  Dates before Meiji 6 (1873) are an error."
  (let ((fn 'nl-dataframe-wareki))
    (setq style (or style 'long))
    (unless (memq style '(long short month year))
      (nl-dataframe--fail fn "unknown style " style))
    (when value
      (let ((day (nl-dataframe-time--day value (nl-dataframe-time--type value type fn))))
        (when (< day (nl-dataframe-time--first-era-day))
          (nl-dataframe--fail fn "no era for a date before 1873-01-01: "
                              (nl-dataframe-date-string day)))
        (let* ((c (nl-dataframe--civil-from-days day))
               (era (cl-find-if (lambda (e)
                                  (>= day (apply #'nl-dataframe--days-from-civil (cddr e))))
                                nl-dataframe-time--eras))
               (year (1+ (- (car c) (nth 2 era))))
               (text (if (= year 1) "元" (number-to-string year))))
          (pcase style
            ('long (format "%s%s年%d月%d日" (car era) text (cadr c) (nth 2 c)))
            ('short (format "%s%d.%d.%d" (cadr era) year (cadr c) (nth 2 c)))
            ('month (format "%s%s年%d月" (car era) text (cadr c)))
            ('year (format "%s%s年" (car era) text))))))))

(defun nl-dataframe-time--ascii (string)
  "STRING with full-width digits and marks as ASCII, trimmed."
  (let ((out (apply #'string
                    (mapcar (lambda (c)
                              (cond ((and (>= c #xff01) (<= c #xff5e)) (- c #xfee0))
                                    ((= c #x3000) ?\s)
                                    (t c)))
                            (append string nil)))))
    (when (string-match "\\` +" out) (setq out (substring out (match-end 0))))
    (when (string-match " +\\'" out) (setq out (substring out 0 (match-beginning 0))))
    out))

(defun nl-dataframe-parse-wareki (string)
  "Day number of the Japanese era date STRING, or nil.
It reads 令和8年12月31日, 令和元年5月1日, R8.12.31 and R8/12/31, also with
full-width digits.  A day outside its era (平成31年5月1日) gives nil."
  (let ((case-fold-search nil))
    (when (stringp string)
      (let ((s (nl-dataframe-time--ascii string)))
        (when (string-match nl-dataframe-time--era-re s)
          (let* ((name (match-string 1 s))
                 (ys (match-string 2 s))
                 (m (string-to-number (match-string 3 s)))
                 (d (string-to-number (match-string 4 s)))
                 (tail nl-dataframe-time--eras)
                 (next nil))
            (while (and tail (not (or (equal name (car (car tail)))
                                      (equal name (cadr (car tail))))))
              (setq next (car tail)
                    tail (cdr tail)))
            (let* ((era (car tail))
                   (n (if (equal ys "元") 1 (string-to-number ys)))
                   (y (+ (nth 2 era) n -1)))
              (when (and (>= n 1) (>= m 1) (<= m 12) (>= d 1)
                         (<= d (nl-dataframe-time--month-days y m)))
                (let ((day (nl-dataframe--days-from-civil y m d)))
                  (and (>= day (max (apply #'nl-dataframe--days-from-civil (cddr era))
                                    (nl-dataframe-time--first-era-day)))
                       (or (not next)
                           (< day (apply #'nl-dataframe--days-from-civil (cddr next))))
                       day))))))))))

(defun nl-dataframe-wareki-date (string)
  "Day number of the Japanese era date STRING; an error when it is none."
  (or (nl-dataframe-parse-wareki string)
      (nl-dataframe--fail 'nl-dataframe-wareki-date "not a Japanese era date: " string)))

(defun nl-dataframe-with-wareki (frame new column &optional style)
  "FRAME with column NEW: the era text of the date column COLUMN in STYLE."
  (let* ((fn 'nl-dataframe-with-wareki)
         (col (nl-dataframe-time--column frame column fn))
         (type (car col)))
    (nl-dataframe--set-column
     frame new 'string
     (nl-dataframe-time--map
      (cdr col) (lambda (x) (nl-dataframe-wareki x style :type type))))))

(cl-defun nl-dataframe-with-wareki-date (frame new column &key (on-error 'error))
  "FRAME with date column NEW read from the era texts of column COLUMN.
ON-ERROR is `error' or `missing' for a text that is no era date."
  (let* ((fn 'nl-dataframe-with-wareki-date)
         (vec (nl-dataframe--col frame column fn))
         (n (length vec))
         (out (make-vector n nil)))
    (unless (memq on-error '(error missing))
      (nl-dataframe--fail fn "unknown :on-error " on-error))
    (dotimes (i n)
      (let ((x (aref vec i)))
        (when (and x (not (equal x "")))
          (let ((day (nl-dataframe-parse-wareki x)))
            (when (and (not day) (eq on-error 'error))
              (nl-dataframe--fail fn "column " (nl-dataframe--quote column) " row " i
                                  ": not a Japanese era date: " x))
            (aset out i day)))))
    (nl-dataframe--set-column frame new 'date out)))

(provide 'nl-dataframe-time)

;;; nl-dataframe-time.el ends here
