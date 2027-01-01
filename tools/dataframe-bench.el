;;; dataframe-bench.el --- time the five cases of docs/DESIGN-dataframe.org  -*- lexical-binding: t; -*-

;; usage: nelisp -Q --batch -L packages/nl-dataframe/src -L packages/nl-xlsx/src
;;          -L packages/nl-zip/src -l tools/dataframe-bench.el
;; 100,000 rows and 6 columns.  The five cases of the design and the workbook
;; reading have limits on the development machine; the others are only timed.

;;; Code:

(require 'nl-dataframe)
(require 'nl-dataframe-group)
(require 'nl-dataframe-csv)
(require 'nl-dataframe-time)
(require 'nl-dataframe-reshape)
(require 'nl-dataframe-window)
(require 'nl-dataframe-json)
(require 'nl-dataframe-xlsx)
(require 'nl-xlsx-write)

(defconst dataframe-bench-rows 100000)

(defun dataframe-bench--frame ()
  "A frame of months, customers, amounts and more, the same every run."
  (let* ((n dataframe-bench-rows)
         (month (make-vector n nil))
         (customer (make-vector n nil))
         (amount (make-vector n 0))
         (rate (make-vector n 0.0))
         (day (make-vector n 0))
         (paid (make-vector n t))
         (months (make-vector 24 nil))
         (customers (make-vector 1000 nil))
         (state 1)
         (i 0))
    (dotimes (k 24)
      (aset months k (format "%d-%02d" (+ 2025 (/ k 12)) (1+ (% k 12)))))
    (dotimes (k 1000)
      (aset customers k (format "得意先%04d" k)))
    (while (< i n)
      (setq state (% (* state 48271) 2147483647))
      (aset month i (aref months (% state 24)))
      (aset customer i (aref customers (% (/ state 24) 1000)))
      (aset amount i (% state 100000))
      (aset rate i (/ (% state 9973) 100.0))
      (aset day i (+ 20000 (% state 700)))
      (aset paid i (if (= 0 (% state 3)) :false t))
      (setq i (1+ i)))
    (nl-dataframe-make "month" month "customer" customer "amount" amount
                       "rate" rate "day" day "paid" paid
                       :types '(("day" . date)))))

(defvar dataframe-bench--failed nil)

(defun dataframe-bench--time (label limit function)
  "Time FUNCTION, print LABEL and LIMIT seconds (nil: none), return the value."
  (garbage-collect)
  (let* ((start (float-time))
         (value (funcall function))
         (took (- (float-time) start)))
    (when (and limit (> took limit)) (setq dataframe-bench--failed t))
    (princ (format "%-28s %6.2f s  %s\n" label took
                   (cond ((not limit) "")
                         ((> took limit) (format "(limit %d s)  SLOW" limit))
                         (t (format "(limit %d s)" limit)))))
    value))

(defun dataframe-bench-run ()
  "Run the five cases."
  (let* ((frame (dataframe-bench--frame))
         (small (nl-dataframe-make
                 "customer" (nl-dataframe-column
                             (nl-dataframe-distinct
                              (nl-dataframe-select frame "customer"))
                             "customer")))
         (file (make-temp-file "dataframe-bench-")))
    (setq small (nl-dataframe-with small "area" '("customer")
                                   (lambda (c) (substring c -1))))
    (unwind-protect
        (progn
          (nl-dataframe-write-csv frame file)
          (dataframe-bench--time
           "filter" 1
           (lambda () (nl-dataframe-filter frame '("amount" >= 50000)
                                           '("month" /= "2026-12"))))
          (dataframe-bench--time
           "sort by two keys" 2
           (lambda () (nl-dataframe-sort frame "customer" '("amount" . desc))))
          (dataframe-bench--time
           "group-by, three aggregates" 2
           (lambda () (nl-dataframe-group-by
                       frame '("month" "customer")
                       '(("sum" sum "amount") ("mean" mean "rate") ("rows" size)))))
          (dataframe-bench--time
           "join with 1,000 rows" 2
           (lambda () (nl-dataframe-join frame small "customer" :how 'left)))
          (let ((read (dataframe-bench--time
                       "CSV reading" 8
                       (lambda () (nl-dataframe-read-csv file)))))
            (unless (= (nl-dataframe-row-count read) dataframe-bench-rows)
              (error "CSV gave %d rows" (nl-dataframe-row-count read)))))
      (delete-file file))
    (when dataframe-bench--failed (kill-emacs 1))))

(defun dataframe-bench-second ()
  "Run the cases of the second part."
  (let* ((frame (dataframe-bench--frame))
         (book (make-temp-file "dataframe-bench-" nil ".xlsx"))
         (part (nl-dataframe-head frame 10000))
         (ten (nl-dataframe-bind
               part (nl-dataframe-rename
                     (nl-dataframe-select part "amount" "rate" "day" "paid")
                     '(("amount" . "amount2") ("rate" . "rate2")
                       ("day" . "day2") ("paid" . "paid2"))))))
    (unwind-protect
        (progn
          (nl-dataframe-write-xlsx ten book)
          (dataframe-bench--time
           "xlsx 10,000 by 10" 10
           (lambda () (nl-dataframe-read-xlsx book :warn nil)))
          (dataframe-bench--time
           "group by fiscal quarter" nil
           (lambda () (nl-dataframe-group-by-period frame "day" 'fiscal-quarter
                                                    '(("sum" sum "amount")))))
          (dataframe-bench--time
           "resample by week, by paid" nil
           (lambda () (nl-dataframe-resample frame "day" 'week '(("sum" sum "amount"))
                                             :keys "paid")))
          (dataframe-bench--time
           "pivot 1,000 by 24, totals" nil
           (lambda () (nl-dataframe-pivot frame "customer" "month" '("sum" sum "amount")
                                          :totals t)))
          (dataframe-bench--time
           "melt two columns" nil
           (lambda () (nl-dataframe-melt frame :ids "customer" :columns '("amount" "rate"))))
          (dataframe-bench--time
           "rolling sum of 30, by paid" nil
           (lambda () (nl-dataframe-rolling frame "r" "rate" 30 'sum :by "paid")))
          (dataframe-bench--time
           "rank" nil (lambda () (nl-dataframe-rank frame "r" "amount")))
          (dataframe-bench--time
           "JSON lines, write and read" nil
           (lambda () (nl-dataframe-read-json-string
                       (nl-dataframe-json-string part :format 'lines)))))
      (delete-file book))))

(dataframe-bench-second)
(dataframe-bench-run)

;;; dataframe-bench.el ends here
