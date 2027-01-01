;;; nl-dataframe-xlsx-test.el --- tests of workbooks  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-dataframe)
(require 'nl-dataframe-xlsx)
(require 'nl-xlsx-write)

(defmacro nl-dataframe-xlsx-test--with (var sheets &rest body)
  "Bind VAR to a new workbook file holding SHEETS while BODY runs."
  (declare (indent 2))
  `(let ((,var (make-temp-file "nl-dataframe" nil ".xlsx")))
     (unwind-protect
         (progn (nl-xlsx-write ,var ,sheets) ,@body)
       (delete-file ,var))))

(defun nl-dataframe-xlsx-test--col (frame name)
  (append (nl-dataframe-column frame name) nil))

(defun nl-dataframe-xlsx-test--warned (result text)
  (cl-some (lambda (w) (string-match-p (regexp-quote text) w)) (plist-get result :warnings)))

(ert-deftest nl-dataframe-xlsx-test-headers ()
  (nl-dataframe-xlsx-test--with file
      (list (list :name "s"
                  :rows (list (list "name" "" "name" 2026 "two\nlines" "name_2")
                              (list "a" 1 "x" 2 3 4)
                              (list "b" 2 "y" 3 4 "１２"))))
    (let* ((r (nl-dataframe-read-xlsx-result file))
           (f (plist-get r :frame)))
      (should (equal (nl-dataframe-names f)
                     '("name" "column_B" "name_2" "2026" "two lines" "name_2_2")))
      (should (nl-dataframe-xlsx-test--warned r "B1 is empty"))
      (should (nl-dataframe-xlsx-test--warned r "repeats"))
      (should (nl-dataframe-xlsx-test--warned r "not text"))
      (should (nl-dataframe-xlsx-test--warned r "line breaks"))
      (should (equal (nl-dataframe-type f "name_2_2") 'any))
      (should (equal (nl-dataframe-xlsx-test--col f "name_2_2") '(4 "１２")))
      (should (equal (plist-get r :range) "A1:F3")))))

(ert-deftest nl-dataframe-xlsx-test-values ()
  (nl-dataframe-xlsx-test--with file
      (list (list :name "s"
                  :rows (list (list "d" "t" "dt" "b" "x" "far")
                              (list (list :v 46387 :style '(:format "yyyy/m/d"))
                                    (list :v 0.5625 :style '(:format "h:mm"))
                                    (list :v 46387.25 :style '(:format "yyyy-mm-dd hh:mm"))
                                    t 1.5 nil)
                              (list nil nil (list :v 46388 :style '(:format "yyyy-mm-dd"))
                                    :false 2 nil)
                              (list nil nil nil nil nil nil)
                              (list nil nil nil nil nil (list :v nil :style '(:fill "FF0000"))))))
    (let ((f (nl-dataframe-read-xlsx file :warn nil)))
      (should (equal (nl-dataframe-types f) '(date string datetime bool float any)))
      (should (= (nl-dataframe-row-count f) 2))
      (should (equal (nl-dataframe-xlsx-test--col f "d")
                     (list (nl-dataframe-date "2026-12-31") nil)))
      (should (equal (nl-dataframe-xlsx-test--col f "t") '("13:30:00" nil)))
      (should (equal (nl-dataframe-xlsx-test--col f "dt")
                     (list (nl-dataframe-datetime "2026-12-31T06:00:00")
                           (nl-dataframe-datetime "2027-01-01T00:00:00"))))
      (should (equal (nl-dataframe-xlsx-test--col f "b") '(t :false)))
      (should (equal (nl-dataframe-xlsx-test--col f "x") '(1.5 2.0))))
    ;; A range keeps its empty rows; no header names columns by letters.
    (let ((f (nl-dataframe-read-xlsx file :range "D2:E4" :header nil :warn nil)))
      (should (equal (nl-dataframe-names f) '("D" "E")))
      (should (= (nl-dataframe-row-count f) 3)))
    (should-error (nl-dataframe-read-xlsx file :sheet "none") :type 'nl-dataframe-error)
    (should-error (nl-dataframe-read-xlsx file :range "A0:B2") :type 'nl-dataframe-error)))

(ert-deftest nl-dataframe-xlsx-test-errors-and-formulas ()
  (nl-dataframe-xlsx-test--with file
      (list (list :name "s" :rows (list (list "a" "b") (list 1 2))))
    (require 'nl-xlsx-formula)
    (let ((book (nl-xlsx-open file)))
      (nl-xlsx-set-formula book "s" "A3" "1/0" '(:error . "#DIV/0!"))
      (nl-xlsx-set-formula book "s" "B3" "A2+B2" 3)
      (nl-xlsx-set-formula book "s" "B4" "A2")
      (let* ((r (nl-dataframe-read-xlsx-result book :range "A1:B4"))
             (f (plist-get r :frame)))
        (should (equal (nl-dataframe-xlsx-test--col f "a") '(1 nil nil)))
        (should (equal (nl-dataframe-xlsx-test--col f "b") '(2 3 nil)))
        (should (nl-dataframe-xlsx-test--warned r "1 error values made missing"))
        (should (nl-dataframe-xlsx-test--warned r "without a stored value")))
      (let ((f (nl-dataframe-read-xlsx book :errors 'text :warn nil)))
        (should (equal (nl-dataframe-xlsx-test--col f "a") '(1 "#DIV/0!")))))))

(ert-deftest nl-dataframe-xlsx-test-merged-and-1904 ()
  (nl-dataframe-xlsx-test--with file
      (list (list :name "s" :rows (list (list "amount" nil) (list 1 2))))
    (let ((book (nl-xlsx-open file)))
      (nl-xlsx-merge-cells book "s" "A1:B1")
      (should (equal (nl-dataframe-names (nl-dataframe-read-xlsx book :warn nil))
                     '("amount" "amount_2")))))
  (should (equal (nl-dataframe-xlsx--date-value 1 t)
                 (cons 'date (nl-dataframe-date "1904-01-02"))))
  (should (equal (nl-dataframe-xlsx--date-value 1 nil)
                 (cons 'date (nl-dataframe-date "1900-01-01"))))
  (should (equal (nl-dataframe-xlsx--date-value 61 nil)
                 (cons 'date (nl-dataframe-date "1900-03-01"))))
  (should (equal (nl-dataframe-xlsx--date-value 0 nil) (cons 'string "00:00:00")))
  (should (= (nl-dataframe-xlsx--day-serial (nl-dataframe-date "2026-12-31") t)
             (- 46387 1462))))

(ert-deftest nl-dataframe-xlsx-test-write-new ()
  (let ((file (make-temp-file "nl-dataframe" nil ".xlsx"))
        (f (nl-dataframe-make "d" '("2026-12-31" nil) "n" (list 1 9007199254740993)
                              "s" '("=x" "１") "w" '("2026-01-02T03:04:05" "1899-01-01T00:00:00")
                              :types '(("d" . date) ("w" . datetime)))))
    (unwind-protect
        (progn
          (nl-dataframe-write-xlsx f file :sheet "out" :formats '(("n" . "#,##0")))
          (let ((g (nl-dataframe-read-xlsx file :warn nil)))
            (should (equal (nl-dataframe-xlsx-test--col g "d")
                           (list (nl-dataframe-date "2026-12-31") nil)))
            (should (equal (nl-dataframe-xlsx-test--col g "n") '(1 "9007199254740993")))
            (should (equal (nl-dataframe-xlsx-test--col g "s") '("=x" "１")))
            ;; 1899 is text in the book, so the column holds two kinds.
            (should (equal (nl-dataframe-xlsx-test--col g "w")
                           '("2026-01-02T03:04:05" "1899-01-01T00:00:00")))))
      (delete-file file))))

(ert-deftest nl-dataframe-xlsx-test-into ()
  (nl-dataframe-xlsx-test--with file
      (list (list :name "s" :rows (list (list "title") (list nil)
                                        (list "item" "n") (list "a" 1) (list "b" 2))))
    (let ((book (nl-xlsx-open file))
          (more (nl-dataframe-make "item" '("p" "q" "r" "s") "n" '(10 20 30 40)))
          (less (nl-dataframe-make "n" '(7) "item" '("z"))))
      (nl-xlsx-add-table book "s" "A3:B5" "Sales")
      (nl-xlsx-set-table book "Sales" :totals-row t)
      (nl-xlsx-set-table-column book "Sales" "n" :totals-function 'sum)
      ;; The totals row is no data, whichever way it is read.
      (should (= (nl-dataframe-row-count (nl-dataframe-read-xlsx book :table "Sales" :warn nil)) 2))
      (let ((r (nl-dataframe-read-xlsx-result book :range "A3:B6")))
        (should (= (nl-dataframe-row-count (plist-get r :frame)) 2))
        (should (nl-dataframe-xlsx-test--warned r "totals row")))
      (let ((done (nl-dataframe-write-xlsx-into book more :table "Sales")))
        (should (equal (plist-get done :range) "A3:B8")))
      (let ((g (nl-dataframe-read-xlsx book :table "Sales" :warn nil)))
        (should (equal (nl-dataframe-xlsx-test--col g "n") '(10 20 30 40))))
      (nl-dataframe-write-xlsx-into book less :table "Sales")
      (let ((g (nl-dataframe-read-xlsx book :table "Sales" :warn nil)))
        (should (equal (nl-dataframe-xlsx-test--col g "item") '("z")))
        (should (= (nl-dataframe-row-count g) 1)))
      (should-not (nl-xlsx-get book "s" "A7"))
      (should-error (nl-dataframe-write-xlsx-into
                     book (nl-dataframe-make "other" '(1)) :table "Sales")
                    :type 'nl-dataframe-error)
      ;; A table does not grow over other values.
      (nl-xlsx-set book "s" "A7" "note")
      (should-error (nl-dataframe-write-xlsx-into book more :table "Sales")
                    :type 'nl-dataframe-error))
    ;; A range is emptied beyond the frame; a new sheet is added.
    (nl-dataframe-write-xlsx-into file (nl-dataframe-make "k" '(1)) :range "A3:B5" :sheet "s")
    (let ((book (nl-xlsx-open file)))
      (should (equal (nl-xlsx-get book "s" "A4") 1))
      (should-not (nl-xlsx-get book "s" "B5")))
    (let ((done (nl-dataframe-write-xlsx-into file (nl-dataframe-make "d" '(0) :types '(("d" . date)))
                                              :sheet "new" :cell "B2")))
      (should (equal (plist-get done :range) "B2:B3"))
      (should (equal (nl-dataframe-xlsx-test--col
                      (nl-dataframe-read-xlsx file :sheet "new" :warn nil) "d")
                     '(0))))
    (let ((done (nl-dataframe-write-xlsx-into file (nl-dataframe-make "title" nil) :sheet "s")))
      (should (string-match-p "still there" (car (plist-get done :warnings)))))
    (should-error (nl-dataframe-write-xlsx-into file (nl-dataframe-make "k" '(1 2 3))
                                                :range "A1:A2")
                  :type 'nl-dataframe-error)))

(ert-deftest nl-dataframe-xlsx-test-streamed-values ()
  (nl-dataframe-xlsx-test--with file
      (list (list :name "s" :rows '(("name" "value") ("a" 1) ("b" 2))))
    (let* ((book (nl-xlsx-open file))
           (model (nl-xlsx--model book "s"))
           (actual (nl-dataframe-read-xlsx-result book)))
      (dolist (row (nl-xlsx--sheet-rows model))
        (should-not (nl-xlsx--row-parsed row)))
      (nl-xlsx-map-cells book "s" #'ignore)
      (should (equal actual (nl-dataframe-read-xlsx-result book)))
      (nl-xlsx-set book "s" "B3" 5)
      (should (equal (nl-dataframe-xlsx-test--col
                      (nl-dataframe-read-xlsx book) "value")
                     '(1 5))))))

(ert-deftest nl-dataframe-xlsx-test-streamed-formula-and-duration ()
  (nl-dataframe-xlsx-test--with file
      (list (list :name "s" :rows
                  (list '("elapsed" "table")
                        (list (list :v 1.5 :style '(:format "[h]:mm")) 2))))
    (let* ((book (nl-xlsx-open file))
           (part (nl-xlsx-sheet-part book "s"))
           (xml (nl-xlsx--part book part)))
      (nl-xlsx--put-part
       book part
       (replace-regexp-in-string
        "</sheetData>"
        "<row r=\"3\"><c r=\"B3\"><f t=\"dataTable\" ref=\"B3:B4\"/></c></row></sheetData>"
        xml t t))
      (let ((result (nl-dataframe-read-xlsx-result book :range "A1:B3")))
        (should (equal (nl-dataframe-xlsx-test--col (plist-get result :frame) "elapsed")
                       '(129600000 nil)))
        (should-not (nl-dataframe-xlsx-test--warned result "without a stored value"))
        (nl-xlsx-map-cells book "s" #'ignore)
        (should (equal result (nl-dataframe-read-xlsx-result book :range "A1:B3")))))))

;;; nl-dataframe-xlsx-test.el ends here
