;;; nl-dataframe-csv-test.el --- tests of CSV  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-dataframe)
(require 'nl-dataframe-csv)

(defmacro nl-dataframe-csv-test--with-file (file &rest body)
  (declare (indent 1))
  `(let ((,file (make-temp-file "nl-dataframe-test-")))
     (unwind-protect (progn ,@body)
       (delete-file ,file))))

(defun nl-dataframe-csv-test--col (frame name)
  (append (nl-dataframe-column frame name) nil))

(ert-deftest nl-dataframe-csv-test-types ()
  (let ((f (nl-dataframe-read-csv-string
            (concat "i,f,d,b,s,z,plus,long,sp,e,empty\n"
                    "1,1,2026-12-31,true, ,007,+1,1234567890123456, 1,\"\",\n"
                    "-2,2.5,2026-01-01,False,x,010,2,1,2,a,\n"
                    ",NaN,,,\"\",0,3,2,3,,\n"))))
    (should (equal (nl-dataframe-types f)
                   '(int float date bool string string string string string string any)))
    (should (equal (nl-dataframe-csv-test--col f "i") '(1 -2 nil)))
    (should (equal (nl-dataframe-csv-test--col f "f") '(1.0 2.5 nil)))
    (should (equal (nl-dataframe-csv-test--col f "d") '(20818 20454 nil)))
    (should (equal (nl-dataframe-csv-test--col f "b") '(t :false nil)))
    (should (equal (nl-dataframe-csv-test--col f "s") '(" " "x" "")))
    (should (equal (nl-dataframe-csv-test--col f "z") '("007" "010" "0")))
    (should (equal (nl-dataframe-csv-test--col f "e") '("" "a" nil)))
    (should (equal (nl-dataframe-csv-test--col f "empty") '(nil nil nil)))))

(ert-deftest nl-dataframe-csv-test-quotes-and-lines ()
  (let ((f (nl-dataframe-read-csv-string
            "a,\"b,1\"\r\n\"x\r\ny\",\"say \"\"hi\"\"\"\r\n\r\n%s,100%d\r\n")))
    (should (equal (nl-dataframe-names f) '("a" "b,1")))
    (should (equal (nl-dataframe-rows f) '(("x\r\ny" "say \"hi\"") ("%s" "100%d")))))
  (should (equal (nl-dataframe-rows (nl-dataframe-read-csv-string "a,b\r1,2\r3,4\r"))
                 '((1 2) (3 4))))
  (should (equal (nl-dataframe-rows (nl-dataframe-read-csv-string "a,b\n1\n"))
                 '((1 nil))))
  (should (equal (nl-dataframe-rows (nl-dataframe-read-csv-string "x\n1\n\n3\n"))
                 '((1) (nil) (3))))
  (should (= (nl-dataframe-column-count (nl-dataframe-read-csv-string "")) 0))
  (should-error (nl-dataframe-read-csv-string "a\n1,2\n") :type 'nl-dataframe-error)
  (should-error (nl-dataframe-read-csv-string "a\n\"x\n") :type 'nl-dataframe-error)
  (should-error (nl-dataframe-read-csv-string "a\n\"x\"y\n") :type 'nl-dataframe-error))

(ert-deftest nl-dataframe-csv-test-options ()
  (let ((f (nl-dataframe-read-csv-string
            "note\nk\tn\tv\n001\t\"1,234\"\tNA\n002\t5\tx\n"
            :skip 1 :separator ?\t :thousands t :missing '("NA")
            :types '(("k" . string)))))
    (should (equal (nl-dataframe-rows f) '(("001" 1234 nil) ("002" 5 "x")))))
  (should (equal (nl-dataframe-rows (nl-dataframe-read-csv-string
                                     "k\n\"1,234\"\n"))
                 '(("1,234"))))
  (should (equal (nl-dataframe-names (nl-dataframe-read-csv-string "1,2\n" :header nil))
                 '("column-1" "column-2")))
  (should (equal (nl-dataframe-names (nl-dataframe-read-csv-string "a,a,\n1,2,3\n"))
                 '("a" "a.1" "column-3")))
  (should (equal (nl-dataframe-types
                  (nl-dataframe-read-csv-string
                   "d,n\n2026-12-31 08:00,7\n" :types '(("d" . datetime) ("n" . float))))
                 '(datetime float)))
  (should-error (nl-dataframe-read-csv-string "n\nx\n" :types '(("n" . int)))
                :type 'nl-dataframe-error))

(ert-deftest nl-dataframe-csv-test-record-boundaries ()
  (should (equal (nl-dataframe-rows
                  (nl-dataframe-read-csv-string "\na,b\n1,2\n\n3,4"))
                 '((1 2) (3 4))))
  (should (equal (nl-dataframe-rows
                  (nl-dataframe-read-csv-string "a\n\"\"\n\nNaN\n\"NaN\""))
                 '(("") (nil) (nil) ("NaN"))))
  ;; A malformed quoted record takes precedence over earlier row/type errors.
  (should (equal (cadr (should-error
                        (nl-dataframe-read-csv-string "a\n1,2\n\"x\n")
                        :type 'nl-dataframe-error))
                 "nl-dataframe-read-csv: a quoted field does not end, record 3"))
  (should (equal (cadr (should-error
                        (nl-dataframe-read-csv-string "a\n\n\"x\"y")
                        :type 'nl-dataframe-error))
                 "nl-dataframe-read-csv: text after a closing quote, record 3"))
  (should (equal (cadr (should-error
                        (nl-dataframe-read-csv-string "a,b\n1,2\n\n3,4,5")
                        :type 'nl-dataframe-error))
                 "nl-dataframe-read-csv: row 1 has more than 2 fields"))
  (should (equal (nl-dataframe-names
                  (nl-dataframe-read-csv-string "a,a.1,a,a.2,a"))
                 '("a" "a.1" "a.2" "a.2.1" "a.3"))))

(ert-deftest nl-dataframe-csv-test-large-records ()
  (let* ((text (concat (mapconcat #'identity (make-list 19999 "x") ",")
                       ",\"last, field\""))
         (frame (nl-dataframe-read-csv-string text :header nil)))
    (should (= (nl-dataframe-column-count frame) 20000))
    (should (equal (nl-dataframe-csv-test--col frame "column-20000")
                   '("last, field"))))
  (let* ((text (concat "a,b\n" (apply #'concat (make-list 10000 "1,日\n"))
                       "2,\"x,y\""))
         (frame (nl-dataframe-read-csv-string text)))
    (should (= (nl-dataframe-row-count frame) 10001))
    (should (equal (aref (nl-dataframe-column frame "b") 10000) "x,y")))
  (let* ((field (concat (make-string 500000 ?x) "\n"
                        (make-string 500000 ?y)))
         (frame (nl-dataframe-read-csv-string (concat "a,b\n1,\"" field "\""))))
    (should (equal (nl-dataframe-csv-test--col frame "b") (list field)))))

(ert-deftest nl-dataframe-csv-test-type-changes ()
  (let ((frame (nl-dataframe-read-csv-string
                (concat "a,b,c,d\n1,1.5,2026-01-01,true\n"
                        "2.5,1234567890123456,2026-01-01,False\n"
                        "3,2.5,invalid,word"))))
    (should (equal (nl-dataframe-types frame) '(float string string string)))
    (should (equal (nl-dataframe-csv-test--col frame "a") '(1.0 2.5 3.0)))
    (should (equal (nl-dataframe-csv-test--col frame "c")
                   '("2026-01-01" "2026-01-01" "invalid"))))
  (should (equal (nl-dataframe-rows
                  (nl-dataframe-read-csv-string "a\n1\n-0\n-999999999999999"))
                 '((1) (0) (-999999999999999))))
  (dolist (code '("01" "1x" "+1" " " "1234567890123456"))
    (should (equal (nl-dataframe-rows
                    (nl-dataframe-read-csv-string (concat "a\n1\n" code)))
                   (list '("1") (list code))))))

(defun nl-dataframe-csv-test--cp932 ()
  "Non-nil when this runtime, or nl-charset, can read cp932."
  (or (ignore-errors (decode-coding-string (unibyte-string #x95 #x5c) 'cp932))
      (require 'nl-charset nil t)))

(ert-deftest nl-dataframe-csv-test-line-ends-in-fields ()
  "A quoted field keeps CR LF, in a file whose lines end so as well."
  (nl-dataframe-csv-test--with-file file
    (dolist (encoding (if (nl-dataframe-csv-test--cp932) '(utf-8 cp932) '(utf-8)))
      (let ((coding-system-for-write 'no-conversion))
        (write-region (string-to-unibyte "x,y\r\n\"a\r\nb\",1\r\n") nil file nil 'silent))
      (should (equal (append (aref (nl-dataframe-column
                                    (nl-dataframe-read-csv file :encoding encoding) "x")
                                   0)
                             nil)
                     '(?a 13 10 ?b))))))

(ert-deftest nl-dataframe-csv-test-round-trip ()
  (let ((f (nl-dataframe-make
            "名前" '("表計算" "a,b" "" nil "NaN" " " "say \"x\"\nnext")
            "x" (list (+ 0.1 0.2) (/ 1.0 3) 1e300 nil -0.0 1.0e+INF 5e-324)
            "n" (list 1 nil (expt 2 40) -5 0 7 8)
            "b" '(t :false nil t t t t)
            "d" '("2026-12-31" nil "1969-01-01" nil nil nil nil)
            :types '(("d" . date)))))
    (dolist (encoding (if (nl-dataframe-csv-test--cp932) '(utf-8 cp932) '(utf-8)))
      (nl-dataframe-csv-test--with-file file
        (nl-dataframe-write-csv f file :encoding encoding)
        (should (nl-dataframe-equal
                 f (nl-dataframe-read-csv file :encoding encoding)))))
    (nl-dataframe-csv-test--with-file file
      (nl-dataframe-write-csv f file :bom t :eol "\r\n" :separator ?\;)
      (should (equal (substring (nl-dataframe--file-bytes file) 0 3)
                     (unibyte-string 239 187 191)))
      (should (nl-dataframe-equal f (nl-dataframe-read-csv file :separator ?\;))))
    ;; Without a character map this is an nl-dataframe-error as well.
    (nl-dataframe-csv-test--with-file file
      (should-error (nl-dataframe-write-csv (nl-dataframe-make "a" '("😀")) file
                                            :encoding 'cp932)
                    :type 'nl-dataframe-error)))
  (should (equal (nl-dataframe-csv-string (nl-dataframe-make "a" '("" nil)))
                 "a\n\"\"\n\n")))

(provide 'nl-dataframe-csv-test)
;;; nl-dataframe-csv-test.el ends here
