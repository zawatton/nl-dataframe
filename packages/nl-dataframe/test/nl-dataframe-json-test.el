;;; nl-dataframe-json-test.el --- tests of JSON, org and SQLite  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-dataframe)
(require 'nl-dataframe-json)
(require 'nl-dataframe-show)

(defun nl-dataframe-json-test--col (frame name)
  (append (nl-dataframe-column frame name) nil))

(ert-deftest nl-dataframe-json-test-parse ()
  (should (equal (nl-dataframe-json-parse
                  " [null, false, true, [], {}, 12345678901234567890, -1.5e2, \"a\\u00e9\\ud83d\\ude00\\n\\\"\"] ")
                 (vector nil :false t (vector) '(:object) (string-to-number "12345678901234567890")
                         -150.0 (concat "a" (string #xe9 #x1f600) "\n\""))))
  (dolist (bad '("" "[1,]" "{\"a\" 1}" "01" "\"x" "[1] 2" "tru" "{a:1}" "\"\\ud800\""))
    (should-error (nl-dataframe-json-parse bad) :type 'nl-dataframe-error))
  (let ((text "{\"a\":[null,false,[],{},123456789012345678901],\"b\":\"\\u0001\"}"))
    (should (equal (nl-dataframe-json-encode (nl-dataframe-json-parse text)) text))))

(ert-deftest nl-dataframe-json-test-frames ()
  (let* ((records "[{\"n\":1,\"b\":false,\"l\":[]},{\"n\":2.5,\"s\":\"2026-01-02\",\"l\":null}]")
         (f (nl-dataframe-read-json-string records)))
    (should (equal (nl-dataframe-names f) '("n" "b" "l" "s")))
    (should (equal (nl-dataframe-types f) '(float bool any string)))
    (should (equal (nl-dataframe-json-test--col f "b") '(:false nil)))
    (should (equal (nl-dataframe-json-test--col f "l") (list (vector) nil)))
    (should (equal (nl-dataframe-type (nl-dataframe-read-json-string records :types '(("s" . date)))
                                      "s")
                   'date))
    (dolist (format '(records columns lines))
      (should (nl-dataframe-equal
               (nl-dataframe-read-json-string (nl-dataframe-json-string f :format format)) f))))
  (let ((f (nl-dataframe-read-json-string "{\"a\":[9007199254740993,0.5]}")))
    (should (equal (nl-dataframe-type f "a") 'any))
    (should (equal (car (nl-dataframe-json-test--col f "a")) 9007199254740993)))
  (should (= (nl-dataframe-row-count (nl-dataframe-read-json-string "[]")) 0))
  (should (equal (nl-dataframe-json-string
                  (nl-dataframe-make "d" '(0) "x" (list 0.0e+NaN) :types '(("d" . date))))
                 "[{\"d\":\"1970-01-01\",\"x\":null}]"))
  (let ((file (make-temp-file "nl-dataframe" nil ".json"))
        (f (nl-dataframe-make "名前" '("あ" nil) "n" '(1 2))))
    (unwind-protect
        (progn
          (nl-dataframe-write-json f file :format 'lines)
          (should (nl-dataframe-equal (nl-dataframe-read-json file) f)))
      (delete-file file)))
  (should (equal (nl-dataframe-to-plists (nl-dataframe-make "a" '(1) "b" '(nil)))
                 '((:a 1 :b nil)))))

(ert-deftest nl-dataframe-json-test-org ()
  (let* ((text "* h\n#+NAME: one\n| x |\n| 1 |\n\n#+name: two\n| 品目 | n    | d          |      |\n|      | <4>  |            |      |\n|------+------+------------+------|\n| a\\vert{}b | 007  | 2026-01-02 | 1.5 |\n|      |      |            | 2    |\n")
         (f (nl-dataframe-from-org text :name "two"))
         (g (nl-dataframe-from-org text)))
    (should (equal (nl-dataframe-names f) '("品目" "n" "d" "column-4")))
    (should (equal (nl-dataframe-types f) '(string string date float)))
    (should (equal (nl-dataframe-json-test--col f "品目") '("a|b" nil)))
    (should (equal (nl-dataframe-json-test--col g "x") '(1)))
    (should (nl-dataframe-equal (nl-dataframe-from-org (nl-dataframe-to-org f)) f))
    (should-error (nl-dataframe-from-org text :name "three") :type 'nl-dataframe-error)))

(ert-deftest nl-dataframe-json-test-sqlite ()
  (if (not (nl-dataframe-sqlite-available-p))
      (should-error (nl-dataframe-read-sqlite "/nonexistent" "select 1")
                    :type 'nl-dataframe-error)
    (let ((file (make-temp-file "nl-dataframe" nil ".db"))
          (f (nl-dataframe-make "a \"b\"" '(1 nil) "d" '("2026-01-02" nil) "t" '(t :false)
                                "s" '("x" "") :types '(("d" . date)))))
      (unwind-protect
          (progn
            (delete-file file)
            (should (= (nl-dataframe-write-sqlite f file "T1 x") 2))
            (should-error (nl-dataframe-write-sqlite f file "T1 x") :type 'nl-dataframe-error)
            (nl-dataframe-write-sqlite f file "T1 x" :if-exists 'append)
            (let ((g (nl-dataframe-read-sqlite file "SELECT * FROM \"T1 x\""
                                               :types '(("d" . date) ("t" . bool)))))
              (should (= (nl-dataframe-row-count g) 4))
              (should (nl-dataframe-equal (nl-dataframe-head g 2) f)))
            (nl-dataframe-write-sqlite f file "T1 x" :if-exists 'replace)
            (should (equal (nl-dataframe-json-test--col
                            (nl-dataframe-read-sqlite
                             file "SELECT count(*) AS n FROM \"T1 x\" WHERE \"t\" = ?"
                             :params '(1))
                            "n")
                           '(1)))
            (should-error (nl-dataframe-read-sqlite (concat file "x") "select 1")
                          :type 'nl-dataframe-error))
        (when (file-exists-p file) (delete-file file))))))

;;; nl-dataframe-json-test.el ends here
