;;; nl-dataframe-show-test.el --- tests of display and summaries  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-dataframe)
(require 'nl-dataframe-show)

(defun nl-dataframe-show-test--f ()
  (nl-dataframe-make "品名" '("電線" "a|b" nil)
                     "n" '(5 1200 nil)
                     "100%" '(1.5 nil "x\ny")))

(ert-deftest nl-dataframe-show-test-width ()
  (should (= (nl-dataframe-string-width "aあｱ漢％") 8))
  (should (= (nl-dataframe-string-width "が") 2))
  (should (equal (nl-dataframe--truncate "漢字漢字" 6) "漢..."))
  (should (equal (nl-dataframe--truncate "abc" 3) "abc")))

(ert-deftest nl-dataframe-show-test-text ()
  (should (equal (nl-dataframe-to-string (nl-dataframe-show-test--f))
                 (concat "品名     n  100%\n"
                         "電線     5  1.5 \n"
                         "a|b   1200  nil \n"
                         "nil    nil  x\\ny\n"
                         "[3 rows x 3 columns]\n")))
  (let* ((f (nl-dataframe-make "i" (number-sequence 0 99)))
         (s (nl-dataframe-to-string f :max-rows 4)))
    (should (equal s "  i\n  0\n  1\n...\n 98\n 99\n[100 rows x 1 columns]\n"))))

(ert-deftest nl-dataframe-show-test-tables ()
  (should (equal (nl-dataframe-to-org (nl-dataframe-show-test--f))
                 (concat "| 品名      |    n | 100% |\n"
                         "|-----------+------+------|\n"
                         "| 電線      |    5 | 1.5  |\n"
                         "| a\\vert{}b | 1200 |      |\n"
                         "|           |      | x\\ny |\n")))
  (should (equal (nl-dataframe-to-markdown (nl-dataframe-make "a|" '(1) "b" '("x")))
                 "| a\\| | b   |\n|----:|-----|\n|   1 | x   |\n")))

(ert-deftest nl-dataframe-show-test-describe-info ()
  (let ((d (nl-dataframe-describe
            (nl-dataframe-make "n" '(1 2 3 4 nil) "s" '("a" "b" "a" "c" "c")))))
    (should (equal (nl-dataframe-names d) '("stat" "n")))
    (should (equal (append (nl-dataframe-column d "n") nil)
                   (list 4.0 2.5 (sqrt (/ 5.0 3)) 1.0 1.75 2.5 3.25 4.0))))
  (should (equal (nl-dataframe-rows
                  (nl-dataframe-describe (nl-dataframe-make "s" '("a" "b" "b" nil))))
                 '(("count" 3) ("unique" 2) ("top" "b") ("freq" 2))))
  (should (equal (nl-dataframe-rows (nl-dataframe-info (nl-dataframe-show-test--f)))
                 '(("品名" "string" 2 1) ("n" "int" 2 1) ("100%" "any" 2 1)))))

(provide 'nl-dataframe-show-test)
;;; nl-dataframe-show-test.el ends here
