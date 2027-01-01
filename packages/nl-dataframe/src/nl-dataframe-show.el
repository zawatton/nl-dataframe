;;; nl-dataframe-show.el --- frames as text, and summaries  -*- lexical-binding: t; -*-

;;; Commentary:

;; Aligned text, org and markdown tables.  East Asian wide letters take
;; two columns; the table of them is here so that all runtimes agree.

;;; Code:

(require 'nl-dataframe)
(require 'nl-dataframe-group)

;;;; Display width

(defconst nl-dataframe--zero-width
  [#x300 #x36f #x1ab0 #x1aff #x1dc0 #x1dff #x200b #x200f #x20d0 #x20ff
         #x3099 #x309a #xfe00 #xfe0f #xfe20 #xfe2f #xfeff #xfeff #xe0100 #xe01ef]
  "Ranges of combining and invisible characters, first and last in turn.")

(defconst nl-dataframe--wide
  [#x1100 #x115f #x231a #x231b #x2329 #x232a #x23e9 #x23ec #x23f0 #x23f0
          #x23f3 #x23f3 #x25fd #x25fe #x2614 #x2615 #x2648 #x2653 #x267f #x267f
          #x2693 #x2693 #x26a1 #x26a1 #x26aa #x26ab #x26bd #x26be #x26c4 #x26c5
          #x26ce #x26ce #x26d4 #x26d4 #x26ea #x26ea #x26f2 #x26f3 #x26f5 #x26f5
          #x26fa #x26fa #x26fd #x26fd #x2705 #x2705 #x270a #x270b #x2728 #x2728
          #x274c #x274c #x274e #x274e #x2753 #x2755 #x2757 #x2757 #x2795 #x2797
          #x27b0 #x27b0 #x27bf #x27bf #x2b1b #x2b1c #x2b50 #x2b50 #x2b55 #x2b55
          #x2e80 #x303e #x3041 #x33ff #x3400 #x4dbf #x4e00 #x9fff #xa000 #xa4cf
          #xa960 #xa97f #xac00 #xd7a3 #xf900 #xfaff #xfe10 #xfe19 #xfe30 #xfe6f
          #xff00 #xff60 #xffe0 #xffe6 #x1f004 #x1f004 #x1f0cf #x1f0cf
          #x1f18e #x1f18e #x1f191 #x1f19a #x1f200 #x1f2ff #x1f300 #x1f64f
          #x1f680 #x1f6ff #x1f900 #x1f9ff #x1fa70 #x1faff #x20000 #x2fffd
          #x30000 #x3fffd]
  "Ranges of characters that take two columns, first and last in turn.")

(defun nl-dataframe--in-ranges (c ranges)
  "Non-nil when the character C is in one of the sorted RANGES."
  (let ((low 0)
        (high (/ (length ranges) 2))
        (found nil))
    (while (and (not found) (< low high))
      (let ((mid (/ (+ low high) 2)))
        (cond ((< c (aref ranges (* 2 mid))) (setq high mid))
              ((> c (aref ranges (1+ (* 2 mid)))) (setq low (1+ mid)))
              (t (setq found t)))))
    found))

(defun nl-dataframe--char-width (c)
  "Columns taken by the character C."
  (cond ((< c #x300) 1)
        ((nl-dataframe--in-ranges c nl-dataframe--zero-width) 0)
        ((nl-dataframe--in-ranges c nl-dataframe--wide) 2)
        (t 1)))

(defun nl-dataframe-string-width (string)
  "Columns taken by STRING."
  (let ((width 0)
        (i 0)
        (n (length string)))
    (while (< i n)
      (setq width (+ width (nl-dataframe--char-width (aref string i)))
            i (1+ i)))
    width))

(defun nl-dataframe--truncate (string width)
  "STRING cut to WIDTH columns, ending in ... when cut."
  (if (<= (nl-dataframe-string-width string) width)
      string
    (let ((room (max 0 (- width 3)))
          (used 0)
          (i 0))
      (while (and (< i (length string))
                  (<= (+ used (nl-dataframe--char-width (aref string i))) room))
        (setq used (+ used (nl-dataframe--char-width (aref string i)))
              i (1+ i)))
      (concat (substring string 0 i) "..."))))

(defun nl-dataframe--replace (string from to)
  "STRING with each character FROM written as TO."
  (mapconcat #'identity (split-string string from) to))

(defun nl-dataframe--cell (x type)
  "The value X of TYPE as one line of text."
  (let ((text (nl-dataframe--text x type)))
    (if (string-match-p "[\n\r\t]" text)
        (nl-dataframe--replace
         (nl-dataframe--replace (nl-dataframe--replace text "\n" "\\n") "\r" "\\r")
         "\t" "\\t")
      text)))

;;;; Tables

(defun nl-dataframe--positions (count limit)
  "Positions of COUNT items to show within LIMIT; -1 marks the gap."
  (if (or (not limit) (<= count limit))
      (append (nl-dataframe--range 0 count) nil)
    (let ((front (/ (1+ limit) 2)))
      (append (nl-dataframe--range 0 front)
              (list -1)
              (nl-dataframe--range (- count (- limit front)) count)
              nil))))

(defun nl-dataframe--pad (string width right)
  "STRING filled with spaces to WIDTH columns, on the left when RIGHT."
  (let ((space (make-string (max 0 (- width (nl-dataframe-string-width string))) ?\s)))
    (if right (concat space string) (concat string space))))

(defun nl-dataframe--grid (frame missing escape max-rows max-columns max-width)
  "The texts of FRAME as (RIGHTS WIDTHS HEADER . ROWS), all lists.
MISSING is the text of a missing value, ESCAPE changes each text, the
limits say how much to show."
  (let ((rows (nl-dataframe--positions (nl-dataframe-row-count frame) max-rows))
        (rights nil)
        (widths nil)
        (columns nil))
    (dolist (c (nl-dataframe--positions (nl-dataframe-column-count frame) max-columns))
      (let* ((gap (< c 0))
             (type (and (not gap) (aref (nl-dataframe--types frame) c)))
             (col (and (not gap) (aref (nl-dataframe--cols frame) c)))
             (show (lambda (text)
                     (funcall escape (if max-width
                                         (nl-dataframe--truncate text max-width)
                                       text))))
             (header (if gap "..."
                       (funcall show (nl-dataframe--cell
                                      (aref (nl-dataframe--names frame) c) 'string))))
             (width (nl-dataframe-string-width header))
             (cells nil))
        (dolist (r rows)
          (let ((text (cond ((or gap (< r 0)) "...")
                            ((null (aref col r)) missing)
                            (t (funcall show (nl-dataframe--cell (aref col r) type))))))
            (setq width (max width (nl-dataframe-string-width text)))
            (push text cells)))
        (push (and (memq type '(int float)) t) rights)
        (push width widths)
        (push (cons header (nreverse cells)) columns)))
    (setq columns (nreverse columns))
    (let ((header (mapcar #'car columns))
          (rest (mapcar #'cdr columns))
          (lines nil))
      (while (car rest)
        (push (mapcar #'car rest) lines)
        (setq rest (mapcar #'cdr rest)))
      (cons (nreverse rights)
            (cons (nreverse widths) (cons header (nreverse lines)))))))

(defun nl-dataframe--line (cells widths rights before between after)
  "One line of the padded CELLS with BEFORE, BETWEEN and AFTER."
  (let ((out nil))
    (while cells
      (push (nl-dataframe--pad (car cells) (car widths) (car rights)) out)
      (setq cells (cdr cells)
            widths (cdr widths)
            rights (cdr rights)))
    (concat before (mapconcat #'identity (nreverse out) between) after)))

(cl-defun nl-dataframe-to-string (frame &key (max-rows 20) (max-columns 20) (max-width 40))
  "FRAME as aligned text.
MAX-ROWS, MAX-COLUMNS and MAX-WIDTH limit what is shown; nil shows all."
  (let* ((grid (nl-dataframe--grid frame "nil" #'identity
                                   max-rows max-columns max-width))
         (rights (car grid))
         (widths (cadr grid))
         (out nil))
    (when (> (nl-dataframe-column-count frame) 0)
      (dolist (cells (cddr grid))
        (push (nl-dataframe--line cells widths rights "" "  " "\n") out)))
    (concat (apply #'concat (nreverse out))
            "[" (number-to-string (nl-dataframe-row-count frame)) " rows x "
            (number-to-string (nl-dataframe-column-count frame)) " columns]\n")))

(defun nl-dataframe-print (frame &rest options)
  "Print FRAME as aligned text; OPTIONS as `nl-dataframe-to-string'."
  (princ (apply #'nl-dataframe-to-string frame options))
  nil)

(cl-defun nl-dataframe-to-org (frame &key max-rows max-columns max-width)
  "FRAME as an org table; missing values are empty cells."
  (if (= (nl-dataframe-column-count frame) 0)
      ""
    (let* ((grid (nl-dataframe--grid
                  frame ""
                  (lambda (s) (if (string-match-p "|" s)
                                  (nl-dataframe--replace s "|" "\\vert{}")
                                s))
                  max-rows max-columns max-width))
           (rights (car grid))
           (widths (cadr grid))
           (line (lambda (cells)
                   (nl-dataframe--line cells widths rights "| " " | " " |\n")))
           (rule (concat "|"
                         (mapconcat (lambda (w) (make-string (+ w 2) ?-)) widths "+")
                         "|\n")))
      (concat (funcall line (nth 2 grid)) rule
              (apply #'concat (mapcar line (nthcdr 3 grid)))))))

(cl-defun nl-dataframe-to-markdown (frame &key max-rows max-columns max-width)
  "FRAME as a markdown table; missing values are empty cells."
  (if (= (nl-dataframe-column-count frame) 0)
      ""
    (let* ((grid (nl-dataframe--grid
                  frame ""
                  (lambda (s) (if (string-match-p "|" s)
                                  (nl-dataframe--replace s "|" "\\|")
                                s))
                  max-rows max-columns max-width))
           (rights (car grid))
           (widths (mapcar (lambda (w) (max w 3)) (cadr grid)))
           (line (lambda (cells)
                   (nl-dataframe--line cells widths rights "| " " | " " |\n")))
           (rule nil)
           (w widths)
           (r rights))
      (while w
        (push (if (car r)
                  (concat (make-string (1+ (car w)) ?-) ":")
                (make-string (+ (car w) 2) ?-))
              rule)
        (setq w (cdr w)
              r (cdr r)))
      (concat (funcall line (nth 2 grid))
              "|" (mapconcat #'identity (nreverse rule) "|") "|\n"
              (apply #'concat (mapcar line (nthcdr 3 grid)))))))

;;;; Summaries

(defun nl-dataframe--summary (frame name stats)
  "The values of the aggregates STATS over column NAME of FRAME."
  (mapcar (lambda (stat)
            (aref (nl-dataframe-column-ref
                   (nl-dataframe-group-by
                    frame nil (list (list "v" (car stat) name (cdr stat))))
                   "v")
                  0))
          stats))

(defun nl-dataframe--describe-numbers (frame name)
  "Count, mean, std, min, quartiles and max of column NAME of FRAME."
  (mapcar (lambda (x) (and x (float x)))
          (nl-dataframe--summary
           frame name '((count) (mean) (std) (min) (quantile . 0.25)
                        (quantile . 0.5) (quantile . 0.75) (max)))))

(defun nl-dataframe--describe-values (frame name)
  "Count, unique values, most frequent and its count of column NAME of FRAME."
  (let* ((counts (nl-dataframe-value-counts
                  (nl-dataframe-drop-missing (nl-dataframe-select frame name))
                  name))
         (top (> (nl-dataframe-row-count counts) 0)))
    (list (apply #'+ (append (nl-dataframe-column-ref counts "count") nil))
          (nl-dataframe-row-count counts)
          (and top (nl-dataframe--text (nl-dataframe-get counts 0 name)
                                       (nl-dataframe-type frame name)))
          (and top (nl-dataframe-get counts 0 "count")))))

(defun nl-dataframe-describe (frame)
  "A summary of FRAME, one row per statistic.
For its int and float columns: count mean std min 25% 50% 75% max.
When it has none, for every column: count, unique values, the most
frequent one and how often it occurs."
  (let ((numeric nil))
    (dolist (name (nl-dataframe-names frame))
      (when (memq (nl-dataframe-type frame name) '(int float))
        (push name numeric)))
    (setq numeric (nreverse numeric))
    (let ((args (list "stat" (if numeric
                                 '("count" "mean" "std" "min" "25%" "50%" "75%" "max")
                               '("count" "unique" "top" "freq"))))
          (types '(("stat" . string))))
      (dolist (name (or numeric (nl-dataframe-names frame)))
        (let ((label (if (equal name "stat") "stat." name)))
          (setq args (append args (list label
                                        (if numeric
                                            (nl-dataframe--describe-numbers frame name)
                                          (nl-dataframe--describe-values frame name))))
                types (cons (cons label (if numeric 'float 'any)) types))))
      (apply #'nl-dataframe-make (append args (list :types types))))))

(defun nl-dataframe-info (frame)
  "A frame with one row per column of FRAME: its type and missing values."
  (let ((rows nil)
        (n (nl-dataframe-row-count frame)))
    (dolist (name (nl-dataframe-names frame))
      (let ((col (nl-dataframe-column-ref frame name))
            (missing 0))
        (dotimes (i n)
          (unless (aref col i) (setq missing (1+ missing))))
        (push (list name (symbol-name (nl-dataframe-type frame name))
                    (- n missing) missing)
              rows)))
    (nl-dataframe-from-rows '("column" "type" "count" "missing") (nreverse rows)
                            :types '(("column" . string) ("type" . string)
                                     ("count" . int) ("missing" . int)))))

(provide 'nl-dataframe-show)
;;; nl-dataframe-show.el ends here
