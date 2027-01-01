;;; nl-dataframe.el --- pandas-like data frames for NeLisp  -*- lexical-binding: t; -*-

;; Keywords: data, pandas, dataframe, table, csv

;;; Commentary:

;; A frame is a value: ordered, named columns of equal length, each a
;; vector with a type (int float string bool date datetime any).
;; Missing is nil, true is t, false is :false.  Dates are days and
;; datetimes milliseconds since 1970-01-01.  No function changes its
;; argument; columns that do not change are shared between frames.
;; The design is in docs/DESIGN-dataframe.org.

;;; Code:

(require 'cl-lib)

(define-error 'nl-dataframe-error "Data frame error")

(cl-defstruct (nl-dataframe (:constructor nl-dataframe--new)
                        (:conc-name nl-dataframe--)
                        (:copier nil))
  names types cols nrow)

;;;; Errors

(defun nl-dataframe--function-p (x)
  "Non-nil when X can be called."
  (cond ((fboundp (quote functionp)) (functionp x))
        ((symbolp x) (fboundp x))
        (t (eq (car-safe x) (quote lambda)))))

(defun nl-dataframe--fail (fn &rest parts)
  "Signal `nl-dataframe-error' for function FN with the text of PARTS.
The parts are only concatenated, never used as a format."
  (signal 'nl-dataframe-error
          (list (concat (symbol-name fn) ": "
                        (mapconcat (lambda (p) (if (stringp p) p (format "%S" p)))
                                   parts "")))))

(defun nl-dataframe--quote (name)
  "NAME in double quotes, for messages."
  (concat "\"" (format "%s" name) "\""))

(defun nl-dataframe--distance (a b)
  "Edit distance of the strings A and B."
  (let* ((n (length b))
         (row (make-vector (1+ n) 0))
         (i 0))
    (dotimes (j (1+ n)) (aset row j j))
    (while (< i (length a))
      (let ((diag (aref row 0))
            (j 0))
        (aset row 0 (1+ i))
        (while (< j n)
          (let ((up (aref row (1+ j))))
            (aset row (1+ j)
                  (min (1+ up)
                       (1+ (aref row j))
                       (+ diag (if (eq (aref a i) (aref b j)) 0 1))))
            (setq diag up))
          (setq j (1+ j))))
      (setq i (1+ i)))
    (aref row n)))

(defun nl-dataframe--index (frame name fn)
  "Position of column NAME in FRAME; FN is named in the error."
  (let* ((names (nl-dataframe--names frame))
         (n (length names))
         (i 0)
         (found nil))
    (while (and (not found) (< i n))
      (if (equal (aref names i) name)
          (setq found i)
        (setq i (1+ i))))
    (unless found
      (let ((near nil))
        (dotimes (j n)
          (let ((other (aref names j)))
            (when (and (stringp name)
                       (or (<= (nl-dataframe--distance (downcase name) (downcase other)) 2)
                           (and (> (length name) 0)
                                (string-match-p (regexp-quote (downcase name))
                                                (downcase other)))))
              (push (nl-dataframe--quote other) near))))
        (nl-dataframe--fail fn "unknown column " (nl-dataframe--quote name)
                        (if near
                            (concat " (near: " (mapconcat #'identity (nreverse near) ", ") ")")
                          ""))))
    found))

(defun nl-dataframe--col (frame name fn)
  "The shared vector of column NAME of FRAME, for function FN."
  (aref (nl-dataframe--cols frame) (nl-dataframe--index frame name fn)))

(defun nl-dataframe--type-of (frame name fn)
  "The type of column NAME of FRAME, for function FN."
  (aref (nl-dataframe--types frame) (nl-dataframe--index frame name fn)))

(defun nl-dataframe--name-list (names)
  "NAMES as a list: a name, a list or a vector of names."
  (cond ((null names) nil)
        ((stringp names) (list names))
        (t (append names nil))))

;;;; Dates

(defun nl-dataframe--days-from-civil (y m d)
  "Days from 1970-01-01 to the day D of month M of year Y."
  (let* ((y (if (<= m 2) (1- y) y))
         (era (floor y 400))
         (yoe (- y (* era 400)))
         (doy (+ (/ (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (1- d)))
         (doe (+ (* yoe 365) (/ yoe 4) (- (/ yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun nl-dataframe--civil-from-days (z)
  "The list (YEAR MONTH DAY) of the day number Z."
  (let* ((z (+ z 719468))
         (era (floor z 146097))
         (doe (- z (* era 146097)))
         (yoe (/ (- doe (/ doe 1460) (- (/ doe 36524)) (/ doe 146096)) 365))
         (doy (- doe (- (+ (* 365 yoe) (/ yoe 4)) (/ yoe 100))))
         (mp (/ (+ (* 5 doy) 2) 153))
         (d (1+ (- doy (/ (+ (* 153 mp) 2) 5))))
         (m (if (< mp 10) (+ mp 3) (- mp 9))))
    (list (+ yoe (* era 400) (if (<= m 2) 1 0)) m d)))

(defun nl-dataframe--digits (s from to)
  "Number written by the ASCII digits of S from FROM to TO, else nil."
  (let ((n 0))
    (while (and n (< from to))
      (let ((c (aref s from)))
        (setq n (and (>= c ?0) (<= c ?9) (+ (* n 10) (- c ?0)))
              from (1+ from))))
    n))

(defun nl-dataframe--parse-date (s)
  "Day number of the ISO date S (YYYY-MM-DD), else nil."
  (when (and (= (length s) 10) (eq (aref s 4) ?-) (eq (aref s 7) ?-))
    (let ((y (nl-dataframe--digits s 0 4))
          (m (nl-dataframe--digits s 5 7))
          (d (nl-dataframe--digits s 8 10)))
      (when (and y m d (>= m 1) (<= m 12) (>= d 1)
                 (<= d (if (= m 2)
                           (if (and (= 0 (% y 4)) (or (/= 0 (% y 100)) (= 0 (% y 400))))
                               29 28)
                         (if (memq m '(4 6 9 11)) 30 31))))
        (nl-dataframe--days-from-civil y m d)))))

(defun nl-dataframe--parse-datetime (s)
  "Milliseconds of the ISO date and time S, else nil.
S is a date, optionally followed by T or a space, HH:MM, :SS and a
fraction of up to three digits."
  (let ((len (length s)))
    (when (>= len 10)
      (let ((day (nl-dataframe--parse-date (substring s 0 10)))
            (ms 0))
        (when day
          (cond
           ((= len 10) (* day 86400000))
           ((and (>= len 16) (memq (aref s 10) '(?T ?\s)) (eq (aref s 13) ?:))
            (let ((h (nl-dataframe--digits s 11 13))
                  (mi (nl-dataframe--digits s 14 16))
                  (sec 0)
                  (ok t))
              (cond
               ((= len 16))
               ((and (>= len 19) (eq (aref s 16) ?:))
                (setq sec (nl-dataframe--digits s 17 19))
                (cond
                 ((= len 19))
                 ((and (> len 20) (<= len 23) (eq (aref s 19) ?.))
                  (setq ms (nl-dataframe--digits s 20 len))
                  (when ms (setq ms (* ms (cond ((= len 21) 100) ((= len 22) 10) (t 1))))))
                 (t (setq ok nil))))
               (t (setq ok nil)))
              (when (and ok h mi sec ms (< h 24) (< mi 60) (< sec 60))
                (+ (* day 86400000) (* h 3600000) (* mi 60000) (* sec 1000) ms))))
           (t nil)))))))

(defun nl-dataframe-date (string)
  "The day number of the ISO date STRING."
  (or (and (stringp string) (nl-dataframe--parse-date string))
      (nl-dataframe--fail 'nl-dataframe-date "not an ISO date: " string)))

(defun nl-dataframe-date-string (n)
  "The ISO text of the day number N; nil for nil."
  (when n
    (let ((c (nl-dataframe--civil-from-days n)))
      (format "%04d-%02d-%02d" (car c) (cadr c) (nth 2 c)))))

(defun nl-dataframe-datetime (string)
  "The milliseconds of the ISO date and time STRING."
  (or (and (stringp string) (nl-dataframe--parse-datetime string))
      (nl-dataframe--fail 'nl-dataframe-datetime "not an ISO date and time: " string)))

(defun nl-dataframe-datetime-string (ms)
  "The ISO text of MS milliseconds since 1970; nil for nil."
  (when ms
    (let* ((day (floor ms 86400000))
           (rest (- ms (* day 86400000))))
      (concat (nl-dataframe-date-string day)
              (format "T%02d:%02d:%02d" (/ rest 3600000) (% (/ rest 60000) 60)
                      (% (/ rest 1000) 60))
              (if (= 0 (% rest 1000)) "" (format ".%03d" (% rest 1000)))))))

;;;; Types and values

(defconst nl-dataframe--all-types '(int float string bool date datetime any))

(defsubst nl-dataframe--nan-p (x)
  "Non-nil when X is the float not-a-number."
  (and (floatp x) (/= x x)))

(defun nl-dataframe--value-type (x)
  "Type of the value X, which is not nil."
  (cond ((integerp x) 'int)
        ((floatp x) 'float)
        ((stringp x) 'string)
        ((or (eq x t) (eq x :false)) 'bool)
        (t 'any)))

(defun nl-dataframe--unify (a b)
  "Type of a column that holds values of the types A and B.
nil stands for no value seen."
  (cond ((null a) b)
        ((null b) a)
        ((eq a b) a)
        ((and (memq a '(int float)) (memq b '(int float))) 'float)
        ((and (memq a '(date datetime)) (memq b '(date datetime))) 'datetime)
        (t 'any)))

(defun nl-dataframe--infer (vec)
  "Type of the values in VEC; nil when all are missing."
  (let ((type nil)
        (i 0)
        (n (length vec)))
    (while (< i n)
      (let ((x (aref vec i)))
        (when x
          (let ((this (nl-dataframe--value-type x)))
            (unless (eq this type)
              (setq type (nl-dataframe--unify type this))))))
      (setq i (1+ i)))
    type))

(defun nl-dataframe--floatify (vec)
  "Turn the integers of the fresh vector VEC into floats."
  (let ((i 0)
        (n (length vec)))
    (while (< i n)
      (let ((x (aref vec i)))
        (when (integerp x) (aset vec i (float x))))
      (setq i (1+ i)))
    vec))

(defun nl-dataframe--coerce (x type fn name row)
  "Value X, given by the caller, as a value of TYPE.
FN, NAME and ROW are for the error."
  (cond
   ((null x) nil)
   ((pcase type
      ('any x)
      ('int (cond ((integerp x) x)
                  ((and (floatp x) (= x x) (< (abs x) 1.0e+INF) (= x (truncate x)))
                   (truncate x))))
      ('float (and (numberp x) (float x)))
      ('string (and (stringp x) x))
      ('bool (and (memq x '(t :false)) x))
      ('date (cond ((integerp x) x) ((stringp x) (nl-dataframe--parse-date x))))
      ('datetime (cond ((integerp x) x) ((stringp x) (nl-dataframe--parse-datetime x))))))
   (t (nl-dataframe--fail fn "column " (nl-dataframe--quote name) " row " row
                      ": not a " (symbol-name type) " value: " x))))

(defun nl-dataframe--typed (vec type fn name)
  "Return (TYPE . VECTOR) for the fresh vector VEC.
TYPE nil means to infer it.  FN and NAME are for errors."
  (if type
      (progn
        (unless (memq type nl-dataframe--all-types)
          (nl-dataframe--fail fn "unknown type " type))
        (let ((i 0)
              (n (length vec)))
          (while (< i n)
            (aset vec i (nl-dataframe--coerce (aref vec i) type fn name i))
            (setq i (1+ i))))
        (cons type vec))
    (setq type (or (nl-dataframe--infer vec) 'any))
    (when (eq type 'float) (nl-dataframe--floatify vec))
    (cons type vec)))

;;;; Making

(defun nl-dataframe--check-names (names fn)
  "Check that the vector NAMES holds unique non-empty strings, for FN."
  (let ((seen (make-hash-table :test 'equal))
        (i 0))
    (while (< i (length names))
      (let ((name (aref names i)))
        (unless (and (stringp name) (> (length name) 0))
          (nl-dataframe--fail fn "a column name is not a non-empty string: " name))
        (when (gethash name seen)
          (nl-dataframe--fail fn "duplicate column name " (nl-dataframe--quote name)))
        (puthash name t seen))
      (setq i (1+ i)))
    names))

(defun nl-dataframe--build (names types cols nrow)
  "A frame from the vectors NAMES, TYPES and COLS with NROW rows."
  (nl-dataframe--new :names names :types types :cols cols :nrow nrow))

(defun nl-dataframe--from-columns (names vectors types fn)
  "A frame from the list NAMES and the list of fresh VECTORS.
TYPES is an alist of declared types.  FN is named in errors."
  (let* ((ncol (length names))
         (nv (nl-dataframe--check-names (vconcat names) fn))
         (tv (make-vector ncol nil))
         (cv (make-vector ncol nil))
         (nrow (if vectors (length (car vectors)) 0))
         (i 0))
    (dolist (pair types)
      (unless (member (car pair) names)
        (nl-dataframe--fail fn "a type for unknown column " (nl-dataframe--quote (car pair)))))
    (dolist (vec vectors)
      (let ((name (aref nv i)))
        (unless (= (length vec) nrow)
          (nl-dataframe--fail fn "column " (nl-dataframe--quote name) " has " (length vec)
                          " values, the first has " nrow))
        (let ((typed (nl-dataframe--typed vec (cdr (assoc name types)) fn name)))
          (aset tv i (car typed))
          (aset cv i (cdr typed))))
      (setq i (1+ i)))
    (nl-dataframe--build nv tv cv nrow)))

(defun nl-dataframe--fresh (values fn name)
  "A new vector of the list or vector VALUES; FN and NAME for errors."
  (unless (or (listp values) (vectorp values))
    (nl-dataframe--fail fn "column " (nl-dataframe--quote name) " is not a list or vector"))
  (vconcat values))

(defun nl-dataframe-make (&rest args)
  "Make a frame from alternating column names and vectors or lists.
After them, :types gives an alist of (NAME . TYPE)."
  (let ((names nil)
        (vectors nil)
        (types nil))
    (while args
      (let ((key (pop args)))
        (unless args
          (nl-dataframe--fail 'nl-dataframe-make "no value after " key))
        (if (eq key :types)
            (setq types (pop args))
          (push key names)
          (push (nl-dataframe--fresh (pop args) 'nl-dataframe-make key) vectors))))
    (nl-dataframe--from-columns (nreverse names) (nreverse vectors) types 'nl-dataframe-make)))

(cl-defun nl-dataframe-from-rows (names rows &key types)
  "Make a frame of columns NAMES from ROWS, each a list or vector.
TYPES is an alist of (NAME . TYPE)."
  (let* ((names (nl-dataframe--name-list names))
         (ncol (length names))
         (nrow (length rows))
         (cols (make-vector ncol nil))
         (r 0))
    (dotimes (c ncol) (aset cols c (make-vector nrow nil)))
    (mapc (lambda (row)
            (unless (= (length row) ncol)
              (nl-dataframe--fail 'nl-dataframe-from-rows "row " r " has " (length row)
                              " values, not " ncol))
            (let ((c 0))
              (if (vectorp row)
                  (while (< c ncol)
                    (aset (aref cols c) r (aref row c))
                    (setq c (1+ c)))
                (while row
                  (aset (aref cols c) r (car row))
                  (setq row (cdr row)
                        c (1+ c)))))
            (setq r (1+ r)))
          rows)
    (nl-dataframe--from-columns names (append cols nil) types 'nl-dataframe-from-rows)))

(defun nl-dataframe--key-name (key)
  "Column name of the plist KEY, a keyword, symbol or string."
  (cond ((stringp key) key)
        ((keywordp key) (substring (symbol-name key) 1))
        ((symbolp key) (symbol-name key))
        (t (nl-dataframe--fail 'nl-dataframe-from-plists "not a column name: " key))))

(cl-defun nl-dataframe-from-plists (plists &key names types)
  "Make a frame from PLISTS, one per row.
NAMES chooses and orders the columns; without it they are all keys in
order of first appearance.  TYPES is an alist of (NAME . TYPE)."
  (let ((found (make-hash-table :test 'equal))
        (order nil)
        (nrow (length plists))
        (r 0))
    (dolist (plist plists)
      (let ((p plist))
        (while p
          (let* ((name (nl-dataframe--key-name (car p)))
                 (col (gethash name found)))
            (unless col
              (setq col (make-vector nrow nil))
              (puthash name col found)
              (push name order))
            (aset col r (cadr p)))
          (setq p (cddr p))))
      (setq r (1+ r)))
    (let ((names (if names (nl-dataframe--name-list names) (nreverse order))))
      (nl-dataframe--from-columns
       names
       (mapcar (lambda (name)
                 (let ((col (gethash name found)))
                   (if col (copy-sequence col) (make-vector nrow nil))))
               names)
       types 'nl-dataframe-from-plists))))

;;;; Looking

(defun nl-dataframe-names (frame)
  "The list of the column names of FRAME."
  (append (nl-dataframe--names frame) nil))

(defun nl-dataframe-types (frame)
  "The list of the column types of FRAME."
  (append (nl-dataframe--types frame) nil))

(defun nl-dataframe-type (frame name)
  "The type of column NAME of FRAME."
  (nl-dataframe--type-of frame name 'nl-dataframe-type))

(defun nl-dataframe-row-count (frame)
  "The number of rows of FRAME."
  (nl-dataframe--nrow frame))

(defun nl-dataframe-column-count (frame)
  "The number of columns of FRAME."
  (length (nl-dataframe--names frame)))

(defun nl-dataframe-column (frame name)
  "A copy of the column NAME of FRAME."
  (copy-sequence (nl-dataframe--col frame name 'nl-dataframe-column)))

(defun nl-dataframe-column-ref (frame name)
  "The shared vector of column NAME of FRAME; do not change it."
  (nl-dataframe--col frame name 'nl-dataframe-column-ref))

(defun nl-dataframe--check-row (frame row fn)
  "Check that ROW is a position of a row of FRAME, for FN."
  (unless (and (integerp row) (>= row 0) (< row (nl-dataframe--nrow frame)))
    (nl-dataframe--fail fn "no row " row "; the frame has " (nl-dataframe--nrow frame))))

(defun nl-dataframe-get (frame row name)
  "The value of FRAME at position ROW of column NAME."
  (let ((col (nl-dataframe--col frame name 'nl-dataframe-get)))
    (nl-dataframe--check-row frame row 'nl-dataframe-get)
    (aref col row)))

(defun nl-dataframe--row-alist (frame row)
  "Row ROW of FRAME as an alist."
  (let ((names (nl-dataframe--names frame))
        (cols (nl-dataframe--cols frame))
        (i (length (nl-dataframe--names frame)))
        (out nil))
    (while (> i 0)
      (setq i (1- i))
      (push (cons (aref names i) (aref (aref cols i) row)) out))
    out))

(defun nl-dataframe-row (frame row)
  "Row ROW of FRAME as an alist of (NAME . VALUE)."
  (nl-dataframe--check-row frame row 'nl-dataframe-row)
  (nl-dataframe--row-alist frame row))

(defun nl-dataframe-rows (frame)
  "The rows of FRAME as a list of lists of values."
  (let ((cols (nl-dataframe--cols frame))
        (r (nl-dataframe--nrow frame))
        (out nil))
    (while (> r 0)
      (setq r (1- r))
      (let ((c (length cols))
            (row nil))
        (while (> c 0)
          (setq c (1- c))
          (push (aref (aref cols c) r) row))
        (push row out)))
    out))

(defun nl-dataframe-each (frame function)
  "Call FUNCTION with each row of FRAME as an alist, in order."
  (let ((r 0)
        (n (nl-dataframe--nrow frame)))
    (while (< r n)
      (funcall function (nl-dataframe--row-alist frame r))
      (setq r (1+ r)))))

;;;; Choosing columns and rows

(defun nl-dataframe--pick (frame indices)
  "A frame of the columns of FRAME at the list INDICES, shared."
  (let* ((n (length indices))
         (names (make-vector n nil))
         (types (make-vector n nil))
         (cols (make-vector n nil))
         (i 0))
    (dolist (j indices)
      (aset names i (aref (nl-dataframe--names frame) j))
      (aset types i (aref (nl-dataframe--types frame) j))
      (aset cols i (aref (nl-dataframe--cols frame) j))
      (setq i (1+ i)))
    (nl-dataframe--build names types cols (nl-dataframe--nrow frame))))

(defun nl-dataframe--names-arg (args)
  "The names given as ARGS: names, or one list or vector of names."
  (if (and args (null (cdr args)) (not (stringp (car args))))
      (nl-dataframe--name-list (car args))
    args))

(defun nl-dataframe-select (frame &rest names)
  "The columns NAMES of FRAME, in that order."
  (let* ((names (nl-dataframe--names-arg names))
         (frame2 (nl-dataframe--pick frame
                                 (mapcar (lambda (name)
                                           (nl-dataframe--index frame name 'nl-dataframe-select))
                                         names))))
    (nl-dataframe--check-names (nl-dataframe--names frame2) 'nl-dataframe-select)
    frame2))

(defun nl-dataframe-drop (frame &rest names)
  "FRAME without the columns NAMES."
  (let ((gone (mapcar (lambda (name) (nl-dataframe--index frame name 'nl-dataframe-drop))
                      (nl-dataframe--names-arg names)))
        (keep nil))
    (dotimes (i (nl-dataframe-column-count frame))
      (unless (memq i gone) (push i keep)))
    (nl-dataframe--pick frame (nreverse keep))))

(defun nl-dataframe-rename (frame pairs)
  "FRAME with columns renamed by PAIRS, an alist of (OLD . NEW)."
  (let ((names (copy-sequence (nl-dataframe--names frame))))
    (dolist (pair pairs)
      (aset names (nl-dataframe--index frame (car pair) 'nl-dataframe-rename) (cdr pair)))
    (nl-dataframe--check-names names 'nl-dataframe-rename)
    (nl-dataframe--build names (nl-dataframe--types frame) (nl-dataframe--cols frame)
                     (nl-dataframe--nrow frame))))

(defun nl-dataframe--gather (col idx)
  "The values of COL at the positions IDX; position -1 is missing."
  (let* ((n (length idx))
         (out (make-vector n nil))
         (i 0))
    (while (< i n)
      (let ((j (aref idx i)))
        (when (>= j 0) (aset out i (aref col j))))
      (setq i (1+ i)))
    out))

(defun nl-dataframe--take-rows (frame idx)
  "The rows of FRAME at the vector of positions IDX; -1 is missing."
  (let* ((cols (nl-dataframe--cols frame))
         (n (length cols))
         (out (make-vector n nil)))
    (dotimes (c n)
      (aset out c (nl-dataframe--gather (aref cols c) idx)))
    (nl-dataframe--build (nl-dataframe--names frame) (nl-dataframe--types frame) out (length idx))))

(defun nl-dataframe--range (start end)
  "The vector of the integers from START below END."
  (let* ((n (max 0 (- end start)))
         (v (make-vector n 0))
         (i 0))
    (while (< i n)
      (aset v i (+ start i))
      (setq i (1+ i)))
    v))

(defun nl-dataframe-slice (frame start &optional end)
  "The rows of FRAME from START below END.
Negative positions count from the end; positions outside are clipped."
  (let* ((n (nl-dataframe--nrow frame))
         (fix (lambda (x) (max 0 (min n (if (< x 0) (+ n x) x)))))
         (from (funcall fix start))
         (to (if end (funcall fix end) n)))
    (nl-dataframe--take-rows frame (nl-dataframe--range from (max from to)))))

(defun nl-dataframe-head (frame &optional n)
  "The first N rows (default 5); negative N drops the last -N."
  (nl-dataframe-slice frame 0 (or n 5)))

(defun nl-dataframe-tail (frame &optional n)
  "The last N rows (default 5); negative N drops the first -N."
  (let ((n (or n 5))
        (count (nl-dataframe--nrow frame)))
    (nl-dataframe-slice frame (if (< n 0) (min count (- n)) (max 0 (- count n))))))

(defun nl-dataframe-take (frame positions)
  "The rows of FRAME at POSITIONS, a list or vector; negative from the end."
  (let ((idx (vconcat positions))
        (n (nl-dataframe--nrow frame))
        (i 0))
    (while (< i (length idx))
      (let* ((p (aref idx i))
             (q (if (and (integerp p) (< p 0)) (+ n p) p)))
        (unless (and (integerp q) (>= q 0) (< q n))
          (nl-dataframe--fail 'nl-dataframe-take "no row " p "; the frame has " n))
        (aset idx i q))
      (setq i (1+ i)))
    (nl-dataframe--take-rows frame idx)))

(cl-defun nl-dataframe-sample (frame n &key seed replace)
  "N rows of FRAME taken at random.
The same integer SEED gives the same rows everywhere.  With REPLACE a
row can be taken more than once."
  (let* ((count (nl-dataframe--nrow frame))
         ;; The minimal standard generator of Park and Miller.
         (state (1+ (mod (or seed
                         (if (fboundp (quote random))
                             (random 1000000000)
                           (truncate (* 1000 (float-time)))))
                     2147483646)))
         (next (lambda (limit)
                 (setq state (% (* state 48271) 2147483647))
                 (% state limit))))
    (unless (and (integerp n) (>= n 0) (if replace (or (> count 0) (= n 0)) (<= n count)))
      (nl-dataframe--fail 'nl-dataframe-sample "cannot take " n " of " count " rows"))
    (let ((out (make-vector n 0))
          (pool (and (not replace) (nl-dataframe--range 0 count)))
          (i 0))
      (while (< i n)
        (if replace
            (aset out i (funcall next count))
          (let* ((j (+ i (funcall next (- count i))))
                 (x (aref pool j)))
            (aset pool j (aref pool i))
            (aset out i x)))
        (setq i (1+ i)))
      (nl-dataframe--take-rows frame out))))

;;;; Calculating by rows

(defun nl-dataframe--apply-rows (columns n function fn)
  "Vector of FUNCTION applied to the N rows of the list of COLUMNS.
A type error in a row that has a missing argument gives missing; FN is
named in the error for other rows."
  (let ((out (make-vector n nil))
        (i 0)
        (bad (lambda (err row args)
               (unless (memq nil args)
                 (nl-dataframe--fail fn "row " row ": " (error-message-string err))))))
    (pcase (length columns)
      (1 (let ((a (car columns)))
           (while (< i n)
             (let ((x (aref a i)))
               (aset out i (condition-case err
                               (funcall function x)
                             (wrong-type-argument (funcall bad err i (list x))))))
             (setq i (1+ i)))))
      (2 (let ((a (car columns))
               (b (cadr columns)))
           (while (< i n)
             (let ((x (aref a i))
                   (y (aref b i)))
               (aset out i (condition-case err
                               (funcall function x y)
                             (wrong-type-argument (funcall bad err i (list x y))))))
             (setq i (1+ i)))))
      (_ (while (< i n)
           (let ((args (mapcar (lambda (col) (aref col i)) columns)))
             (aset out i (condition-case err
                             (apply function args)
                           (wrong-type-argument (funcall bad err i args)))))
           (setq i (1+ i)))))
    out))

(defun nl-dataframe--mask-rows (frame mask)
  "The rows of FRAME where the vector MASK is non-nil and not :false."
  (let ((n (length mask))
        (count 0)
        (i 0))
    (while (< i n)
      (let ((x (aref mask i)))
        (when (and x (not (eq x :false))) (setq count (1+ count))))
      (setq i (1+ i)))
    (if (= count n)
        frame
      (let ((idx (make-vector count 0))
            (k 0))
        (setq i 0)
        (while (< i n)
          (let ((x (aref mask i)))
            (when (and x (not (eq x :false)))
              (aset idx k i)
              (setq k (1+ k))))
          (setq i (1+ i)))
        (nl-dataframe--take-rows frame idx)))))

(defun nl-dataframe-where (frame columns function)
  "The rows of FRAME for which FUNCTION of the values of COLUMNS holds.
FUNCTION gets one argument per name in COLUMNS; nil and :false drop
the row."
  (let ((cols (mapcar (lambda (name) (nl-dataframe--col frame name 'nl-dataframe-where))
                      (nl-dataframe--name-list columns))))
    (nl-dataframe--mask-rows
     frame (nl-dataframe--apply-rows cols (nl-dataframe--nrow frame) function 'nl-dataframe-where))))

(defun nl-dataframe--set-key (x)
  "X as a key of a set of values that compares numbers by value."
  (cond ((not (floatp x)) x)
        ((/= x x) 'nl-dataframe--nan)
        ((and (< (abs x) 1.0e+INF) (= x (truncate x))) (truncate x))
        (t x)))

(defun nl-dataframe--condition (frame condition)
  "Return (COLUMN . TEST) for CONDITION, (NAME OP VALUE...), on FRAME."
  (let* ((fn 'nl-dataframe-filter)
         (name (car condition))
         (op (cadr condition))
         (args (cddr condition))
         (col (nl-dataframe--col frame name fn))
         (type (nl-dataframe--type-of frame name fn))
         (prepare
          (lambda (v)
            (cond
             ((and (memq type '(date datetime)) (stringp v))
              (or (if (eq type 'date) (nl-dataframe--parse-date v) (nl-dataframe--parse-datetime v))
                  (nl-dataframe--fail fn "column " (nl-dataframe--quote name) ": not a "
                                  (symbol-name type) ": " v)))
             (t v))))
         (orderable
          (lambda (v)
            (unless (pcase type
                      ((or 'int 'float 'date 'datetime) (numberp v))
                      ('string (stringp v))
                      ('any (or (numberp v) (stringp v))))
              (nl-dataframe--fail fn "column " (nl-dataframe--quote name) " of type "
                              (symbol-name type) " cannot be ordered against " v)))))
    (unless (= (length args)
               (cond ((memq op '(missing present)) 0) ((eq op 'between) 2) (t 1)))
      (nl-dataframe--fail fn "wrong number of values for operator " op))
    (when (and (memq op '(matches starts-with contains))
               (not (and (memq type '(string any)) (stringp (car args)))))
      (nl-dataframe--fail fn "column " (nl-dataframe--quote name) ": " op " needs strings"))
    (let* ((v (and args (not (memq op '(in not-in))) (funcall prepare (car args))))
           (w (and (eq op 'between) (funcall prepare (cadr args))))
           (same (lambda (x) (cond ((numberp v) (and (numberp x) (= x v)))
                                   (v (equal x v)))))
           ;; X against BOUND: -1, 0, 1, or nil when they do not compare.
           (compare (lambda (x bound)
                      (cond ((and (numberp x) (numberp bound))
                             (cond ((< x bound) -1) ((> x bound) 1) ((= x bound) 0)))
                            ((and (stringp x) (stringp bound))
                             (cond ((string< x bound) -1) ((string< bound x) 1) (t 0)))))))
      (when (memq op '(< <= > >= between))
        (funcall orderable v)
        (when (eq op 'between) (funcall orderable w)))
      (cons
       col
       (pcase op
         ('= (lambda (x) (and x (funcall same x))))
         ('/= (lambda (x) (and x v (not (funcall same x)))))
         ('< (lambda (x) (eq (funcall compare x v) -1)))
         ('> (lambda (x) (eq (funcall compare x v) 1)))
         ('<= (lambda (x) (memq (funcall compare x v) '(-1 0))))
         ('>= (lambda (x) (memq (funcall compare x v) '(0 1))))
         ('between (lambda (x) (and (memq (funcall compare x v) '(0 1))
                                    (memq (funcall compare x w) '(-1 0)))))
         ((or 'in 'not-in)
          (let ((set (make-hash-table :test 'equal))
                (negate (eq op 'not-in)))
            (mapc (lambda (item)
                    (when item
                      (puthash (nl-dataframe--set-key (funcall prepare item)) t set)))
                  (car args))
            (lambda (x) (and x (if (gethash (nl-dataframe--set-key x) set)
                                   (not negate)
                                 negate)))))
         ('missing #'null)
         ('present (lambda (x) (and x t)))
         ('matches (lambda (x) (let ((case-fold-search nil))
                                 (and (stringp x) (string-match-p v x)))))
         ('contains (let ((re (regexp-quote v)))
                      (lambda (x) (let ((case-fold-search nil))
                                    (and (stringp x) (string-match-p re x))))))
         ('starts-with (lambda (x) (and (stringp x) (string-prefix-p v x))))
         (_ (nl-dataframe--fail fn "unknown operator " op)))))))

(defun nl-dataframe-filter (frame &rest conditions)
  "The rows of FRAME for which all CONDITIONS hold.
A condition is (NAME OP VALUE); OP is one of = /= < <= > >= in not-in
missing present between matches starts-with contains.  `between' takes
two values, `missing' and `present' none.  A comparison with a missing
value is false."
  (let* ((n (nl-dataframe--nrow frame))
         (mask (make-vector n t)))
    (dolist (condition conditions)
      (let* ((pair (nl-dataframe--condition frame condition))
             (col (car pair))
             (test (cdr pair))
             (i 0))
        (while (< i n)
          (when (aref mask i)
            (aset mask i (funcall test (aref col i))))
          (setq i (1+ i)))))
    (nl-dataframe--mask-rows frame mask)))

(defun nl-dataframe--set-column (frame name type vec)
  "FRAME with column NAME set to VEC of TYPE, appended when new."
  (let* ((names (nl-dataframe--names frame))
         (found nil)
         (i 0))
    (while (and (not found) (< i (length names)))
      (if (equal (aref names i) name)
          (setq found i)
        (setq i (1+ i))))
    (let ((types (if found
                     (copy-sequence (nl-dataframe--types frame))
                   (vconcat (nl-dataframe--types frame) (list type))))
          (cols (if found
                    (copy-sequence (nl-dataframe--cols frame))
                  (vconcat (nl-dataframe--cols frame) (list vec)))))
      (when found
        (aset types found type)
        (aset cols found vec))
      (unless found
        (setq names (nl-dataframe--check-names (vconcat names (list name)) 'nl-dataframe-with)))
      (nl-dataframe--build names types cols (length vec)))))

(defun nl-dataframe-with (frame name &rest spec)
  "FRAME with column NAME new or changed.
\(nl-dataframe-with FRAME NAME COLUMNS FUNCTION) computes each value from
the values of COLUMNS.  (nl-dataframe-with FRAME NAME VALUE) takes a list
or vector with one value per row, or a constant for all rows.  A last
:type TYPE declares the type."
  (let ((n (nl-dataframe--nrow frame))
        (vec nil)
        (type nil))
    (cond
     ((and (cdr spec) (nl-dataframe--function-p (cadr spec)))
      (let ((cols (mapcar (lambda (c) (nl-dataframe--col frame c 'nl-dataframe-with))
                          (nl-dataframe--name-list (car spec)))))
        (setq vec (nl-dataframe--apply-rows cols n (cadr spec) 'nl-dataframe-with)
              spec (cddr spec))))
     (spec
      (let ((value (car spec)))
        (setq vec (if (or (vectorp value) (consp value))
                      (vconcat value)
                    (make-vector n value))
              spec (cdr spec)))
      (unless (or (= (length vec) n) (= (nl-dataframe-column-count frame) 0))
        (nl-dataframe--fail 'nl-dataframe-with "column " (nl-dataframe--quote name) ": " (length vec)
                        " values for " n " rows")))
     (t (nl-dataframe--fail 'nl-dataframe-with "no value for column " (nl-dataframe--quote name))))
    (when spec
      (unless (and (eq (car spec) :type) (cdr spec) (null (cddr spec)))
        (nl-dataframe--fail 'nl-dataframe-with "unexpected arguments: " spec))
      (setq type (cadr spec)))
    (let ((typed (nl-dataframe--typed vec type 'nl-dataframe-with name)))
      (nl-dataframe--set-column frame name (car typed) (cdr typed)))))

;;;; Converting

(defconst nl-dataframe--int-re "\\`[+-]?[0-9]+\\'")
(defconst nl-dataframe--float-re
  "\\`[+-]?\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?\\'")

(defun nl-dataframe--parse-float (s)
  "The float written by S, or nil."
  (cond ((string-match-p nl-dataframe--float-re s) (float (string-to-number s)))
        ((or (equal s "inf") (equal s "+inf")) 1.0e+INF)
        ((equal s "-inf") -1.0e+INF)
        ((or (equal s "nan") (equal s "NaN")) 0.0e+NaN)))

(defun nl-dataframe--text (x type)
  "The text of the value X of a column of TYPE, not nil."
  (cond ((stringp x) x)
        ((eq type 'date) (nl-dataframe-date-string x))
        ((eq type 'datetime) (nl-dataframe-datetime-string x))
        ((eq x t) "true")
        ((eq x :false) "false")
        ((floatp x) (cond ((/= x x) "nan")
                          ((= x 1.0e+INF) "inf")
                          ((= x -1.0e+INF) "-inf")
                          (t (number-to-string x))))
        ((integerp x) (number-to-string x))
        (t (prin1-to-string x))))

(defun nl-dataframe--convert-value (x from to)
  "Value X of a column of type FROM as type TO.
Return `nl-dataframe--bad' when it cannot be done without loss."
  (let ((out
         (pcase to
           ('any x)
           ('string (nl-dataframe--text x from))
           ('int (cond ((memq x '(t :false)) (if (eq x t) 1 0))
                       ((integerp x) x)
                       ((floatp x)
                        (cond ((/= x x) 'nl-dataframe--missing)
                              ((and (< (abs x) 1.0e+INF) (= x (truncate x))) (truncate x))))
                       ((and (stringp x) (string-match-p nl-dataframe--int-re x))
                        (string-to-number (if (eq (aref x 0) ?+) (substring x 1) x)))))
           ('float (cond ((memq x '(t :false)) (if (eq x t) 1.0 0.0))
                         ((numberp x) (float x))
                         ((stringp x) (nl-dataframe--parse-float x))))
           ('bool (cond ((memq x '(t :false)) x)
                        ((and (numberp x) (= x 1)) t)
                        ((and (numberp x) (= x 0)) :false)
                        ((and (stringp x) (member (downcase x) '("true" "1"))) t)
                        ((and (stringp x) (member (downcase x) '("false" "0"))) :false)))
           ('date (cond ((eq from 'datetime) (floor x 86400000))
                        ((integerp x) x)
                        ((stringp x) (nl-dataframe--parse-date x))))
           ('datetime (cond ((eq from 'date) (* x 86400000))
                            ((integerp x) x)
                            ((stringp x) (nl-dataframe--parse-datetime x)))))))
    (cond ((eq out 'nl-dataframe--missing) nil)
          (out out)
          (t 'nl-dataframe--bad))))

(cl-defun nl-dataframe-convert (frame types &key (on-error 'error))
  "FRAME with column types changed by TYPES, an alist of (NAME . TYPE).
ON-ERROR says what a value that cannot be converted without loss does:
`error' (the default) or `missing'."
  (unless (memq on-error '(error missing))
    (nl-dataframe--fail 'nl-dataframe-convert "unknown :on-error " on-error))
  (let ((out frame))
    (dolist (pair types)
      (let* ((name (car pair))
             (to (cdr pair))
             (col (nl-dataframe--col out name 'nl-dataframe-convert))
             (from (nl-dataframe--type-of out name 'nl-dataframe-convert))
             (n (length col)))
        (unless (memq to nl-dataframe--all-types)
          (nl-dataframe--fail 'nl-dataframe-convert "unknown type " to))
        (unless (eq from to)
          (let ((vec (make-vector n nil))
                (i 0))
            (while (< i n)
              (let ((x (aref col i)))
                (when x
                  (let ((y (nl-dataframe--convert-value x from to)))
                    (cond
                     ((not (eq y 'nl-dataframe--bad)) (aset vec i y))
                     ((eq on-error 'error)
                      (nl-dataframe--fail 'nl-dataframe-convert "column " (nl-dataframe--quote name)
                                      " row " i ": cannot convert " x " to "
                                      (symbol-name to)))))))
              (setq i (1+ i)))
            (setq out (nl-dataframe--set-column out name to vec))))))
    out))

;;;; Keys, sorting, distinct rows

(defsubst nl-dataframe--key (x)
  "X as a hash key: one zero and one not-a-number."
  (cond ((not (floatp x)) x)
        ((/= x x) 'nl-dataframe--nan)
        ((= x 0.0) 0.0)
        (t x)))

(defun nl-dataframe--ids (col type)
  "Return (IDS COUNT . VALUES) for the column COL of TYPE.
IDS gives each row the number of its value in order of first
appearance, COUNT is the number of different values and VALUES lists
them in that order.  All missing rows share one value, nil."
  (let* ((n (length col))
         (ids (make-vector n 0))
         (table (make-hash-table :test (if (memq type '(int date datetime)) 'eql 'equal)))
         (values nil)
         (count 0)
         (i 0))
    (while (< i n)
      (let* ((k (nl-dataframe--key (aref col i)))
             (id (gethash k table)))
        (unless id
          (setq id count
                count (1+ count))
          (puthash k id table)
          (push (aref col i) values))
        (aset ids i id))
      (setq i (1+ i)))
    (cons ids (cons count (nreverse values)))))

(defun nl-dataframe--any-less (a b)
  "Order of values of a column of type any: numbers, strings, others."
  (cond ((numberp a) (if (numberp b) (< a b) t))
        ((numberp b) nil)
        ((stringp a) (if (stringp b) (string< a b) t))
        ((stringp b) nil)
        (t (string< (prin1-to-string a) (prin1-to-string b)))))

(defun nl-dataframe--plain-ranks (col type)
  "`nl-dataframe--ranks' for numbers or strings, which the runtime sorts itself."
  (let* ((n (length col))
         (test (if (memq type '(float string)) 'equal 'eql))
         (table (make-hash-table :test test))
         (distinct nil)
         (ranks (make-vector n 0))
         (i 0))
    (while (< i n)
      (let ((x (aref col i)))
        (when x
          (let ((k (nl-dataframe--key x)))
            (unless (or (eq k 'nl-dataframe--nan) (gethash k table))
              (puthash k t table)
              (push k distinct)))))
      (setq i (1+ i)))
    (let ((sorted (sort (vconcat distinct) (if (eq type 'string) #'string< #'<)))
          (r 0))
      (while (< r (length sorted))
        (puthash (aref sorted r) r table)
        (setq r (1+ r)))
      (setq i 0)
      (while (< i n)
        (let ((x (aref col i)))
          (aset ranks i (cond ((null x) -1)
                              ((nl-dataframe--nan-p x) -2)
                              (t (gethash (nl-dataframe--key x) table)))))
        (setq i (1+ i)))
      (cons ranks r))))

(defun nl-dataframe--mixed-ranks (col type)
  "`nl-dataframe--ranks' for booleans and columns of any type."
  (let* ((found (nl-dataframe--ids col type))
         (ids (car found))
         (count (cadr found))
         (pairs (make-vector count nil))
         (rank-of (make-vector count 0))
         (m 0)
         (id 0)
         (less (if (eq type 'bool)
                   (lambda (a b) (and (eq a :false) (eq b t)))
                 #'nl-dataframe--any-less)))
    (dolist (v (cddr found))
      (cond ((null v) (aset rank-of id -1))
            ((nl-dataframe--nan-p v) (aset rank-of id -2))
            (t (aset pairs m (cons v id))
               (setq m (1+ m))))
      (setq id (1+ id)))
    (let ((sorted (make-vector m nil))
          (i 0)
          (rank -1)
          (prev nil))
      (while (< i m)
        (aset sorted i (aref pairs i))
        (setq i (1+ i)))
      (setq sorted (sort sorted (lambda (a b) (funcall less (car a) (car b))))
            i 0)
      (while (< i m)
        (let ((v (car (aref sorted i))))
          (unless (and (> i 0) (not (funcall less prev v)))
            (setq rank (1+ rank)))
          (aset rank-of (cdr (aref sorted i)) rank)
          (setq prev v))
        (setq i (1+ i)))
      (let* ((n (length col))
             (ranks (make-vector n 0))
             (r 0))
        (while (< r n)
          (aset ranks r (aref rank-of (aref ids r)))
          (setq r (1+ r)))
        (cons ranks (1+ rank))))))
(defun nl-dataframe--ranks (col type)
  "Return (RANKS . COUNT) for ordering the column COL of TYPE.
RANKS holds 0 to COUNT-1 for ordinary values, -1 for missing and -2
for not-a-number."
  (if (memq type '(int float date datetime string))
      (nl-dataframe--plain-ranks col type)
    (nl-dataframe--mixed-ranks col type)))

(defun nl-dataframe--sort-positions (columns n)
  "Positions of N rows in order of COLUMNS, a list of (COL TYPE DESC).
Equal rows keep their order; missing values are last."
  (let ((codes (make-vector n 0))
        (radix 1)
        (limit (/ (ash 1 60) (max n 1))))
    (dolist (spec columns)
      (let* ((found (nl-dataframe--ranks (car spec) (cadr spec)))
             (ranks (car found))
             (count (cdr found))
             (desc (nth 2 spec))
             (width (+ count 2))
             (i 0))
        (when (> (* radix width) limit)
          (let ((dense (nl-dataframe--ranks codes 'int)))
            (setq codes (car dense)
                  radix (cdr dense))))
        (while (< i n)
          (let ((r (aref ranks i)))
            (setq r (cond ((= r -1) (1+ count))
                          ((= r -2) count)
                          (desc (- count 1 r))
                          (t r)))
            (aset codes i (+ (* (aref codes i) width) r)))
          (setq i (1+ i)))
        (setq radix (* radix width))))
    (let ((keys (make-vector n 0))
          (i 0))
      (while (< i n)
        (aset keys i (+ (* (aref codes i) n) i))
        (setq i (1+ i)))
      (setq keys (sort keys #'<)
            i 0)
      (while (< i n)
        (aset keys i (% (aref keys i) n))
        (setq i (1+ i)))
      keys)))

(defun nl-dataframe-sort (frame &rest keys)
  "FRAME sorted by KEYS, each NAME, (NAME . asc) or (NAME . desc).
The sort is stable and missing values are last in both directions."
  (let ((columns
         (mapcar (lambda (key)
                   (let ((name (if (consp key) (car key) key))
                         (dir (if (consp key) (cdr key) 'asc)))
                     (unless (memq dir '(asc desc))
                       (nl-dataframe--fail 'nl-dataframe-sort "unknown direction " dir))
                     (list (nl-dataframe--col frame name 'nl-dataframe-sort)
                           (nl-dataframe--type-of frame name 'nl-dataframe-sort)
                           (eq dir 'desc))))
                 keys)))
    (nl-dataframe--take-rows frame (nl-dataframe--sort-positions columns (nl-dataframe--nrow frame)))))

(defun nl-dataframe--group-ids (frame names fn)
  "Return (IDS . COUNT) numbering the rows of FRAME by the values of NAMES.
Numbers are given in order of first appearance.  With no NAMES all rows
are one group.  FN is named in errors."
  (let ((n (nl-dataframe--nrow frame))
        (ids nil)
        (count 1))
    (if (null names)
        (cons (make-vector n 0) 1)
      (dolist (name names)
        (let* ((found (nl-dataframe--ids (nl-dataframe--col frame name fn)
                                     (nl-dataframe--type-of frame name fn)))
               (next (car found))
               (width (cadr found)))
          (if (null ids)
              (setq ids next
                    count width)
            (let ((i 0))
              (while (< i n)
                (aset next i (+ (* (aref ids i) width) (aref next i)))
                (setq i (1+ i)))
              (let ((dense (nl-dataframe--ids next 'int)))
                (setq ids (car dense)
                      count (cadr dense)))))))
      (cons ids count))))

(defun nl-dataframe--first-rows (ids count)
  "For each of COUNT groups, the first row position that has it in IDS."
  (let ((first (make-vector count -1))
        (i 0))
    (while (< i (length ids))
      (when (= (aref first (aref ids i)) -1)
        (aset first (aref ids i) i))
      (setq i (1+ i)))
    first))

(defun nl-dataframe-distinct (frame &optional names)
  "FRAME without rows that repeat the values of NAMES (default all).
The first of equal rows stays."
  (let ((found (nl-dataframe--group-ids frame
                                    (or (nl-dataframe--name-list names) (nl-dataframe-names frame))
                                    'nl-dataframe-distinct)))
    (if (= (nl-dataframe-column-count frame) 0)
        frame
      (nl-dataframe--take-rows frame (nl-dataframe--first-rows (car found)
                                                       (if (= (nl-dataframe--nrow frame) 0)
                                                           0
                                                         (cdr found)))))))

(defun nl-dataframe-duplicated (frame &optional names)
  "A bool vector: t for rows that repeat an earlier one in NAMES."
  (let* ((found (nl-dataframe--group-ids frame
                                     (or (nl-dataframe--name-list names) (nl-dataframe-names frame))
                                     'nl-dataframe-duplicated))
         (ids (car found))
         (n (length ids))
         (seen (make-vector (max (cdr found) 1) nil))
         (out (make-vector n :false))
         (i 0))
    (while (< i n)
      (if (aref seen (aref ids i))
          (aset out i t)
        (aset seen (aref ids i) t))
      (setq i (1+ i)))
    out))

;;;; Putting frames together

(defun nl-dataframe--recast (col from to)
  "Column COL of type FROM as a column of the wider type TO."
  (cond ((and (eq from 'int) (eq to 'float)) (nl-dataframe--floatify (copy-sequence col)))
        ((and (eq from 'date) (eq to 'datetime))
         (let ((v (make-vector (length col) nil)))
           (dotimes (i (length col))
             (when (aref col i) (aset v i (* (aref col i) 86400000))))
           v))
        (t col)))

(cl-defun nl-dataframe-concat (frames &key (columns 'union))
  "The rows of the list of FRAMES one after another.
COLUMNS `union' (the default) keeps every column, missing where a frame
has none; `common' keeps those that all frames have."
  (unless (memq columns '(union common))
    (nl-dataframe--fail 'nl-dataframe-concat "unknown :columns " columns))
  (let ((names nil)
        (total 0))
    (dolist (f frames)
      (setq total (+ total (nl-dataframe--nrow f)))
      (dolist (name (nl-dataframe-names f))
        (unless (member name names) (push name names))))
    (setq names (nreverse names))
    (when (eq columns 'common)
      (setq names (cl-remove-if-not
                   (lambda (name)
                     (cl-every (lambda (f) (member name (nl-dataframe-names f))) frames))
                   names)))
    (let* ((ncol (length names))
           (tv (make-vector ncol nil))
           (cv (make-vector ncol nil))
           (c 0))
      (dolist (name names)
        (let ((type nil)
              (out (make-vector total nil))
              (at 0))
          ;; A column with no value at all does not decide the type.
          (dolist (f frames)
            (when (member name (nl-dataframe-names f))
              (let ((this (nl-dataframe--type-of f name 'nl-dataframe-concat)))
                (unless (and (eq this 'any)
                             (null (nl-dataframe--infer (nl-dataframe--col f name 'nl-dataframe-concat))))
                  (setq type (nl-dataframe--unify type this))))))
          (setq type (or type 'any))
          (dolist (f frames)
            (when (member name (nl-dataframe-names f))
              (let* ((from (nl-dataframe--type-of f name 'nl-dataframe-concat))
                     (col (nl-dataframe--recast (nl-dataframe--col f name 'nl-dataframe-concat)
                                            from type))
                     (i 0))
                (while (< i (length col))
                  (aset out (+ at i) (aref col i))
                  (setq i (1+ i)))))
            (setq at (+ at (nl-dataframe--nrow f))))
          (aset tv c type)
          (aset cv c out))
        (setq c (1+ c)))
      (nl-dataframe--build (vconcat names) tv cv total))))

(defun nl-dataframe-bind (&rest frames)
  "The columns of FRAMES side by side; all have the same number of rows."
  (let ((names nil)
        (types nil)
        (cols nil)
        (nrow (if frames (nl-dataframe--nrow (car frames)) 0)))
    (dolist (f frames)
      (unless (= (nl-dataframe--nrow f) nrow)
        (nl-dataframe--fail 'nl-dataframe-bind "frames of " nrow " and " (nl-dataframe--nrow f) " rows"))
      (dotimes (i (nl-dataframe-column-count f))
        (push (aref (nl-dataframe--names f) i) names)
        (push (aref (nl-dataframe--types f) i) types)
        (push (aref (nl-dataframe--cols f) i) cols)))
    (nl-dataframe--build (nl-dataframe--check-names (vconcat (nreverse names)) 'nl-dataframe-bind)
                     (vconcat (nreverse types))
                     (vconcat (nreverse cols))
                     nrow)))

;;;; Missing values

(cl-defun nl-dataframe-fill-missing (frame &key (value nil has-value) method columns)
  "FRAME with missing values of COLUMNS (default all) filled.
Give VALUE, or METHOD `forward' or `backward' to copy the value before
or after."
  (unless (if method
              (and (memq method '(forward backward)) (not has-value))
            has-value)
    (nl-dataframe--fail 'nl-dataframe-fill-missing "give :value, or :method forward or backward"))
  (let ((out frame))
    (dolist (name (or (nl-dataframe--name-list columns) (nl-dataframe-names frame)))
      (let* ((col (nl-dataframe--col out name 'nl-dataframe-fill-missing))
             (type (nl-dataframe--type-of out name 'nl-dataframe-fill-missing))
             (n (length col)))
        (when (cl-position nil col)
          (let ((vec (copy-sequence col)))
            (pcase method
              ('nil
               (when value
                 (let ((fill value))
                   (if (and (memq type '(date datetime)) (stringp fill))
                       (setq fill (nl-dataframe--coerce fill type 'nl-dataframe-fill-missing name 0))
                     (unless (and (memq type '(date datetime)) (integerp fill))
                       (setq type (if (cl-every #'null col)
                                      (nl-dataframe--value-type fill)
                                    (nl-dataframe--unify type (nl-dataframe--value-type fill))))))
                   (dotimes (i n)
                     (unless (aref vec i) (aset vec i fill)))
                   (when (eq type 'float) (nl-dataframe--floatify vec)))))
              ('forward
               (let ((last nil))
                 (dotimes (i n)
                   (if (aref vec i)
                       (setq last (aref vec i))
                     (aset vec i last)))))
              ('backward
               (let ((last nil)
                     (i n))
                 (while (> i 0)
                   (setq i (1- i))
                   (if (aref vec i)
                       (setq last (aref vec i))
                     (aset vec i last))))))
            (setq out (nl-dataframe--set-column out name type vec))))))
    out))

(cl-defun nl-dataframe-drop-missing (frame &key columns (how 'any))
  "FRAME without rows that miss a value in COLUMNS (default all).
HOW `any' drops a row with one missing value, `all' only a row where
every one is missing."
  (unless (memq how '(any all))
    (nl-dataframe--fail 'nl-dataframe-drop-missing "unknown :how " how))
  (let* ((cols (mapcar (lambda (name) (nl-dataframe--col frame name 'nl-dataframe-drop-missing))
                       (or (nl-dataframe--name-list columns) (nl-dataframe-names frame))))
         (n (nl-dataframe--nrow frame))
         (mask (make-vector n t))
         (i 0))
    (when cols
      (while (< i n)
        (let ((missing 0))
          (dolist (col cols)
            (unless (aref col i) (setq missing (1+ missing))))
          (when (if (eq how 'any) (> missing 0) (= missing (length cols)))
            (aset mask i nil)))
        (setq i (1+ i))))
    (nl-dataframe--mask-rows frame mask)))

(cl-defun nl-dataframe-equal (a b &key (tolerance 0))
  "Non-nil when the frames A and B have the same names, types and values.
Floats may differ by the relative TOLERANCE."
  (and (equal (nl-dataframe--names a) (nl-dataframe--names b))
       (equal (nl-dataframe--types a) (nl-dataframe--types b))
       (= (nl-dataframe--nrow a) (nl-dataframe--nrow b))
       (let ((same t)
             (c 0))
         (while (and same (< c (nl-dataframe-column-count a)))
           (let ((x (aref (nl-dataframe--cols a) c))
                 (y (aref (nl-dataframe--cols b) c))
                 (i 0))
             (while (and same (< i (length x)))
               (let ((u (aref x i))
                     (v (aref y i)))
                 (setq same
                       (if (and (floatp u) (floatp v))
                           (or (= u v)
                               (and (/= u u) (/= v v))
                               (<= (abs (- u v)) (* tolerance (max (abs u) (abs v)))))
                         (equal u v))))
               (setq i (1+ i))))
           (setq c (1+ c)))
         same)))

(provide 'nl-dataframe)
;;; nl-dataframe.el ends here
