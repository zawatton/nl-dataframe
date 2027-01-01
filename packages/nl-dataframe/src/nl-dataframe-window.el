;;; nl-dataframe-window.el --- shifts, ranks and windows  -*- lexical-binding: t; -*-

;;; Commentary:

;; Functions that look at neighbouring rows: shift, difference, percent
;; change, cumulative functions, ranks, rolling and expanding windows,
;; correlation and covariance.  Each adds a column; rows are taken in the
;; order of the frame, within the groups of :by when it is given.  Missing
;; values and NaN are left out of calculations.
;;
;; Rolling sums are never made by subtracting the value that leaves: a
;; window is a suffix of one block plus a prefix of the next, so no error
;; is carried from one window to the next.

;;; Code:

(require 'cl-lib)
(require 'nl-dataframe)
(require 'nl-dataframe-group)

(defun nl-dataframe-window--groups (frame by fn)
  "A list of vectors of the row positions of each group of BY in FRAME."
  (let ((n (nl-dataframe-row-count frame))
        (by (nl-dataframe--name-list by)))
    (cond
     ((= n 0) nil)
     ((not by) (let ((all (make-vector n 0)))
                 (dotimes (i n) (aset all i i))
                 (list all)))
     (t (let* ((found (nl-dataframe--group-ids frame by fn))
               (layout (nl-dataframe--layout (car found) (cdr found)))
               (starts (car layout))
               (out nil))
          (dotimes (g (cdr found))
            (push (nl-dataframe--subvector (cdr layout) (aref starts g) (aref starts (1+ g)))
                  out))
          (nreverse out))))))

(defun nl-dataframe-window--add (frame new column by type function fn)
  "FRAME with column NEW of TYPE made by FUNCTION from the groups of COLUMN.
FUNCTION takes the values of one group as a vector and returns as many.
TYPE nil means to infer it."
  (let* ((col (nl-dataframe--col frame column fn))
         (out (make-vector (nl-dataframe-row-count frame) nil)))
    (dolist (rows (nl-dataframe-window--groups frame by fn))
      (let* ((part (nl-dataframe--gather col rows))
             (done (funcall function part)))
        (dotimes (i (length rows))
          (aset out (aref rows i) (aref done i)))))
    (if type
        (nl-dataframe--set-column frame new type out)
      (let ((typed (nl-dataframe--typed out nil fn new)))
        (nl-dataframe--set-column frame new (car typed) (cdr typed))))))

(defun nl-dataframe-window--numeric (frame column fn &optional more)
  "The type of COLUMN of FRAME, which must hold numbers or one of MORE."
  (let ((type (nl-dataframe--type-of frame column fn)))
    (unless (or (memq type '(int float bool))
                (memq type more)
                (cl-every (lambda (x) (or (null x) (numberp x)))
                          (nl-dataframe--col frame column fn)))
      (nl-dataframe--fail fn "column " (nl-dataframe--quote column) " of type "
                          (symbol-name type) " is not numeric"))
    type))

(defun nl-dataframe-window--number (x)
  "X as a number for a calculation, or nil when it is missing or NaN."
  (cond ((null x) nil)
        ((eq x t) 1)
        ((eq x :false) 0)
        ((nl-dataframe--nan-p x) nil)
        (t x)))

;;;; Shift, difference, percent change

(defun nl-dataframe-window--shifted (values n fill)
  "VALUES moved N places down (negative: up), the gap holding FILL."
  (let* ((len (length values))
         (out (make-vector len fill))
         (i (max 0 n))
         (end (min len (+ len n))))
    (while (< i end)
      (aset out i (aref values (- i n)))
      (setq i (1+ i)))
    out))

(cl-defun nl-dataframe-shift (frame new column &optional (n 1) &key by fill)
  "FRAME with column NEW: the value of COLUMN N rows before (negative: after).
Rows without one get FILL.  BY names the columns of the groups."
  (let ((fn 'nl-dataframe-shift)
        (n (or n 1)))
    (let ((type (nl-dataframe--type-of frame column fn)))
      (when fill
        (setq type (and (eq type (nl-dataframe--value-type fill)) type)))
      (nl-dataframe-window--add
       frame new column by type
       (lambda (v) (nl-dataframe-window--shifted v n fill))
       fn))))

(cl-defun nl-dataframe-diff (frame new column &optional (n 1) &key by)
  "FRAME with column NEW: COLUMN minus its value N rows before.
Dates give a number of days, datetimes of milliseconds."
  (let* ((fn 'nl-dataframe-diff)
         (n (or n 1))
         (type (nl-dataframe-window--numeric frame column fn '(date datetime))))
    (nl-dataframe-window--add
     frame new column by (if (eq type 'float) 'float 'int)
     (lambda (v)
       (let ((out (nl-dataframe-window--shifted v n nil)))
         (dotimes (i (length v))
           (let ((a (nl-dataframe-window--number (aref v i)))
                 (b (nl-dataframe-window--number (aref out i))))
             (aset out i (and a b (- a b)))))
         out))
     fn)))

(defun nl-dataframe-window--ratio (a b)
  "A over B minus 1, as floats: a change from zero is infinite or NaN."
  (- (/ (float a) (float b)) 1.0))

(cl-defun nl-dataframe-pct-change (frame new column &optional (n 1) &key by)
  "FRAME with column NEW: the change of COLUMN from N rows before, as a share.
0.5 is half more.  From zero the change is inf, -inf, or NaN for zero to
zero.  Missing values are not filled: next to one the change is missing."
  (let* ((fn 'nl-dataframe-pct-change)
         (n (or n 1)))
    (nl-dataframe-window--numeric frame column fn)
    (nl-dataframe-window--add
     frame new column by 'float
     (lambda (v)
       (let ((out (nl-dataframe-window--shifted v n nil)))
         (dotimes (i (length v))
           (let ((a (nl-dataframe-window--number (aref v i)))
                 (b (nl-dataframe-window--number (aref out i))))
             (aset out i (and a b (nl-dataframe-window--ratio a b)))))
         out))
     fn)))

;;;; Cumulative functions

(defun nl-dataframe-window--cumulate (frame new column by kind fn)
  "FRAME with column NEW: the running KIND of COLUMN, within groups of BY."
  (let* ((type (nl-dataframe-window--numeric
                frame column fn (and (memq kind '(min max)) '(date datetime string))))
         (less (if (eq type 'string) #'string< #'<))
         (out-type (cond ((memq kind '(min max)) (if (eq type 'bool) 'int type))
                         ((eq type 'float) 'float)
                         (t 'int))))
    (nl-dataframe-window--add
     frame new column by out-type
     (lambda (v)
       (let ((out (make-vector (length v) nil))
             (acc nil)
             ;; The part of a float sum lost in rounding.
             (rest 0.0))
         (dotimes (i (length v))
           (let ((x (nl-dataframe-window--number (aref v i))))
             (when x
               (cond
                ((not acc) (setq acc x))
                ((eq kind 'sum)
                 (if (eq out-type 'float)
                     (let ((s (+ acc x)))
                       (setq rest (+ rest (if (>= (abs acc) (abs x))
                                              (+ (- acc s) x)
                                            (+ (- x s) acc)))
                             acc s))
                   (setq acc (+ acc x))))
                ((eq kind 'prod) (setq acc (* acc x)))
                ((eq kind 'min) (when (funcall less x acc) (setq acc x)))
                (t (when (funcall less acc x) (setq acc x))))
               (aset out i (if (and (eq kind 'sum) (eq out-type 'float) (= (- acc acc) 0))
                               (+ acc rest)
                             acc)))))
         out))
     fn)))

(cl-defun nl-dataframe-cumsum (frame new column &key by)
  "FRAME with column NEW: the sum of COLUMN up to each row.
A missing value stays missing and is left out."
  (nl-dataframe-window--cumulate frame new column by 'sum 'nl-dataframe-cumsum))

(cl-defun nl-dataframe-cumprod (frame new column &key by)
  "FRAME with column NEW: the product of COLUMN up to each row."
  (nl-dataframe-window--cumulate frame new column by 'prod 'nl-dataframe-cumprod))

(cl-defun nl-dataframe-cummin (frame new column &key by)
  "FRAME with column NEW: the smallest value of COLUMN up to each row."
  (nl-dataframe-window--cumulate frame new column by 'min 'nl-dataframe-cummin))

(cl-defun nl-dataframe-cummax (frame new column &key by)
  "FRAME with column NEW: the largest value of COLUMN up to each row."
  (nl-dataframe-window--cumulate frame new column by 'max 'nl-dataframe-cummax))

;;;; Ranks

(cl-defun nl-dataframe-rank (frame new column &key by (method 'average) desc pct)
  "FRAME with column NEW: the rank of each value of COLUMN, from 1.
METHOD says what equal values get: `average' of their places, `min',
`max', `first' in the order of the rows, or `dense' (min without gaps).
DESC ranks the largest first.  PCT divides by the number of values (dense:
of different values).  Missing values have no rank."
  (let ((fn 'nl-dataframe-rank))
    (unless (memq method '(average min max first dense))
      (nl-dataframe--fail fn "unknown rank method " method))
    (nl-dataframe-window--add
     frame new column by (if (or pct (eq method 'average)) 'float 'int)
     (lambda (v)
       (dotimes (i (length v))
         (when (nl-dataframe--nan-p (aref v i)) (aset v i nil)))
       (let ((out (nl-dataframe--rank v method desc)))
         (when pct
           (let ((top 0))
             (dotimes (i (length out))
               (when (aref out i)
                 (setq top (if (eq method 'dense) (max top (aref out i)) (1+ top)))))
             (dotimes (i (length out))
               (when (aref out i)
                 (aset out i (/ (float (aref out i)) top))))))
         out))
     fn)))

;;;; Rolling and expanding windows

;; A state summarizes some values: (COUNT SUM REST) for sum and mean,
;; (COUNT VALUE) for min and max, (COUNT MEAN M2) for var and std.  Two
;; states are combined without ever taking a value away.

(defun nl-dataframe-window--state (x kind)
  "The state of the single value X for KIND."
  (cond ((memq kind '(sum mean)) (list 1 (float x) 0.0))
        ((memq kind '(var std)) (list 1 (float x) 0.0))
        (t (list 1 x))))

(defun nl-dataframe-window--combine (a b kind)
  "The state of the values of the states A and B together."
  (cond
   ((not a) b)
   ((not b) a)
   (t
    (let ((na (car a))
          (nb (car b)))
      (cond
       ((memq kind '(sum mean))
        (let* ((x (nth 1 a))
               (y (nth 1 b))
               (s (+ x y))
               (rest (+ (nth 2 a) (nth 2 b))))
          (when (= (- s s) 0)
            (setq rest (+ rest (if (>= (abs x) (abs y))
                                   (+ (- x s) y)
                                 (+ (- y s) x)))))
          (list (+ na nb) s rest)))
       ((memq kind '(var std))
        (let* ((n (+ na nb))
               (delta (- (nth 1 b) (nth 1 a))))
          (list n
                (+ (nth 1 a) (/ (* delta nb) n))
                (+ (nth 2 a) (nth 2 b) (/ (* delta delta na nb) n)))))
       ((eq kind 'min) (list (+ na nb) (min (nth 1 a) (nth 1 b))))
       (t (list (+ na nb) (max (nth 1 a) (nth 1 b)))))))))

(defun nl-dataframe-window--result (state kind min-periods)
  "The value of KIND for STATE, nil with fewer than MIN-PERIODS values."
  (let ((n (if state (car state) 0)))
    (cond
     ((< n min-periods) nil)
     ((eq kind 'count) n)
     ((= n 0) (if (eq kind 'sum) 0.0 nil))
     ((memq kind '(sum mean))
      (let ((s (nth 1 state)))
        (when (= (- s s) 0) (setq s (+ s (nth 2 state))))
        (if (eq kind 'sum) s (/ s n))))
     ((memq kind '(var std))
      (and (> n 1)
           (let ((v (/ (nth 2 state) (1- n))))
             (if (eq kind 'var) v (if (fboundp 'sqrt) (sqrt v) (expt v 0.5))))))
     (t (nth 1 state)))))

(defun nl-dataframe-window--fold (values lo hi width kind)
  "States of the windows of VALUES from (aref LO I) below (aref HI I).
WIDTH is the largest number of rows of a window."
  (let* ((n (length values))
         (width (max 1 width))
         (suffix (make-vector n nil))
         (prefix (make-vector n nil))
         (count (if (eq kind 'count) 'sum kind))
         (out (make-vector n nil))
         (i 0))
    ;; Within each block of WIDTH rows: states from the block start to
    ;; each row, and from each row to the block end.
    (while (< i n)
      (let* ((end (min n (+ i width)))
             (acc nil)
             (j i))
        (while (< j end)
          (let ((x (aref values j)))
            (when x
              (setq acc (nl-dataframe-window--combine
                         acc (nl-dataframe-window--state (if (eq kind 'count) 1 x) count) count))))
          (aset prefix j acc)
          (setq j (1+ j)))
        (setq acc nil
              j (1- end))
        (while (>= j i)
          (let ((x (aref values j)))
            (when x
              (setq acc (nl-dataframe-window--combine
                         (nl-dataframe-window--state (if (eq kind 'count) 1 x) count) acc count))))
          (aset suffix j acc)
          (setq j (1- j)))
        (setq i end)))
    (dotimes (i n)
      (let ((from (aref lo i))
            (to (1- (aref hi i))))
        (when (>= to from)
          (aset out i
                (cond
                 ;; One block: it starts it, or ends it.
                 ((= (/ from width) (/ to width))
                  (cond ((= (% from width) 0) (aref prefix to))
                        (t (aref suffix from))))
                 (t (nl-dataframe-window--combine (aref suffix from) (aref prefix to)
                                                  count)))))))
    out))

(defun nl-dataframe-window--roll (values window function min-periods center)
  "The result of FUNCTION over each window of VALUES.
WINDOW is the number of rows, or nil for all rows so far."
  (let* ((n (length values))
         (lo (make-vector n 0))
         (hi (make-vector n 0))
         (offset (if (and center window) (/ (1- window) 2) 0))
         (width (or window (max 1 n)))
         (kind (and (symbolp function) function))
         (out (make-vector n nil)))
    (dotimes (i n)
      (let ((end (+ i 1 offset)))
        (aset hi i (max 0 (min n end)))
        (aset lo i (if window (max 0 (min n (- end window))) 0))))
    (if (memq kind '(sum mean count min max var std))
        (let ((states (nl-dataframe-window--fold values lo hi width kind)))
          (dotimes (i n)
            (aset out i (nl-dataframe-window--result (aref states i) kind min-periods))))
      (dotimes (i n)
        (let ((present nil)
              (count 0)
              (j (1- (aref hi i))))
          (while (>= j (aref lo i))
            (when (aref values j)
              (push (aref values j) present)
              (setq count (1+ count)))
            (setq j (1- j)))
          (when (and (>= count min-periods) (> count 0))
            (let ((v (vconcat present)))
              (aset out i (if (eq kind 'median)
                              (nl-dataframe--quantile-range v 0 count 0.5)
                            (funcall function v))))))))
    out))

(defun nl-dataframe-window--apply (frame new column window function min-periods center by fn)
  "The work of `nl-dataframe-rolling' and `nl-dataframe-expanding' (WINDOW nil)."
  (let ((named (memq function '(sum mean count min max var std median))))
    (unless (or named (and (nl-dataframe--function-p function) (not (keywordp function))))
      (nl-dataframe--fail fn "unknown window function " function))
    (unless (or (not named) (eq function 'count))
      (nl-dataframe-window--numeric frame column fn))
    (unless (and (integerp min-periods) (>= min-periods 0))
      (nl-dataframe--fail fn ":min-periods is not a number from 0: " min-periods))
    (when (and window (> min-periods window))
      (nl-dataframe--fail fn ":min-periods " min-periods " is more than the window " window))
    (let ((type (and named
                     (cond ((eq function 'count) 'int)
                           ((and (memq function '(min max))
                                 (eq (nl-dataframe--type-of frame column fn) 'int))
                            'int)
                           (t 'float)))))
      (nl-dataframe-window--add
       frame new column by type
       (lambda (v)
         (dotimes (i (length v))
           (let ((x (aref v i)))
             (aset v i (if (eq function 'count)
                           (and x (not (nl-dataframe--nan-p x)) 1)
                         (nl-dataframe-window--number x)))))
         (nl-dataframe-window--roll v window function min-periods center))
       fn))))

(cl-defun nl-dataframe-rolling (frame new column window function &key min-periods center by)
  "FRAME with column NEW: FUNCTION over the WINDOW rows ending at each row.
FUNCTION is sum mean min max count var std median, or a Lisp function of
the vector of present values.  With fewer than MIN-PERIODS (default
WINDOW) present values the result is missing.  CENTER puts the row in the
middle of its window."
  (let ((fn 'nl-dataframe-rolling))
    (unless (and (integerp window) (> window 0))
      (nl-dataframe--fail fn "the window is not a positive number of rows: " window))
    (nl-dataframe-window--apply frame new column window function
                                (or min-periods window) center by fn)))

(cl-defun nl-dataframe-expanding (frame new column function &key (min-periods 1) by)
  "FRAME with column NEW: FUNCTION over all rows up to each row.
FUNCTION and MIN-PERIODS are those of `nl-dataframe-rolling'."
  (nl-dataframe-window--apply frame new column nil function min-periods nil by
                              'nl-dataframe-expanding))

;;;; Correlation and covariance

(defun nl-dataframe-window--moments (a b)
  "The list (N SXX SYY SXY) of the rows where both A and B have a number.
Two passes, the second corrected for the rounding of the means, so that
large values that differ little keep their digits."
  (let* ((len (length a))
         (xs (make-vector len nil))
         (ys (make-vector len nil))
         (n 0))
    (dotimes (i len)
      (let ((x (nl-dataframe-window--number (aref a i)))
            (y (nl-dataframe-window--number (aref b i))))
        (when (and x y)
          (aset xs n x)
          (aset ys n y)
          (setq n (1+ n)))))
    (if (= n 0)
        (list 0 0.0 0.0 0.0)
      (let ((mx (nl-dataframe--mean-range xs 0 n))
            (my (nl-dataframe--mean-range ys 0 n))
            (sxx 0.0)
            (syy 0.0)
            (sxy 0.0)
            (ex 0.0)
            (ey 0.0))
        (dotimes (i n)
          (let ((dx (- (aref xs i) mx))
                (dy (- (aref ys i) my)))
            (setq ex (+ ex dx)
                  ey (+ ey dy)
                  sxx (+ sxx (* dx dx))
                  syy (+ syy (* dy dy))
                  sxy (+ sxy (* dx dy)))))
        (list n
              (- sxx (/ (* ex ex) n))
              (- syy (/ (* ey ey) n))
              (- sxy (/ (* ex ey) n)))))))

(defun nl-dataframe-window--pairs (frame names function fn)
  "A square frame of FUNCTION of each pair of the numeric columns NAMES."
  (let* ((names (if names
                    (nl-dataframe--name-list names)
                  (cl-remove-if-not (lambda (x)
                                      (memq (nl-dataframe-type frame x) '(int float bool)))
                                    (nl-dataframe-names frame))))
         (k (length names))
         (cols (make-vector k nil))
         (out (make-vector k nil))
         (i 0))
    (dolist (name names)
      (nl-dataframe-window--numeric frame name fn)
      (aset cols i (nl-dataframe--col frame name fn))
      (aset out i (make-vector k nil))
      (setq i (1+ i)))
    (dotimes (i k)
      (dotimes (j k)
        (when (<= i j)
          (let ((v (funcall function (aref cols i) (aref cols j))))
            (aset (aref out i) j v)
            (aset (aref out j) i v)))))
    (nl-dataframe--build (nl-dataframe--check-names (vconcat (cons "column" names)) fn)
                         (vconcat (cons 'string (make-list k 'float)))
                         (vconcat (cons (vconcat names) (append out nil)))
                         k)))

(cl-defun nl-dataframe-cov (frame &optional names &key (ddof 1) (min-periods 1))
  "The covariances of the numeric columns NAMES (default all) of FRAME.
Each pair uses the rows where both are present.  DDOF is taken off the
number of rows.  A pair with fewer than MIN-PERIODS rows is missing."
  (nl-dataframe-window--pairs
   frame names
   (lambda (a b)
     (let* ((m (nl-dataframe-window--moments a b))
            (n (car m)))
       (and (>= n min-periods) (> (- n ddof) 0)
            (/ (nth 3 m) (- n ddof)))))
   'nl-dataframe-cov))

(cl-defun nl-dataframe-corr (frame &optional names &key (method 'pearson) (min-periods 1))
  "The correlations of the numeric columns NAMES (default all) of FRAME.
METHOD is `pearson' or `spearman' (of the ranks).  Each pair uses the rows
where both are present.  A constant column correlates with nothing."
  (let ((fn 'nl-dataframe-corr))
    (unless (memq method '(pearson spearman))
      (nl-dataframe--fail fn "unknown method " method))
    (nl-dataframe-window--pairs
     frame names
     (lambda (a b)
       (when (eq method 'spearman)
         (setq a (vconcat (mapcar #'nl-dataframe-window--number a))
               b (vconcat (mapcar #'nl-dataframe-window--number b)))
         (dotimes (i (length a))
           (unless (and (aref a i) (aref b i))
             (aset a i nil)
             (aset b i nil)))
         (setq a (nl-dataframe--rank a 'average nil)
               b (nl-dataframe--rank b 'average nil)))
       (let* ((m (nl-dataframe-window--moments a b))
              (den (* (nth 1 m) (nth 2 m))))
         (and (>= (car m) (max 2 min-periods)) (> den 0)
              (/ (nth 3 m) (if (fboundp 'sqrt) (sqrt den) (expt den 0.5))))))
     fn)))

(provide 'nl-dataframe-window)

;;; nl-dataframe-window.el ends here
