;;; nl-dataframe-reshape.el --- pivot, melt, cut and others  -*- lexical-binding: t; -*-

;;; Commentary:

;; Frames turned into other shapes: pivot with several aggregates and
;; totals, melt, cross table, transpose, explode, cut into bins and dummy
;; columns.  A column made from several values is named by them, joined
;; with " / "; a missing value is written "(missing)"; a name that is
;; already taken gets "_2", "_3" and so on.

;;; Code:

(require 'cl-lib)
(require 'nl-dataframe)
(require 'nl-dataframe-group)

(defconst nl-dataframe-reshape--missing "(missing)")

(defun nl-dataframe-reshape--free-name (name taken)
  "NAME, or NAME with a number, not yet in the hash table TAKEN; then taken."
  (let ((out name)
        (k 2))
    (when (equal out "") (setq out "(empty)"))
    (while (gethash out taken)
      (setq out (concat name "_" (number-to-string k))
            k (1+ k)))
    (puthash out t taken)
    out))

(defun nl-dataframe-reshape--label (x type)
  "The text of the value X of a column of TYPE, for a column name."
  (if (null x)
      nl-dataframe-reshape--missing
    (nl-dataframe--text x type)))

(defun nl-dataframe-reshape--merge (values types)
  "Return (TYPE . VECTOR) for VALUES, a vector of values of the types TYPES.
TYPES is a vector with the source type of each value.  Dates among other
things become their ISO text."
  (let ((seen nil)
        (n (length values)))
    (dotimes (i n)
      (when (aref values i)
        (let ((type (aref types i)))
          (when (eq type 'any) (setq type (nl-dataframe--value-type (aref values i))))
          (unless (memq type seen) (push type seen)))))
    (let ((type (cond ((null seen) 'any)
                      ((null (cdr seen)) (car seen))
                      ((cl-subsetp seen '(int float)) 'float)
                      ((cl-subsetp seen '(date datetime)) 'datetime)
                      (t 'any))))
      (dotimes (i n)
        (let ((x (aref values i))
              (from (aref types i)))
          (when x
            (cond ((eq type 'float) (aset values i (float x)))
                  ((and (eq type 'datetime) (eq from 'date)) (aset values i (* x 86400000)))
                  ((and (eq type 'any) (memq from '(date datetime)))
                   (aset values i (nl-dataframe--text x from)))))))
      (cons type values))))

;;;; Pivot and cross table

(defun nl-dataframe-reshape--aggs (aggs fn)
  "AGGS as a list of aggregate specs; FN for errors."
  (unless (consp aggs)
    (nl-dataframe--fail fn "no aggregate"))
  (let ((list (if (consp (car aggs)) aggs (list aggs))))
    ;; (lambda ...) as the function of a single spec is not a list of specs.
    (when (eq (car aggs) 'lambda)
      (nl-dataframe--fail fn "an aggregate is (NAME FUNCTION COLUMN)"))
    list))

(cl-defun nl-dataframe-pivot (frame rows columns aggs &key fill totals (totals-label "Total")
                                    (separator " / ") (sort t) (skip-missing t))
  "One row per value of ROWS and one column per value of COLUMNS.
ROWS and COLUMNS are a column name or a list of them.  AGGS is one
aggregate (NAME FUNCTION COLUMN) or a list, as for
`nl-dataframe-group-by'; with several the names of the new columns start
with NAME.  A cell without rows holds FILL (default missing).  TOTALS
adds a column over all columns and a row over all rows, computed from
the rows, not from the cells.  SORT (default) orders rows and columns by
their values."
  (let* ((fn 'nl-dataframe-pivot)
         (rows (nl-dataframe--name-list rows))
         (columns (nl-dataframe--name-list columns))
         (aggs (nl-dataframe-reshape--aggs aggs fn))
         (n (nl-dataframe-row-count frame))
         (several (cdr aggs)))
    (unless columns
      (nl-dataframe--fail fn "no column to spread"))
    (when sort
      (setq frame (apply #'nl-dataframe-sort frame (append rows columns))))
    (let* ((rf (nl-dataframe--group-ids frame rows fn))
           (cf (nl-dataframe--group-ids frame columns fn))
           (rids (car rf))
           (cids (car cf))
           (nr (cond ((= n 0) 0) (rows (cdr rf)) (t 1)))
           (nc (if (= n 0) 0 (cdr cf)))
           (rfirst (if rows (nl-dataframe--first-rows rids nr) (vector)))
           (cfirst (nl-dataframe--first-rows cids nc))
           ;; Columns in the order of their keys, not of first appearance
           ;; within the order of the rows.
           (order (let ((v (make-vector nc 0)))
                    (dotimes (c nc) (aset v c c))
                    (if (and sort (> nc 1))
                        (let ((keys (nl-dataframe--take-rows
                                     (apply #'nl-dataframe-select frame columns) cfirst))
                              (pos (make-vector nc 0)))
                          (dotimes (c nc) (aset pos c c))
                          (setq keys (nl-dataframe--set-column keys " position" 'int pos))
                          (nl-dataframe-column
                           (apply #'nl-dataframe-sort keys columns) " position"))
                      v)))
           (cells (make-vector n 0))
           (names nil)
           (types nil)
           (cols nil)
           (taken (make-hash-table :test 'equal)))
      (dotimes (i n)
        (aset cells i (+ (* (aref rids i) nc) (aref cids i))))
      (when (= nr 0) (setq totals nil))
      (dolist (key rows)
        (let ((col (nl-dataframe--gather (nl-dataframe--col frame key fn) rfirst))
              (type (nl-dataframe--type-of frame key fn)))
          (when totals
            (let ((merged (vconcat col (list (and (equal key (car rows)) totals-label))))
                  (from (make-vector (1+ nr) type)))
              (when (equal key (car rows)) (aset from nr 'string))
              (let ((done (nl-dataframe-reshape--merge merged from)))
                (setq type (car done)
                      col (cdr done)))))
          (puthash key t taken)
          (push key names)
          (push type types)
          (push col cols)))
      (let ((layout (nl-dataframe--layout cells (* nr nc)))
            (row-layout (and totals (nl-dataframe--layout rids nr)))
            (col-layout (and totals (nl-dataframe--layout cids nc)))
            (all-layout (and totals (nl-dataframe--layout (make-vector n 0) 1))))
        (dolist (spec aggs)
          (let* ((done (nl-dataframe--aggregate frame spec layout (* nr nc) skip-missing fn))
                 (type (cadr done))
                 (values (cddr done))
                 (starts (car layout))
                 (by-col (and totals (cddr (nl-dataframe--aggregate
                                            frame spec col-layout nc skip-missing fn))))
                 (by-row (and totals (nl-dataframe--aggregate
                                      frame spec row-layout nr skip-missing fn)))
                 (all (and totals (aref (cddr (nl-dataframe--aggregate
                                               frame spec all-layout 1 skip-missing fn))
                                        0))))
            (dotimes (k nc)
              (let* ((c (aref order k))
                     (col (make-vector (if totals (1+ nr) nr) nil))
                     (label (mapconcat
                             (lambda (key)
                               (nl-dataframe-reshape--label
                                (aref (nl-dataframe--col frame key fn) (aref cfirst c))
                                (nl-dataframe--type-of frame key fn)))
                             columns separator))
                     (col-type type))
                (dotimes (r nr)
                  (let ((g (+ (* r nc) c)))
                    (aset col r (if (= (aref starts g) (aref starts (1+ g)))
                                    fill
                                  (aref values g)))))
                (when totals (aset col nr (aref by-col c)))
                (when (and fill (not (eq col-type 'any)))
                  (setq col-type (nl-dataframe--unify col-type (nl-dataframe--value-type fill)))
                  (when (eq col-type 'float) (nl-dataframe--floatify col)))
                (push (nl-dataframe-reshape--free-name
                       (if several (concat (car spec) separator label) label) taken)
                      names)
                (push col-type types)
                (push col cols)))
            (when totals
              (let ((col (vconcat (cddr by-row) (list all))))
                (push (nl-dataframe-reshape--free-name
                       (if several (concat (car spec) separator totals-label) totals-label)
                       taken)
                      names)
                (push type types)
                (push col cols))))))
      (nl-dataframe--build (vconcat (nreverse names)) (vconcat (nreverse types))
                           (vconcat (nreverse cols)) (if totals (1+ nr) nr)))))

(cl-defun nl-dataframe-crosstab (frame rows columns &key totals (totals-label "Total") normalize)
  "The number of rows of FRAME for each value of ROWS and of COLUMNS.
TOTALS adds sums.  NORMALIZE `all', `rows' or `columns' gives shares of
the grand total, of each row or of each column instead of counts."
  (let ((fn 'nl-dataframe-crosstab))
    (unless (memq normalize '(nil all rows columns))
      (nl-dataframe--fail fn "unknown :normalize " normalize))
    (when (and normalize totals)
      (nl-dataframe--fail fn "totals of shares are not offered"))
    (let ((out (nl-dataframe-pivot frame rows columns '("count" size nil)
                                   :fill 0 :totals totals :totals-label totals-label)))
      (if (not normalize)
          out
        (let* ((skip (length (nl-dataframe--name-list rows)))
               (names (nl-dataframe--names out))
               (ncol (length names))
               (cols (copy-sequence (nl-dataframe--cols out)))
               (types (copy-sequence (nl-dataframe--types out)))
               (nr (nl-dataframe-row-count out))
               (row-sum (make-vector nr 0))
               (col-sum (make-vector ncol 0))
               (total 0))
          (cl-loop for c from skip below ncol do
                   (dotimes (r nr)
                     (let ((x (aref (aref cols c) r)))
                       (aset row-sum r (+ (aref row-sum r) x))
                       (aset col-sum c (+ (aref col-sum c) x))
                       (setq total (+ total x)))))
          (cl-loop for c from skip below ncol do
                   (let ((col (make-vector nr 0.0)))
                     (dotimes (r nr)
                       (let ((by (pcase normalize
                                   ('all total)
                                   ('rows (aref row-sum r))
                                   ('columns (aref col-sum c)))))
                         (aset col r (if (= by 0) 0.0 (/ (float (aref (aref cols c) r)) by)))))
                     (aset cols c col)
                     (aset types c 'float)))
          (nl-dataframe--build names types cols nr))))))

;;;; Melt

(cl-defun nl-dataframe-melt (frame &key ids columns (name "variable") (value "value"))
  "FRAME with the columns COLUMNS turned into rows.
IDS (names) are repeated; COLUMNS default to all others.  The column
NAME holds the name of the column a value comes from, VALUE the value.
The rows of the first column come first."
  ;; No variable here is called `values': NeLisp's cl-defun loses it.
  (let* ((fn 'nl-dataframe-melt)
         (ids (nl-dataframe--name-list ids))
         (melted (nl-dataframe--name-list columns))
         (n (nl-dataframe-row-count frame)))
    (unless melted
      (dolist (column (nl-dataframe-names frame))
        (unless (member column ids) (push column melted)))
      (setq melted (nreverse melted)))
    (let* ((total (* n (length melted)))
           (which (make-vector total nil))
           (data (make-vector total nil))
           (from (make-vector total nil))
           (take (make-vector total 0))
           (at 0))
      (dolist (column melted)
        (let ((col (nl-dataframe--col frame column fn))
              (type (nl-dataframe--type-of frame column fn)))
          (dotimes (r n)
            (aset which at column)
            (aset data at (aref col r))
            (aset from at type)
            (aset take at r)
            (setq at (1+ at)))))
      (let ((done (nl-dataframe-reshape--merge data from))
            (names nil)
            (types nil)
            (cols nil))
        (dolist (id ids)
          (push id names)
          (push (nl-dataframe--type-of frame id fn) types)
          (push (nl-dataframe--gather (nl-dataframe--col frame id fn) take) cols))
        (push name names)
        (push 'string types)
        (push which cols)
        (push value names)
        (push (car done) types)
        (push (cdr done) cols)
        (nl-dataframe--build (nl-dataframe--check-names (vconcat (nreverse names)) fn)
                             (vconcat (nreverse types))
                             (vconcat (nreverse cols))
                             total)))))

;;;; Transpose and explode

(cl-defun nl-dataframe-transpose (frame &key header (name "column"))
  "FRAME with rows and columns exchanged.
The column NAME holds the names of the columns of FRAME.  The new columns
are named by the values of the column HEADER, else by the row numbers."
  (let* ((fn 'nl-dataframe-transpose)
         (rest (if header
                   (progn (nl-dataframe--index frame header fn)
                          (cl-remove header (nl-dataframe-names frame) :test #'equal))
                 (nl-dataframe-names frame)))
         (n (nl-dataframe-row-count frame))
         (k (length rest))
         (taken (make-hash-table :test 'equal))
         (names (list name))
         (types (list 'string))
         (cols (list (vconcat rest))))
    (puthash name t taken)
    (dotimes (r n)
      (let ((data (make-vector k nil))
            (from (make-vector k nil))
            (i 0))
        (dolist (column rest)
          (aset data i (aref (nl-dataframe--col frame column fn) r))
          (aset from i (nl-dataframe--type-of frame column fn))
          (setq i (1+ i)))
        (let ((done (nl-dataframe-reshape--merge data from)))
          (push (nl-dataframe-reshape--free-name
                 (if header
                     (nl-dataframe-reshape--label
                      (aref (nl-dataframe--col frame header fn) r)
                      (nl-dataframe--type-of frame header fn))
                   (number-to-string r))
                 taken)
                names)
          (push (car done) types)
          (push (cdr done) cols))))
    (nl-dataframe--build (vconcat (nreverse names)) (vconcat (nreverse types))
                         (vconcat (nreverse cols)) k)))

(defun nl-dataframe-explode (frame column)
  "FRAME with one row per element of the lists or vectors in COLUMN.
An empty one and a missing value give one row with a missing value; other
values stay.  The other columns repeat."
  (let* ((fn 'nl-dataframe-explode)
         (at (nl-dataframe--index frame column fn))
         (col (nl-dataframe--col frame column fn))
         (values nil)
         (take nil))
    (dotimes (r (nl-dataframe-row-count frame))
      (let ((x (aref col r)))
        (cond ((and (or (consp x) (vectorp x)) (> (length x) 0))
               (mapc (lambda (item)
                       (push item values)
                       (push r take))
                     x))
              (t (push (if (or (vectorp x) (consp x)) nil x) values)
                 (push r take)))))
    (let* ((out (nl-dataframe--take-rows frame (vconcat (nreverse take))))
           (typed (nl-dataframe--typed (vconcat (nreverse values)) nil fn column))
           (cols (copy-sequence (nl-dataframe--cols out)))
           (types (copy-sequence (nl-dataframe--types out))))
      (aset cols at (cdr typed))
      (aset types at (car typed))
      (nl-dataframe--build (nl-dataframe--names out) types cols (nl-dataframe-row-count out)))))

;;;; Bins

(defun nl-dataframe-reshape--numbers (frame column fn)
  "The vector of the numeric column COLUMN of FRAME, for FN."
  (let ((type (nl-dataframe--type-of frame column fn))
        (vec (nl-dataframe--col frame column fn)))
    (unless (or (memq type '(int float date datetime))
                (cl-every (lambda (x) (or (null x) (numberp x))) vec))
      (nl-dataframe--fail fn "column " (nl-dataframe--quote column) " of type "
                          (symbol-name type) " has no bins"))
    vec))

(defun nl-dataframe-reshape--number-text (x type)
  "The text of the bin edge X of a column of TYPE."
  (cond ((eq type 'date) (nl-dataframe-date-string (floor x)))
        ((eq type 'datetime) (nl-dataframe-datetime-string (floor x)))
        ((integerp x) (number-to-string x))
        ((and (= x (floor x)) (< (abs x) 1e15)) (number-to-string (truncate x)))
        (t (format "%.6g" x))))

(defun nl-dataframe-reshape--bins (frame new vec edges type labels right include-lowest fn)
  "FRAME with column NEW telling the bin of each value of VEC between EDGES."
  (let* ((count (1- (length edges)))
         (n (length vec))
         (out (make-vector n nil))
         (codes (eq labels 'codes))
         (names (cond
                 (codes nil)
                 (labels
                  (let ((v (vconcat labels)))
                    (unless (= (length v) count)
                      (nl-dataframe--fail fn (length v) " labels for " count " bins"))
                    v))
                 (t (let ((v (make-vector count nil)))
                      (dotimes (i count)
                        (aset v i (concat
                                   (if (if right (and include-lowest (= i 0)) t) "[" "(")
                                   (nl-dataframe-reshape--number-text (aref edges i) type)
                                   ", "
                                   (nl-dataframe-reshape--number-text (aref edges (1+ i)) type)
                                   (if (if right t (and include-lowest (= i (1- count)))) "]" ")"))))
                      v)))))
    (dotimes (r n)
      (let ((x (aref vec r)))
        (when (and x (not (nl-dataframe--nan-p x)) (> count 0))
          ;; The first edge above X (RIGHT: not below X), by halving.
          (let ((lo 0)
                (hi (1+ count)))
            (while (< lo hi)
              (let ((mid (/ (+ lo hi) 2)))
                (if (if right (< (aref edges mid) x) (<= (aref edges mid) x))
                    (setq lo (1+ mid))
                  (setq hi mid))))
            (let ((bin (1- lo)))
              (when (and include-lowest
                         (if right
                             (and (= bin -1) (= x (aref edges 0)))
                           (and (= bin count) (= x (aref edges count)))))
                (setq bin (if right 0 (1- count))))
              (when (and (>= bin 0) (< bin count))
                (aset out r (if codes bin (aref names bin)))))))))
    (if codes
        (nl-dataframe--set-column frame new 'int out)
      (let ((typed (nl-dataframe--typed out nil fn new)))
        (nl-dataframe--set-column
         frame new (if (cl-every #'stringp names) 'string (car typed)) (cdr typed))))))

(cl-defun nl-dataframe-cut (frame new column bins &key labels (right t) include-lowest)
  "FRAME with column NEW naming the bin of each value of COLUMN.
BINS is a number of bins of equal width over the values, or a list of
edges in increasing order.  A bin holds its upper edge, or its lower one
without RIGHT; INCLUDE-LOWEST puts the first edge into the first bin of
bins closed at the top.  A number of bins holds all values.  LABELS names the bins; `codes' gives their
numbers from 0.  A value outside is missing."
  (let* ((fn 'nl-dataframe-cut)
         (vec (nl-dataframe-reshape--numbers frame column fn))
         (type (nl-dataframe--type-of frame column fn))
         (edges nil))
    (if (integerp bins)
        (let ((low nil)
              (high nil))
          (unless (> bins 0)
            (nl-dataframe--fail fn "the number of bins is not positive: " bins))
          (dotimes (i (length vec))
            (let ((x (aref vec i)))
              (when (and x (not (nl-dataframe--nan-p x)))
                (when (or (not low) (< x low)) (setq low x))
                (when (or (not high) (> x high)) (setq high x)))))
          (when (and low (or (= low 1.0e+INF) (= low -1.0e+INF)
                             (= high 1.0e+INF) (= high -1.0e+INF)))
            (nl-dataframe--fail fn "equal bins need finite values"))
          (cond
           ((not low) (setq edges (vector)))
           (t
            (when (= low high)
              (let ((d (if (= low 0) 0.001 (* 0.001 (abs low)))))
                (setq low (- low d) high (+ high d))))
            (setq edges (make-vector (1+ bins) high))
            (let ((width (/ (- high low) (float bins))))
              (dotimes (i bins)
                (aset edges i (if (= i 0) low (+ low (* i width))))))))
          (setq include-lowest t))
      (setq edges (vconcat (mapcar (lambda (x)
                                     (cond ((and (stringp x) (eq type 'date))
                                            (nl-dataframe-date x))
                                           ((and (stringp x) (eq type 'datetime))
                                            (nl-dataframe-datetime x))
                                           ((numberp x) x)
                                           (t (nl-dataframe--fail fn "not a number: " x))))
                                   bins)))
      ;; Bins open at the top have no lowest edge to add.
      (unless right (setq include-lowest nil))
      (when (< (length edges) 2)
        (nl-dataframe--fail fn "at least two edges are needed"))
      (dotimes (i (1- (length edges)))
        (unless (< (aref edges i) (aref edges (1+ i)))
          (nl-dataframe--fail fn "the edges do not increase"))))
    (nl-dataframe-reshape--bins frame new vec edges type labels right include-lowest fn)))

(cl-defun nl-dataframe-qcut (frame new column quantiles &key labels duplicates)
  "FRAME with column NEW naming the quantile bin of each value of COLUMN.
QUANTILES is a number of bins with equally many values, or a list of
quantiles from 0 to 1.  Quantiles are linear between values.  Equal edges
are an error, or one edge with DUPLICATES `drop'.  LABELS as in
`nl-dataframe-cut'."
  (let* ((fn 'nl-dataframe-qcut)
         (vec (nl-dataframe-reshape--numbers frame column fn))
         (type (nl-dataframe--type-of frame column fn))
         (qs (if (integerp quantiles)
                 (let ((out nil))
                   (unless (> quantiles 0)
                     (nl-dataframe--fail fn "the number of bins is not positive: " quantiles))
                   ;; Steps of 1/N, as NumPy's linspace makes them: an edge
                   ;; that equals a value must be the same float.
                   (dotimes (i quantiles)
                     (push (* i (/ 1.0 quantiles)) out))
                   (nreverse (cons 1.0 out)))
               quantiles))
         (present (vconcat (cl-remove-if (lambda (x) (or (null x) (nl-dataframe--nan-p x)))
                                         (append vec nil))))
         (edges nil))
    (dolist (q qs)
      (unless (and (numberp q) (<= 0 q) (<= q 1))
        (nl-dataframe--fail fn "not a quantile: " q)))
    (when (> (length present) 0)
      (dolist (q qs)
        (let ((edge (nl-dataframe--quantile-range present 0 (length present) q)))
          (cond ((and edges (< edge (car edges)))
                 (nl-dataframe--fail fn "the quantiles do not increase"))
                ((and edges (= edge (car edges)))
                 (unless (eq duplicates 'drop)
                   (nl-dataframe--fail fn "equal quantile edges (:duplicates 'drop merges them)")))
                (t (push edge edges))))))
    (nl-dataframe-reshape--bins frame new vec (vconcat (nreverse edges)) type labels t t fn)))

;;;; Dummies

(cl-defun nl-dataframe-dummies (frame column &key prefix (separator "_") drop-first dummy-missing)
  "FRAME with COLUMN replaced by one bool column per value of it.
The names are PREFIX (default COLUMN), SEPARATOR and the value, in the
order of the values.  A missing value is false in all of them, or has a
column of its own with DUMMY-MISSING.  DROP-FIRST leaves out the first."
  (let* ((fn 'nl-dataframe-dummies)
         (col (nl-dataframe--col frame column fn))
         (type (nl-dataframe--type-of frame column fn))
         (n (length col))
         (found (nl-dataframe--ids col type))
         (ids (car found))
         (values (vconcat (cddr found)))
         (ranks (car (nl-dataframe--ranks values type)))
         (order nil)
         (taken (make-hash-table :test 'equal))
         (names nil)
         (types nil)
         (cols nil))
    (dotimes (i (length values))
      (cond ((null (aref values i)))
            (t (push i order))))
    (setq order (sort (nreverse order)
                      (lambda (a b) (< (aref ranks a) (aref ranks b)))))
    (when dummy-missing
      (dotimes (i (length values))
        (unless (aref values i)
          (setq order (append order (list i))))))
    (when drop-first (setq order (cdr order)))
    (dolist (name (nl-dataframe-names frame))
      (unless (equal name column) (puthash name t taken)))
    (dolist (name (nl-dataframe-names frame))
      (if (equal name column)
          (dolist (id order)
            (let ((out (make-vector n :false)))
              (dotimes (r n)
                (when (= (aref ids r) id) (aset out r t)))
              (push (nl-dataframe-reshape--free-name
                     (concat (or prefix column) separator
                             (nl-dataframe-reshape--label (aref values id) type))
                     taken)
                    names)
              (push 'bool types)
              (push out cols)))
        (push name names)
        (push (nl-dataframe--type-of frame name fn) types)
        (push (nl-dataframe--col frame name fn) cols)))
    (nl-dataframe--build (vconcat (nreverse names)) (vconcat (nreverse types))
                         (vconcat (nreverse cols)) n)))

(provide 'nl-dataframe-reshape)

;;; nl-dataframe-reshape.el ends here
