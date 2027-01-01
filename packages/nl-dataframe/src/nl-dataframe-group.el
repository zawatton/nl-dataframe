;;; nl-dataframe-group.el --- groups and joins of frames  -*- lexical-binding: t; -*-

;;; Commentary:

;; Groups come in the order of first appearance of their key, joins in
;; the order of the left rows and then of the right ones.

;;; Code:

(require 'nl-dataframe)

;;;; Numbers of a range of a vector

(defun nl-dataframe--sum-range (v from to)
  "Compensated float sum (Neumaier) of V from FROM below TO."
  (let ((sum 0.0)
        (c 0.0)
        (i from))
    (while (< i to)
      (let* ((x (float (aref v i)))
             (s (+ sum x)))
        (setq c (+ c (if (>= (abs sum) (abs x))
                         (+ (- sum s) x)
                       (+ (- x s) sum)))
              sum s
              i (1+ i))))
    ;; The compensation is not a number once the sum is infinite.
    (if (= c c) (+ sum c) sum)))

(defun nl-dataframe--int-sum-range (v from to)
  "Exact sum of the integers of V from FROM below TO; t counts 1."
  (let ((sum 0)
        (i from))
    (while (< i to)
      (let ((x (aref v i)))
        (cond ((integerp x) (setq sum (+ sum x)))
              ((eq x t) (setq sum (1+ sum)))))
      (setq i (1+ i)))
    sum))

(defun nl-dataframe--mean-range (v from to)
  "Mean of the numbers of V from FROM below TO; there is at least one."
  (let ((i from)
        (ints t))
    (while (and ints (< i to))
      (setq ints (integerp (aref v i))
            i (1+ i)))
    (/ (if ints
           (float (nl-dataframe--int-sum-range v from to))
         (nl-dataframe--sum-range v from to))
       (- to from))))

(defun nl-dataframe--var-range (v from to)
  "Sample variance of the numbers of V from FROM below TO, or nil."
  (let ((n (- to from)))
    (when (> n 1)
      (let ((mean (nl-dataframe--mean-range v from to))
            (squares 0.0)
            (rest 0.0)
            (i from))
        (while (< i to)
          (let ((d (- (aref v i) mean)))
            (setq squares (+ squares (* d d))
                  rest (+ rest d)
                  i (1+ i))))
        (/ (- squares (/ (* rest rest) n)) (1- n))))))

(defun nl-dataframe--quantile-range (v from to q)
  "The quantile Q of the numbers of V from FROM below TO, linear."
  (let ((n (- to from)))
    (when (> n 0)
      (let ((s (make-vector n 0.0))
            (i 0)
            (nan nil))
        (while (< i n)
          (let ((x (float (aref v (+ from i)))))
            (when (/= x x) (setq nan t))
            (aset s i x))
          (setq i (1+ i)))
        (if nan
            0.0e+NaN
          (setq s (sort s #'<))
          (let* ((h (* (1- n) (float q)))
                 (lo (floor h))
                 (a (aref s lo)))
            (if (= h lo)
                a
              (+ a (* (- h lo) (- (aref s (1+ lo)) a))))))))))

(defun nl-dataframe--extreme-range (v from to type maximum)
  "Smallest value of V from FROM below TO of TYPE; largest if MAXIMUM."
  (when (< from to)
    (let ((best (aref v from))
          (i (1+ from))
          (less (pcase type
                  ('string #'string<)
                  ('bool (lambda (a b) (and (eq a :false) (eq b t))))
                  ('any #'nl-dataframe--any-less)
                  (_ #'<))))
      (while (< i to)
        (let ((x (aref v i)))
          (cond ((nl-dataframe--nan-p best))
                ((nl-dataframe--nan-p x) (setq best x))
                ((if maximum (funcall less best x) (funcall less x best))
                 (setq best x))))
        (setq i (1+ i)))
      best)))

(defun nl-dataframe--truth (x)
  "Non-nil when the present value X counts as true."
  (not (or (eq x :false) (equal x "") (and (numberp x) (= x 0)))))

(defun nl-dataframe--subvector (v from to)
  "A new vector of V from FROM below TO."
  (let ((out (make-vector (- to from) nil))
        (i from))
    (while (< i to)
      (aset out (- i from) (aref v i))
      (setq i (1+ i)))
    out))

;;;; Aggregates

(defun nl-dataframe--layout (ids count)
  "Return (STARTS . ORDER) of the rows numbered by IDS in COUNT groups.
The rows of group G are ORDER from STARTS[G] below STARTS[G+1]."
  (let* ((n (length ids))
         (starts (make-vector (1+ count) 0))
         (order (make-vector n 0))
         (fill (make-vector count 0))
         (i 0))
    (while (< i n)
      (let ((g (1+ (aref ids i))))
        (aset starts g (1+ (aref starts g))))
      (setq i (1+ i)))
    (setq i 1)
    (while (<= i count)
      (aset starts i (+ (aref starts i) (aref starts (1- i))))
      (setq i (1+ i)))
    (setq i 0)
    (while (< i n)
      (let ((g (aref ids i)))
        (aset order (+ (aref starts g) (aref fill g)) i)
        (aset fill g (1+ (aref fill g))))
      (setq i (1+ i)))
    (cons starts order)))

(defun nl-dataframe--present (col layout count)
  "Return (VALUES . STARTS): the present values of COL group by group.
LAYOUT and COUNT describe the groups."
  (let* ((starts (car layout))
         (order (cdr layout))
         (values (make-vector (length order) nil))
         (out (make-vector (1+ count) 0))
         (g 0)
         (at 0))
    (while (< g count)
      (aset out g at)
      (let ((i (aref starts g))
            (end (aref starts (1+ g))))
        (while (< i end)
          (let ((x (aref col (aref order i))))
            (when x
              (aset values at x)
              (setq at (1+ at))))
          (setq i (1+ i))))
      (setq g (1+ g)))
    (aset out count at)
    (cons values out)))

(defconst nl-dataframe--aggregates
  '(count size sum mean median min max first last nunique std var prod any all
          quantile list))

(defun nl-dataframe--aggregate (frame spec layout count skip fn)
  "Return (NAME TYPE . VECTOR) for the aggregate SPEC over COUNT groups.
SPEC is (NAME FUNCTION COLUMN ARG) on FRAME; LAYOUT gives the rows of
the groups.  Without SKIP a group with a missing value gives nil.  FN
is named in errors."
  (let* ((name (car spec))
         (func (cadr spec))
         (column (nth 2 spec))
         (arg (nth 3 spec))
         (col (and column (nl-dataframe--col frame column fn)))
         (type (and column (nl-dataframe--type-of frame column fn)))
         (starts (car layout))
         (out (make-vector count nil))
         (packed nil)
         (values nil)
         (out-type nil)
         (g 0))
    (unless (or (nl-dataframe--function-p func) (memq func nl-dataframe--aggregates))
      (nl-dataframe--fail fn "unknown aggregate " func))
    (unless (or col (eq func 'size))
      (nl-dataframe--fail fn "column " (nl-dataframe--quote name) ": " func " needs a column"))
    (when (and (memq func '(sum mean median std var prod quantile))
               (not (memq type '(int float bool any))))
      (nl-dataframe--fail fn "column " (nl-dataframe--quote column) " of type " (symbol-name type)
                      " has no " (symbol-name func)))
    (when (and (eq func 'quantile) (not (and (numberp arg) (<= 0 arg) (<= arg 1))))
      (nl-dataframe--fail fn "quantile needs a number from 0 to 1, not " arg))
    (when (and col (not (memq func '(size list))))
      (setq packed (nl-dataframe--present col layout count)
            values (car packed)))
    ;; Booleans count 1 and 0 in calculations.
    (when (and (eq type 'bool) (memq func '(mean median std var quantile prod)))
      (dotimes (i (aref (cdr packed) count))
        (aset values i (if (eq (aref values i) t) 1 0))))
    (setq out-type
          (cond ((memq func '(count size nunique)) 'int)
                ((memq func '(mean median std var quantile)) 'float)
                ((memq func '(sum prod)) (cond ((memq type '(int bool)) 'int)
                                               ((eq type 'float) 'float)))
                ((memq func '(min max first last)) type)
                ((memq func '(any all)) 'bool)
                ((eq func 'list) 'any)))
    (while (< g count)
      (let* ((from (if packed (aref (cdr packed) g) 0))
             (to (if packed (aref (cdr packed) (1+ g)) 0))
             (size (- (aref starts (1+ g)) (aref starts g)))
             (present (- to from)))
        (unless (and (not skip) packed (< present size) (not (eq func 'count)))
          (aset out g
                (pcase func
                  ('size size)
                  ('count present)
                  ('list (let ((list (make-vector size nil))
                               (order (cdr layout)))
                           (dotimes (i size)
                             (aset list i (aref col (aref order (+ (aref starts g) i)))))
                           list))
                  ('sum (pcase type
                          ((or 'int 'bool) (nl-dataframe--int-sum-range values from to))
                          ('float (nl-dataframe--sum-range values from to))
                          (_ (let ((s 0))
                               (dotimes (i present)
                                 (let ((x (aref values (+ from i))))
                                   (unless (numberp x)
                                     (nl-dataframe--fail fn "column " (nl-dataframe--quote column)
                                                     ": not a number: " x))
                                   (setq s (+ s x))))
                               s))))
                  ('mean (and (> present 0) (nl-dataframe--mean-range values from to)))
                  ('median (nl-dataframe--quantile-range values from to 0.5))
                  ('quantile (nl-dataframe--quantile-range values from to arg))
                  ('var (nl-dataframe--var-range values from to))
                  ('std (let ((var (nl-dataframe--var-range values from to)))
                          (and var (if (fboundp (quote sqrt)) (sqrt var) (expt var 0.5)))))
                  ('min (nl-dataframe--extreme-range values from to type nil))
                  ('max (nl-dataframe--extreme-range values from to type t))
                  ('first (and (> present 0) (aref values from)))
                  ('last (and (> present 0) (aref values (1- to))))
                  ('nunique (let ((seen (make-hash-table :test 'equal)))
                              (dotimes (i present)
                                (puthash (nl-dataframe--key (aref values (+ from i))) t seen))
                              (hash-table-count seen)))
                  ('prod (let ((p (if (eq type 'float) 1.0 1)))
                           (dotimes (i present)
                             (setq p (* p (aref values (+ from i)))))
                           p))
                  ('any (let ((found :false))
                          (dotimes (i present)
                            (when (nl-dataframe--truth (aref values (+ from i))) (setq found t)))
                          found))
                  ('all (let ((found t))
                          (dotimes (i present)
                            (unless (nl-dataframe--truth (aref values (+ from i)))
                              (setq found :false)))
                          found))
                  (_ (funcall func (nl-dataframe--subvector values from to)))))))
      (setq g (1+ g)))
    (unless out-type
      (setq out-type (or (nl-dataframe--infer out) 'any))
      (when (eq out-type 'float) (nl-dataframe--floatify out)))
    (cons name (cons out-type out))))

(cl-defun nl-dataframe-group-by (frame keys aggs &key sort (skip-missing t))
  "One row per group of the rows of FRAME with equal values of KEYS.
AGGS is a list of (NEW-NAME FUNCTION COLUMN): count size sum mean
median min max first last nunique std var prod any all list, quantile
with a fourth element from 0 to 1, or a function of a vector of the
present values.  `size' needs no column.  Groups come in the order of
first appearance, with SORT in the order of their keys.  Without
SKIP-MISSING a group with a missing value gives nil.  With no KEYS the
result is one row for the whole frame."
  (let* ((fn 'nl-dataframe-group-by)
         (keys (nl-dataframe--name-list keys))
         (found (nl-dataframe--group-ids frame keys fn))
         (ids (car found))
         (count (if (and keys (= (nl-dataframe-row-count frame) 0)) 0 (cdr found)))
         (layout (nl-dataframe--layout ids count))
         (first (if keys (nl-dataframe--first-rows ids count) (vector)))
         (names nil)
         (types nil)
         (cols nil))
    (dolist (key keys)
      (push key names)
      (push (nl-dataframe--type-of frame key fn) types)
      (push (nl-dataframe--gather (nl-dataframe--col frame key fn) first) cols))
    (dolist (spec aggs)
      (let ((done (nl-dataframe--aggregate frame spec layout count skip-missing fn)))
        (push (car done) names)
        (push (cadr done) types)
        (push (cddr done) cols)))
    (let ((out (nl-dataframe--build
                (nl-dataframe--check-names (vconcat (nreverse names)) fn)
                (vconcat (nreverse types))
                (vconcat (nreverse cols))
                count)))
      (if (and sort keys)
          (apply #'nl-dataframe-sort out keys)
        out))))

(defun nl-dataframe-group-map (frame keys &optional function)
  "List of FUNCTION applied to the frame of each group of KEYS in FRAME.
Without FUNCTION the frames themselves."
  (let* ((fn 'nl-dataframe-group-map)
         (found (nl-dataframe--group-ids frame (nl-dataframe--name-list keys) fn))
         (count (if (= (nl-dataframe-row-count frame) 0) 0 (cdr found)))
         (layout (nl-dataframe--layout (car found) count))
         (starts (car layout))
         (out nil))
    (dotimes (g count)
      (let ((part (nl-dataframe--take-rows
                   frame (nl-dataframe--subvector (cdr layout) (aref starts g)
                                              (aref starts (1+ g))))))
        (push (if function (funcall function part) part) out)))
    (nreverse out)))

(defun nl-dataframe--rank (values method desc)
  "Ranks from 1 of the VALUES vector with METHOD, largest first if DESC.
Missing values have no rank."
  (let* ((n (length values))
         (type (or (nl-dataframe--infer values) 'any))
         (order (nl-dataframe--sort-positions (list (list values type desc)) n))
         (ranks (car (nl-dataframe--ranks values type)))
         (out (make-vector n nil))
         (i 0)
         (dense 0))
    (while (< i n)
      (let* ((r (aref ranks (aref order i)))
             (j (1+ i)))
        (while (and (< j n) (= (aref ranks (aref order j)) r))
          (setq j (1+ j)))
        (setq dense (1+ dense))
        (let ((k i))
          (while (< k j)
            (when (>= r 0)
              (aset out (aref order k)
                    (pcase method
                      ('average (/ (+ i 1 j) 2.0))
                      ('min (1+ i))
                      ('max j)
                      ('first (1+ k))
                      ('dense dense)
                      (_ (nl-dataframe--fail 'nl-dataframe-group-with "unknown rank method " method)))))
            (setq k (1+ k))))
        (setq i j)))
    out))

(cl-defun nl-dataframe-group-with (frame keys specs &key (skip-missing t))
  "FRAME with a new column per spec, computed within the groups of KEYS.
SPECS is a list of (NEW-NAME FUNCTION COLUMN ...).  The aggregates of
`nl-dataframe-group-by' give every row of a group the same value.  `share'
is the value divided by the sum of the group, `cumsum' the running sum,
`cumcount' the position in the group, `rank' the rank, with optionally
a method (average min max first dense) and `desc'.  A Lisp function
gets the vector of all values of the group and returns one value or a
vector with one per row."
  (let* ((fn 'nl-dataframe-group-with)
         (found (nl-dataframe--group-ids frame (nl-dataframe--name-list keys) fn))
         (n (nl-dataframe-row-count frame))
         (count (if (= n 0) 0 (cdr found)))
         (layout (nl-dataframe--layout (car found) count))
         (starts (car layout))
         (order (cdr layout))
         (out frame))
    (dolist (spec specs)
      (let* ((name (car spec))
             (func (cadr spec))
             (column (nth 2 spec))
             (col (and column (nl-dataframe--col frame column fn)))
             (type (and column (nl-dataframe--type-of frame column fn)))
             (result (make-vector n nil))
             (result-type nil))
        (unless (or col (memq func '(size cumcount)))
          (nl-dataframe--fail fn "column " (nl-dataframe--quote name) ": " func " needs a column"))
        (when (and (memq func '(share cumsum)) (not (memq type '(int float bool))))
          (nl-dataframe--fail fn "column " (nl-dataframe--quote column) " of type "
                          (symbol-name type) " has no " (symbol-name func)))
        (cond
         ((and (memq func nl-dataframe--aggregates) (not (nl-dataframe--function-p func)))
          (let* ((done (nl-dataframe--aggregate frame spec layout count skip-missing fn))
                 (values (cddr done)))
            (setq result-type (cadr done))
            (dotimes (i n)
              (aset result i (aref values (aref (car found) i))))))
         (t
          (setq result-type (pcase func
                              ('share 'float)
                              ('cumsum (if (eq type 'float) 'float 'int))
                              ('cumcount 'int)
                              ('rank (if (memq (nth 3 spec) '(nil average)) 'float 'int))))
          (dotimes (g count)
            (let* ((from (aref starts g))
                   (size (- (aref starts (1+ g)) from))
                   (values (and col (make-vector size nil)))
                   (part nil))
              (when col
                (dotimes (i size)
                  (aset values i (aref col (aref order (+ from i))))))
              (pcase func
                ('cumcount
                 (setq part (nl-dataframe--range 0 size)))
                ('cumsum
                 (let ((sum (if (eq type 'float) 0.0 0))
                       (c 0.0))
                   (setq part (make-vector size nil))
                   (dotimes (i size)
                     (let ((x (aref values i)))
                       (when x
                         (if (eq type 'float)
                             (let ((s (+ sum x)))
                               (setq c (+ c (if (>= (abs sum) (abs x))
                                                (+ (- sum s) x)
                                              (+ (- x s) sum)))
                                     sum s)
                               (aset part i (if (= c c) (+ sum c) sum)))
                           (setq sum (+ sum (cond ((eq x t) 1) ((eq x :false) 0) (t x))))
                           (aset part i sum)))))))
                ('share
                 (let ((total 0.0))
                   (setq part (make-vector size nil))
                   (let ((present (make-vector size 0))
                         (m 0))
                     (dotimes (i size)
                       (let ((x (aref values i)))
                         (when x
                           (aset present m (cond ((eq x t) 1) ((eq x :false) 0) (t x)))
                           (setq m (1+ m)))))
                     (setq total (nl-dataframe--sum-range present 0 m)))
                   (dotimes (i size)
                     (let ((x (aref values i)))
                       (when (and x (/= total 0.0))
                         (aset part i (/ (float (cond ((eq x t) 1) ((eq x :false) 0) (t x)))
                                         total)))))))
                ('rank
                 (setq part (nl-dataframe--rank values (or (nth 3 spec) 'average)
                                            (eq (nth 4 spec) 'desc))))
                (_
                 (unless (nl-dataframe--function-p func)
                   (nl-dataframe--fail fn "unknown function " func))
                 (setq part (funcall func values))
                 (cond ((consp part) (setq part (vconcat part)))
                       ((not (vectorp part)) (setq part (make-vector size part))))
                 (unless (= (length part) size)
                   (nl-dataframe--fail fn "column " (nl-dataframe--quote name) ": " (length part)
                                   " values for a group of " size " rows"))))
              (dotimes (i size)
                (aset result (aref order (+ from i)) (aref part i)))))))
        (unless result-type
          (setq result-type (or (nl-dataframe--infer result) 'any))
          (when (eq result-type 'float) (nl-dataframe--floatify result)))
        (setq out (nl-dataframe--set-column out name result-type result))))
    out))

(defun nl-dataframe-value-counts (frame keys)
  "The different values of KEYS in FRAME and the rows of each, \"count\".
The most frequent come first, equal counts in order of first
appearance.  Missing is counted as a value."
  (nl-dataframe-sort (nl-dataframe-group-by frame keys '(("count" size)))
                 '("count" . desc)))

;;;; Joins

(defun nl-dataframe--join-types (ltype lcol rtype rcol lname rname)
  "Common type of the key columns LCOL and RCOL of types LTYPE and RTYPE.
LNAME and RNAME are for the error."
  (cond ((eq ltype rtype) ltype)
        ((and (eq ltype 'any) (null (nl-dataframe--infer lcol))) rtype)
        ((and (eq rtype 'any) (null (nl-dataframe--infer rcol))) ltype)
        ((or (eq ltype 'any) (eq rtype 'any)) 'any)
        ((and (memq ltype '(int float)) (memq rtype '(int float))) 'float)
        ((and (memq ltype '(date datetime)) (memq rtype '(date datetime))) 'datetime)
        (t (nl-dataframe--fail 'nl-dataframe-join "key " (nl-dataframe--quote lname) " is "
                           (symbol-name ltype) " but " (nl-dataframe--quote rname) " is "
                           (symbol-name rtype)))))

(defun nl-dataframe--join-ids (left right lkeys rkeys match-missing)
  "Return (LIDS RIDS . COUNT) numbering the keys of both frames alike.
LKEYS and RKEYS name the key columns of LEFT and RIGHT.  A row with a
missing key has number -1 unless MATCH-MISSING."
  (let* ((n (nl-dataframe-row-count left))
         (m (nl-dataframe-row-count right))
         (ids nil)
         (count 1)
         (missing (make-vector (+ n m) nil)))
    (cl-mapc
     (lambda (lname rname)
       (let* ((fn 'nl-dataframe-join)
              (lcol (nl-dataframe--col left lname fn))
              (rcol (nl-dataframe--col right rname fn))
              (ltype (nl-dataframe--type-of left lname fn))
              (rtype (nl-dataframe--type-of right rname fn))
              (type (nl-dataframe--join-types ltype lcol rtype rcol lname rname))
              (both (make-vector (+ n m) nil)))
         (setq lcol (nl-dataframe--recast lcol ltype type)
               rcol (nl-dataframe--recast rcol rtype type))
         (dotimes (i n) (aset both i (aref lcol i)))
         (dotimes (j m) (aset both (+ n j) (aref rcol j)))
         (unless match-missing
           (dotimes (i (+ n m))
             (unless (aref both i) (aset missing i t))))
         (let* ((found (nl-dataframe--ids both type))
                (next (car found))
                (width (cadr found)))
           (if (null ids)
               (setq ids next
                     count width)
             (dotimes (i (+ n m))
               (aset next i (+ (* (aref ids i) width) (aref next i))))
             (let ((dense (nl-dataframe--ids next 'int)))
               (setq ids (car dense)
                     count (cadr dense)))))))
     lkeys rkeys)
    (let ((lids (make-vector n 0))
          (rids (make-vector m 0)))
      (dotimes (i n) (aset lids i (if (aref missing i) -1 (aref ids i))))
      (dotimes (j m) (aset rids j (if (aref missing (+ n j)) -1 (aref ids (+ n j)))))
      (cons lids (cons rids count)))))

(defun nl-dataframe--check-unique (ids count side)
  "Signal when a number occurs twice in IDS of COUNT; SIDE names the frame."
  (let ((seen (make-vector (1+ count) nil)))
    (dotimes (i (length ids))
      (let ((g (1+ (aref ids i))))
        (when (aref seen g)
          (nl-dataframe--fail 'nl-dataframe-join "the " side " keys are not unique: row " i))
        (aset seen g t)))))

(defun nl-dataframe--join-pairs (lids rids count how)
  "Return (LROWS . RROWS), the rows paired by a join HOW; -1 is no row."
  (let* ((n (length lids))
         (m (length rids))
         (head (make-vector count -1))
         (next (make-vector m -1))
         (matches (make-vector count 0))
         (used (make-vector m nil))
         (total 0)
         (keep-left (memq how '(left outer)))
         (keep-right (memq how '(right outer))))
    (let ((j m))
      (while (> j 0)
        (setq j (1- j))
        (let ((g (aref rids j)))
          (when (>= g 0)
            (aset next j (aref head g))
            (aset head g j)
            (aset matches g (1+ (aref matches g)))))))
    (let ((i 0))
      (while (< i n)
        (let* ((g (aref lids i))
               (c (if (< g 0) 0 (aref matches g))))
          (setq total (+ total (if (= c 0) (if keep-left 1 0) c)))
          (when (and keep-right (> c 0))
            (let ((j (aref head g)))
              (while (>= j 0)
                (aset used j t)
                (setq j (aref next j))))))
        (setq i (1+ i))))
    (when keep-right
      (dotimes (j m)
        (unless (aref used j) (setq total (1+ total)))))
    (let ((lrows (make-vector total -1))
          (rrows (make-vector total -1))
          (k 0)
          (i 0))
      (while (< i n)
        (let* ((g (aref lids i))
               (j (if (< g 0) -1 (aref head g))))
          (when (and (< j 0) keep-left)
            (aset lrows k i)
            (setq k (1+ k)))
          (while (>= j 0)
            (aset lrows k i)
            (aset rrows k j)
            (setq k (1+ k)
                  j (aref next j))))
        (setq i (1+ i)))
      (when keep-right
        (dotimes (j m)
          (unless (aref used j)
            (aset rrows k j)
            (setq k (1+ k)))))
      (cons lrows rrows))))

(defun nl-dataframe--join-columns (left right lrows rrows shared suffixes fn)
  "The frame of the rows LROWS of LEFT beside the rows RROWS of RIGHT.
SHARED lists the names of the key columns both frames have under one
name; they appear once.  Other equal names get SUFFIXES.  FN is named
in errors."
  (let ((names nil)
        (types nil)
        (cols nil)
        (n (length lrows))
        (lnames (nl-dataframe-names left))
        (rnames (nl-dataframe-names right)))
    (dolist (name lnames)
      (let ((type (nl-dataframe--type-of left name fn))
            (col (nl-dataframe--col left name fn)))
        (if (member name shared)
            (let* ((rcol (nl-dataframe--col right name fn))
                   (rtype (nl-dataframe--type-of right name fn))
                   (common (nl-dataframe--join-types type col rtype rcol name name))
                   (l (nl-dataframe--recast col type common))
                   (r (nl-dataframe--recast rcol rtype common))
                   (out (make-vector n nil)))
              (dotimes (k n)
                (let ((i (aref lrows k)))
                  (aset out k (if (>= i 0) (aref l i) (aref r (aref rrows k))))))
              (push name names)
              (push common types)
              (push out cols))
          (push (if (member name rnames) (concat name (car suffixes)) name) names)
          (push type types)
          (push (nl-dataframe--gather col lrows) cols))))
    (dolist (name rnames)
      (unless (member name shared)
        (push (if (member name lnames) (concat name (cadr suffixes)) name) names)
        (push (nl-dataframe--type-of right name fn) types)
        (push (nl-dataframe--gather (nl-dataframe--col right name fn) rrows) cols)))
    (nl-dataframe--build (nl-dataframe--check-names (vconcat (nreverse names)) fn)
                     (vconcat (nreverse types))
                     (vconcat (nreverse cols))
                     n)))

(cl-defun nl-dataframe-join (left right on &key (how 'inner) left-on right-on
                              (suffixes '("_x" "_y")) validate indicator match-missing)
  "Join the frames LEFT and RIGHT on equal values of the columns ON.
ON is a name or a list of names; instead of it, LEFT-ON and RIGHT-ON
name the columns of each side.  HOW is inner, left, right, outer, semi,
anti or cross.  Columns of one name that are not keys get SUFFIXES.
VALIDATE is one-to-one, one-to-many, many-to-one or many-to-many.
INDICATOR t or a name adds a column that says both, left_only or
right_only.  A missing key matches nothing unless MATCH-MISSING.  Rows
come in the order of the left rows, then of the right ones."
  (let ((fn 'nl-dataframe-join)
        (lkeys (nl-dataframe--name-list (or left-on on)))
        (rkeys (nl-dataframe--name-list (or right-on on))))
    (unless (memq how '(inner left right outer semi anti cross))
      (nl-dataframe--fail fn "unknown :how " how))
    (unless (memq validate '(nil one-to-one one-to-many many-to-one many-to-many))
      (nl-dataframe--fail fn "unknown :validate " validate))
    (if (eq how 'cross)
        (when (or lkeys rkeys)
          (nl-dataframe--fail fn "a cross join takes no keys"))
      (unless (and lkeys (= (length lkeys) (length rkeys)))
        (nl-dataframe--fail fn "give ON, or LEFT-ON and RIGHT-ON of the same length")))
    (let* ((n (nl-dataframe-row-count left))
           (m (nl-dataframe-row-count right))
           (shared nil)
           (pairs
            (if (eq how 'cross)
                (let ((lrows (make-vector (* n m) 0))
                      (rrows (make-vector (* n m) 0)))
                  (dotimes (k (* n m))
                    (aset lrows k (/ k m))
                    (aset rrows k (% k m)))
                  (cons lrows rrows))
              (let* ((found (nl-dataframe--join-ids left right lkeys rkeys match-missing))
                     (lids (car found))
                     (rids (cadr found))
                     (count (cddr found)))
                (when (memq validate '(one-to-one one-to-many))
                  (nl-dataframe--check-unique lids count "left"))
                (when (memq validate '(one-to-one many-to-one))
                  (nl-dataframe--check-unique rids count "right"))
                (cl-mapc (lambda (l r) (when (equal l r) (push l shared))) lkeys rkeys)
                (nl-dataframe--join-pairs lids rids (max count 1)
                                      (if (memq how '(semi anti)) 'left how))))))
      (if (memq how '(semi anti))
          (let ((mask (make-vector n nil))
                (want (eq how 'semi)))
            (dotimes (k (length (car pairs)))
              (when (eq (>= (aref (cdr pairs) k) 0) want)
                (aset mask (aref (car pairs) k) t)))
            (nl-dataframe--mask-rows left mask))
        (let ((out (nl-dataframe--join-columns left right (car pairs) (cdr pairs)
                                           shared suffixes fn)))
          (if (not indicator)
              out
            (let* ((k (nl-dataframe-row-count out))
                   (vec (make-vector k "both")))
              (dotimes (i k)
                (cond ((< (aref (car pairs) i) 0) (aset vec i "right_only"))
                      ((< (aref (cdr pairs) i) 0) (aset vec i "left_only"))))
              (nl-dataframe--set-column out (if (stringp indicator) indicator "_merge")
                                    'string vec))))))))

(defun nl-dataframe--search (values x strict)
  "Number of elements of the sorted VALUES below X.
Unless STRICT, those equal to X count too."
  (let ((low 0)
        (high (length values)))
    (while (< low high)
      (let* ((mid (/ (+ low high) 2))
             (v (aref values mid)))
        (if (if strict (< v x) (<= v x))
            (setq low (1+ mid))
          (setq high mid))))
    low))

(cl-defun nl-dataframe-join-nearest (left right on &key by (direction 'backward) tolerance
                                      (allow-exact t) (suffixes '("_x" "_y")))
  "Each row of LEFT with the row of RIGHT nearest in the column ON.
ON holds numbers or dates.  DIRECTION backward takes the last row at or
before, forward the first at or after, nearest the closer one.  BY names
columns that must be equal; TOLERANCE limits the difference; without
ALLOW-EXACT an equal value does not count.  All left rows stay, in
their order; neither frame needs to be sorted."
  (let* ((fn 'nl-dataframe-join-nearest)
         (by (nl-dataframe--name-list by))
         (n (nl-dataframe-row-count left))
         (m (nl-dataframe-row-count right))
         (lon (nl-dataframe--col left on fn))
         (ron (nl-dataframe--col right on fn))
         (ids (and by (nl-dataframe--join-ids left right by by nil)))
         (count (if by (max 1 (cddr ids)) 1))
         (groups (make-vector count nil))
         (order (nl-dataframe--sort-positions
                 (list (list ron (nl-dataframe--type-of right on fn) nil)) m))
         (rows (make-vector n -1)))
    (unless (memq direction '(backward forward nearest))
      (nl-dataframe--fail fn "unknown :direction " direction))
    (dolist (type (list (nl-dataframe--type-of left on fn) (nl-dataframe--type-of right on fn)))
      (unless (memq type '(int float date datetime))
        (nl-dataframe--fail fn "column " (nl-dataframe--quote on) " must hold numbers or dates")))
    (let ((k m))
      (while (> k 0)
        (setq k (1- k))
        (let* ((j (aref order k))
               (g (if by (aref (cadr ids) j) 0))
               (v (aref ron j)))
          (when (and (>= g 0) v (not (nl-dataframe--nan-p v)))
            (push j (aref groups g))))))
    ;; Each group as (VALUES . POSITIONS), both in order of the values.
    (dotimes (g count)
      (let ((js (vconcat (aref groups g))))
        (aset groups g (cons (nl-dataframe--gather ron js) js))))
    (dotimes (i n)
      (let ((x (aref lon i))
            (g (if by (aref (car ids) i) 0)))
        (when (and x (>= g 0) (not (nl-dataframe--nan-p x)))
          (let* ((values (car (aref groups g)))
                 (js (cdr (aref groups g)))
                 (size (length values))
                 (b (and (memq direction '(backward nearest))
                         (1- (nl-dataframe--search values x (not allow-exact)))))
                 (f (and (memq direction '(forward nearest))
                         (nl-dataframe--search values x allow-exact)))
                 (pick nil))
            (when (and b (< b 0)) (setq b nil))
            (when (and f (>= f size)) (setq f nil))
            (setq pick (cond ((not b) f)
                             ((not f) b)
                             ((<= (- x (aref values b)) (- (aref values f) x)) b)
                             (t f)))
            (when (and pick (or (not tolerance)
                                (<= (abs (- x (aref values pick))) tolerance)))
              (aset rows i (aref js pick)))))))
    (nl-dataframe--join-columns left right (nl-dataframe--range 0 n) rows
                            (cons on by) suffixes fn)))

(provide 'nl-dataframe-group)
;;; nl-dataframe-group.el ends here
