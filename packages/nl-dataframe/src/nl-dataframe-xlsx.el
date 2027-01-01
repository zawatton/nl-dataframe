;;; nl-dataframe-xlsx.el --- frames from and into workbooks  -*- lexical-binding: t; -*-

;;; Commentary:

;; Reads a sheet, a range or a table of an xlsx file through nl-xlsx, and
;; writes a frame into a new book or into a sheet, range or table of an
;; existing one.  Only this file needs nl-xlsx and nl-zip.
;;
;; Reading takes the stored values of formulas.  A column of date cells
;; becomes `date' or `datetime' (by the number format, also in the 1904
;; system), a time of day alone becomes the text "HH:MM:SS", an elapsed
;; time ([h]:mm) a number of milliseconds.  Text is never turned into a
;; number: full-width digits stay text.  Whatever cannot be taken as it
;; is gives a warning.

;;; Code:

(require 'cl-lib)
(require 'nl-dataframe)
(require 'nl-xlsx)
(require 'nl-xlsx-merge)
(require 'nl-xlsx-table)

;; Loaded when they are needed.
(declare-function nl-xlsx-write "nl-xlsx-write")
(declare-function nl-xlsx-add-sheet "nl-xlsx-sheets")

;;;; References

(defun nl-dataframe-xlsx--ref-position (ref)
  "The position of REF such as \"B3\" as (ROW . COL), both from 1."
  (let ((i 0)
        (n (length ref))
        (col 0)
        (row 0)
        (more t))
    (while (and more (< i n))
      (let ((c (aref ref i)))
        (cond ((and (>= c ?A) (<= c ?Z)) (setq col (+ (* col 26) (- c ?A) 1)))
              ((and (>= c ?a) (<= c ?z)) (setq col (+ (* col 26) (- c ?a) 1)))
              ((eq c ?$))
              (t (setq more nil))))
      (when more (setq i (1+ i))))
    (while (< i n)
      (let ((c (aref ref i)))
        (cond ((and (>= c ?0) (<= c ?9)) (setq row (+ (* row 10) (- c ?0))))
              ((eq c ?$))
              (t (setq row -1 i n))))
      (setq i (1+ i)))
    (and (> col 0) (> row 0) (cons row col))))

(defun nl-dataframe-xlsx--area (range fn)
  "The list (ROW1 COL1 ROW2 COL2) of RANGE; ROW2 and COL2 nil for one cell."
  (let* ((colon (and (stringp range) (string-match ":" range)))
         (from (and (stringp range)
                    (nl-dataframe-xlsx--ref-position (if colon (substring range 0 colon) range))))
         (to (and colon (nl-dataframe-xlsx--ref-position (substring range (1+ colon))))))
    (unless (and from (or (not colon) to))
      (nl-dataframe--fail fn "not a cell or range such as \"A1\" or \"A1:C9\": " range))
    (if to
        (list (min (car from) (car to)) (min (cdr from) (cdr to))
              (max (car from) (car to)) (max (cdr from) (cdr to)))
      (list (car from) (cdr from) nil nil))))

(defun nl-dataframe-xlsx--ref (row col)
  "The name of the cell at ROW and COL."
  (concat (nl-xlsx-column-name col) (number-to-string row)))

(defun nl-dataframe-xlsx--book (source fn)
  "The book of SOURCE, a file name or an open book; FN for errors."
  (cond ((stringp source)
         (unless (file-readable-p source)
           (nl-dataframe--fail fn "cannot read the file " source))
         (nl-xlsx-open source))
        (t source)))

(defun nl-dataframe-xlsx--sheet (book sheet fn)
  "The name of SHEET of BOOK: a name, a position from 0, or nil for the first."
  (let ((names (nl-xlsx-sheet-names book)))
    (cond
     ((null sheet)
      (or (cl-find-if (lambda (s) (eq (nl-xlsx-sheet-type book s) 'worksheet)) names)
          (nl-dataframe--fail fn "the book has no worksheet")))
     ((integerp sheet)
      (or (and (>= sheet 0) (nth sheet names))
          (nl-dataframe--fail fn "no sheet " sheet "; the book has " (length names))))
     ((member sheet names) sheet)
     (t (nl-dataframe--fail fn "no sheet " (nl-dataframe--quote sheet) "; the sheets are "
                            (mapconcat #'nl-dataframe--quote names ", "))))))

(defun nl-dataframe-xlsx--table (book name fn)
  "The plist of the table NAME of BOOK; FN for errors."
  (or (nl-xlsx-table book name)
      (nl-dataframe--fail fn "no table " (nl-dataframe--quote name) "; the tables are "
                          (mapconcat (lambda (tb) (nl-dataframe--quote (plist-get tb :name)))
                                     (nl-xlsx-tables book) ", "))))

;;;; Dates

(defun nl-dataframe-xlsx--serial-day (serial date1904)
  "Day number since 1970 of the whole day SERIAL."
  (cond (date1904 (- serial 24107))
        ;; The 1900 system counts a 29 February 1900 that never was.
        ((< serial 61) (- serial 25568))
        (t (- serial 25569))))

(defun nl-dataframe-xlsx--day-serial (day date1904)
  "Serial number of DAY, or nil when the book cannot hold it."
  (cond (date1904 (and (>= day -24107) (+ day 24107)))
        ((>= day -25508) (+ day 25569))
        ((>= day -25567) (+ day 25568))))

(defun nl-dataframe-xlsx--clock (ms)
  "The text of the time of day MS milliseconds after midnight."
  (concat (format "%02d:%02d:%02d" (/ ms 3600000) (% (/ ms 60000) 60) (% (/ ms 1000) 60))
          (if (= 0 (% ms 1000)) "" (format ".%03d" (% ms 1000)))))

(defun nl-dataframe-xlsx--date-value (serial date1904)
  "Return (KIND . VALUE) for the date cell value SERIAL."
  (if (and (integerp serial) (/= serial 0))
      (cons 'date (nl-dataframe-xlsx--serial-day serial date1904))
    (let* ((whole (floor serial))
           (ms (round (* (- serial whole) 86400000))))
      (when (>= ms 86400000)
        (setq whole (1+ whole) ms 0))
      (cond ((and (= whole 0) (>= serial 0)) (cons 'string (nl-dataframe-xlsx--clock ms)))
            ((= ms 0) (cons 'date (nl-dataframe-xlsx--serial-day whole date1904)))
            (t (cons 'datetime
                     (+ (* (nl-dataframe-xlsx--serial-day whole date1904) 86400000) ms)))))))

;;;; Reading

(defun nl-dataframe-xlsx--clean-name (text)
  "TEXT of a header cell on one line, without outer spaces."
  (let ((out text))
    (when (string-match-p "[\r\n\t]" out)
      (setq out (replace-regexp-in-string "[ \t]*[\r\n\t]+[ \t]*" " " out t t)))
    (when (string-match "\\`[ \t\r\n]+" out) (setq out (substring out (match-end 0))))
    (when (string-match "[ \t\r\n]+\\'" out) (setq out (substring out 0 (match-beginning 0))))
    out))

(defun nl-dataframe-xlsx--name-text (cell)
  "The text of the header CELL (KIND . VALUE)."
  (let ((kind (car cell))
        (value (cdr cell)))
    (cond ((eq kind 'date) (nl-dataframe-date-string value))
          ((eq kind 'datetime) (nl-dataframe-datetime-string value))
          ((eq kind 'bool) (if (eq value t) "TRUE" "FALSE"))
          ((stringp value) value)
          (t (number-to-string value)))))

(defun nl-dataframe-xlsx--names (cells first-col header-row merges warn)
  "Column names from the header CELLS, a vector from column FIRST-COL.
HEADER-ROW is their row, MERGES the merged ranges of the sheet, WARN is
called with each warning."
  (let* ((n (length cells))
         (names (make-vector n nil))
         (taken (make-hash-table :test 'equal))
         (cells (copy-sequence cells)))
    ;; A merged heading names each of its columns.
    (dolist (range merges)
      (let* ((a (nl-dataframe-xlsx--area range 'nl-dataframe-read-xlsx))
             (row (car a))
             (col (cadr a))
             (row2 (nth 2 a))
             (col2 (nth 3 a)))
        (when (and row2 (<= row header-row) (>= row2 header-row))
          (let ((i (- col first-col)))
            (when (and (>= i 0) (< i n) (aref cells i) (> col2 col))
              (funcall warn (concat "merged header " range " names "
                                    (number-to-string (1+ (- col2 col))) " columns"))
              (cl-loop for j from (1+ i) to (min (1- n) (- col2 first-col))
                       unless (aref cells j) do (aset cells j (aref cells i))))))))
    (dotimes (i n)
      (let* ((cell (aref cells i))
             (ref (nl-dataframe-xlsx--ref header-row (+ first-col i)))
             (raw (and cell (nl-dataframe-xlsx--name-text cell)))
             (name (and raw (nl-dataframe-xlsx--clean-name raw))))
        (cond
         ((or (null name) (equal name ""))
          (setq name (concat "column_" (nl-xlsx-column-name (+ first-col i))))
          (funcall warn (concat "header " ref " is empty: column named " name)))
         ((not (eq (car cell) 'string))
          (funcall warn (concat "header " ref " is not text: column named " name)))
         ((string-match-p "[\r\n]" raw)
          (funcall warn (concat "header " ref " has line breaks: column named " name))))
        (when (gethash name taken)
          (let ((k 2))
            (while (gethash (concat name "_" (number-to-string k)) taken)
              (setq k (1+ k)))
            (funcall warn (concat "header " ref " repeats " (nl-dataframe--quote name)
                                  ": column named " name "_" (number-to-string k)))
            (setq name (concat name "_" (number-to-string k)))))
        (puthash name t taken)
        (aset names i name)))
    names))

(defun nl-dataframe-xlsx--type (kinds)
  "The type of a column whose cells are of KINDS."
  (cond ((null kinds) 'any)
        ((null (cdr kinds)) (car kinds))
        ((cl-subsetp kinds '(int float)) 'float)
        ((cl-subsetp kinds '(date datetime)) 'datetime)
        (t 'any)))

(cl-defun nl-dataframe-read-xlsx-result (source &key sheet range table (header t) names types
                                                (errors 'missing) (skip 0))
  "Read SOURCE, a file or an open book, and report what was changed.
The result is a plist: :frame the frame, :warnings a list of texts, :sheet
and :range what was read.  SHEET is a name or a position from 0 (default
the first worksheet).  RANGE is \"A1:D20\", or \"B3\" for all that starts
there; TABLE is the name of a table, whose totals row is no data.
Without HEADER the columns are named by their letters.  SKIP leaves out
that many rows first.  NAMES replaces the column names, TYPES is an alist
of (NAME . TYPE).  ERRORS `missing' (default) makes error values missing,
`text' keeps them as text."
  (let* ((fn 'nl-dataframe-read-xlsx)
         (book (nl-dataframe-xlsx--book source fn))
         (warnings nil)
         (warn (lambda (text) (push text warnings)))
         (info (and table (nl-dataframe-xlsx--table book table fn)))
         (sheet (if info
                    (plist-get info :sheet)
                  (nl-dataframe-xlsx--sheet book sheet fn)))
         (area (cond (info (nl-dataframe-xlsx--area (plist-get info :ref) fn))
                     (range (nl-dataframe-xlsx--area range fn))
                     (t (list 1 1 nil nil))))
         (row1 (+ (car area) skip))
         (col1 (cadr area))
         (row2 (nth 2 area))
         (col2 (nth 3 area))
         (date1904 (nl-xlsx-date1904-p book))
         (last (or row2 (nl-xlsx-last-row book sheet)))
         (height (max 0 (1+ (- last row1))))
         ;; The values of each sheet column from row1, made when needed.
         (store (make-vector 16385 nil))
         (min-row nil)
         (max-row 0)
         (min-col 16385)
         (max-col 0)
         (errors-seen 0)
         (durations 0)
         (no-value 0))
    (unless (memq errors '(missing text))
      (nl-dataframe--fail fn "unknown :errors " errors))
    (when (and info range)
      (nl-dataframe--fail fn "give a range or a table, not both"))
    (when info
      (when (plist-get info :totals-row) (setq row2 (1- row2)))
      (unless (plist-get info :header-row) (setq header nil)))
    (nl-xlsx-map-values
     book sheet
     (lambda (r c type value formula-p)
       (let ((found nil))
         (cond
          ((null value)
           (when (eq formula-p t) (setq no-value (1+ no-value))))
          ((eq type 'string) (unless (equal value "") (setq found value)))
          ((eq type 'number) (setq found value))
          ((eq type 'boolean) (setq found value))
          ((eq type 'date) (setq found (nl-dataframe-xlsx--date-value value date1904))
           ;; A time of day is text; dates keep their kind.
           (when (eq (car found) 'string) (setq found (cdr found))))
          ((eq type 'timedelta)
           (setq found (round (* value 86400000))
                 durations (1+ durations)))
          ((eq type 'error)
           (setq errors-seen (1+ errors-seen))
           (when (eq errors 'text) (setq found (cdr value)))))
         (when found
           (unless min-row (setq min-row r))
           (setq max-row r)
           (when (< c min-col) (setq min-col c))
           (when (> c max-col) (setq max-col c))
           (let ((vec (aref store c)))
             (unless vec
               (setq vec (make-vector height nil))
               (aset store c vec))
             (aset vec (- r row1) found)))))
     row1 row2 col1 col2)
    ;; Without a range the area is what holds values.
    (unless row2
      (let ((from (or min-row row1)))
        (setq row2 (if min-row max-row (1- from))
              col1 (if (and min-row (not range)) min-col col1)
              col2 (if min-row max-col (1- col1)))
        (when (> from row1)
          (dotimes (c 16385)
            (when (aref store c)
              (aset store c (cl-subseq (aref store c) (- from row1))))))
        (setq row1 from)))
    (let* ((ncol (max 0 (1+ (- col2 col1))))
           (data1 (if (and header (> ncol 0) (>= row2 row1)) (1+ row1) row1))
           (total (max 0 (1+ (- row2 data1))))
           (heads (make-vector ncol nil))
           (drop nil))
      ;; Totals rows of the tables of the sheet are sums, not data.
      (unless info
        (dolist (tb (nl-xlsx-tables book sheet))
          (when (plist-get tb :totals-row)
            (let* ((a (nl-dataframe-xlsx--area (plist-get tb :ref) fn))
                   (end (nth 2 a))
                   (outside nil))
              (when (and (>= end data1) (<= end row2)
                         (<= (cadr a) col2) (>= (nth 3 a) col1))
                (dotimes (i ncol)
                  (let ((c (+ col1 i)))
                    (when (and (or (< c (cadr a)) (> c (nth 3 a)))
                               (aref store c)
                               (aref (aref store c) (- end row1)))
                      (setq outside t))))
                (unless outside
                  (push end drop)
                  (funcall warn (concat "row " (number-to-string end)
                                        " is the totals row of table " (plist-get tb :name)
                                        ": left out"))))))))
      (let ((nrow (- total (length drop)))
            (cols (make-vector ncol nil))
            (found-kinds (make-vector ncol nil))
            (type-vec (make-vector ncol nil))
            (keep nil))
        (when drop
          (setq keep (make-vector nrow 0))
          (let ((at 0))
            (dotimes (i total)
              (unless (memq (+ data1 i) drop)
                (aset keep at i)
                (setq at (1+ at))))))
        (dotimes (c ncol)
          (let* ((source-vec (aref store (+ col1 c)))
                 (skip-rows (- data1 row1))
                 (values (make-vector nrow nil))
                 (kinds nil))
            (when source-vec
              (when (and header (> skip-rows 0))
                (let ((h (aref source-vec 0)))
                  (when h
                    (aset heads c (cond ((consp h) h)
                                        ((integerp h) (cons 'int h))
                                        ((floatp h) (cons 'float h))
                                        ((stringp h) (cons 'string h))
                                        (t (cons 'bool h)))))))
              (let ((i 0))
                (while (< i nrow)
                  (let ((x (aref source-vec (+ skip-rows (if keep (aref keep i) i)))))
                    (when x
                      (aset values i x)
                      (let ((kind (cond ((consp x) (car x))
                                        ((integerp x) 'int)
                                        ((stringp x) 'string)
                                        ((floatp x) 'float)
                                        (t 'bool))))
                        (unless (memq kind kinds) (push kind kinds)))))
                  (setq i (1+ i)))))
            (aset cols c values)
            (aset found-kinds c kinds)))
        (let ((column-names
               (cond
                (names
                 (let ((v (vconcat names)))
                   (unless (= (length v) ncol)
                     (nl-dataframe--fail fn (length v) " names for " ncol " columns"))
                   v))
                (header (nl-dataframe-xlsx--names heads col1 row1
                                                  (nl-xlsx-merged-ranges book sheet) warn))
                (t (let ((v (make-vector ncol nil)))
                     (dotimes (c ncol) (aset v c (nl-xlsx-column-name (+ col1 c))))
                     v)))))
          (dotimes (c ncol)
            (let* ((values (aref cols c))
                   (kinds (aref found-kinds c))
                   (type (nl-dataframe-xlsx--type kinds)))
              (aset type-vec c type)
              (cond
               ((or (memq 'date kinds) (memq 'datetime kinds))
                (dotimes (p nrow)
                  (let ((x (aref values p)))
                    (when (consp x)
                      (aset values p
                            (cond ((eq type 'date) (cdr x))
                                  ((eq type 'datetime)
                                   (if (eq (car x) 'date) (* (cdr x) 86400000) (cdr x)))
                                  ((eq (car x) 'date) (nl-dataframe-date-string (cdr x)))
                                  (t (nl-dataframe-datetime-string (cdr x)))))))))
               ((and (eq type 'float) (memq 'int kinds))
                (nl-dataframe--floatify values)))
              (when (and (eq type 'any) kinds)
                (funcall warn (concat "column " (nl-dataframe--quote (aref column-names c))
                                      " holds values of several types")))))
          (when (> errors-seen 0)
            (funcall warn (concat (number-to-string errors-seen) " error values "
                                  (if (eq errors 'text) "kept as text" "made missing"))))
          (when (> no-value 0)
            (funcall warn (concat (number-to-string no-value)
                                  " formulas without a stored value are missing")))
          (when (> durations 0)
            (funcall warn (concat (number-to-string durations)
                                  " elapsed times are numbers of milliseconds")))
          (let ((frame (nl-dataframe--build
                        (nl-dataframe--check-names column-names fn) type-vec cols nrow)))
            (when types
              (setq frame (nl-dataframe-convert frame types)))
            (list :frame frame
                  :warnings (nreverse warnings)
                  :sheet sheet
                  :range (and (> ncol 0) (>= row2 row1)
                              (concat (nl-dataframe-xlsx--ref row1 col1) ":"
                                      (nl-dataframe-xlsx--ref row2 col2))))))))))

(cl-defun nl-dataframe-read-xlsx (source &rest keys &key sheet range table header names types
                                         errors skip (warn #'message))
  "The frame read from SOURCE, a file or an open book.
The keys are those of `nl-dataframe-read-xlsx-result'; WARN is called
with each warning (default `message'), nil for none."
  (ignore sheet range table header names types errors skip)
  (let ((rest nil))
    (while keys
      (unless (eq (car keys) :warn)
        (setq rest (cons (cadr keys) (cons (car keys) rest))))
      (setq keys (cddr keys)))
    (let ((result (apply #'nl-dataframe-read-xlsx-result source (nreverse rest))))
      (when warn
        (dolist (text (plist-get result :warnings))
          (funcall warn (concat "nl-dataframe-read-xlsx: " text))))
      (plist-get result :frame))))

;;;; Writing

(defconst nl-dataframe-xlsx--date-format "yyyy-mm-dd")
(defconst nl-dataframe-xlsx--datetime-format "yyyy-mm-dd hh:mm:ss")
;; A cell holds a double: whole numbers above this lose digits.
(defconst nl-dataframe-xlsx--exact 9007199254740992)

(defun nl-dataframe-xlsx--value (x type date1904)
  "Return (VALUE . FORMAT) to store for X of a column of TYPE.
FORMAT is the number format a date needs, else nil."
  (cond
   ((null x) (list nil))
   ((and (eq type 'date) (integerp x))
    (let ((serial (nl-dataframe-xlsx--day-serial x date1904)))
      (if serial
          (cons serial nl-dataframe-xlsx--date-format)
        (list (nl-dataframe-date-string x)))))
   ((and (eq type 'datetime) (integerp x))
    (let ((serial (nl-dataframe-xlsx--day-serial (floor x 86400000) date1904)))
      (if serial
          (cons (+ serial (/ (mod x 86400000) 86400000.0))
                nl-dataframe-xlsx--datetime-format)
        (list (nl-dataframe-datetime-string x)))))
   ((integerp x)
    (list (if (> (abs x) nl-dataframe-xlsx--exact) (number-to-string x) x)))
   ((floatp x)
    (list (cond ((/= x x) "nan")
                ((= x 1.0e+INF) "inf")
                ((= x -1.0e+INF) "-inf")
                (t x))))
   ((or (stringp x) (memq x '(t :false))) (list x))
   (t (list (prin1-to-string x)))))

(cl-defun nl-dataframe-write-xlsx (frame file &key (sheet "Sheet1") (header t) formats widths
                                         freeze)
  "Write FRAME into the new workbook FILE, in the sheet SHEET.
FORMATS is an alist of (NAME . NUMBER-FORMAT), WIDTHS of (NAME . WIDTH).
Dates get the format yyyy-mm-dd unless FORMATS says otherwise.  With
HEADER the first row holds the names; FREEZE keeps it on screen."
  (require 'nl-xlsx-write)
  (let* ((fn 'nl-dataframe-write-xlsx)
         (names (nl-dataframe--names frame))
         (types (nl-dataframe--types frame))
         (cols (nl-dataframe--cols frame))
         (ncol (length names))
         (rows nil)
         (r (nl-dataframe-row-count frame)))
    (dolist (pair (append formats widths))
      (nl-dataframe--index frame (car pair) fn))
    (while (> r 0)
      (setq r (1- r))
      (let ((c ncol)
            (row nil))
        (while (> c 0)
          (setq c (1- c))
          (let* ((pair (nl-dataframe-xlsx--value (aref (aref cols c) r) (aref types c) nil))
                 (value (car pair))
                 (format (and formats (cdr (assoc (aref names c) formats)))))
            (setq format (or format (cdr pair)))
            (push (if (and format value (not (equal value "")))
                      (list :v value :style (list :format format))
                    value)
                  row)))
        (push row rows)))
    (when header
      (push (append names nil) rows))
    (nl-xlsx-write
     file
     (list (append (list :name sheet :rows rows)
                   (and widths
                        (list :widths (mapcar (lambda (pair)
                                                (cons (1+ (nl-dataframe--index frame (car pair) fn))
                                                      (cdr pair)))
                                              widths)))
                   (and freeze header (list :freeze "A2")))))
    file))

(defun nl-dataframe-xlsx--put (book sheet row col pair format overwrite)
  "Store the value of PAIR (VALUE . FORMAT) at ROW and COL of SHEET.
FORMAT, when given, replaces the number format; OVERWRITE permits
formula cells."
  (let ((ref (nl-dataframe-xlsx--ref row col))
        (value (car pair)))
    (cond
     ((null value)
      (when (nl-xlsx-cell-info book sheet ref)
        (nl-xlsx-set book sheet ref nil overwrite)))
     (format
      (nl-xlsx-set book sheet ref value overwrite)
      (nl-xlsx-set-number-format book sheet ref format))
     ((cdr pair)
      (nl-xlsx-set-date book sheet ref value (cdr pair) overwrite))
     (t (nl-xlsx-set book sheet ref value overwrite)))))

(defun nl-dataframe-xlsx--write-cells (book sheet frame targets row header-p formats overwrite)
  "Write FRAME into SHEET: column I into column (aref TARGETS I), nil skips it.
ROW is the first row, the header row when HEADER-P."
  (let* ((names (nl-dataframe--names frame))
         (types (nl-dataframe--types frame))
         (cols (nl-dataframe--cols frame))
         (date1904 (nl-xlsx-date1904-p book))
         (n (nl-dataframe-row-count frame)))
    (dotimes (c (length names))
      (let ((col (aref targets c))
            (format (cdr (assoc (aref names c) formats)))
            (first row))
        (when col
          (when header-p
            (nl-dataframe-xlsx--put book sheet row col (list (aref names c)) nil overwrite)
            (setq first (1+ row)))
          (dotimes (r n)
            (nl-dataframe-xlsx--put
             book sheet (+ first r) col
             (nl-dataframe-xlsx--value (aref (aref cols c) r) (aref types c) date1904)
             format overwrite)))))))

(defun nl-dataframe-xlsx--values-in (book sheet row1 col1 row2 col2)
  "The positions (ROW . COL) holding a value or formula in the area."
  (let ((out nil))
    (when (<= row1 row2)
      (nl-xlsx-map-cells
       book sheet
       (lambda (ref cell)
         (when (or (plist-get cell :value) (plist-get cell :formula))
           (push (nl-dataframe-xlsx--ref-position ref) out)))
       row1 row2 col1 col2))
    (nreverse out)))

(defun nl-dataframe-xlsx--clear (book sheet positions overwrite)
  "Empty the cells of SHEET at POSITIONS."
  (dolist (p positions)
    (nl-xlsx-set book sheet (nl-dataframe-xlsx--ref (car p) (cdr p)) nil overwrite)))

(defun nl-dataframe-xlsx--check-merged (book sheet row1 col1 row2 col2 warn)
  "Call WARN for each merged range of SHEET that meets the written area."
  (dolist (range (nl-xlsx-merged-ranges book sheet))
    (let ((a (nl-dataframe-xlsx--area range 'nl-dataframe-write-xlsx-into)))
      (when (and (nth 2 a)
                 (<= (car a) row2) (>= (nth 2 a) row1)
                 (<= (cadr a) col2) (>= (nth 3 a) col1))
        (funcall warn (concat "merged range " range
                              " is in the written area: covered values do not show"))))))

(defun nl-dataframe-xlsx--into-table (book frame name formats overwrite warn)
  "Put the rows of FRAME into the table NAME of BOOK; return the new range."
  (let* ((fn 'nl-dataframe-write-xlsx-into)
         (info (nl-dataframe-xlsx--table book name fn))
         (sheet (plist-get info :sheet))
         (a (nl-dataframe-xlsx--area (plist-get info :ref) fn))
         (row1 (car a))
         (col1 (cadr a))
         (row2 (nth 2 a))
         (col2 (nth 3 a))
         (totals (if (plist-get info :totals-row) 1 0))
         (data1 (if (plist-get info :header-row) (1+ row1) row1))
         (old (- (1+ (- row2 data1)) totals))
         (new (max 1 (nl-dataframe-row-count frame)))
         (columns (plist-get info :columns))
         (targets (make-vector (nl-dataframe-column-count frame) nil))
         (i 0))
    (dolist (column (nl-dataframe-names frame))
      (let ((k 0)
            (found nil))
        (dolist (tc columns)
          (when (equal (nl-dataframe-xlsx--clean-name (plist-get tc :name)) column)
            (setq found (cons k tc)))
          (setq k (1+ k)))
        (unless found
          (nl-dataframe--fail fn "table " (nl-dataframe--quote name) " has no column "
                              (nl-dataframe--quote column)))
        (if (and (plist-get (cdr found) :formula) (not overwrite))
            (funcall warn (concat "column " (nl-dataframe--quote column)
                                  " is calculated by the table: not written"))
          (aset targets i (+ col1 (car found)))))
      (setq i (1+ i)))
    (cond
     ((> new old)
      (let ((below (nl-dataframe-xlsx--values-in book sheet (+ row2 1) col1
                                                 (+ data1 new totals -1) col2)))
        (when below
          (nl-dataframe--fail fn "table " (nl-dataframe--quote name) " cannot grow: "
                              (nl-dataframe-xlsx--ref (car (car below)) (cdr (car below)))
                              " below it is not empty"))))
     ((< new old)
      (nl-dataframe-xlsx--clear
       book sheet
       (nl-dataframe-xlsx--values-in book sheet (+ data1 new) col1 (+ data1 old -1) col2)
       t)))
    (let ((ref (concat (nl-dataframe-xlsx--ref row1 col1) ":"
                       (nl-dataframe-xlsx--ref (+ data1 new totals -1) col2))))
      (unless (= new old)
        (nl-xlsx-resize-table book name ref))
      (nl-dataframe-xlsx--write-cells book sheet frame targets data1 nil formats overwrite)
      (when (= (nl-dataframe-row-count frame) 0)
        (dotimes (c (length targets))
          (when (aref targets c)
            (nl-dataframe-xlsx--put book sheet data1 (aref targets c) (list nil) nil overwrite))))
      (cons sheet ref))))

(cl-defun nl-dataframe-write-xlsx-into (target frame &key sheet cell range table (header t)
                                               formats out clear overwrite-formulas)
  "Write FRAME into the existing workbook TARGET, a file or an open book.
TABLE names a table: the columns go to its columns of the same names and
it takes the number of rows of FRAME; calculated columns are kept.
RANGE (\"B2:E20\") takes the frame at its top left and is emptied beyond
it.  Else the frame goes into SHEET (added when missing) at CELL (\"A1\");
CLEAR empties the old values below it.  HEADER writes the names (not for
a table).  FORMATS is an alist of (NAME . NUMBER-FORMAT); a cell keeps its
style otherwise.  Formula cells are refused unless OVERWRITE-FORMULAS.
A file is saved to OUT, by default over itself; a book only to OUT.
The result is a plist :sheet :range :warnings."
  (let* ((fn 'nl-dataframe-write-xlsx-into)
         (book (nl-dataframe-xlsx--book target fn))
         (warnings nil)
         (warn (lambda (text) (push text warnings)))
         (ncol (nl-dataframe-column-count frame))
         (height (+ (nl-dataframe-row-count frame) (if header 1 0)))
         (name nil)
         (written nil))
    (dolist (pair formats)
      (nl-dataframe--index frame (car pair) fn))
    (when (= ncol 0)
      (nl-dataframe--fail fn "the frame has no columns"))
    (cond
     (table
      (when (or range cell sheet)
        (nl-dataframe--fail fn "a table needs no sheet, cell or range"))
      (let ((done (nl-dataframe-xlsx--into-table book frame table formats
                                                 overwrite-formulas warn)))
        (setq name (car done)
              written (cdr done))))
     (t
      (cond
       ((and sheet (stringp sheet) (not (member sheet (nl-xlsx-sheet-names book))))
        (when range
          (nl-dataframe--fail fn "no sheet " (nl-dataframe--quote sheet)))
        (require 'nl-xlsx-sheets)
        (nl-xlsx-add-sheet book sheet)
        (setq name sheet))
       (t (setq name (nl-dataframe-xlsx--sheet book sheet fn))))
      (let* ((a (nl-dataframe-xlsx--area (or range cell "A1") fn))
             (row1 (car a))
             (col1 (cadr a))
             (row2 (+ row1 height -1))
             (col2 (+ col1 ncol -1))
             (targets (make-vector ncol nil)))
        (when (and range (nth 2 a)
                   (or (> row2 (nth 2 a)) (> col2 (nth 3 a))))
          (nl-dataframe--fail fn "the frame needs " height " rows and " ncol
                              " columns, more than the range " range))
        (dotimes (i ncol) (aset targets i (+ col1 i)))
        (nl-dataframe-xlsx--check-merged book name row1 col1 row2 col2 warn)
        (nl-dataframe-xlsx--write-cells book name frame targets row1 header formats
                                        overwrite-formulas)
        (cond
         ((and range (nth 2 a))
          (let ((rest (cl-remove-if (lambda (p) (and (<= (car p) row2) (<= (cdr p) col2)))
                                    (nl-dataframe-xlsx--values-in
                                     book name row1 col1 (nth 2 a) (nth 3 a)))))
            (nl-dataframe-xlsx--clear book name rest overwrite-formulas)))
         (t
          (let ((below (nl-dataframe-xlsx--values-in
                        book name (1+ row2) col1 (nl-xlsx-last-row book name) col2)))
            (when below
              (if clear
                  (nl-dataframe-xlsx--clear book name below overwrite-formulas)
                (funcall warn (concat (number-to-string (length below))
                                      " values below the written rows are still there")))))))
        (setq written (concat (nl-dataframe-xlsx--ref row1 col1) ":"
                              (nl-dataframe-xlsx--ref (max row1 row2) col2))))))
    (let ((file (or out (and (stringp target) target))))
      (when file
        (nl-xlsx-save book file)))
    (list :sheet name :range written :warnings (nreverse warnings))))

(provide 'nl-dataframe-xlsx)

;;; nl-dataframe-xlsx.el ends here
