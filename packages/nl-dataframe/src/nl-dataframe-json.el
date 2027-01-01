;;; nl-dataframe-json.el --- frames from and into JSON, org and SQLite  -*- lexical-binding: t; -*-

;;; Commentary:

;; JSON records ([{"a":1}, ...]), columns ({"a":[1, ...]}) and lines (an
;; object per line), lists of plists, org tables, and SQLite where the
;; runtime has it.
;;
;; The JSON reader and writer are here, so that null, false, the empty
;; list and large integers stay apart: null is nil (missing), false is
;; :false, true is t, an array is a vector, an object (:object (KEY .
;; VALUE) ...), and integers of any size are exact.  Text is UTF-8.

;;; Code:

(require 'cl-lib)
(require 'nl-dataframe)
(require 'nl-dataframe-csv)

;;;; Reading JSON

(defun nl-dataframe-json--fail (pos text)
  "Signal that the JSON is wrong at POS, saying TEXT."
  (nl-dataframe--fail 'nl-dataframe-json-parse text " at character " pos))

(defun nl-dataframe-json--space (s pos)
  "The first position from POS in S that holds no white space."
  (let ((n (length s))
        c)
    (while (and (< pos n)
                (progn (setq c (aref s pos))
                       (or (eq c ?\s) (eq c ?\n) (eq c ?\t) (eq c ?\r))))
      (setq pos (1+ pos)))
    pos))

(defun nl-dataframe-json--hex (s pos)
  "The number of the four hex digits of S at POS."
  (let ((n 0))
    (unless (<= (+ pos 4) (length s))
      (nl-dataframe-json--fail pos "a short \\u escape"))
    (dotimes (i 4)
      (let ((c (aref s (+ pos i))))
        (setq n (+ (* n 16)
                   (cond ((and (>= c ?0) (<= c ?9)) (- c ?0))
                         ((and (>= c ?a) (<= c ?f)) (- c 87))
                         ((and (>= c ?A) (<= c ?F)) (- c 55))
                         (t (nl-dataframe-json--fail (+ pos i) "a bad \\u escape")))))))
    n))

(defun nl-dataframe-json--string (s pos)
  "Read the string of S whose text starts at POS; return (STRING . END)."
  (let ((parts nil)
        (done nil))
    (while (not done)
      (let ((at (string-match "[\"\\\\]" s pos)))
        (unless at (nl-dataframe-json--fail pos "a string that does not end"))
        (when (> at pos) (push (substring s pos at) parts))
        (if (eq (aref s at) ?\")
            (setq done t
                  pos (1+ at))
          (let ((c (and (< (1+ at) (length s)) (aref s (1+ at)))))
            (setq pos (+ at 2))
            (push (pcase c
                    ((or ?\" ?\\ ?/) (string c))
                    (?n "\n")
                    (?t "\t")
                    (?r "\r")
                    (?b "\b")
                    (?f "\f")
                    (?u (let ((code (nl-dataframe-json--hex s pos)))
                          (setq pos (+ pos 4))
                          ;; Two halves of a character above U+FFFF.
                          (when (and (>= code #xd800) (< code #xdc00)
                                     (< (+ pos 5) (length s))
                                     (eq (aref s pos) ?\\) (eq (aref s (1+ pos)) ?u))
                            (let ((low (nl-dataframe-json--hex s (+ pos 2))))
                              (when (and (>= low #xdc00) (< low #xe000))
                                (setq code (+ #x10000 (* (- code #xd800) 1024) (- low #xdc00))
                                      pos (+ pos 6)))))
                          (when (and (>= code #xd800) (< code #xe000))
                            (nl-dataframe-json--fail pos "half of a surrogate pair"))
                          (string code)))
                    (_ (nl-dataframe-json--fail at "a bad escape")))
                  parts)))))
    (cons (if (cdr parts) (apply #'concat (nreverse parts)) (or (car parts) "")) pos)))

(defconst nl-dataframe-json--number-re
  "\\`-?\\(?:0\\|[1-9][0-9]*\\)\\(?:\\.[0-9]+\\)?\\(?:[eE][+-]?[0-9]+\\)?\\'")

(defconst nl-dataframe-json--words
  '(("true" . t) ("false" . :false) ("null" . nil)
    ("NaN" . nil) ("Infinity" . 1.0e+INF) ("-Infinity" . -1.0e+INF)))

(defun nl-dataframe-json--atom (s pos)
  "Read the number or word of S at POS; return (VALUE . END)."
  (let ((n (length s))
        (end pos)
        (float nil)
        c)
    (while (and (< end n)
                (progn (setq c (aref s end))
                       (or (and (>= c ?0) (<= c ?9)) (and (>= c ?a) (<= c ?z))
                           (and (>= c ?A) (<= c ?Z)) (eq c ?-) (eq c ?+) (eq c ?.))))
      (when (or (eq c ?.) (eq c ?e) (eq c ?E)) (setq float t))
      (setq end (1+ end)))
    (let* ((text (substring s pos end))
           (word (assoc text nl-dataframe-json--words))
           (case-fold-search nil))
      (cond
       (word (cons (cdr word) end))
       ((string-match-p nl-dataframe-json--number-re text)
        (cons (if float (float (string-to-number text)) (string-to-number text)) end))
       (t (nl-dataframe-json--fail pos "not a value"))))))

(defun nl-dataframe-json--value (s pos)
  "Read the value of S at or after POS; return (VALUE . END)."
  (setq pos (nl-dataframe-json--space s pos))
  (unless (< pos (length s))
    (nl-dataframe-json--fail pos "the text ends"))
  (let ((c (aref s pos)))
    (cond
     ((eq c ?\") (nl-dataframe-json--string s (1+ pos)))
     ((or (eq c ?\[) (eq c ?\{))
      (let ((object (eq c ?\{))
            (close (if (eq c ?\{) ?\} ?\]))
            (out nil)
            (more t))
        (setq pos (nl-dataframe-json--space s (1+ pos)))
        (when (and (< pos (length s)) (eq (aref s pos) close))
          (setq more nil
                pos (1+ pos)))
        (while more
          (let ((key nil))
            (when object
              (setq pos (nl-dataframe-json--space s pos))
              (unless (and (< pos (length s)) (eq (aref s pos) ?\"))
                (nl-dataframe-json--fail pos "a key is expected"))
              (let ((k (nl-dataframe-json--string s (1+ pos))))
                (setq key (car k)
                      pos (nl-dataframe-json--space s (cdr k))))
              (unless (and (< pos (length s)) (eq (aref s pos) ?:))
                (nl-dataframe-json--fail pos "a colon is expected"))
              (setq pos (1+ pos)))
            (let ((v (nl-dataframe-json--value s pos)))
              (push (if object (cons key (car v)) (car v)) out)
              (setq pos (nl-dataframe-json--space s (cdr v)))))
          (cond ((and (< pos (length s)) (eq (aref s pos) ?,))
                 (setq pos (1+ pos)))
                ((and (< pos (length s)) (eq (aref s pos) close))
                 (setq more nil
                       pos (1+ pos)))
                (t (nl-dataframe-json--fail pos "a comma or the end is expected"))))
        (cons (if object (cons :object (nreverse out)) (vconcat (nreverse out))) pos)))
     (t (nl-dataframe-json--atom s pos)))))

(defun nl-dataframe-json--start (s)
  "The position in S after a byte order mark."
  (if (and (> (length s) 0) (eq (aref s 0) #xfeff)) 1 0))

(defun nl-dataframe-json-parse (string)
  "The value of the JSON text STRING.
null is nil, false :false, true t, an array a vector and an object
\(:object (KEY . VALUE) ...)."
  (let* ((found (nl-dataframe-json--value string (nl-dataframe-json--start string)))
         (end (nl-dataframe-json--space string (cdr found))))
    (unless (= end (length string))
      (nl-dataframe-json--fail end "more text follows"))
    (car found)))

(defun nl-dataframe-json--all (string)
  "The list of the values written one after another in STRING."
  (let ((pos (nl-dataframe-json--space string (nl-dataframe-json--start string)))
        (out nil))
    (while (< pos (length string))
      (let ((found (nl-dataframe-json--value string pos)))
        (push (car found) out)
        (setq pos (nl-dataframe-json--space string (cdr found)))))
    (nreverse out)))

;;;; Frames from JSON

(defun nl-dataframe-json--column (vec fn name)
  "Return (TYPE . VECTOR) for the values VEC of column NAME; FN for errors."
  (let ((type (nl-dataframe--infer vec)))
    ;; A large integer would lose digits among floats.
    (if (and (eq type 'float)
             (cl-some (lambda (x) (and (integerp x) (> (abs x) 9007199254740992)))
                      (append vec nil)))
        (cons 'any vec)
      (nl-dataframe--typed vec nil fn name))))

(defun nl-dataframe-json--frame (names vectors types fn)
  "A frame of the list NAMES and the list VECTORS, converted to TYPES."
  (let* ((n (length names))
         (tv (make-vector n nil))
         (cv (make-vector n nil))
         (nrow (if vectors (length (car vectors)) 0))
         (i 0))
    (cl-mapc (lambda (name vec)
               (unless (= (length vec) nrow)
                 (nl-dataframe--fail fn "column " (nl-dataframe--quote name) " has "
                                     (length vec) " values, the first has " nrow))
               (let ((typed (nl-dataframe-json--column vec fn name)))
                 (aset tv i (car typed))
                 (aset cv i (cdr typed)))
               (setq i (1+ i)))
             names vectors)
    (let ((frame (nl-dataframe--build (nl-dataframe--check-names (vconcat names) fn) tv cv nrow)))
      (if types (nl-dataframe-convert frame types) frame))))

(defun nl-dataframe-json--records (records types fn)
  "A frame of RECORDS, a list of objects."
  (let ((found (make-hash-table :test 'equal))
        (order nil)
        (nrow (length records))
        (r 0))
    (dolist (record records)
      (unless (eq (car-safe record) :object)
        (nl-dataframe--fail fn "record " r " is not an object"))
      (dolist (pair (cdr record))
        (let ((col (gethash (car pair) found)))
          (unless col
            (setq col (make-vector nrow nil))
            (puthash (car pair) col found)
            (push (car pair) order))
          (aset col r (cdr pair))))
      (setq r (1+ r)))
    (setq order (nreverse order))
    (nl-dataframe-json--frame order
                              (mapcar (lambda (name) (gethash name found)) order)
                              types fn)))

(defun nl-dataframe-json--columns (object types fn)
  "A frame of OBJECT, whose values are arrays."
  (nl-dataframe-json--frame
   (mapcar #'car (cdr object))
   (mapcar (lambda (pair)
             (unless (vectorp (cdr pair))
               (nl-dataframe--fail fn "column " (nl-dataframe--quote (car pair))
                                   " is not an array"))
             (copy-sequence (cdr pair)))
           (cdr object))
   types fn))

(cl-defun nl-dataframe-read-json-string (string &key format types)
  "The frame written as JSON in STRING.
FORMAT is `records', `columns' or `lines'; without it an array is records,
one object of arrays columns, and objects one after another lines.  Types
are those of the values (dates stay text); TYPES is an alist of (NAME .
TYPE) to convert to."
  (let ((fn 'nl-dataframe-read-json))
    (unless (memq format '(nil records columns lines))
      (nl-dataframe--fail fn "unknown :format " format))
    (if (eq format 'lines)
        (nl-dataframe-json--records (nl-dataframe-json--all string) types fn)
      (let ((all (nl-dataframe-json--all string)))
        (cond
         ((not all) (nl-dataframe-json--frame nil nil types fn))
         ((and (not format) (cdr all)) (nl-dataframe-json--records all types fn))
         ((cdr all) (nl-dataframe--fail fn "more than one value"))
         (t
          (let ((value (car all)))
            (cond
             ((and (vectorp value) (not (eq format 'columns)))
              (nl-dataframe-json--records (append value nil) types fn))
             ((and (eq (car-safe value) :object)
                   (or (eq format 'columns)
                       (and (not format)
                            (cl-every (lambda (p) (vectorp (cdr p))) (cdr value)))))
              (nl-dataframe-json--columns value types fn))
             ((and (eq (car-safe value) :object) (not format))
              (nl-dataframe-json--records all types fn))
             (t (nl-dataframe--fail fn "not " (or format "a table")
                                    " of JSON"))))))))))

(defun nl-dataframe-json--file-text (file fn)
  "The text of the UTF-8 file FILE, for FN."
  (unless (file-readable-p file)
    (nl-dataframe--fail fn "cannot read the file " file))
  (nl-dataframe--decode (nl-dataframe--file-bytes file) 'utf-8 fn))

(defun nl-dataframe-read-json (file &rest options)
  "The frame of the JSON FILE; OPTIONS as for `nl-dataframe-read-json-string'."
  (apply #'nl-dataframe-read-json-string
         (nl-dataframe-json--file-text file 'nl-dataframe-read-json)
         options))

;;;; Writing JSON

(defun nl-dataframe-json--quote (string)
  "STRING as a JSON string."
  (if (not (string-match-p "[\"\\\\\000-\037]" string))
      (concat "\"" string "\"")
    (concat "\""
            (mapconcat (lambda (c)
                         (cond ((eq c ?\") "\\\"")
                               ((eq c ?\\) "\\\\")
                               ((eq c ?\n) "\\n")
                               ((eq c ?\t) "\\t")
                               ((eq c ?\r) "\\r")
                               ((< c 32) (format "\\u%04x" c))
                               (t (string c))))
                       (append string nil) "")
            "\"")))

(defun nl-dataframe-json-encode (value)
  "VALUE as JSON text, in the terms of `nl-dataframe-json-parse'.
NaN and the infinities, which JSON lacks, are null."
  (cond
   ((null value) "null")
   ((eq value t) "true")
   ((eq value :false) "false")
   ((integerp value) (number-to-string value))
   ((floatp value) (if (= (- value value) 0) (number-to-string value) "null"))
   ((stringp value) (nl-dataframe-json--quote value))
   ((eq (car-safe value) :object)
    (concat "{"
            (mapconcat (lambda (p)
                         (concat (nl-dataframe-json--quote (car p)) ":"
                                 (nl-dataframe-json-encode (cdr p))))
                       (cdr value) ",")
            "}"))
   ((or (vectorp value) (consp value))
    (concat "[" (mapconcat #'nl-dataframe-json-encode (append value nil) ",") "]"))
   (t (nl-dataframe-json--quote (prin1-to-string value)))))

(defun nl-dataframe-json--cell (x type)
  "The JSON text of the value X of a column of TYPE."
  (nl-dataframe-json-encode
   (cond ((not (integerp x)) x)
         ((eq type 'date) (nl-dataframe-date-string x))
         ((eq type 'datetime) (nl-dataframe-datetime-string x))
         (t x))))

(cl-defun nl-dataframe-json-string (frame &key (format 'records))
  "FRAME as JSON text in FORMAT `records', `columns' or `lines'.
Dates are ISO text, missing values null."
  (let* ((fn 'nl-dataframe-json-string)
         (names (nl-dataframe--names frame))
         (types (nl-dataframe--types frame))
         (cols (nl-dataframe--cols frame))
         (ncol (length names))
         (nrow (nl-dataframe-row-count frame))
         (keys (make-vector ncol nil))
         (out nil))
    (unless (memq format '(records columns lines))
      (nl-dataframe--fail fn "unknown :format " format))
    (dotimes (c ncol)
      (aset keys c (concat (nl-dataframe-json--quote (aref names c)) ":")))
    (if (eq format 'columns)
        (progn
          (dotimes (c ncol)
            (let ((col (aref cols c))
                  (type (aref types c))
                  (cells nil))
              (dotimes (r nrow)
                (push (nl-dataframe-json--cell (aref col r) type) cells))
              (push (concat (aref keys c) "["
                            (mapconcat #'identity (nreverse cells) ",") "]")
                    out)))
          (concat "{" (mapconcat #'identity (nreverse out) ",") "}"))
      (dotimes (r nrow)
        (let ((cells nil))
          (dotimes (c ncol)
            (push (concat (aref keys c)
                          (nl-dataframe-json--cell (aref (aref cols c) r) (aref types c)))
                  cells))
          (push (concat "{" (mapconcat #'identity (nreverse cells) ",") "}") out)))
      (setq out (nreverse out))
      (if (eq format 'lines)
          (mapconcat (lambda (line) (concat line "\n")) out "")
        (concat "[" (mapconcat #'identity out ",") "]")))))

(defun nl-dataframe-json--write (file text)
  "Write TEXT into FILE as UTF-8, replacing it only when complete."
  (let* ((path (expand-file-name file))
         (tmp (make-temp-file
               (expand-file-name ".nl-dataframe-" (file-name-directory path)))))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region (encode-coding-string text 'utf-8) nil tmp nil 'silent))
          (set-file-modes tmp (if (file-exists-p path) (file-modes path) #o644))
          (rename-file tmp path t))
      (when (file-exists-p tmp) (delete-file tmp)))
    file))

(cl-defun nl-dataframe-write-json (frame file &key (format 'records))
  "Write FRAME into FILE as JSON; FORMAT as in `nl-dataframe-json-string'."
  (nl-dataframe-json--write file (nl-dataframe-json-string frame :format format)))

;;;; Plists

(defun nl-dataframe-to-plists (frame)
  "The rows of FRAME as plists with keys such as :amount."
  (let ((keys (mapcar (lambda (name) (intern (concat ":" name))) (nl-dataframe-names frame))))
    (mapcar (lambda (row)
              (let ((out nil))
                (cl-mapc (lambda (k v)
                           (push k out)
                           (push v out))
                         keys row)
                (nreverse out)))
            (nl-dataframe-rows frame))))

;;;; Org tables

(defun nl-dataframe-json--org-cells (line)
  "The trimmed cells of the org table LINE."
  (let* ((from (1+ (string-match "|" line)))
         (body (substring line from))
         (cells (split-string body "|")))
    ;; The bar that ends the line leaves an empty part.
    (when (string-match-p "|[ \t]*\\'" line)
      (setq cells (butlast cells)))
    (mapcar (lambda (cell)
              (when (string-match "\\`[ \t]+" cell) (setq cell (substring cell (match-end 0))))
              (when (string-match "[ \t]+\\'" cell)
                (setq cell (substring cell 0 (match-beginning 0))))
              (when (string-match-p "\\\\vert" cell)
                (setq cell (replace-regexp-in-string "\\\\vert\\(?:{}\\)?" "|" cell t t)))
              cell)
            cells)))

(defun nl-dataframe-json--org-table (text name fn)
  "The lines of the table of TEXT, the one named NAME or the first."
  (let ((lines (split-string text "\r?\n"))
        (wanted (null name))
        (out nil)
        (done nil))
    (while (and lines (not done))
      (let ((line (car lines)))
        (cond
         ((string-match-p "\\`[ \t]*|" line)
          (when wanted (push line out)))
         (out (setq done t))
         ((and name (string-match "\\`[ \t]*#\\+[Nn][Aa][Mm][Ee]:[ \t]*\\(.*[^ \t]\\)[ \t]*\\'"
                                  line))
          (setq wanted (equal (match-string 1 line) name)))
         ((and name (not (string-match-p "\\`[ \t]*\\(?:#\\+.*\\)?\\'" line)))
          (setq wanted nil))))
      (setq lines (cdr lines)))
    (unless out
      (nl-dataframe--fail fn (if name (concat "no table named " name) "no org table")))
    (nreverse out)))

(cl-defun nl-dataframe-from-org (text &key name types (header t) thousands)
  "The frame of an org table in TEXT: the one after #+NAME: NAME, else the first.
The first row holds the names unless HEADER is nil; rules and rows of
widths such as <10> are skipped.  Types are guessed as for CSV, empty
cells are missing; TYPES and THOUSANDS as in `nl-dataframe-read-csv'."
  (let* ((fn 'nl-dataframe-from-org)
         (rows nil))
    (dolist (line (nl-dataframe-json--org-table text name fn))
      (unless (string-match-p "\\`[ \t]*|-" line)
        (let ((cells (nl-dataframe-json--org-cells line)))
          (unless (and (cl-every (lambda (c) (string-match-p "\\`\\(?:<[lrc]?[0-9]*>\\)?\\'" c))
                                 cells)
                       (cl-some (lambda (c) (not (equal c ""))) cells))
            (push cells rows)))))
    (setq rows (nreverse rows))
    (let* ((ncol (apply #'max 0 (mapcar #'length rows)))
           (names (and header rows (car rows)))
           (nrow (- (length rows) (if (and header rows) 1 0)))
           (cols nil)
           (all nil))
      (when (and header rows) (setq rows (cdr rows)))
      (dotimes (c ncol)
        (push (make-vector nrow nil) cols))
      (setq cols (nreverse cols))
      (let ((r 0))
        (dolist (row rows)
          (let ((tail cols))
            (dolist (cell row)
              (unless (equal cell "") (aset (car tail) r cell))
              (setq tail (cdr tail))))
          (setq r (1+ r))))
      (let ((taken (make-hash-table :test 'equal))
            (c 0))
        (dotimes (i ncol)
          (let* ((base (or (nth i names) ""))
                 (base (if (equal base "") (concat "column-" (number-to-string (1+ i))) base))
                 (new base)
                 (k 1))
            (while (gethash new taken)
              (setq k (1+ k)
                    new (concat base "_" (number-to-string k))))
            (puthash new t taken)
            (push new all)))
        (setq all (nreverse all))
        (dolist (pair types)
          (unless (member (car pair) all)
            (nl-dataframe--fail fn "a type for unknown column "
                                (nl-dataframe--quote (car pair)))))
        (let ((tv (make-vector ncol nil))
              (cv (make-vector ncol nil)))
          (dolist (col cols)
            (let* ((new (nth c all))
                   (typed (nl-dataframe--csv-column col (cdr (assoc new types)) thousands new)))
              (aset tv c (car typed))
              (aset cv c (cdr typed)))
            (setq c (1+ c)))
          (nl-dataframe--build (vconcat all) tv cv nrow))))))

(defun nl-dataframe-read-org (file &rest options)
  "The frame of a table of the org FILE; OPTIONS as for `nl-dataframe-from-org'."
  (apply #'nl-dataframe-from-org
         (nl-dataframe-json--file-text file 'nl-dataframe-read-org)
         options))

;;;; SQLite

(declare-function sqlite-open "sqlite.c")
(declare-function sqlite-close "sqlite.c")
(declare-function sqlite-select "sqlite.c")
(declare-function sqlite-execute "sqlite.c")

(defun nl-dataframe-sqlite-available-p ()
  "Non-nil when this runtime has SQLite."
  (and (fboundp 'sqlite-open)
       (fboundp 'sqlite-select)
       (or (not (fboundp 'sqlite-available-p)) (sqlite-available-p))
       t))

(defun nl-dataframe-json--with-db (source function fn)
  "Call FUNCTION with the database SOURCE, a file or an open connection."
  (unless (nl-dataframe-sqlite-available-p)
    (nl-dataframe--fail fn "this runtime has no SQLite"))
  (if (not (stringp source))
      (funcall function source)
    (let ((db (sqlite-open (expand-file-name source))))
      (unwind-protect (funcall function db)
        (sqlite-close db)))))

(cl-defun nl-dataframe-read-sqlite (source query &key params types)
  "The frame of the rows of the SQL QUERY on SOURCE, a file or a connection.
PARAMS fill the ? of the query; TYPES converts columns.  SQLite has no
dates or booleans: give TYPES for them."
  (let ((fn 'nl-dataframe-read-sqlite))
    (when (and (stringp source) (not (file-exists-p source)))
      (nl-dataframe--fail fn "no database " source))
    (nl-dataframe-json--with-db
     source
     (lambda (db)
       (let* ((result (sqlite-select db query params 'full))
              (names (car result))
              (rows (cdr result))
              (n (length rows))
              (cols (mapcar (lambda (_) (make-vector n nil)) names))
              (r 0))
         (dolist (row rows)
           (let ((tail cols))
             (dolist (x row)
               (aset (car tail) r x)
               (setq tail (cdr tail))))
           (setq r (1+ r)))
         (nl-dataframe-json--frame names cols types fn)))
     fn)))

(defun nl-dataframe-json--sql-name (name)
  "NAME quoted as an SQL identifier."
  (concat "\"" (replace-regexp-in-string "\"" "\"\"" name t t) "\""))

(cl-defun nl-dataframe-write-sqlite (frame source table &key (if-exists 'error))
  "Write FRAME as the table TABLE of SOURCE, a file or a connection.
IF-EXISTS `error' (default), `replace' or `append'.  Dates become ISO
text, true and false 1 and 0.  Returns the number of rows written."
  (let* ((fn 'nl-dataframe-write-sqlite)
         (names (nl-dataframe-names frame))
         (types (nl-dataframe-types frame)))
    (unless (memq if-exists '(error replace append))
      (nl-dataframe--fail fn "unknown :if-exists " if-exists))
    (unless names
      (nl-dataframe--fail fn "the frame has no columns"))
    (nl-dataframe-json--with-db
     source
     (lambda (db)
       (let ((there (sqlite-select db "SELECT 1 FROM sqlite_master WHERE type='table' AND name=?"
                                   (list table)))
             (name (nl-dataframe-json--sql-name table))
             (done nil))
         (when (and there (eq if-exists 'error))
           (nl-dataframe--fail fn "the table " table " exists"))
         (sqlite-execute db "BEGIN")
         (unwind-protect
             (progn
               (when (and there (eq if-exists 'replace))
                 (sqlite-execute db (concat "DROP TABLE " name))
                 (setq there nil))
               (unless there
                 (sqlite-execute
                  db (concat "CREATE TABLE " name " ("
                             (mapconcat #'identity
                                        (cl-mapcar (lambda (c type)
                                                     (concat (nl-dataframe-json--sql-name c)
                                                             (pcase type
                                                               ((or 'int 'bool) " INTEGER")
                                                               ('float " REAL")
                                                               ('any "")
                                                               (_ " TEXT"))))
                                                   names types)
                                        ", ")
                             ")")))
               (let ((sql (concat "INSERT INTO " name " ("
                                  (mapconcat #'nl-dataframe-json--sql-name names ", ")
                                  ") VALUES ("
                                  (mapconcat (lambda (_) "?") names ", ")
                                  ")")))
                 (dolist (row (nl-dataframe-rows frame))
                   (sqlite-execute
                    db sql
                    (cl-mapcar (lambda (x type)
                                 (cond ((null x) nil)
                                       ((eq x t) 1)
                                       ((eq x :false) 0)
                                       ((eq type 'date) (nl-dataframe-date-string x))
                                       ((eq type 'datetime) (nl-dataframe-datetime-string x))
                                       ((and (integerp x)
                                             (or (> x 9223372036854775807)
                                                 (< x -9223372036854775807)))
                                        (number-to-string x))
                                       ((or (numberp x) (stringp x)) x)
                                       (t (nl-dataframe-json-encode x))))
                               row types))))
               (sqlite-execute db "COMMIT")
               (setq done t))
           (unless done (sqlite-execute db "ROLLBACK"))))
       (nl-dataframe-row-count frame))
     fn)))

(provide 'nl-dataframe-json)

;;; nl-dataframe-json.el ends here
