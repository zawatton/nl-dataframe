;;; nl-dataframe-csv.el --- CSV files as frames  -*- lexical-binding: t; -*-

;;; Commentary:

;; RFC 4180 with quotes and line breaks inside fields.  An unquoted
;; empty field (or NaN) is missing, a quoted empty field is "".

;;; Code:

(require 'nl-dataframe)

;;;; Reading records

;; A field is a string as written, or a list of one string when it was
;; quoted.  A record is a list of fields; a blank line is nil.

(defun nl-dataframe--csv-split (text separator)
  "Records of TEXT, which has no quotation marks."
  (when (string-match-p "\r" text)
    (setq text (mapconcat #'identity (split-string text "\r\n") "\n"))
    (setq text (mapconcat #'identity (split-string text "\r") "\n")))
  (let ((lines (split-string text "\n"))
        (sep (regexp-quote (char-to-string separator)))
        (out nil))
    (while lines
      (let ((line (car lines)))
        (setq lines (cdr lines))
        (cond ((> (length line) 0)
               (push (split-string line sep) out))
              ;; The text after the last line break is no record.
              (lines (push nil out)))))
    (nreverse out)))

(defun nl-dataframe--csv-scan (text separator &optional line)
  "Records of TEXT with fields separated by SEPARATOR.
LINE means TEXT contains no line breaks."
  (let ((len (length text))
        (sep (char-to-string separator))
        (end-re (concat "\r\\|\n\\|" (regexp-quote (char-to-string separator))))
        (pos 0)
        (record nil)
        (fields 0)
        (out nil)
        (fn 'nl-dataframe-read-csv))
    (while (or (< pos len) (> fields 0))
      (let ((field nil)
            (stop nil))
        (if (and (< pos len) (eq (aref text pos) ?\"))
            (let ((from (1+ pos))
                  (parts nil)
                  (open t))
              (while open
                (let ((at (string-search "\"" text from)))
                  (unless at
                    (nl-dataframe--fail fn "a quoted field does not end, record "
                                        (1+ (length out))))
                  (if (and (< (1+ at) len) (eq (aref text (1+ at)) ?\"))
                      (progn (push (substring text from (1+ at)) parts)
                             (setq from (+ at 2)))
                    (push (substring text from at) parts)
                    (setq from (1+ at)
                          open nil))))
              (setq field (list (apply #'concat (nreverse parts)))
                    stop from)
              (unless (or (= stop len)
                          (memq (aref text stop) (list separator ?\r ?\n)))
                (nl-dataframe--fail fn "text after a closing quote, record "
                                    (1+ (length out)))))
          (setq stop (or (if line (string-search sep text pos)
                           (and (string-match end-re text pos) (match-beginning 0)))
                         len)
                field (substring text pos stop)))
        (push field record)
        (setq fields (1+ fields))
        (if (and (< stop len) (eq (aref text stop) separator))
            (setq pos (1+ stop))
          ;; The record ends here.
          (push (if (and (= fields 1) (equal field "")) nil (nreverse record)) out)
          (setq record nil
                fields 0
                pos (cond ((>= stop len) len)
                          ((and (eq (aref text stop) ?\r) (< (1+ stop) len)
                                (eq (aref text (1+ stop)) ?\n))
                           (+ stop 2))
                          (t (1+ stop)))))))
    (nreverse out)))

(defun nl-dataframe--csv-skip (text skip)
  "TEXT after the first SKIP physical lines."
  (let ((pos 0))
    (dotimes (_ skip)
      (setq pos (if (string-match "\r\n\\|\n\\|\r" text pos)
                    (match-end 0)
                  (length text))))
    (if (> pos 0) (substring text pos) text)))

(defun nl-dataframe--csv-records (text separator skip)
  "Records of TEXT after the first SKIP lines."
  (setq text (nl-dataframe--csv-skip text skip))
  (if (string-match-p "\"" text)
      (nl-dataframe--csv-scan text separator)
    (nl-dataframe--csv-split text separator)))

(defun nl-dataframe--csv-line (line separator sep)
  "Fields of LINE, with SEPARATOR and its regexp SEP."
  (let ((quote (string-search "\"" line)))
    (cond ((not quote) (split-string line sep))
          ;; Split the unquoted prefix in bulk.
          ((and (> quote 0) (eq (aref line (1- quote)) separator))
           (nconc (split-string (substring line 0 (1- quote)) sep)
                  (car (nl-dataframe--csv-scan (substring line quote) separator t))))
          (t (car (nl-dataframe--csv-scan line separator t))))))

;;;; Types

(defconst nl-dataframe--csv-integer "\\`-?[0-9]+\\'")
(defconst nl-dataframe--csv-int "\\`-?\\(?:0\\|[1-9][0-9]*\\)\\'")
(defconst nl-dataframe--csv-float
  (concat "\\`-?\\(?:\\(?:0\\|[1-9][0-9]*\\)\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)"
          "\\(?:[eE][+-]?[0-9]+\\)?\\'"))
(defconst nl-dataframe--csv-grouped
  "\\`-?[1-9][0-9]?[0-9]?\\(?:,[0-9][0-9][0-9]\\)+\\(?:\\.[0-9]*\\)?\\'")

(defun nl-dataframe--csv-type (s)
  "The type that the field S looks like."
  (let ((c (if (> (length s) 0) (aref s 0) 0)))
    (cond
     ((or (and (>= c ?0) (<= c ?9)) (eq c ?-) (eq c ?.))
      (cond ((nl-dataframe--parse-date s) 'date)
            ((string-match-p nl-dataframe--csv-integer s)
             ;; Leading zeros and more than 15 digits are codes, not numbers.
             (if (and (string-match-p nl-dataframe--csv-int s)
                      (<= (length s) (if (eq c ?-) 16 15)))
                 'int
               'string))
            ((string-match-p nl-dataframe--csv-float s) 'float)
            ((equal s "-inf") 'float)
            (t 'string)))
     ((member s '("true" "false" "True" "False" "TRUE" "FALSE")) 'bool)
     ((equal s "inf") 'float)
     (t 'string))))

(defun nl-dataframe--csv-still (s type)
  "Non-nil when a look at the field S shows that it keeps a column at TYPE."
  (pcase type
    ('int (and (<= (length s) 15) (string-match-p nl-dataframe--csv-int s)))
    ('date (nl-dataframe--parse-date s))
    ('bool (member s '("true" "false" "True" "False" "TRUE" "FALSE")))))

(defun nl-dataframe--csv-value (s type)
  "The value of the field S, which was found to look like TYPE."
  (pcase type
    ('int (string-to-number s))
    ('float (cond ((equal s "inf") 1.0e+INF)
                  ((equal s "-inf") -1.0e+INF)
                  (t (float (string-to-number s)))))
    ('date (nl-dataframe--parse-date s))
    ('bool (if (memq (aref s 0) '(?t ?T)) t :false))))

(defun nl-dataframe--csv-number (s thousands)
  "S without the separators of thousands, when THOUSANDS and S has them."
  (if (and thousands (string-match-p nl-dataframe--csv-grouped s))
      (apply #'concat (split-string s ","))
    s))

(defun nl-dataframe--csv-uniform (strings)
  "Convert a uniformly typed column, or return nil for mixed types.
Keep STRINGS intact until its type is known."
  (let* ((n (length strings))
         (i 0)
         (type nil)
         (values nil)
         (cache nil))
    (while (and (< i n) (null (aref strings i))) (setq i (1+ i)))
    (setq type (if (< i n) (nl-dataframe--csv-type (aref strings i)) 'any))
    (when (< i n)
      (unless (eq type 'string)
        (setq values (make-vector n nil))
        (when (eq type 'date) (setq cache (make-hash-table :test 'equal)))
        (while (and type (< i n))
          (let ((s (aref strings i)))
            (when s
              (let ((v
                     (pcase type
                       ('int
                        (when (or (<= (length s) 15)
                                  (and (= (length s) 16) (eq (aref s 0) ?-)))
                          (let ((value (string-to-number s)))
                            ;; A canonical decimal round trip rejects codes,
                            ;; partial numbers and all non-integer syntax.
                            (and (integerp value)
                                 (or (equal s (number-to-string value))
                                     (equal s "-0"))
                                 value))))
                       ('float
                        (cond
                         ((equal s "inf") 1.0e+INF)
                         ((equal s "-inf") -1.0e+INF)
                         ;; Long integer strings remain codes even here.
                         ((and (string-match-p nl-dataframe--csv-float s)
                               (or (<= (length s) 15)
                                   (and (= (length s) 16) (eq (aref s 0) ?-))
                                   (not (string-match-p nl-dataframe--csv-integer s))))
                          (float (string-to-number s)))))
                       ('date (or (gethash s cache)
                                  (let ((day (nl-dataframe--parse-date s)))
                                    (when (and day (< (hash-table-count cache) 1024))
                                      (puthash s day cache))
                                    day)))
                       ('bool (and (nl-dataframe--csv-still s 'bool)
                                   (nl-dataframe--csv-value s 'bool))))))
                (if v (aset values i v) (setq type nil)))))
          (setq i (1+ i)))))
    (when type (cons type (or values strings)))))

(defun nl-dataframe--csv-column (strings declared thousands name)
  "Return (TYPE . VECTOR) for STRINGS, DECLARED, THOUSANDS and NAME."
  (or (and (not declared) (not thousands)
           (nl-dataframe--csv-uniform strings))
      (nl-dataframe--csv-column-mixed strings declared thousands name)))

(defun nl-dataframe--csv-column-mixed (strings declared thousands name)
  "Return (TYPE . VECTOR) for the column NAME read as STRINGS.
STRINGS holds nil for missing fields and is changed.  DECLARED is the
type asked for, or nil; THOUSANDS allows 1,234 as a number."
  (let ((n (length strings))
        (type declared)
        (i 0))
    (unless type
      (while (and (< i n) (not (eq type 'string)))
        (let ((s (aref strings i)))
          (when (and s (not (nl-dataframe--csv-still s type)))
            (let ((this (nl-dataframe--csv-type (nl-dataframe--csv-number s thousands))))
              (cond ((eq this type))
                    ((not type) (setq type this))
                    ((and (memq this '(int float)) (memq type '(int float)))
                     (setq type 'float))
                    (t (setq type 'string))))))
        (setq i (1+ i))))
    (setq type (or type 'any))
    (unless (memq type '(string any))
      (setq i 0)
      (while (< i n)
        (let ((s (aref strings i)))
          (when s
            (aset strings i
                  (cond
                   ;; A quoted empty field.
                   ((equal s "") nil)
                   (t (when thousands
                        (setq s (nl-dataframe--csv-number s thousands)))
                      (if (not declared)
                          (nl-dataframe--csv-value s type)
                        (let ((v (nl-dataframe--convert-value s 'string type)))
                          (when (eq v 'nl-dataframe--bad)
                            (nl-dataframe--fail
                             'nl-dataframe-read-csv "column " (nl-dataframe--quote name)
                             " row " i ": not a " (symbol-name type) " value: " s))
                          v)))))))
        (setq i (1+ i))))
    (cons type strings)))

(defun nl-dataframe--csv-names (header)
  "Column names from the fields of the HEADER record."
  (let ((seen (make-hash-table :test 'equal))
        (suffixes (make-hash-table :test 'equal))
        (k 0))
    (mapcar (lambda (field)
              (setq k (1+ k))
              (let* ((text (if (consp field) (car field) field))
                     (base (if (equal text "") (concat "column-" (number-to-string k)) text))
                     (name base)
                     (again (or (gethash base suffixes) 0)))
                (while (gethash name seen)
                  (setq again (1+ again)
                        name (concat base "." (number-to-string again))))
                (when (> again 0) (puthash base again suffixes))
                (puthash name t seen)
                name))
            header)))

(defun nl-dataframe--csv-frame (text &rest options)
  "Read TEXT with CSV OPTIONS, using physical lines when possible."
  ;; A quoted field may span physical lines.  The full scanner also
  ;; establishes record numbering and syntax-error precedence on failure.
  (or (condition-case nil
          (apply #'nl-dataframe--csv-frame-1 text t options)
        (nl-dataframe-error nil))
      (apply #'nl-dataframe--csv-frame-1 text nil options)))

(cl-defun nl-dataframe--csv-frame-1 (text line-mode &key types names (header t)
                                         (skip 0) missing (separator ?,) thousands)
  "The frame written as CSV in TEXT; see `nl-dataframe-read-csv'.
LINE-MODE splits physical lines on demand while filling columns."
  (let* ((fn 'nl-dataframe-read-csv)
         (text (nl-dataframe--csv-skip text skip))
         (line-mode (and line-mode (not (memq separator '(?\r ?\n ?\")))
                         ;; The full regexp scanner honors case-fold-search.
                         (eq (upcase separator) (downcase separator))
                         (not (string-search "\r" text))))
         (sep (regexp-quote (char-to-string separator)))
         (quoted (and line-mode (string-search "\"" text)))
         (records (if line-mode
                      (if (equal text "") nil
                        (split-string
                         (if (eq (aref text (1- (length text))) ?\n)
                             (substring text 0 -1) text)
                         "\n"))
                    (nl-dataframe--csv-records text separator 0)))
         (names (nl-dataframe--name-list names))
         (nas (append '("" "NaN" "nan") missing))
         (na (make-hash-table :test 'equal))
         (ncol nil))
    (dolist (s nas) (puthash s t na))
    (when line-mode
      (let ((lines records))
        (while lines
          (when (equal (car lines) "") (setcar lines nil))
          (setq lines (cdr lines)))))
    (when header
      (while (and records (null (car records)))
        (setq records (cdr records)))
      (when records
        (let ((found (nl-dataframe--csv-names
                      (if line-mode
                          (if quoted
                              (nl-dataframe--csv-line (car records) separator sep)
                            (split-string (car records) sep))
                        (car records)))))
          (when (and names (/= (length names) (length found)))
            (nl-dataframe--fail fn (length names) " names for " (length found) " columns"))
          (unless names (setq names found)))
        (setq records (cdr records))))
    (setq ncol (cond (names (length names))
                     (t (let ((first (cl-find-if #'identity records)))
                          (length (if (and line-mode first)
                                      (if quoted (nl-dataframe--csv-line first separator sep)
                                        (split-string first sep))
                                    first))))))
    (unless names
      (let (made)
        (dotimes (k ncol)
          (push (concat "column-" (number-to-string (1+ k))) made))
        (setq names (nreverse made))))
    (dolist (pair types)
      (unless (member (car pair) names)
        (nl-dataframe--fail fn "a type for unknown column "
                            (nl-dataframe--quote (car pair))))
      (unless (memq (cdr pair) nl-dataframe--all-types)
        (nl-dataframe--fail fn "unknown type " (cdr pair))))
    ;; A blank line is a missing value in a table of one column, else nothing.
    (unless (= ncol 1)
      (setq records (delq nil records)))
    (let* ((nrow (length records))
           (cols (make-vector ncol nil))
           (r 0))
      (dotimes (c ncol) (aset cols c (make-vector nrow nil)))
      (while records
        (let ((fields (if (and line-mode (car records))
                          (if quoted (nl-dataframe--csv-line (car records) separator sep)
                            (split-string (car records) sep))
                        (car records)))
              (c 0))
          (while fields
            (let ((field (car fields)))
              (unless (< c ncol)
                (nl-dataframe--fail fn "row " r " has more than " ncol " fields"))
              (aset (aref cols c) r
                    (cond ((consp field) (car field))
                          ((if missing (gethash field na)
                             (and (<= (length field) 3)
                                  (member field '("" "NaN" "nan")))) nil)
                          (t field))))
            (setq fields (cdr fields)
                  c (1+ c))))
        (setq records (cdr records)
              r (1+ r)))
      (let ((tv (make-vector ncol nil))
            (c 0))
        (dolist (name names)
          (let ((done (nl-dataframe--csv-column (aref cols c) (cdr (assoc name types))
                                                thousands name)))
            (aset tv c (car done))
            (aset cols c (cdr done)))
          (setq c (1+ c)))
        (nl-dataframe--build (nl-dataframe--check-names (vconcat names) fn) tv cols
                             nrow)))))

;;;; Encodings

(declare-function nl-charset-to-utf8 "nl-charset" (text name))

(defun nl-dataframe--decode (bytes encoding fn)
  "Return the text of BYTES in ENCODING, for FN; nil may mean invalid bytes.
Line ends stay as they are: a quoted field may hold CR LF.
A runtime may know cp932 but lack its character map; then the package
nl-charset does it, when it is installed."
  (condition-case err
      (decode-coding-string bytes (if (eq encoding 'cp932) 'cp932-unix 'utf-8-unix))
    (file-missing
     (if (require 'nl-charset nil t)
         (let ((utf8 (nl-charset-to-utf8 bytes "CP932")))
           (and utf8 (decode-coding-string utf8 'utf-8-unix)))
       (nl-dataframe--fail fn "this runtime lacks the character map of "
                           encoding "; install nl-charset")))))

(defun nl-dataframe--coding (encoding fn)
  "Check that ENCODING can be used here, for FN."
  (unless (memq encoding '(utf-8 cp932))
    (nl-dataframe--fail fn "unknown :encoding " encoding))
  (when (eq encoding 'cp932)
    (unless (and (fboundp 'decode-coding-string) (fboundp 'encode-coding-string)
                 (or (not (fboundp 'coding-system-p)) (coding-system-p 'cp932)))
      (nl-dataframe--fail fn "this runtime has no cp932 coding system")))
  encoding)

(defun nl-dataframe--file-bytes (file)
  "The bytes of FILE as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents-literally file))
    (buffer-string)))

(defun nl-dataframe-read-csv (file &rest options)
  "Read the CSV FILE into a frame.
OPTIONS: :types an alist of (NAME . TYPE); :names column names;
:header nil when the first record is data; :skip lines to leave out
before it; :missing further strings that mean missing; :encoding
utf-8 (default, with or without BOM) or cp932; :separator a character;
:thousands t to read 1,234 as a number.  Types are guessed as int,
float, date, bool or string; text with leading zeros, a leading + or
more than 15 digits stays text."
  (let* ((encoding (nl-dataframe--coding (or (plist-get options :encoding) 'utf-8)
                                         'nl-dataframe-read-csv))
         (bytes (nl-dataframe--file-bytes file))
         (rest nil))
    (when (and (eq encoding 'utf-8) (>= (length bytes) 3)
               (= (aref bytes 0) 239) (= (aref bytes 1) 187) (= (aref bytes 2) 191))
      (setq bytes (substring bytes 3)))
    (while options
      (unless (eq (car options) :encoding)
        (setq rest (append rest (list (car options) (cadr options)))))
      (setq options (cddr options)))
    (apply #'nl-dataframe--csv-frame (or (nl-dataframe--decode bytes encoding 'nl-dataframe-read-csv)
               (nl-dataframe--fail 'nl-dataframe-read-csv file " is not valid "
                                   encoding))
           rest)))

(defun nl-dataframe-read-csv-string (string &rest options)
  "Read the CSV text STRING into a frame; OPTIONS as `nl-dataframe-read-csv'."
  (when (and (> (length string) 0) (eq (aref string 0) #xfeff))
    (setq string (substring string 1)))
  (apply #'nl-dataframe--csv-frame string options))

;;;; Writing

(defun nl-dataframe--csv-field (text quote-re)
  "TEXT as a field, quoted when QUOTE-RE matches it."
  (if (string-match-p quote-re text)
      (concat "\"" (mapconcat #'identity (split-string text "\"") "\"\"") "\"")
    text))

(cl-defun nl-dataframe-csv-string (frame &key (separator ?,) (header t) (eol "\n"))
  "FRAME as CSV text.
A missing value is an empty field and the string \"\" is written as
\"\"."
  (let* ((quote-re (concat "\\`\\'\\|\"\\|\r\\|\n\\|\\`NaN\\'\\|\\`nan\\'\\|"
                           (regexp-quote (char-to-string separator))))
         (sep (char-to-string separator))
         (ncol (nl-dataframe-column-count frame))
         (nrow (if (= ncol 0) 0 (nl-dataframe-row-count frame)))
         (cols (nl-dataframe--cols frame))
         (types (nl-dataframe--types frame))
         (head (if (and header (> ncol 0)) 1 0))
         (lines (make-vector (+ head nrow) nil))
         (r 0))
    (when (= head 1)
      (aset lines 0 (mapconcat (lambda (name) (nl-dataframe--csv-field name quote-re))
                               (nl-dataframe--names frame) sep)))
    (while (< r nrow)
      (let ((c ncol)
            (fields nil))
        (while (> c 0)
          (setq c (1- c))
          (let ((x (aref (aref cols c) r))
                (type (aref types c)))
            (push (cond ((null x) "")
                        ((stringp x) (nl-dataframe--csv-field x quote-re))
                        ((eq type 'float) (nl-dataframe--text x type))
                        (t (nl-dataframe--csv-field (nl-dataframe--text x type) quote-re)))
                  fields)))
        (aset lines (+ head r) (mapconcat #'identity fields sep)))
      (setq r (1+ r)))
    (if (= (length lines) 0)
        ""
      (concat (mapconcat #'identity lines eol) eol))))

(cl-defun nl-dataframe-write-csv (frame file &key (separator ?,) (header t)
                                        (encoding 'utf-8) bom (eol "\n"))
  "Write FRAME to FILE as CSV, in ENCODING utf-8 or cp932.
BOM writes a byte order mark before UTF-8.  The file is replaced only
when it has been written completely."
  (let* ((fn 'nl-dataframe-write-csv)
         (encoding (nl-dataframe--coding encoding fn))
         (text (nl-dataframe-csv-string frame :separator separator :header header
                                        :eol eol))
         (bytes (encode-coding-string text encoding))
         (path (expand-file-name file))
         (tmp nil))
    (when (and (eq encoding 'cp932)
               (not (equal (nl-dataframe--decode bytes 'cp932 fn) text)))
      (nl-dataframe--fail fn "the frame has characters that cp932 cannot write"))
    (when (and bom (eq encoding 'utf-8))
      (setq bytes (concat (unibyte-string 239 187 191) bytes)))
    (setq tmp (make-temp-file
               (expand-file-name ".nl-dataframe-" (file-name-directory path))))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region bytes nil tmp nil 'silent))
          (set-file-modes tmp (if (file-exists-p path) (file-modes path) #o644))
          (rename-file tmp path t))
      (when (file-exists-p tmp) (delete-file tmp)))
    file))

(provide 'nl-dataframe-csv)
;;; nl-dataframe-csv.el ends here
