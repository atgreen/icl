;;; icl-sql-adaptors.lisp --- Backend ,sql result-adaptor protocol.
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; This module is injected into the inferior Lisp (like the cl-arrow adapter).
;;; It defines the ICL-SQL adaptor protocol: an adaptor turns the result of a
;;; DuckDB query — a list of plists — into a table object (a Lisp-Stat
;;; data-frame, a vellum table, a list of plists, or something you define), and
;;; knows how to turn that object back into rows (for the terminal table) and how
;;; to read a data file directly (for `--notebook data.csv').
;;;
;;; The frontend never manipulates these objects; it calls ICL-SQL:RUN /
;;; ICL-SQL:READ-SOURCE / ICL-SQL:RESULT->ROWS by name and marshals the printed
;;; result back. Neither Lisp-Stat nor vellum is required — each adaptor probes
;;; for its library at run time and falls back to plists when it is absent.

(cl:defpackage #:icl-sql
  (:use #:cl)
  (:export #:adaptor #:adaptor-name
           #:auto-adaptor #:df-adaptor #:vellum-adaptor #:plist-adaptor
           #:build-result #:result->rows #:read-source
           #:*adaptors* #:register-adaptor #:find-adaptor #:list-adaptors
           #:run #:define-simple-adaptor
           #:parse-csv #:read-csv-file #:quick-chart #:*duckdb-program*))

(cl:in-package #:icl-sql)

;;; ─── Protocol ────────────────────────────────────────────────────────────────

(defclass adaptor ()
  ((name :initarg :name :reader adaptor-name :initform "?"))
  (:documentation "Base class for ,sql result adaptors."))

(defgeneric build-result (adaptor rows)
  (:documentation "Turn ROWS (a list of plists) into ADAPTOR's table object."))

(defgeneric result->rows (adaptor result)
  (:documentation "Turn RESULT (an object ADAPTOR produced) back into a list of
plists, for the terminal's text table."))

(defgeneric read-source (adaptor path &key format)
  (:documentation "Read the data file at PATH into ADAPTOR's table object.
FORMAT defaults to :csv."))

;;; ─── Registry ────────────────────────────────────────────────────────────────

(defvar *adaptors* (make-hash-table :test 'equal)
  "Registry of adaptor instances, keyed by lowercase name.")

(defun register-adaptor (name instance)
  "Register adaptor INSTANCE under NAME (case-insensitive)."
  (setf (gethash (string-downcase (string name)) *adaptors*) instance)
  (string-downcase (string name)))

(defun find-adaptor (name)
  "The adaptor instance named NAME (case-insensitive), or NIL."
  (and name (gethash (string-downcase (string name)) *adaptors*)))

(defun list-adaptors ()
  "Sorted names of the registered adaptors."
  (sort (loop for k being the hash-keys of *adaptors* collect k) #'string<))

;;; ─── Shared helpers ──────────────────────────────────────────────────────────

(defun %keys (rows)
  "Column keys of a list of plists (from the first row)."
  (loop for (k v) on (first rows) by #'cddr collect k))

(defun %row-values (row keys) (mapcar (lambda (k) (getf row k)) keys))

(defun %split-csv-line (line)
  "Split one line of DuckDB CSV output into fields (handles quoting)."
  (let ((fields '()) (buf (make-string-output-stream)) (inq nil)
        (i 0) (n (length line)))
    (loop while (< i n) for c = (char line i) do
      (cond (inq (cond ((char= c #\")
                        (if (and (< (1+ i) n) (char= (char line (1+ i)) #\"))
                            (progn (write-char #\" buf) (incf i))
                            (setf inq nil)))
                       (t (write-char c buf))))
            ((char= c #\") (setf inq t))
            ((char= c #\,) (push (get-output-stream-string buf) fields))
            (t (write-char c buf)))
      (incf i))
    (push (get-output-stream-string buf) fields)
    (nreverse fields)))

(defun %coerce-val (s)
  "Coerce a CSV field string: empty -> NIL, a real number -> that number, else S."
  (if (zerop (length s)) nil
      (let ((*read-eval* nil))
        (multiple-value-bind (v pos) (ignore-errors (read-from-string s nil nil))
          (if (and (realp v) (eql pos (length s))) v s)))))

(defun %csv->rows (csv)
  "Parse DuckDB -csv output text CSV into a list of plists."
  (let* ((lines (remove-if (lambda (l) (zerop (length l)))
                           (uiop:split-string
                            (string-right-trim '(#\Newline #\Return) csv)
                            :separator (string #\Newline))))
         (cols (and lines (mapcar (lambda (c) (intern (string-upcase c) :keyword))
                                  (%split-csv-line (first lines))))))
    (mapcar (lambda (line)
              (loop for k in cols for v in (%split-csv-line line)
                    append (list k (%coerce-val v))))
            (rest lines))))

(defvar *duckdb-program* "duckdb"
  "The DuckDB CLI program. When it cannot be run, data files are read with the
built-in CSV reader instead.")

(defun %duckdb-available-p ()
  "T when *DUCKDB-PROGRAM* can be run."
  (handler-case
      (progn (uiop:run-program (list *duckdb-program* "--version")
                               :output nil :error-output nil)
             t)
    (error () nil)))

(defun %duckdb (script)
  "Run SCRIPT through the DuckDB CLI, returning its CSV output (signals on error)."
  (multiple-value-bind (out err code)
      ;; -nullvalue '': print SQL NULL as an empty field, which reads as NIL.
      ;; The CLI's default is the text NULL, which came back as a string.
      (uiop:run-program (list *duckdb-program* "-csv" "-nullvalue" "" "-c" script)
                        :output :string :error-output :string :ignore-error-status t)
    (unless (eql code 0)
      (error "duckdb: ~A" (string-trim '(#\Newline #\Space) (or err ""))))
    out))

(defun %session-df-views (names)
  "SQL that exposes each session data-frame among NAMES as a DuckDB view (by
exporting it to a temp CSV). Returns a string (possibly empty)."
  (with-output-to-string (s)
    (dolist (nm names)
      (let ((sym (ignore-errors (find-symbol (string-upcase nm)))))
        (when (and sym (boundp sym) (find-package :data-frame)
                   (ignore-errors
                    (typep (symbol-value sym) (find-symbol "DATA-FRAME" :data-frame))))
          (let ((p (format nil "/tmp/icl-sql-~A.csv" nm))
                (w (and (find-package :lisp-stat)
                        (find-symbol "WRITE-CSV" :lisp-stat))))
            (when (and w (fboundp w)
                       (ignore-errors (funcall w (symbol-value sym) p) t))
              (format s "CREATE OR REPLACE VIEW ~A AS SELECT * FROM read_csv_auto('~A');~%"
                      nm p))))))))

;;; ─── Built-in CSV reader (no DuckDB, no Lisp-Stat) ──────────────────────────
;;;
;;; Enough of RFC 4180 for real-world files: a header row, quoted fields that
;;; hold separators, doubled quotes and newlines, CRLF line ends, a UTF-8 BOM and
;;; empty fields. A column becomes numeric only when every non-empty value in it
;;; is a number. Numbers are recognised by their characters before the Lisp
;;; reader sees them, so a field can never evaluate (#.) or intern a symbol.

(defun %split-csv-records (text separator)
  "Split TEXT into a list of records, each a list of field strings."
  (let ((records '()) (fields '()) (buf (make-string-output-stream))
        (inq nil) (field-started nil) (at-start t) (i 0) (n (length text)))
    (flet ((end-field ()
             (push (get-output-stream-string buf) fields)
             (setf at-start t))
           (end-record ()
             ;; A blank line (one empty field, never quoted) is not a record.
             (unless (and (null (rest fields)) (equal (first fields) "")
                          (not field-started))
               (push (nreverse fields) records))
             (setf fields '() field-started nil)))
      (loop while (< i n)
            for c = (char text i) do
              (cond
                (inq (if (char= c #\")
                         (if (and (< (1+ i) n) (char= (char text (1+ i)) #\"))
                             (progn (write-char #\" buf) (incf i))
                             (setf inq nil))
                         (write-char c buf)))
                ;; A quote opens a quoted field only at the field's start; inside
                ;; an unquoted field it is an ordinary character.
                ((and (char= c #\") at-start)
                 (setf inq t field-started t at-start nil))
                ((char= c separator) (end-field))
                ((char= c #\Return)
                 (when (and (< (1+ i) n) (char= (char text (1+ i)) #\Newline)) (incf i))
                 (end-field) (end-record))
                ((char= c #\Newline) (end-field) (end-record))
                (t (write-char c buf) (setf at-start nil)))
              (incf i))
      ;; Last record when the text does not end with a newline.
      (let ((tail (get-output-stream-string buf)))
        (when (or fields (plusp (length tail)) field-started)
          (push tail fields)
          (push (nreverse fields) records))))
    (nreverse records)))

(defun %number-syntax-p (s)
  "Classify S: :INTEGER, :FLOAT, or NIL when it is not plain decimal number text."
  (let ((i 0) (n (length s)) (int-digits 0) (frac-digits 0) (dot nil) (expo nil))
    (when (and (< i n) (find (char s i) "+-")) (incf i))
    (loop while (and (< i n) (digit-char-p (char s i))) do (incf i) (incf int-digits))
    (when (and (< i n) (char= (char s i) #\.))
      (setf dot t) (incf i)
      (loop while (and (< i n) (digit-char-p (char s i))) do (incf i) (incf frac-digits)))
    (when (zerop (+ int-digits frac-digits)) (return-from %number-syntax-p nil))
    (when (and (< i n) (char-equal (char s i) #\e))
      (setf expo t) (incf i)
      (when (and (< i n) (find (char s i) "+-")) (incf i))
      (let ((start i))
        (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
        (when (= i start) (return-from %number-syntax-p nil))))
    (and (= i n) (if (or dot expo) :float :integer))))

(defun %parse-number-text (s)
  "The number S denotes. S must already satisfy %NUMBER-SYNTAX-P."
  (ecase (%number-syntax-p s)
    (:integer (parse-integer s))
    (:float (let ((*read-eval* nil)
                  (*read-default-float-format* 'double-float)
                  (*read-base* 10))
              ;; Normalise to digits on both sides of the point so the reader
              ;; reads a float ("1." alone would read as an integer).
              (let* ((e (position-if (lambda (c) (char-equal c #\e)) s))
                     (mant (subseq s 0 (or e (length s))))
                     (exp (if e (subseq s e) ""))
                     (dot (position #\. mant)))
                (when (null dot) (setf mant (concatenate 'string mant ".0")))
                (when (and dot (= dot (1- (length mant)))) (setf mant (concatenate 'string mant "0")))
                (let ((sign-end (if (and (plusp (length mant)) (find (char mant 0) "+-")) 1 0)))
                  (when (char= (char mant sign-end) #\.)
                    (setf mant (concatenate 'string (subseq mant 0 sign-end) "0" (subseq mant sign-end)))))
                (let ((v (read-from-string (substitute #\d #\e (string-downcase (concatenate 'string mant exp))))))
                  (coerce v 'double-float)))))))

(defun %column-key (name index seen)
  "A keyword for header NAME (column INDEX), unique among the keys in SEEN."
  (let* ((base (string-upcase (string-trim '(#\Space #\Tab) name)))
         (base (if (zerop (length base)) (format nil "COLUMN-~D" (1+ index)) base))
         (key base))
    (loop for k from 2 while (gethash key seen)
          do (setf key (format nil "~A-~D" base k)))
    (setf (gethash key seen) t)
    (intern key :keyword)))

(defun parse-csv (text &key (separator #\,) missing)
  "Parse CSV TEXT (the first record is the header) into a list of plists, one
per row, keyed by keywords made from the header names. An empty field reads as
NIL. MISSING is a list of further strings that mean \"no value\", such as
(\"NA\"); a field equal to one of them also reads as NIL, so a numeric column
that uses the marker is still read as numbers."
  (let* ((text (if (and (plusp (length text)) (char= (char text 0) (code-char #xFEFF)))
                   (subseq text 1) text))
         (records (%split-csv-records text separator)))
    (when records
      (let* ((seen (make-hash-table :test 'equal))
             (keys (loop for h in (first records) for i from 0
                         collect (%column-key h i seen)))
             (ncols (length keys))
             (rows (mapcar (lambda (r)
                             (let ((v (make-array ncols :initial-element nil)))
                               (loop for f in r for i from 0 below ncols
                                     do (setf (aref v i)
                                              (if (or (zerop (length f))
                                                      (member f missing :test #'string=))
                                                  nil
                                                  f)))
                               v))
                           (rest records))))
        ;; Type each column: numeric only if every non-empty value is a number.
        (dotimes (j ncols)
          (when (and (some (lambda (v) (aref v j)) rows)
                     (every (lambda (v) (let ((f (aref v j))) (or (null f) (%number-syntax-p f))))
                            rows))
            (dolist (v rows)
              (when (aref v j) (setf (aref v j) (%parse-number-text (aref v j)))))))
        (mapcar (lambda (v) (loop for k in keys for j from 0 append (list k (aref v j))))
                rows)))))

(defun read-csv-file (path &key separator missing)
  "Read the CSV (or, by extension, TSV) file at PATH into a list of plists with
the built-in reader. SEPARATOR overrides the one chosen from the extension.
MISSING lists strings that mean \"no value\", as for PARSE-CSV."
  (let ((sep (or separator
                 (if (string-equal (or (pathname-type (pathname path)) "") "tsv") #\Tab #\,))))
    (parse-csv (uiop:read-file-string path :external-format :utf-8)
               :separator sep :missing missing)))

;;; ─── Library bridges (all optional, probed at run time) ──────────────────────

(defun %make-df (rows)
  "A Lisp-Stat data-frame from ROWS, or NIL if the data-frame system is absent."
  (let ((f (and rows (find-package "DATA-FRAME") (find-symbol "MAKE-DF" "DATA-FRAME"))))
    (when (and f (fboundp f))
      (let ((keys (%keys rows)))
        (funcall f keys (mapcar (lambda (k) (map 'vector (lambda (r) (getf r k)) rows)) keys))))))

(defun %df-p (x)
  (let ((c (and (find-package "DATA-FRAME") (find-symbol "DATA-FRAME" "DATA-FRAME"))))
    (and c (find-class c nil) (typep x (find-class c nil)))))

(defun %df->rows (df)
  (let* ((keys (coerce (funcall (find-symbol "KEYS" "DATA-FRAME") df) 'list))
         (cols (coerce (funcall (find-symbol "COLUMNS" "DATA-FRAME") df) 'list))
         (n (if cols (length (elt cols 0)) 0)))
    (loop for i below n
          ;; Lisp-Stat's missing value is :NA. A row has NIL there.
          collect (loop for k in keys for col in cols for v = (elt col i)
                        append (list k (if (eq v :na) nil v))))))

(defun %make-vellum (rows)
  "A vellum table from ROWS, or NIL if vellum is absent."
  (let ((f (and rows (find-package "VELLUM") (find-symbol "TO-TABLE" "VELLUM"))))
    (when (and f (fboundp f))
      (let ((keys (%keys rows)))
        (funcall f (mapcar (lambda (r) (%row-values r keys)) rows) :columns keys)))))

(defun %vellum-p (x)
  (let ((c (and (find-package "VELLUM.TABLE") (find-symbol "STANDARD-TABLE" "VELLUM.TABLE"))))
    (and c (find-class c nil) (typep x (find-class c nil)))))

(defun %vellum->rows (tbl)
  (let* ((names (funcall (find-symbol "COLUMN-NAMES" "VELLUM") tbl))
         (nc (length names))
         (nr (funcall (find-symbol "ROW-COUNT" "VELLUM") tbl))
         (at (find-symbol "AT" "VELLUM")))
    (loop for i below nr
          collect (loop for j below nc for nm in names
                        append (list (intern (string-upcase (princ-to-string nm)) :keyword)
                                     (funcall at tbl i j))))))

(defun %read-csv-plists (path)
  "Read a CSV file at PATH into a list of plists: through DuckDB when it is
installed (better type detection), else with the built-in reader."
  (if (%duckdb-available-p)
      (%csv->rows (%duckdb (format nil "SELECT * FROM read_csv_auto('~A');"
                                   (namestring path))))
      (read-csv-file path)))

;;; ─── Built-in adaptors ───────────────────────────────────────────────────────

(defclass plist-adaptor (adaptor) ())
(defmethod build-result ((a plist-adaptor) rows) rows)
(defmethod result->rows ((a plist-adaptor) result) result)
(defmethod read-source ((a plist-adaptor) path &key (format :csv))
  (declare (ignore format))
  (%read-csv-plists path))

(defclass df-adaptor (adaptor) ())
(defmethod build-result ((a df-adaptor) rows) (or (%make-df rows) rows))
(defmethod result->rows ((a df-adaptor) result)
  (if (%df-p result) (%df->rows result) result))
(defmethod read-source ((a df-adaptor) path &key (format :csv))
  (declare (ignore format))
  ;; Prefer Lisp-Stat's typed reader; otherwise read to plists and build a df.
  (let ((f (and (find-package "LISP-STAT") (find-symbol "READ-CSV" "LISP-STAT"))))
    (or (and f (fboundp f) (ignore-errors (funcall f path)))
        (%make-df (%read-csv-plists path))
        (%read-csv-plists path))))

(defclass vellum-adaptor (adaptor) ())
(defmethod build-result ((a vellum-adaptor) rows) (or (%make-vellum rows) rows))
(defmethod result->rows ((a vellum-adaptor) result)
  (if (%vellum-p result) (%vellum->rows result) result))
(defmethod read-source ((a vellum-adaptor) path &key (format :csv))
  (declare (ignore format))
  ;; Read to plists via DuckDB, then build a vellum table (reliable across
  ;; vellum versions; avoids vellum:copy-from's format-specific arglist).
  (or (%make-vellum (%read-csv-plists path)) (%read-csv-plists path)))

;; AUTO: data-frame if Lisp-Stat is loaded, else vellum if vellum is loaded, else
;; plists. RESULT->ROWS detects which of the three it actually got.
(defclass auto-adaptor (adaptor) ())
(defmethod build-result ((a auto-adaptor) rows)
  (or (%make-df rows) (%make-vellum rows) rows))
(defmethod result->rows ((a auto-adaptor) result)
  (cond ((%df-p result) (%df->rows result))
        ((%vellum-p result) (%vellum->rows result))
        (t result)))
(defmethod read-source ((a auto-adaptor) path &key (format :csv))
  (declare (ignore format))
  (cond ((and (find-package "DATA-FRAME") (find-symbol "MAKE-DF" "DATA-FRAME"))
         (read-source (or (find-adaptor "df") (make-instance 'df-adaptor)) path))
        ((and (find-package "VELLUM") (find-symbol "TO-TABLE" "VELLUM"))
         (read-source (or (find-adaptor "vellum") (make-instance 'vellum-adaptor)) path))
        (t (%read-csv-plists path))))

(register-adaptor "plist"  (make-instance 'plist-adaptor  :name "plist"))
(register-adaptor "df"     (make-instance 'df-adaptor     :name "df"))
(register-adaptor "vellum" (make-instance 'vellum-adaptor :name "vellum"))
(register-adaptor "auto"   (make-instance 'auto-adaptor   :name "auto"))

;;; ─── Convenience for user-defined adaptors ───────────────────────────────────

(defmacro define-simple-adaptor (name (rows-var) &body build-body)
  "Define and register an adaptor NAME whose BUILD-RESULT evaluates BUILD-BODY
with ROWS-VAR bound to the result rows (a list of plists). RESULT->ROWS and
READ-SOURCE fall back to plists unless you specialize them yourself."
  (let ((class (intern (format nil "~:@(~A~)-ADAPTOR" name))))
    `(progn
       (defclass ,class (adaptor) ())
       (defmethod build-result ((a ,class) ,rows-var) ,@build-body)
       (defmethod result->rows ((a ,class) result)
         (if (listp result) result (call-next-method)))
       (register-adaptor ,(string-downcase (string name))
                         (make-instance ',class :name ,(string-downcase (string name)))))))

(defmethod result->rows ((a adaptor) result)
  "Fallback: assume RESULT is already a list of plists."
  result)

;;; ─── Entry point used by the ICL frontend ────────────────────────────────────

(defun run (prologue query names adaptor-name)
  "Run QUERY through DuckDB (with any source-attach PROLOGUE and session
data-frame views for NAMES) and return the result via the named adaptor."
  (let* ((script (with-output-to-string (s)
                   (write-string (or prologue "") s)
                   (write-string (%session-df-views names) s)
                   (write-string query s)
                   (unless (and (plusp (length query))
                                (char= (char query (1- (length query))) #\;))
                     (write-char #\; s))))
         (rows (%csv->rows (%duckdb script)))
         (adaptor (or (find-adaptor (or adaptor-name "auto"))
                      (find-adaptor "auto"))))
    (build-result adaptor rows)))

;;; ─── quick-chart: a first look at a table ────────────────────────────────────

(defun %json-string (s out)
  (write-char #\" out)
  (loop for c across s
        do (case c
             (#\" (write-string "\\\"" out))
             (#\\ (write-string "\\\\" out))
             (#\Newline (write-string "\\n" out))
             (#\Return (write-string "\\r" out))
             (#\Tab (write-string "\\t" out))
             (t (if (< (char-code c) 32)
                    (format out "\\u~4,'0X" (char-code c))
                    (write-char c out)))))
  (write-char #\" out))

(defun %json-value (v out)
  (cond ((null v) (write-string "null" out))
        ((integerp v) (format out "~D" v))
        ((realp v)
         (let ((d (ignore-errors (coerce v 'double-float))))
           (if (and d (= d d) (< (abs d) most-positive-double-float))
               (let ((*read-default-float-format* 'double-float))
                 (write-string (substitute #\e #\d (prin1-to-string d)) out))
               (write-string "null" out))))
        ((stringp v) (%json-string v out))
        ((eq v t) (write-string "true" out))
        (t (%json-string (princ-to-string v) out))))

(defun %field-name (key) (string-downcase (string key)))

(defun %json (v) (with-output-to-string (out) (%json-value v out)))

(defun %json-object (&rest keys-and-values)
  "A JSON object from alternating keys and values. Each value is JSON text
already; a NIL value leaves its key out."
  (format nil "{~{~A:~A~^,~}}"
          (loop for (k v) on keys-and-values by #'cddr
                when v collect (%json k) and collect v)))

(defun %numeric-column-p (rows key)
  (and (some (lambda (r) (getf r key)) rows)
       (every (lambda (r) (let ((v (getf r key))) (or (null v) (realp v)))) rows)))

(defun %chart-word (x) (and x (string-downcase (string x))))

(defun quick-chart (table &key (max-rows 5000) mark x y color size order tooltip title
                               bin log-x x-domain y-domain x-type
                               (width "container") (height "container"))
  "A Vega-Lite chart (a JSON string) of TABLE — a list of plists or anything the
auto adaptor turns into rows.

With no options it picks a first look: two numeric columns give a scatter plot;
a text column and a numeric column give a bar chart; one numeric column gives a
bar per row. With no numeric column, it returns a short explanation instead.

Options choose the chart. X and Y name columns (keywords). With X alone, Y is
the count of rows (add :BIN T for a histogram). MARK is \"point\", \"bar\",
\"line\", \"circle\" and so on; it defaults to \"bar\" for a text X and
\"point\" otherwise. COLOR and SIZE name columns to colour and size by; a bar
chart with a text X and a COLOR draws the bars side by side. TOOLTIP is a list
of columns to show on hover. ORDER names a column that gives the drawing order
of a line's points (a path that doubles back, rather than one sorted by X).
X-TYPE overrides the X axis type (\"ordinal\" suits
years). LOG-X, X-DOMAIN and Y-DOMAIN set the scales. Text categories keep the
order they have in the data. WIDTH and HEIGHT are pixels, or \"container\"."
  (let* ((rows (if (listp table) table
                   (result->rows (or (find-adaptor "auto") (make-instance 'auto-adaptor)) table)))
         (rows (subseq rows 0 (min max-rows (length rows))))
         (keys (%keys rows))
         (numeric (remove-if-not (lambda (k) (%numeric-column-p rows k)) keys))
         (text (find-if (lambda (k) (and (not (member k numeric))
                                         (some (lambda (r) (stringp (getf r k))) rows)))
                        keys))
         (count-rows (and x (null y))))
    ;; No X: choose the columns, as a first look at the table.
    (unless x
      (when (null numeric)
        (return-from quick-chart "quick-chart: no numeric column to plot."))
      (cond ((second numeric) (setf x (first numeric) y (second numeric)))
            (text (setf x text y (first numeric)))
            (t (setf x :row y (first numeric) x-type (or x-type "ordinal")))))
    (let* ((x-type (or (%chart-word x-type)
                       (if (%numeric-column-p rows x) "quantitative" "nominal")))
           (nominal (string= x-type "nominal"))
           (quantitative (string= x-type "quantitative"))
           (mark (or (%chart-word mark) (if quantitative "point" "bar")))
           (bar (string= mark "bar")))
      (flet ((field (key) (%json (%field-name key)))
             (domain (d) (and d (format nil "[~{~A~^,~}]" (mapcar #'%json d)))))
        (%json-object
         "$schema" (%json "https://vega.github.io/schema/vega-lite/v5.json")
         "title" (and title (%json title))
         "width" (%json width)
         "height" (%json height)
         "mark" (if (or color size order tooltip title)
                    (%json-object "type" (%json mark) "tooltip" "true")
                    (%json mark))
         "encoding"
         (%json-object
          "x" (%json-object
               "field" (field x) "type" (%json x-type)
               ;; Keep categories in data order, not alphabetical.
               "sort" (and nominal "null")
               "bin" (and bin "true")
               "scale" (and quantitative (not bin) (or log-x x-domain (not bar))
                            (%json-object "type" (and log-x (%json "log"))
                                          "domain" (domain x-domain)
                                          "zero" (and (not bar) "false"))))
          "y" (if count-rows
                  (%json-object "aggregate" (%json "count") "type" (%json "quantitative"))
                  (%json-object
                   "field" (field y) "type" (%json "quantitative")
                   "scale" (and (or y-domain (not bar))
                                (%json-object "domain" (domain y-domain)
                                              "zero" (and (not bar) "false")))))
          "color" (and color (%json-object "field" (field color) "type" (%json "nominal")))
          ;; Side-by-side bars when a bar chart is split by colour.
          "xOffset" (and color nominal bar (%json-object "field" (field color)))
          "size" (and size (%json-object "field" (field size)
                                         "type" (%json "quantitative")
                                         "scale" (%json-object "range" "[20,1500]")
                                         "legend" "null"))
          "order" (and order (%json-object "field" (field order)
                                           "type" (%json "quantitative")))
          "tooltip" (and tooltip
                         (format nil "[~{~A~^,~}]"
                                 (mapcar (lambda (k) (%json-object "field" (field k)))
                                         tooltip))))
         "data"
         (%json-object
          "values"
          (with-output-to-string (out)
            (write-char #\[ out)
            (loop for r in rows for i from 1 for first = t then nil
                  do (unless first (write-char #\, out))
                     (write-char #\{ out)
                     (when (eq x :row) (format out "\"row\":~D," i))
                     (loop for (k v) on r by #'cddr for kf = t then nil
                           do (unless kf (write-char #\, out))
                              (%json-string (%field-name k) out)
                              (write-char #\: out)
                              (%json-value v out))
                     (write-char #\} out))
            (write-char #\] out))))))))
