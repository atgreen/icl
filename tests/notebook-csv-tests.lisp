;;; tests/notebook-csv-tests.lisp --- Tests for the built-in CSV reader and
;;; starter chart in the backend ICL-SQL module (GitHub issue #47)
;;;
;;; SPDX-License-Identifier: MIT

(in-package #:icl-tests)

(def-suite notebook-csv-tests
  :description "Built-in CSV reader, its DuckDB-free fallback, and quick-chart"
  :in icl-tests)

(in-suite notebook-csv-tests)

;;; The ICL-SQL module normally runs in the inferior Lisp. It is plain CL plus
;;; UIOP, so load the embedded source into the test image to exercise it here.
(unless (find-package :icl-sql)
  (with-input-from-string (s icl::*icl-sql-adaptor-source*)
    (handler-bind ((warning #'muffle-warning))
      (load s))))

(defun %csv (text &rest args)
  (apply (find-symbol "PARSE-CSV" :icl-sql) text args))

(defmacro with-temp-csv ((path text) &body body)
  `(let ((,path (uiop:tmpize-pathname
                 (merge-pathnames "icl-csv-test.csv" (uiop:temporary-directory)))))
     (unwind-protect
          (progn (with-open-file (o ,path :direction :output :if-exists :supersede
                                          :external-format :utf-8)
                   (write-string ,text o))
                 ,@body)
       (ignore-errors (delete-file ,path)))))

(test csv-header-and-numbers
  "The header row names the columns; numeric columns become numbers."
  (let ((rows (%csv (format nil "name,age,score~%ann,31,9.5~%bob,42,-1e2~%"))))
    (is (= 2 (length rows)))
    (is (equal "ann" (getf (first rows) :name)))
    (is (eql 31 (getf (first rows) :age)))
    (is (= 9.5d0 (getf (first rows) :score)))
    (is (= -100 (getf (second rows) :score)))))

(test csv-quoted-fields
  "Quoted fields may hold commas, doubled quotes and newlines."
  (let ((rows (%csv (format nil "a,b~%\"x, y\",\"say \"\"hi\"\"\"~%\"line1~%line2\",z~%"))))
    (is (= 2 (length rows)))
    (is (equal "x, y" (getf (first rows) :a)))
    (is (equal "say \"hi\"" (getf (first rows) :b)))
    (is (equal (format nil "line1~%line2") (getf (second rows) :a)))
    (is (equal "z" (getf (second rows) :b)))))

(test csv-crlf-bom-and-no-final-newline
  "CRLF line ends, a UTF-8 BOM and a missing final newline are all accepted."
  (let ((rows (%csv (format nil "~Ca,b~C~C1,2~C~C3,4" (code-char #xFEFF)
                            #\Return #\Newline #\Return #\Newline))))
    (is (= 2 (length rows)))
    (is (eql 1 (getf (first rows) :a)))
    (is (eql 4 (getf (second rows) :b)))))

(test csv-empty-fields-and-short-rows
  "Empty fields read as NIL; a short row leaves its missing columns NIL."
  (let ((rows (%csv (format nil "a,b,c~%1,,3~%4~%"))))
    (is (null (getf (first rows) :b)))
    (is (eql 3 (getf (first rows) :c)))
    (is (eql 4 (getf (second rows) :a)))
    (is (null (getf (second rows) :c)))))

(test csv-mixed-column-stays-text
  "A column is numeric only when every non-empty value is a number."
  (let ((rows (%csv (format nil "zip,n~%02134,1~%N/A,2~%"))))
    (is (equal "02134" (getf (first rows) :zip)))
    (is (equal "N/A" (getf (second rows) :zip)))
    (is (eql 2 (getf (second rows) :n)))))

(test csv-never-evaluates-or-interns
  "Reader syntax in a field stays text: no #. evaluation, no symbol interning."
  (let* ((before (let ((n 0)) (do-symbols (s :icl-sql) (declare (ignore s)) (incf n)) n))
         (rows (%csv (format nil "x~%#.(error \"boom\")~%some-new-symbol-xyzzy~%1/2~%")))
         (after (let ((n 0)) (do-symbols (s :icl-sql) (declare (ignore s)) (incf n)) n)))
    (is (equal "#.(error \"boom\")" (getf (first rows) :x)))
    (is (equal "some-new-symbol-xyzzy" (getf (second rows) :x)))
    (is (equal "1/2" (getf (third rows) :x)))
    (is (= before after))
    (is (null (find-symbol "SOME-NEW-SYMBOL-XYZZY" :icl-sql)))))

(test csv-tsv-separator
  "A separator other than comma is supported (TSV)."
  (let ((rows (%csv (format nil "a~Cb~%1~C2~%" #\Tab #\Tab) :separator #\Tab)))
    (is (eql 2 (getf (first rows) :b)))))

(test csv-header-only-and-empty
  "A header-only file has no rows; an empty file has no rows."
  (is (null (%csv (format nil "a,b~%"))))
  (is (null (%csv ""))))

(test csv-read-source-without-duckdb
  "With no DuckDB and no Lisp-Stat, the plist and auto adaptors read a CSV with
   the built-in reader."
  (let ((dk (find-symbol "*DUCKDB-PROGRAM*" :icl-sql)))
    (is-true dk)
    (progv (list dk) (list "icl-test-no-such-duckdb")
      (with-temp-csv (p (format nil "k,v~%a,1~%b,2~%"))
        (dolist (name '("plist" "auto"))
          (let ((rows (funcall (find-symbol "READ-SOURCE" :icl-sql)
                               (funcall (find-symbol "FIND-ADAPTOR" :icl-sql) name)
                               p)))
            ;; AUTO may return a data-frame if Lisp-Stat is in this image; only
            ;; check the plist shape when it returned plists.
            (when (listp rows)
              (is (= 2 (length rows)))
              (is (eql 2 (getf (second rows) :v))))))))))

(test csv-read-file-tsv-by-extension
  "READ-CSV-FILE picks a tab separator for .tsv files."
  (let ((p (uiop:tmpize-pathname
            (merge-pathnames "icl-csv-test.tsv" (uiop:temporary-directory)))))
    (unwind-protect
         (progn (with-open-file (o p :direction :output :if-exists :supersede)
                  (format o "a~Cb~%x~C7~%" #\Tab #\Tab))
                (let ((rows (funcall (find-symbol "READ-CSV-FILE" :icl-sql) p)))
                  (is (eql 7 (getf (first rows) :b)))))
      (ignore-errors (delete-file p)))))

(test csv-missing-markers-are-opt-in
  "MISSING names strings that read as NIL, so a numeric column that uses the
   marker is typed as numbers. Without it the marker is ordinary text."
  (let ((rows (%csv (format nil "sex,mass~%male,3750~%NA,NA~%female,~%") :missing '("NA"))))
    (is (eql 3750 (getf (first rows) :mass)))
    (is (null (getf (second rows) :mass)))
    (is (null (getf (second rows) :sex)))
    (is (null (getf (third rows) :mass))))
  (let ((rows (%csv (format nil "sex,mass~%male,3750~%NA,NA~%"))))
    (is (equal "3750" (getf (first rows) :mass)))
    (is (equal "NA" (getf (second rows) :sex)))))

;;; ─── quick-chart ─────────────────────────────────────────────────────────────

(defun %chart (rows &rest options)
  (apply (find-symbol "QUICK-CHART" :icl-sql) rows options))

(test quick-chart-scatter-of-two-numeric-columns
  "Two numeric columns give a Vega-Lite scatter of the first against the second."
  (let ((spec (%chart '((:name "a" :x 1 :y 2.5d0) (:name "b" :x 3 :y 4)))))
    (is (stringp spec))
    (let ((h (com.inuoe.jzon:parse spec)))
      (is (search "vega-lite" (gethash "$schema" h)))
      (is (string= "point" (gethash "mark" h)))
      (is (string= "x" (gethash "field" (gethash "x" (gethash "encoding" h)))))
      (is (string= "y" (gethash "field" (gethash "y" (gethash "encoding" h)))))
      (is (= 2 (length (gethash "values" (gethash "data" h))))))))

(test quick-chart-bar-of-category-and-number
  "One text column and one numeric column give a bar chart."
  (let ((h (com.inuoe.jzon:parse (%chart '((:city "Oslo" :pop 700) (:city "Bergen" :pop 290))))))
    (is (string= "bar" (gethash "mark" h)))
    (is (string= "city" (gethash "field" (gethash "x" (gethash "encoding" h)))))))

(test quick-chart-escapes-strings
  "Strings with quotes, backslashes and control characters are valid JSON."
  (let ((h (com.inuoe.jzon:parse
            (%chart (list (list :label (format nil "a\"b\\c~Cd" #\Tab) :n 1))))))
    (is (string= (format nil "a\"b\\c~Cd" #\Tab)
                 (gethash "label" (aref (gethash "values" (gethash "data" h)) 0))))))

(test quick-chart-explains-when-no-numbers
  "With no numeric column there is nothing to plot: say so as a string."
  (let ((s (%chart '((:a "x") (:a "y")))))
    (is (stringp s))
    (is (null (search "vega-lite" s)))))

;;; ─── Missing values (GitHub issue #49) ───────────────────────────────────────
;;;
;;; Lisp-Stat marks a missing value with :NA, and the CSV reader gives NIL for
;;; an empty field. Either way the column must stay numeric.

(defmacro with-stub-data-frame ((df keys columns) &body body)
  "Run BODY with DF bound to a stand-in Lisp-Stat data-frame (KEYS and COLUMNS
are vectors). The stand-in DATA-FRAME package exists only during BODY, so no
other test sees a fake Lisp-Stat."
  `(progn
     (when (find-package "DATA-FRAME") (error "a real DATA-FRAME package is loaded"))
     (let ((pkg (make-package "DATA-FRAME" :use '(:cl))))
       (unwind-protect
            (let* ((class-name (intern "DATA-FRAME" pkg))
                   (keys-fn (intern "KEYS" pkg))
                   (cols-fn (intern "COLUMNS" pkg)))
              (eval `(defclass ,class-name () ((k :initarg :k :reader ,keys-fn)
                                               (c :initarg :c :reader ,cols-fn))))
              (let ((,df (make-instance class-name :k ,keys :c ,columns)))
                ,@body))
         (let ((class-name (find-symbol "DATA-FRAME" pkg)))
           (when class-name (setf (find-class class-name) nil)))
         (delete-package pkg)))))

(test df-rows-turn-na-into-nil
  "Rows read from a data-frame have NIL, not :NA, where a value is missing."
  (with-stub-data-frame (df #(:mpg :hp) (vector #(21.0d0 22.8d0 21.4d0) #(110 93 :na)))
    (let ((rows (funcall (find-symbol "%DF->ROWS" :icl-sql) df)))
      (is (= 3 (length rows)))
      (is (null (getf (third rows) :hp)))
      (is (eql 93 (getf (second rows) :hp))))))

(test quick-chart-plots-a-column-with-a-missing-value
  "A numeric column with a missing value is still plotted (mpg against hp)."
  (with-stub-data-frame (df #(:name :mpg :hp)
                            (vector #("A" "B" "C") #(21.0d0 22.8d0 21.4d0) #(110 93 :na)))
    (let ((h (com.inuoe.jzon:parse (%chart df))))
      (is (string= "point" (gethash "mark" h)))
      (is (string= "mpg" (gethash "field" (gethash "x" (gethash "encoding" h)))))
      (is (string= "hp" (gethash "field" (gethash "y" (gethash "encoding" h))))))))

;;; The grid gets its columns from the Arrow adapter, which needs cl-arrow.
(defun %ensure-arrow-adapter ()
  (unless (fboundp 'cl-user::icl-arrow-columns)
    (dolist (src (list icl::*cl-arrow-bundle-source* icl::*icl-arrow-adapter-source*))
      (with-input-from-string (s src)
        (handler-bind ((warning #'muffle-warning)) (load s))))))

(defun %arrow-type-name (specs column)
  "The Arrow type of COLUMN in SPECS, printed (e.g. \"#<int64>\")."
  (princ-to-string (second (find column specs :key #'first :test #'string-equal))))

(test arrow-df-column-with-na-stays-numeric
  (%ensure-arrow-adapter)
  (with-stub-data-frame (df #(:mpg :hp) (vector #(21.0d0 22.8d0 21.4d0) #(110 93 :na)))
    (let ((specs (cl-user::icl-arrow-columns df)))
      (is (search "int64" (%arrow-type-name specs "HP")))
      (is (search "double" (%arrow-type-name specs "MPG"))))))

(test arrow-plist-column-with-nil-stays-numeric
  "An empty CSV field (NIL in the row) is a null, not text."
  (%ensure-arrow-adapter)
  (let ((specs (cl-user::icl-arrow-columns
                '((:mpg 21.0d0 :hp 110) (:mpg 22.8d0 :hp 93) (:mpg 21.4d0 :hp nil)))))
    (is (search "int64" (%arrow-type-name specs "HP")))))
(defun %enc (h name) (gethash name (gethash "encoding" h)))

(test quick-chart-chosen-columns-and-colour
  "X, Y, MARK and COLOR choose the chart; a numeric X is quantitative."
  (let ((h (com.inuoe.jzon:parse
            (%chart '((:species "Adelie" :flipper 181 :mass 3750 :year 2007)
                      (:species "Gentoo" :flipper 217 :mass 5000 :year 2008))
                    :x :flipper :y :mass :color :species :title "T"))))
    (is (string= "T" (gethash "title" h)))
    (is (string= "point" (gethash "type" (gethash "mark" h))))
    (is (string= "flipper" (gethash "field" (%enc h "x"))))
    (is (string= "quantitative" (gethash "type" (%enc h "x"))))
    (is (string= "mass" (gethash "field" (%enc h "y"))))
    (is (string= "species" (gethash "field" (%enc h "color"))))))

(test quick-chart-text-x-keeps-data-order-and-groups-bars
  "A text X is a bar chart in data order; with a colour the bars sit side by side."
  (let ((h (com.inuoe.jzon:parse
            (%chart '((:month "Jan" :sex "f" :n 1) (:month "Feb" :sex "m" :n 2))
                    :x :month :y :n :color :sex))))
    (is (string= "bar" (gethash "type" (gethash "mark" h))))
    (is (string= "nominal" (gethash "type" (%enc h "x"))))
    (multiple-value-bind (sort present) (gethash "sort" (%enc h "x"))
      (is-true present)
      (is (eq 'null sort)))
    (is (string= "sex" (gethash "field" (%enc h "xOffset")))))
  ;; The automatic bar chart keeps data order too.
  (let ((h (com.inuoe.jzon:parse (%chart '((:month "Jan" :n 1) (:month "Feb" :n 2))))))
    (is-true (nth-value 1 (gethash "sort" (%enc h "x"))))))

(test quick-chart-x-alone-counts-rows
  "With X and no Y the chart counts rows; :BIN makes a histogram."
  (let ((h (com.inuoe.jzon:parse
            (%chart '((:age 22) (:age 38) (:age 4)) :x :age :mark "bar" :bin t))))
    (is (string= "count" (gethash "aggregate" (%enc h "y"))))
    (is (eq t (gethash "bin" (%enc h "x"))))))

(test quick-chart-scales-size-and-tooltip
  "LOG-X, domains, SIZE and TOOLTIP reach the spec."
  (let ((h (com.inuoe.jzon:parse
            (%chart '((:country "A" :gdp 500.5d0 :life 40 :pop 10)
                      (:country "B" :gdp 30000 :life 80 :pop 90))
                    :x :gdp :y :life :size :pop :mark :circle :log-x t
                    :x-domain '(200 120000) :y-domain '(20 90)
                    :tooltip '(:country :pop) :width 620))))
    (is (string= "circle" (gethash "type" (gethash "mark" h))))
    (is (= 620 (gethash "width" h)))
    (is (string= "log" (gethash "type" (gethash "scale" (%enc h "x")))))
    (is (equalp #(200 120000) (gethash "domain" (gethash "scale" (%enc h "x")))))
    (is (equalp #(20 90) (gethash "domain" (gethash "scale" (%enc h "y")))))
    (is (string= "pop" (gethash "field" (%enc h "size"))))
    (is (null (%enc h "order")))
    (is (= 2 (length (%enc h "tooltip"))))))

(test quick-chart-order-draws-a-path
  "ORDER gives the drawing order of a line, for paths that double back."
  (let ((h (com.inuoe.jzon:parse
            (%chart '((:t 0 :x 1 :z 2) (:t 1 :x 0 :z 3)) :mark "line" :x :x :y :z :order :t))))
    (is (string= "line" (gethash "type" (gethash "mark" h))))
    (is (string= "t" (gethash "field" (%enc h "order"))))))
