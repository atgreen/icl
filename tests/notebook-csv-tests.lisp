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

;;; ─── quick-chart ─────────────────────────────────────────────────────────────

(defun %chart (rows) (funcall (find-symbol "QUICK-CHART" :icl-sql) rows))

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
