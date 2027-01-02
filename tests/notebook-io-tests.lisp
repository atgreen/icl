;;; tests/notebook-io-tests.lisp --- Notebook saving, opening and uploading
;;; (GitHub issue #47)
;;;
;;; SPDX-License-Identifier: MIT

(in-package #:icl-tests)

(def-suite notebook-io-tests
  :description "Saving outputs, the save ack, default paths, open dispatch,
uploads, file listing and URL preview for notebooks"
  :in icl-tests)

(in-suite notebook-io-tests)

(defun %tmp-dir ()
  "A fresh, empty temporary directory."
  (let ((d (uiop:ensure-directory-pathname
            (merge-pathnames (format nil "icl-nbio-~36R/" (random (expt 36 8)))
                             (uiop:temporary-directory)))))
    (ensure-directories-exist d)
    d))

(defmacro with-tmp-dir ((var) &body body)
  `(let ((,var (%tmp-dir)))
     (unwind-protect (progn ,@body)
       (ignore-errors (uiop:delete-directory-tree ,var :validate t)))))

(defun %write-file (path text)
  (with-open-file (o path :direction :output :if-exists :supersede)
    (write-string text o))
  path)

(defun %wire-roundtrip (output)
  "OUTPUT -> wire hash -> JSON text -> parsed JSON -> output."
  (icl::notebook-wire->output
   (com.inuoe.jzon:parse (com.inuoe.jzon:stringify (icl::notebook-output->wire output)))))

;;; ─── Wire <-> output ─────────────────────────────────────────────────────────

(test wire-roundtrip-text-kinds
  "Text outputs survive the browser round trip unchanged."
  (dolist (kind '(:value :stdout :error :markdown :html :svg :vega-lite :mermaid
                  :json :image :arrow))
    (let ((o (icl::make-cell-output kind "payload text")))
      (is (equal o (%wire-roundtrip o)) "kind ~S" kind))))

(test wire-roundtrip-table
  (let ((o (icl::make-cell-output :table '(:columns ("a" "b") :rows ((1 "x") (2 "y"))))))
    (is (equal o (%wire-roundtrip o)))))

(test wire-roundtrip-hash-table
  (let ((o (icl::make-cell-output :hash-table '(:count 2 :entries (("k" "v") ("k2" "v2"))))))
    (is (equal o (%wire-roundtrip o)))))

(test wire-roundtrip-widget
  (let* ((o (icl::make-cell-output :widget '(:control "dropdown" :symbol "X"
                                             :value "a" :choices ("a" "b"))))
         (back (%wire-roundtrip o)))
    (is (eq :widget (icl::cell-output-kind back)))
    (is (equal "dropdown" (getf (icl::cell-output-payload back) :control)))
    (is (equal '("a" "b") (getf (icl::cell-output-payload back) :choices)))))

(test wire-rejects-unknown-and-malformed
  "Unknown kinds and non-string payloads from the browser are dropped, not saved."
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "kind" h) "no-such-kind" (gethash "payload" h) "x")
    (is (null (icl::notebook-wire->output h))))
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "kind" h) "value" (gethash "payload" h) (vector 1 2))
    (is (null (icl::notebook-wire->output h))))
  (is (null (icl::notebook-wire->output "not a hash"))))

;;; ─── Saving outputs ──────────────────────────────────────────────────────────

(defun %wire-cells (&rest specs)
  "Build a JSON-parsed cells vector, as the browser sends it."
  (com.inuoe.jzon:parse (com.inuoe.jzon:stringify (coerce specs 'vector))))

(defun %jobj (&rest kv)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on kv by #'cddr do (setf (gethash k h) v))
    h))

(test notebook-save-keeps-the-view
  "The browser's view is saved with the notebook and sent back when it reopens."
  (with-tmp-dir (d)
    (let ((path (merge-pathnames "nb.iclnb" d))
          (cells (%wire-cells (%jobj "kind" "code" "source" "(+ 1 2)"))))
      (icl::notebook-save-from-wire path "nb" cells 1 "report")
      (let ((nb (icl::load-notebook path)))
        (is (eq :report (icl::notebook-view nb)))
        (is (string= "report" (gethash "view" (icl::notebook-open-message nb)))))
      (icl::notebook-save-from-wire path "nb" cells 2 "edit")
      (let ((nb (icl::load-notebook path)))
        (is (null (icl::notebook-view nb)))
        (is (string= "edit" (gethash "view" (icl::notebook-open-message nb))))))))

(test save-keeps-outputs-and-exec-count
  "Saving from the browser stores outputs and exec-count; loading gives them back."
  (with-tmp-dir (d)
    (let* ((path (merge-pathnames "nb.iclnb" d))
           (cells (%wire-cells
                   (%jobj "kind" "code" "source" "(+ 1 2)" "execCount" 4
                          "outputs" (vector (%jobj "kind" "stdout" "payload" "hi")
                                            (%jobj "kind" "value" "payload" "3")))
                   (%jobj "kind" "markdown" "source" "# T")))
           (reply (icl::notebook-save-from-wire path "nb" cells 17)))
      (is (string= "notebook-saved" (gethash "type" reply)))
      (is (eql 17 (gethash "saveId" reply)))
      (let* ((nb (icl::load-notebook path))
             (c (first (icl::notebook-cell-list nb))))
        (is (eql 4 (icl::notebook-cell-exec-count c)))
        (is (equal (list (icl::make-cell-output :stdout "hi")
                         (icl::make-cell-output :value "3"))
                   (icl::notebook-cell-outputs c)))
        (is (eq :markdown (icl::notebook-cell-kind (second (icl::notebook-cell-list nb)))))))))

(test save-error-reply-carries-save-id
  "A failed save answers notebook-error with the same saveId."
  (with-tmp-dir (d)
    ;; A path under an ordinary file can't be created on any OS.
    (let* ((blocker (%write-file (merge-pathnames "blocker" d) "x"))
           (reply (icl::notebook-save-from-wire
                   (merge-pathnames "sub/nb.iclnb" (uiop:ensure-directory-pathname blocker))
                   "x" (%wire-cells) 9)))
      (is (string= "notebook-error" (gethash "type" reply)))
      (is (eql 9 (gethash "saveId" reply)))
      (is (stringp (gethash "message" reply))))))

(test save-caps-large-outputs
  "An output over the size cap is saved as a marker saying it was left out."
  (with-tmp-dir (d)
    (let ((icl::*notebook-max-saved-output-bytes* 1000)
          (path (merge-pathnames "big.iclnb" d)))
      (icl::notebook-save-from-wire
       path "big"
       (%wire-cells (%jobj "kind" "code" "source" "x" "execCount" 1
                           "outputs" (vector (%jobj "kind" "value" "payload"
                                                    (make-string 5000 :initial-element #\a))
                                             (%jobj "kind" "value" "payload" "small"))))
       1)
      (let* ((outs (icl::notebook-cell-outputs
                    (first (icl::notebook-cell-list (icl::load-notebook path)))))
             (marker (first outs)))
        (is (eq :omitted (icl::cell-output-kind marker)))
        (is (search "re-run" (icl::cell-output-payload marker) :test #'char-equal))
        (is (search "KB" (icl::cell-output-payload marker)))
        (is (equal (icl::make-cell-output :value "small") (second outs)))))))

(test save-creates-missing-directories
  (with-tmp-dir (d)
    (let ((path (merge-pathnames "a/b/nb.iclnb" d))
          (nb (icl::make-notebook)))
      (icl::notebook-add-cell nb :source "1")
      (icl::save-notebook nb path)
      (is-true (probe-file path)))))

;;; ─── Default path and open dispatch ──────────────────────────────────────────

(test default-path-is-unique-in-notebook-directory
  (with-tmp-dir (d)
    (let* ((icl::*notebook-directory* d)
           (p1 (icl::notebook-default-path)))
      (is (string-equal "iclnb" (pathname-type p1)))
      (is (equal (pathname-directory d) (pathname-directory p1)))
      (%write-file p1 "x")
      (is (not (equal p1 (icl::notebook-default-path)))))))

(test notebook-for-path-new-untitled
  "No path: a one-cell notebook with a default path in the notebook directory."
  (with-tmp-dir (d)
    (let* ((icl::*notebook-directory* d)
           (nb (icl::notebook-for-path nil)))
      (is (= 1 (icl::notebook-cell-count nb)))
      (is (equal (pathname-directory d) (pathname-directory (icl::notebook-path nb)))))))

(test notebook-for-path-dispatches-by-kind
  (with-tmp-dir (d)
    ;; .iclnb -> loaded
    (let ((nb (icl::make-notebook :title "Saved")))
      (icl::notebook-add-cell nb :source "(list 1)")
      (icl::save-notebook nb (merge-pathnames "s.iclnb" d)))
    (let ((nb (icl::notebook-for-path (merge-pathnames "s.iclnb" d))))
      (is (string= "(list 1)" (icl::notebook-cell-source (first (icl::notebook-cell-list nb))))))
    ;; data file -> template, saved as a sibling .iclnb
    (%write-file (merge-pathnames "data.csv" d) (format nil "a~%1~%"))
    (let ((nb (icl::notebook-for-path (namestring (merge-pathnames "data.csv" d)))))
      (is (string-equal "iclnb" (pathname-type (icl::notebook-path nb))))
      (is (string= "data" (pathname-name (icl::notebook-path nb))))
      (is (some (lambda (c) (search "data.csv" (icl::notebook-cell-source c)))
                (icl::notebook-cell-list nb))))
    ;; unknown existing file -> a NOTEBOOK-OPEN-ERROR
    (%write-file (merge-pathnames "x.weird" d) "?")
    (signals icl::notebook-open-error
      (icl::notebook-for-path (merge-pathnames "x.weird" d)))
    ;; a path that does not exist yet -> a new notebook that will save there
    (let ((nb (icl::notebook-for-path (merge-pathnames "new.iclnb" d))))
      (is (= 1 (icl::notebook-cell-count nb)))
      (is (string= "new" (pathname-name (icl::notebook-path nb)))))))

;;; ─── Safe reading ────────────────────────────────────────────────────────────

(test notebook-read-is-safe
  "Reading a notebook never evaluates #. and never interns into the ICL package."
  (signals error (icl::notebook-from-string "(:iclnb 1 :title #.(error \"no\") :cells ())"))
  (icl::notebook-from-string
   "(:iclnb 1 :title \"t\" :cells ((:id 1 :kind :code :source \"x\" :junk icl-test-zzqq-sym)))")
  (is (null (find-symbol "ICL-TEST-ZZQQ-SYM" :icl)))
  (is (null (find-symbol "ICL-TEST-ZZQQ-SYM" :cl-user))))

;;; ─── Uploads ─────────────────────────────────────────────────────────────────

(defun %octets (s) (flexi-streams:string-to-octets s :external-format :utf-8))

(test upload-writes-into-notebook-directory
  (with-tmp-dir (d)
    (let* ((icl::*notebook-directory* d)
           (p (icl::notebook-store-upload "data.csv" (%octets (format nil "a,b~%1,2~%")))))
      (is (equal (pathname-directory d) (pathname-directory p)))
      (is (string= "data" (pathname-name p)))
      ;; Compare bytes: the upload must be stored exactly as sent, and text
      ;; reads would translate line endings on Windows.
      (is (equalp (%octets (format nil "a,b~%1,2~%"))
                  (with-open-file (in p :element-type '(unsigned-byte 8))
                    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                      (read-sequence v in)
                      v)))))))

(test upload-never-overwrites
  (with-tmp-dir (d)
    (let* ((icl::*notebook-directory* d)
           (p1 (icl::notebook-store-upload "d.csv" (%octets "1")))
           (p2 (icl::notebook-store-upload "d.csv" (%octets "2"))))
      (is (not (equal p1 p2)))
      (is (string= "1" (uiop:read-file-string p1)))
      (is (string= "2" (uiop:read-file-string p2))))))

(test upload-rejects-unsafe-names
  (with-tmp-dir (d)
    (let ((icl::*notebook-directory* d))
      (dolist (bad '("../evil.csv" "/etc/passwd" "a/b.csv" "a\\b.csv" ".." "." ""
                     ".hidden" "x.csv/" "C:evil.csv"))
        (signals error (icl::notebook-store-upload bad (%octets "x"))
          "should reject ~S" bad))
      (is (null (directory (merge-pathnames "*.*" d)))))))

;;; ─── Listing ─────────────────────────────────────────────────────────────────

(test list-files-shows-notebooks-and-data
  (with-tmp-dir (d)
    (%write-file (merge-pathnames "one.iclnb" d) "(:iclnb 1 :cells ())")
    (%write-file (merge-pathnames "data.csv" d) "a")
    (%write-file (merge-pathnames "notes.txt" d) "no")
    (let ((names (mapcar (lambda (e) (getf e :name)) (icl::notebook-list-files (list d)))))
      (is (member "one.iclnb" names :test #'string=))
      (is (member "data.csv" names :test #'string=))
      (is (not (member "notes.txt" names :test #'string=))))))

;;; ─── URL preview ─────────────────────────────────────────────────────────────

(test url-scheme-is-checked
  (signals error (icl::notebook-check-url "file:///etc/passwd"))
  (signals error (icl::notebook-check-url "javascript:alert(1)"))
  (is (string= "https://example.com/a.iclnb"
               (icl::notebook-check-url "https://example.com/a.iclnb"))))

(test url-notebook-is-preview-and-unsaved
  "A notebook read from a URL is marked as a preview and has no local path."
  (let ((nb (icl::notebook-from-url-text
             "https://example.com/demo.iclnb"
             "(:iclnb 1 :title \"Demo\" :cells ((:id 1 :kind :code :source \"(launch)\")))")))
    (is-true (icl::notebook-preview nb))
    (is (null (icl::notebook-path nb)))
    (is (string= "Demo" (icl::notebook-title nb)))
    (let ((wire (icl::notebook-open-message nb)))
      (is (eq t (gethash "preview" wire)))
      (is (string= "https://example.com/demo.iclnb" (gethash "source" wire))))))

(test url-data-file-uses-template
  "A CSV fetched from a URL becomes a template notebook over a local copy."
  (with-tmp-dir (d)
    (let* ((icl::*notebook-directory* d)
           (nb (icl::notebook-from-url-text "https://example.com/x/cars.csv"
                                            (format nil "mpg~%21~%"))))
      (is-true (icl::notebook-preview nb))
      (is (some (lambda (c) (search "cars" (icl::notebook-cell-source c)))
                (icl::notebook-cell-list nb))))))

;;; ─── CSV template ────────────────────────────────────────────────────────────

(test csv-template-works-without-lisp-stat
  "The CSV template loads Lisp-Stat only if it can, and ends with a chart cell."
  (with-tmp-dir (d)
    (%write-file (merge-pathnames "t.csv" d) (format nil "a,b~%1,2~%"))
    (let* ((nb (icl::make-notebook-from-template (merge-pathnames "t.csv" d)))
           (srcs (mapcar #'icl::notebook-cell-source (icl::notebook-cell-list nb))))
      ;; The load must not signal when Lisp-Stat is missing.
      (is (search "handler-case" (first srcs)))
      (is (some (lambda (s) (search "icl-sql:quick-chart" s)) srcs)))))

;;; ─── Large browser messages ──────────────────────────────────────────────────

(test large-browser-message-parses
  "A message with a string over jzon's default 1 MiB limit still parses: a save
   with a big output, or an upload of a file over ~768 KB, must not be dropped."
  (let* ((big (make-string (* 2 1024 1024) :initial-element #\a))
         (text (com.inuoe.jzon:stringify
                (%jobj "type" "notebook-upload" "name" "big.csv" "data" big)))
         (json (icl::parse-browser-message text)))
    (is (hash-table-p json))
    (is (string= "notebook-upload" (gethash "type" json)))
    (is (= (length big) (length (gethash "data" json))))))

(test malformed-browser-message-is-nil
  (is (null (icl::parse-browser-message "{not json")))
  (is (null (icl::parse-browser-message "[1,2]"))))

;;; ─── Run queue ───────────────────────────────────────────────────────────────

(test notebook-runs-happen-one-at-a-time-in-order
  "Cells sent together (Run all) run in the order sent, never overlapping, even
   when an earlier one takes longer."
  (let ((log '()) (lock (bt:make-lock)) (active 0) (overlap nil)
        (done (bt:make-semaphore)))
    (loop for (n delay) in '((1 0.3) (2 0.1) (3 0))
          do (let ((n n) (delay delay))
               (icl::notebook-enqueue-run
                (lambda ()
                  (bt:with-lock-held (lock)
                    (when (plusp active) (setf overlap t))
                    (incf active))
                  (sleep delay)
                  (bt:with-lock-held (lock) (decf active) (push n log))
                  (bt:signal-semaphore done)))))
    (dotimes (i 3) (bt:wait-on-semaphore done :timeout 10))
    (is (equal '(1 2 3) (reverse log)))
    (is (not overlap))))

(test notebook-run-queue-survives-an-error
  "A job that signals does not stop the jobs after it."
  (let ((done (bt:make-semaphore)) (ran nil))
    (icl::notebook-enqueue-run (lambda () (error "boom")))
    (icl::notebook-enqueue-run (lambda () (setf ran t) (bt:signal-semaphore done)))
    (bt:wait-on-semaphore done :timeout 10)
    (is-true ran)))
