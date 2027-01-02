;;; notebook.lisp --- Notebook document model for ICL
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2025  Anthony Green <green@moxielogic.com>
;;;
;;; A notebook is an ordered list of cells (code or markdown) with their
;;; captured outputs. This file is the protocol-independent document model:
;;; the in-memory structs, cell evaluation over the capturing-eval path, and
;;; load/save of the ".iclnb" s-expression format ("Format A"). The browser
;;; panel and websocket protocol are wired on top of this elsewhere.

(in-package #:icl)

(defvar *current-notebook* nil
  "The notebook currently open in the browser, or NIL.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Data model
;;; ─────────────────────────────────────────────────────────────────────────────

(defstruct (notebook-cell (:constructor %make-notebook-cell))
  "A single notebook cell."
  (id 0 :type fixnum)                       ; Stable id, unique within a notebook
  (kind :code :type keyword)                ; :code or :markdown
  (source "" :type string)                  ; Cell text
  (exec-count nil :type (or null fixnum))   ; Times a code cell has run, or NIL
  (outputs nil :type list)                  ; List of output blobs (see below)
  (view-config nil)                         ; Perspective grid config (JSON string) or NIL
  (tags nil :type list))                    ; List of tag strings (e.g. "parameters", "hide-input")

(defstruct (notebook (:constructor %make-notebook))
  "An ordered collection of cells plus document metadata."
  (title "Untitled" :type string)
  (path nil)                                ; Pathname on disk, or NIL if unsaved
  (backend-info nil)                        ; Description of the backend image
  (next-id 1 :type fixnum)                  ; Next cell id to hand out
  (cells (make-array 0 :adjustable t :fill-pointer 0))
  (view nil)                                ; NIL (editing view) or :REPORT (reading view)
  (preview nil)                             ; T: opened from a URL, read-only until trusted
  (source nil))                             ; Where a preview came from (a URL string)

;;; An output blob is a plist (:kind K :payload P). KIND mirrors the browser's
;;; existing render taxonomy so blobs map straight onto the client renderers:
;;;   :value :stdout :error   (text, rendered in the MVP)
;;;   :markdown :html :vega-lite :mermaid :hash-table :svg :image  (rich, later)
(defun make-cell-output (kind payload)
  "Build an output blob of KIND (a keyword) carrying PAYLOAD."
  (list :kind kind :payload payload))

(defun cell-output-kind (output)
  "The kind keyword of OUTPUT, e.g. :value or :table."
  (getf output :kind))

(defun cell-output-payload (output)
  "The payload of OUTPUT: a string, or a plist for structured kinds."
  (getf output :payload))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Construction and cell operations
;;; ─────────────────────────────────────────────────────────────────────────────

(defun make-notebook (&key title path backend-info)
  "Create an empty notebook. When TITLE is omitted, it defaults to PATH's
   base name (or \"Untitled\")."
  (let ((p (and path (pathname path))))
    (%make-notebook :title (or title (and p (pathname-name p)) "Untitled")
                    :path p
                    :backend-info backend-info)))

(defun notebook-cell-count (nb)
  "Number of cells in NB."
  (fill-pointer (notebook-cells nb)))

(defun notebook-cell-list (nb)
  "The cells of NB as a fresh list, in order."
  (coerce (notebook-cells nb) 'list))

(defun notebook-cell-index (nb id)
  "Index of the cell with ID in NB, or NIL."
  (position id (notebook-cells nb) :key #'notebook-cell-id))

(defun notebook-cell-by-id (nb id)
  "The cell with ID in NB, or NIL."
  (find id (notebook-cells nb) :key #'notebook-cell-id))

(defun %vector-insert-at (vec index elt)
  "Insert ELT into adjustable VEC at INDEX, shifting the tail right."
  (vector-push-extend elt vec)          ; grow by one; value overwritten below
  (loop for i from (1- (fill-pointer vec)) above index
        do (setf (aref vec i) (aref vec (1- i))))
  (setf (aref vec index) elt)
  vec)

(defun notebook-add-cell (nb &key (kind :code) (source "") after-id view-config tags)
  "Add a new cell to NB and return it. When AFTER-ID names an existing cell,
   insert directly after it; otherwise append."
  (let ((cell (%make-notebook-cell :id (notebook-next-id nb)
                                   :kind kind
                                   :source source
                                   :view-config view-config
                                   :tags tags))
        (cells (notebook-cells nb)))
    (incf (notebook-next-id nb))
    (let ((idx (and after-id (notebook-cell-index nb after-id))))
      (if idx
          (%vector-insert-at cells (1+ idx) cell)
          (vector-push-extend cell cells)))
    cell))

(defun notebook-remove-cell (nb id)
  "Remove the cell with ID from NB. Returns T if a cell was removed."
  (let ((idx (notebook-cell-index nb id))
        (cells (notebook-cells nb)))
    (when idx
      (loop for i from idx below (1- (fill-pointer cells))
            do (setf (aref cells i) (aref cells (1+ i))))
      (decf (fill-pointer cells))
      t)))

(defun notebook-move-cell (nb id direction)
  "Move the cell with ID one slot :UP or :DOWN. Returns T if it moved."
  (let ((idx (notebook-cell-index nb id))
        (cells (notebook-cells nb)))
    (when idx
      (let ((j (ecase direction (:up (1- idx)) (:down (1+ idx)))))
        (when (and (>= j 0) (< j (fill-pointer cells)))
          (rotatef (aref cells idx) (aref cells j))
          t)))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Evaluation
;;; ─────────────────────────────────────────────────────────────────────────────

(defun notebook-eval-cell (cell &key (evaluator #'backend-eval-capture))
  "Evaluate CELL and store its OUTPUTS; returns CELL.

   EVALUATOR is called on the cell source and must return
   (values output-string value-strings), signalling an error on failure —
   the contract of BACKEND-EVAL-CAPTURE. It is a parameter so the model can
   be tested without a live backend.

   Markdown cells are not evaluated; their output is the source itself, to be
   rendered by the client."
  (ecase (notebook-cell-kind cell)
    (:markdown
     (setf (notebook-cell-outputs cell)
           (list (make-cell-output :markdown (notebook-cell-source cell)))))
    (:code
     (setf (notebook-cell-outputs cell)
           (handler-case
               (multiple-value-bind (output values)
                   (funcall evaluator (notebook-cell-source cell))
                 (let ((outputs '()))
                   (when (and output (plusp (length output)))
                     (push (make-cell-output :stdout output) outputs))
                   (when values
                     (push (make-cell-output
                            :value (format nil "~{~A~^, ~}" values))
                           outputs))
                   (nreverse outputs)))
             (error (e)
               (list (make-cell-output :error (princ-to-string e))))))
     (setf (notebook-cell-exec-count cell)
           (1+ (or (notebook-cell-exec-count cell) 0)))))
  cell)

(defun notebook-eval-all (nb &key (evaluator #'backend-eval-capture))
  "Evaluate every cell in NB in order. Returns NB."
  (loop for cell across (notebook-cells nb)
        do (notebook-eval-cell cell :evaluator evaluator))
  nb)

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Data-file templates
;;; ─────────────────────────────────────────────────────────────────────────────
;;;
;;; `icl --notebook data.csv' scaffolds a *fresh* notebook that loads the data
;;; file, chosen by the file's extension. A template is just a function of the
;;; data file's pathname that returns a list of cell specs — each a plist
;;;   (:kind :code|:markdown :source STRING)
;;; Users register their own for any extension in ~/.iclrc, e.g.:
;;;
;;;   (icl:register-notebook-template "parquet"
;;;     (lambda (path)
;;;       (list (list :kind :code
;;;                   :source (format nil "(load-parquet ~S)" (namestring path))))))

(defvar *notebook-templates* (make-hash-table :test 'equalp)
  "Maps a lowercase file-extension string (no dot) to a template function.
   A template function takes the data file's pathname and returns a list of
   cell specs, each a plist (:kind :code|:markdown :source STRING). Consulted
   by `icl --notebook DATAFILE' to scaffold a new notebook that loads the file.")

(defun register-notebook-template (extension fn)
  "Register FN as the notebook template for EXTENSION (a string or keyword such
   as \"csv\" or :csv). FN receives the data file's pathname and returns a list
   of cell specs. Returns EXTENSION."
  (setf (gethash (string-downcase (string extension)) *notebook-templates*) fn)
  extension)

(defun notebook-template-for (path)
  "The template function registered for PATH's extension, or NIL."
  (let ((ext (pathname-type (pathname path))))
    (and ext (gethash (string-downcase ext) *notebook-templates*))))

(defun make-notebook-from-template (data-path &key template)
  "Build a fresh notebook scaffolded to load DATA-PATH, using its extension's
   registered template (or TEMPLATE when supplied). The new notebook's path is a
   sibling *.iclnb, so saving never clobbers the data file. Signals when no
   template applies."
  (let ((tpl (or template (notebook-template-for data-path)))
        (p (pathname data-path)))
    (unless tpl
      (error "No notebook template for ~A (extension .~A). Register one with ~
              ICL:REGISTER-NOTEBOOK-TEMPLATE." data-path (pathname-type p)))
    (let ((nb (make-notebook :title (pathname-name p)
                             :path (make-pathname :type "iclnb" :defaults p))))
      (dolist (spec (funcall tpl p) nb)
        (notebook-add-cell nb :kind (getf spec :kind :code)
                              :source (getf spec :source ""))))))

(defun %template-data-namestring (path)
  "A clean, absolute namestring for PATH to embed in generated cell source."
  (namestring (or (ignore-errors (truename path)) (merge-pathnames path))))

;;; Built-in template: CSV (and TSV) -> a table, via the ICL-SQL read adaptor.
;;; The reader is adaptor-driven: `auto' reads into a Lisp-Stat data-frame if
;;; Lisp-Stat is loaded, a vellum table if vellum is loaded, else plain plists —
;;; so the same template serves whichever table library you prefer.
(flet ((csv-cells (path)
         (let ((ns (%template-data-namestring path)))
           (list
            ;; 1. Try a table library. Lisp-Stat gives a data-frame; when it is
            ;;    not available the file is read as plain plists, with no
            ;;    outside tools (the built-in reader needs neither DuckDB nor
            ;;    Lisp-Stat).
            (list :kind :code
                  :source (format nil ";; Use Lisp-Stat for a data-frame when it is available; otherwise~%~
                                       ;; the file is read as a list of plists by ICL's built-in reader.~%~
                                       ;; Swap in (asdf:load-system \"vellum\") for a vellum table.~%~
                                       (handler-case (progn (asdf:load-system \"lisp-stat\") :lisp-stat)~%~
                                       ~2t(error () :plists))"))
            ;; 2. Read the file into *df* via the adaptor and return it to render.
            (list :kind :code
                  :source (format nil "(progn~%~
                                       ~2t(defparameter *df*~%~
                                       ~4t(icl-sql:read-source (icl-sql:find-adaptor \"auto\") #P~S))~%~
                                       ~2t*df*)"
                                  ns))
            ;; 3. A first chart: scatter of two numeric columns, or a bar chart.
            (list :kind :code
                  :source (format nil ";; A first look: plots the first numeric columns of *df*.~%~
                                       (icl-sql:quick-chart *df*)"))))))
  (register-notebook-template "csv" #'csv-cells)
  (register-notebook-template "tsv" #'csv-cells))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Serialization — Format A (.iclnb s-expression)
;;; ─────────────────────────────────────────────────────────────────────────────
;;;
;;; The on-disk form is a plain, readable s-expression decoupled from the
;;; in-memory structs, so the file format can evolve independently:
;;;
;;;   (:iclnb 1
;;;    :title "..." :backend-info "..." :next-id N
;;;    :cells ((:id 1 :kind :code :source "..." :exec-count 2
;;;             :outputs ((:kind :value :payload "3")))
;;;            ...))

(defvar *notebook-max-saved-output-bytes* (* 1024 1024)
  "Largest single cell output, in characters of its printed form, that is saved
   in an .iclnb file. A bigger output is saved as an :omitted marker that says
   to re-run the cell. NIL saves every output whole.")

(defun notebook-cap-output (output)
  "OUTPUT, or an :omitted marker when it is over *NOTEBOOK-MAX-SAVED-OUTPUT-BYTES*."
  (let ((limit *notebook-max-saved-output-bytes*))
    (if (null limit)
        output
        (let ((size (length (let ((*print-pretty* nil) (*print-circle* nil))
                              (prin1-to-string (cell-output-payload output))))))
          (if (<= size limit)
              output
              (make-cell-output
               :omitted
               (format nil "Output omitted from the saved file (~:D KB, over the ~:D KB ~
                            limit). Re-run the cell to see it."
                       (ceiling size 1024) (ceiling limit 1024))))))))

(defun cell->sexp (cell)
  "Serialize CELL to a readable plist. Outputs over the size cap are replaced
   by an :omitted marker."
  (list* :id (notebook-cell-id cell)
         :kind (notebook-cell-kind cell)
         :source (notebook-cell-source cell)
         :exec-count (notebook-cell-exec-count cell)
         :outputs (mapcar #'notebook-cap-output (notebook-cell-outputs cell))
         ;; Only emit optional fields when set, to keep clean notebooks tidy.
         (append
          (when (notebook-cell-view-config cell)
            (list :view-config (notebook-cell-view-config cell)))
          (when (notebook-cell-tags cell)
            (list :tags (notebook-cell-tags cell))))))

(defun sexp->cell (plist)
  "Reconstruct a cell from a serialized PLIST."
  (%make-notebook-cell :id (getf plist :id 0)
                       :kind (getf plist :kind :code)
                       :source (getf plist :source "")
                       :exec-count (getf plist :exec-count)
                       :outputs (getf plist :outputs)
                       :view-config (getf plist :view-config)
                       :tags (getf plist :tags)))

(defun notebook->sexp (nb)
  "Serialize NB to a readable s-expression."
  (list* :iclnb 1
         :title (notebook-title nb)
         :backend-info (notebook-backend-info nb)
         :next-id (notebook-next-id nb)
         ;; Only written when set, so notebooks that never used it are unchanged.
         (append
          (when (notebook-view nb) (list :view (notebook-view nb)))
          (list :cells (map 'list #'cell->sexp (notebook-cells nb))))))

(defun sexp->notebook (form)
  "Reconstruct a notebook from a serialized FORM."
  (unless (and (consp form) (eq (first form) :iclnb))
    (error "Not an ICL notebook (expected an :iclnb form)."))
  (let ((nb (%make-notebook :title (getf form :title "Untitled")
                            :backend-info (getf form :backend-info)
                            :next-id (getf form :next-id 1)
                            ;; An unknown view opens in the editing view.
                            :view (and (eq (getf form :view) :report) :report))))
    (dolist (cp (getf form :cells))
      (vector-push-extend (sexp->cell cp) (notebook-cells nb)))
    ;; Guarantee NEXT-ID never collides with a loaded cell id.
    (setf (notebook-next-id nb)
          (max (notebook-next-id nb)
               (1+ (reduce #'max (notebook-cells nb)
                           :key #'notebook-cell-id :initial-value 0))))
    nb))

(defun save-notebook (nb &optional (path (notebook-path nb)))
  "Write NB to PATH as an .iclnb s-expression. Returns NB."
  (unless path
    (error "Notebook has no path; supply one to SAVE-NOTEBOOK."))
  (let ((path (pathname path)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output
                              :if-exists :supersede
                              :if-does-not-exist :create)
      (let ((*print-pretty* t)
            (*print-case* :downcase)
            (*print-readably* nil)
            (*print-circle* nil))
        (prin1 (notebook->sexp nb) out)
        (terpri out)))
    (setf (notebook-path nb) path)
    nb))

;;; Notebook files may come from anywhere (a download, a URL). Read them with
;;; *READ-EVAL* off and in a scratch package, so a file can neither run code
;;; (#.) nor intern symbols into ICL's own packages.

(defpackage #:icl-notebook-reader
  (:use #:cl)
  (:documentation "Scratch package that notebook files are read in, so reading
one never interns symbols into ICL's own packages."))

(defun %read-notebook-form (stream)
  "Read one notebook form from STREAM without evaluation or interning into ICL."
  (let ((*read-eval* nil)
        (*read-base* 10)
        (*read-default-float-format* 'double-float)
        (*package* (find-package '#:icl-notebook-reader)))
    (read stream)))

(defun notebook-from-string (text)
  "Parse notebook TEXT (an .iclnb s-expression) into a notebook with no path."
  (with-input-from-string (in text)
    (sexp->notebook (%read-notebook-form in))))

(defun load-notebook (path)
  "Read a notebook from the .iclnb file at PATH. Returns the notebook."
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let* ((nb (sexp->notebook (%read-notebook-form in)))
           (p (pathname path)))
      (setf (notebook-path nb) p)
      ;; Title the notebook after its file unless it carries a real title.
      (when (or (null (notebook-title nb)) (string= (notebook-title nb) "Untitled"))
        (setf (notebook-title nb) (pathname-name p)))
      nb)))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Where notebooks live, and opening any file as a notebook
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *notebook-directory* nil
  "Directory for new, unnamed notebooks and uploaded files. NIL means
   $XDG_DATA_HOME/icl/notebooks/ (usually ~/.local/share/icl/notebooks/).")

(defun notebook-directory ()
  "The directory new notebooks and uploads go to, as a directory pathname."
  (uiop:ensure-directory-pathname
   (or *notebook-directory* (uiop:xdg-data-home "icl/notebooks/"))))

(defun %unique-path (path)
  "PATH, or PATH with -2, -3, ... added to its name, whichever does not exist."
  (loop for n from 1
        for p = (if (= n 1) path
                    (make-pathname :name (format nil "~A-~D" (pathname-name path) n)
                                   :defaults path))
        unless (probe-file p) return p))

(defun notebook-default-path (&optional (dir (notebook-directory)))
  "A fresh path for a new, unnamed notebook in DIR, named after the time."
  (multiple-value-bind (s mi h d mo y) (decode-universal-time (get-universal-time))
    (%unique-path
     (merge-pathnames (format nil "untitled-~D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D.iclnb"
                              y mo d h mi s)
                      (uiop:ensure-directory-pathname dir)))))

(define-condition notebook-open-error (simple-error) ()
  (:documentation "A file cannot be opened as a notebook."))

(defun %empty-notebook (path)
  "A new notebook for PATH with one empty code cell."
  (let ((nb (make-notebook :path path)))
    (notebook-add-cell nb :kind :code :source "")
    nb))

(defun notebook-for-path (path)
  "Open PATH as a notebook, whatever it is:
   - NIL: a new, empty notebook with a default path in the notebook directory;
   - a path that does not exist yet: a new, empty notebook that saves there;
   - an .iclnb file: that notebook;
   - a data file with a registered template: a new notebook that loads it.
   Any other file signals NOTEBOOK-OPEN-ERROR."
  (let* ((p (and path (pathname path)))
         (ext (and p (pathname-type p))))
    (cond ((null p) (%empty-notebook (notebook-default-path)))
          ((not (probe-file p)) (%empty-notebook p))
          ((and ext (string-equal ext "iclnb")) (load-notebook p))
          ((notebook-template-for p) (make-notebook-from-template p))
          (t (error 'notebook-open-error
                    :format-control "No notebook template for .~A files. Register one in ~
                                     ~~/.iclrc, e.g. (icl:register-notebook-template ~S ~
                                     (lambda (path) ...))"
                    :format-arguments (list ext (or ext "")))))))

(defun %notebook-openable-file-p (path)
  "T when PATH is an .iclnb or a data file with a registered template."
  (let ((ext (pathname-type path)))
    (and ext (pathname-name path)
         (or (string-equal ext "iclnb") (notebook-template-for path)))))

(defun notebook-list-files (&optional (dirs (list (notebook-directory) (uiop:getcwd))))
  "Notebooks and data files ICL can open in DIRS, newest first, as plists
   (:name NAME :path NAMESTRING :kind \"notebook\"|\"data\" :dir DIR)."
  (let ((seen (make-hash-table :test 'equal)) (out '()))
    (dolist (d (remove-duplicates (mapcar #'uiop:ensure-directory-pathname dirs)
                                  :test #'equal :from-end t))
      (dolist (f (ignore-errors (uiop:directory-files d)))
        (let ((ns (namestring f)))
          (when (and (%notebook-openable-file-p f) (not (gethash ns seen)))
            (setf (gethash ns seen) t)
            (push (list :name (file-namestring f) :path ns
                        :kind (if (string-equal (pathname-type f) "iclnb") "notebook" "data")
                        :dir (namestring d)
                        :mtime (or (ignore-errors (file-write-date f)) 0))
                  out)))))
    (sort out #'> :key (lambda (e) (getf e :mtime)))))

;;; ─── Uploads ─────────────────────────────────────────────────────────────────

(defun notebook-safe-upload-name (name)
  "NAME when it is a plain file name safe to create in the notebook directory,
   else signal. No directory parts, no drive letters, no leading dot."
  (unless (and (stringp name)
               (< 0 (length name) 200)
               (not (find-if (lambda (c) (or (find c "/\\:") (< (char-code c) 32)))
                             name))
               (char/= (char name 0) #\.))
    (error "Not a safe file name for an upload: ~S" name))
  name)

(defun notebook-store-upload (name octets &key (dir (notebook-directory)))
  "Write OCTETS to a new file called NAME in DIR, never overwriting: when NAME
   is taken, -2, -3, ... is added. Returns the new file's pathname."
  (notebook-safe-upload-name name)
  (let* ((dir (uiop:ensure-directory-pathname dir))
         (dot (position #\. name :from-end t))
         (target (%unique-path
                  (make-pathname :name (if dot (subseq name 0 dot) name)
                                 :type (and dot (subseq name (1+ dot)))
                                 :defaults dir))))
    (ensure-directories-exist target)
    (with-open-file (o target :direction :output :element-type '(unsigned-byte 8)
                              :if-exists :error :if-does-not-exist :create)
      (write-sequence octets o))
    target))

;;; ─── Opening from a URL (read-only preview) ──────────────────────────────────

(defvar *notebook-url-max-bytes* (* 32 1024 1024)
  "Largest notebook or data file ICL fetches from a URL.")

(defun notebook-url-p (string)
  "T when STRING looks like an http(s) URL."
  (and (stringp string)
       (let ((d (string-downcase string)))
         (or (uiop:string-prefix-p "https://" d) (uiop:string-prefix-p "http://" d)))))

(defun notebook-check-url (url)
  "URL when it is an http(s) URL, else signal."
  (unless (and (stringp url)
               (or (uiop:string-prefix-p "https://" (string-downcase url))
                   (uiop:string-prefix-p "http://" (string-downcase url))))
    (error "Only http:// and https:// URLs can be opened: ~S" url))
  url)

(defun %url-file-name (url)
  "The last path segment of URL, without query or fragment."
  (let* ((end (or (position-if (lambda (c) (find c "?#")) url) (length url)))
         (path (subseq url 0 end))
         (slash (position #\/ path :from-end t)))
    (if slash (subseq path (1+ slash)) path)))

(defun notebook-from-url-text (url text)
  "A read-only preview notebook from TEXT fetched from URL. An .iclnb (or any
   text that is an :iclnb form) opens as is, with no local path; a data file is
   stored in the notebook directory and opened through its template. Nothing is
   run either way."
  (let* ((name (%url-file-name url))
         (ext (let ((d (position #\. name :from-end t))) (and d (subseq name (1+ d)))))
         (looks-iclnb (uiop:string-prefix-p "(:iclnb" (string-left-trim '(#\Space #\Tab #\Newline #\Return) text)))
         (nb (cond
               ((or looks-iclnb (and ext (string-equal ext "iclnb")))
                (let ((nb (notebook-from-string text)))
                  (when (string= (notebook-title nb) "Untitled")
                    (setf (notebook-title nb)
                          (or (ignore-errors (pathname-name (pathname name))) "Untitled")))
                  nb))
               ((and ext (notebook-template-for (make-pathname :name "x" :type ext)))
                (make-notebook-from-template
                 (notebook-store-upload name (flexi-streams:string-to-octets
                                              text :external-format :utf-8))))
               (t (error "~A is neither a notebook nor a data file ICL has a template for."
                         url)))))
    (setf (notebook-preview nb) t
          (notebook-source nb) url)
    nb))

(defun notebook-fetch-url (url)
  "Fetch URL's body as a string (UTF-8), refusing anything over
   *NOTEBOOK-URL-MAX-BYTES*."
  (notebook-check-url url)
  (multiple-value-bind (body status)
      (uiop:symbol-call :drakma :http-request url :force-binary t :connection-timeout 20)
    (unless (eql status 200)
      (error "Fetching ~A failed: HTTP ~A" url status))
    (when (> (length body) *notebook-url-max-bytes*)
      (error "~A is larger than ~:D bytes." url *notebook-url-max-bytes*))
    (flexi-streams:octets-to-string body :external-format :utf-8)))

(defun notebook-open-url (url)
  "Fetch URL and return a read-only preview notebook for it."
  (notebook-from-url-text url (notebook-fetch-url url)))
