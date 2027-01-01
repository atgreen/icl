;;; image-cache.lisp --- Cached inferior images with Slynk pre-loaded
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2025  Anthony Green <green@moxielogic.com>
;;;
;;; This module manages cached images with Slynk already loaded, enabling much
;;; faster inferior Lisp startup times.  Each implementation that can dump a
;;; world supplies methods for the protocol below; the cache key, the cache
;;; directory and the staleness rules are shared.
;;;
;;; SBCL dumps a core restarted as `sbcl --core <image> <port>'.  EGCL dumps one
;;; restarted as `egcl --image <image> -- <port>'.  Miser saves a world restarted
;;; as `miser <image> <port>'.  Everything else falls back to loading Slynk on
;;; every start.

(in-package #:icl)

;;; -------------------------------------------------------------------------
;;; Cache Path Management
;;; -------------------------------------------------------------------------

(defun icl-cache-directory ()
  "Return the ICL cache directory (~/.cache/icl/).
   Creates the directory if it doesn't exist."
  (let* ((xdg-cache (uiop:getenv "XDG_CACHE_HOME"))
         (base-cache (if (and xdg-cache (plusp (length xdg-cache)))
                         (pathname (concatenate 'string xdg-cache "/"))
                         (merge-pathnames ".cache/" (user-homedir-pathname))))
         (cache-dir (merge-pathnames "icl/" base-cache)))
    (ensure-directories-exist cache-dir)
    cache-dir))

(defun program-version-token (program)
  "Run PROGRAM --version and return the version it reports, or \"unknown\".
   The version is the first whitespace-delimited token of the first line that
   starts with a digit, which is also the part that is safe to put in a
   filename.  Its position varies: \"SBCL 2.6.8\" and \"egcl 0.0.6
   (x86_64-unknown-linux-gnu)\" have it second, \"Evergreen Common Lisp 0.5.1\"
   fourth — taking the second token there keyed every EGCL image \"Common\", so
   an upgrade would not have rebuilt it."
  (let ((result (ignore-errors
                  (uiop:run-program (list program "--version")
                                    :output '(:string :stripped t)
                                    :ignore-error-status t))))
    (or (when (and result (stringp result))
          (let* ((first-line (subseq result 0 (position #\Newline result)))
                 (tokens (remove "" (uiop:split-string first-line :separator " ")
                                 :test #'string=)))
            (or (find-if (lambda (token) (digit-char-p (char token 0))) tokens)
                (second tokens))))
        "unknown")))

(defun file-content-hash (path)
  "Compute a short hash of file contents for cache invalidation.
   Returns a 7-character hex string, or 'noinit' if file doesn't exist."
  (if (and path (probe-file path))
      (let ((hash 0))
        ;; Simple but effective: FNV-1a-like hash of file contents
        (with-open-file (stream path :element-type '(unsigned-byte 8))
          (loop for byte = (read-byte stream nil nil)
                while byte
                do (setf hash (logxor hash byte))
                   (setf hash (logand #xFFFFFFFF
                                      (* hash 16777619)))))
        ;; Return first 7 hex chars
        (subseq (format nil "~8,'0X" (logand hash #xFFFFFFFF)) 0 7))
      "noinit"))

;;; -------------------------------------------------------------------------
;;; Per-Implementation Protocol
;;; -------------------------------------------------------------------------
;;;
;;; An implementation joins the cache by defining methods on these.  Only
;;; IMAGE-CACHE-SUPPORTED-P has to be answered positively; the rest then
;;; describe how to build the image and how to start from it.

(defgeneric image-cache-supported-p (impl)
  (:documentation "True when IMPL can dump an image ICL knows how to restart.")
  (:method (impl)
    (declare (ignore impl))
    nil))

(defgeneric implementation-version-string (impl)
  (:documentation "IMPL's version, for the cache key.  Uses the installed
   implementation, not the one ICL itself was built with.")
  (:method (impl)
    (declare (ignore impl))
    "unknown"))

(defgeneric implementation-init-file (impl)
  (:documentation "Pathname of the init file IMPL reads at startup, or NIL.
   Hashed into the cache key: an image is built with the user's init file
   loaded, so editing it has to invalidate the image.")
  (:method (impl)
    (declare (ignore impl))
    nil))

(defgeneric build-cached-image (impl program output-path)
  (:documentation "Build IMPL's cached image at OUTPUT-PATH by running PROGRAM.
   Returns OUTPUT-PATH on success, NIL on failure — a failure is not an error,
   it just means ICL starts the inferior the slow way.")
  (:method (impl program output-path)
    (declare (ignore impl program output-path))
    nil))

(defgeneric cached-image-args (impl image port extra-args)
  (:documentation "Command-line arguments that start IMPL from IMAGE, serving
   Slynk on PORT.  EXTRA-ARGS come from the user (`icl --lisp sbcl --
   --dynamic-space-size 8192') and must land where the implementation takes
   runtime options."))

(defun cached-image-path (impl)
  "Where IMPL's cached image lives.
   The name carries the ICL version, the implementation version and a hash of
   the user's init file, so every one of them invalidates the cache by simply
   naming a file that isn't there yet."
  (merge-pathnames (format nil "icl-~A-~(~A~)-~A-~A.core"
                           +version+
                           impl
                           (implementation-version-string impl)
                           (file-content-hash (implementation-init-file impl)))
                   (icl-cache-directory)))

(defun cached-image-exists-p (impl)
  "The path of IMPL's cached image if it is already built, else NIL."
  (let ((path (cached-image-path impl)))
    (and (probe-file path) path)))

(defun ensure-cached-image (impl program)
  "Ensure a cached image for IMPL exists, building it with PROGRAM if needed.
   Returns the image path, or NIL when IMPL has no image cache or the build
   failed."
  (when (image-cache-supported-p impl)
    (or (cached-image-exists-p impl)
        (build-cached-image impl program (cached-image-path impl)))))

;;; -------------------------------------------------------------------------
;;; SBCL
;;; -------------------------------------------------------------------------

(defmethod image-cache-supported-p ((impl (eql :sbcl)))
  t)

(defmethod implementation-version-string ((impl (eql :sbcl)))
  (program-version-token "sbcl"))

(defmethod implementation-init-file ((impl (eql :sbcl)))
  (probe-file (merge-pathnames ".sbclrc" (user-homedir-pathname))))

(defmethod cached-image-args ((impl (eql :sbcl)) image port extra-args)
  "EXTRA-ARGS go before --core so runtime options like --dynamic-space-size
   take effect."
  (append (list "--noinform")
          extra-args
          (list "--core" (namestring image)
                (princ-to-string port))))

(defun generate-image-creation-code (output-path slynk-dir)
  "Generate Lisp code that creates the cached SBCL+Slynk image.
   The image will have Slynk loaded and configured, ready to start a server.
   Assumes ASDF is already loaded (via a prior --eval)."
  (format nil "(progn
  ;; Add Slynk to ASDF registry and load it
  (push ~S asdf:*central-registry*)
  (let ((*debug-io* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream))
        (*standard-output* (make-broadcast-stream)))
    (handler-bind ((warning #'muffle-warning))
      (asdf:load-system :slynk)))

  ;; Pre-configure Slynk (disable auth/secret)
  (let ((secret (find-symbol \"SLY-SECRET\" :slynk)))
    (when secret (setf (symbol-function secret) (lambda () nil))))
  (let ((auth (find-symbol \"AUTHENTICATE-CLIENT\" :slynk)))
    (when auth (setf (symbol-function auth) (lambda (stream) (declare (ignore stream)) nil))))
  (let ((x (find-symbol \"*TRANSLATING-SWANK-TO-SLYNK*\" :slynk-rpc)))
    (when x (setf (symbol-value x) nil)))

  ;; Define the toplevel function for the cached image
  (defun icl-cached-slynk-main ()
    \"Toplevel for cached Slynk image. Reads port from command line.\"
    (let* ((args sb-ext:*posix-argv*)
           (port-arg (second args))
           (port (when port-arg (parse-integer port-arg :junk-allowed t))))
      (unless port
        (format *error-output* \"Usage: sbcl --core <image> <port>~%%\")
        (sb-ext:exit :code 1))
      ;; Add current working directory to ASDF registry (allows loading local .asd files)
      (push (uiop:getcwd) asdf:*central-registry*)
      ;; Configure worker thread bindings
      (let ((bindings-var (find-symbol \"*DEFAULT-WORKER-THREAD-BINDINGS*\" :slynk)))
        (when bindings-var
          (let ((io (make-two-way-stream *standard-input* *standard-output*)))
            (setf (symbol-value bindings-var)
                  (list (cons '*debug-io* io)
                        (cons '*query-io* io)
                        (cons '*terminal-io* io))))))
      ;; Start Slynk server (suppress startup message)
      ;; Slynk's init hook sets *log-output* to *error-output*, so we bind both
      (let* ((null-stream (make-broadcast-stream))
             (*standard-output* null-stream)
             (*error-output* null-stream))
        (funcall (find-symbol \"CREATE-SERVER\" :slynk) :port port :dont-close t))
      ;; Keep process alive
      (loop (sleep 60))))

  ;; Save the image
  (format t \"~~&Saving cached Slynk image to ~~A...~~%\" ~S)
  (sb-ext:save-lisp-and-die ~S
    :toplevel #'icl-cached-slynk-main
    :executable nil
    :compression t))"
          (uiop:unix-namestring slynk-dir)
          (namestring output-path)
          (namestring output-path)))

(defmethod build-cached-image ((impl (eql :sbcl)) program output-path)
  (let ((slynk-dir (find-slynk-asd)))
    (unless slynk-dir
      (warn "Cannot find Slynk directory for image caching")
      (return-from build-cached-image nil))

    (format t "~&; Creating cached SBCL+Slynk image (one-time setup)...~%")
    (force-output)

    (let* ((init-code (generate-image-creation-code output-path slynk-dir))
           (process (sb-ext:run-program program
                                        (list "--noinform"
                                              "--eval" "(require :asdf)"
                                              "--eval" init-code)
                                        :search t
                                        :wait t
                                        :output *standard-output*
                                        :error *error-output*)))
      (if (and (zerop (sb-ext:process-exit-code process))
               (probe-file output-path))
          (progn
            (format t "~&; Cached image created: ~A~%" output-path)
            output-path)
          (progn
            (warn "Failed to create cached SBCL image")
            nil)))))

;;; -------------------------------------------------------------------------
;;; EGCL (Evergreen Common Lisp)
;;; -------------------------------------------------------------------------
;;;
;;; EGCL's SAVE-LISP-AND-DIE is SBCL-shaped, so the image is built the same way:
;;; load Slynk, define a toplevel that starts a server on the port in argv, dump.
;;; What differs is that Slynk is loaded by LOAD in a fixed order rather than by
;;; ASDF (see GENERATE-EGCL-SLYNK-LOAD-CODE), and that the image is a core
;;; restarted with --image rather than --core.

(defmethod image-cache-supported-p ((impl (eql :egcl)))
  t)

(defmethod implementation-version-string ((impl (eql :egcl)))
  (program-version-token "egcl"))

(defmethod implementation-init-file ((impl (eql :egcl)))
  (let ((env (uiop:getenv "EGCL_INIT_FILE")))
    (if (and env (plusp (length env)))
        (probe-file env)
        (probe-file (merge-pathnames ".egclrc" (user-homedir-pathname))))))

(defmethod cached-image-args ((impl (eql :egcl)) image port extra-args)
  "EXTRA-ARGS go before --image, where EGCL takes its runtime options (e.g.
   --heap-size).  The port goes after --, which is how EGCL hands arguments to
   the application rather than interpreting them itself."
  (append extra-args
          (list "--image" (namestring image)
                "--" (princ-to-string port))))

(defun generate-egcl-image-creation-code (output-path slynk-dir)
  "Generate Lisp code that creates the cached EGCL+Slynk core.
   Loaded by `egcl --load'.  EGCL-EXT's names are written qualified: CL-USER
   used to inherit them, and as of EGCL 0.5 it does not."
  (format nil "(in-package :cl-user)

~A

;;; ICL's runtime, baked in.  Injecting it over the wire costs seconds under
;;; EGCL, and INJECT-ICL-RUNTIME skips the work when the version already
;;; matches, so the image carries it and the session starts ready.
~A

~A

(in-package :cl-user)

(defun icl-cached-slynk-main ()
  \"Toplevel for the cached EGCL Slynk image. Reads the port from argv.
   RAW-COMMAND-LINE-ARGUMENTS rather than *COMMAND-LINE-ARGS*: the latter is
   bound in a fresh EGCL process but comes back unbound in a restored core,
   which would make this toplevel fail before it could serve anything.\"
  (let* ((args (rest (member \"--\" (egcl-ext:raw-command-line-arguments)
                             :test #'string=)))
         (port (when (first args) (parse-integer (first args) :junk-allowed t))))
    ;; Signalling is how a saved toplevel fails under EGCL: the runtime reports
    ;; an unhandled error and exits unsuccessfully.
    (unless port
      (error \"Usage: egcl --image <core> -- <port> (got ~~S)\" args))
    ;; Note that Slynk's log output cannot be bound around CREATE-SERVER the way
    ;; the SBCL image binds it: EGCL's CREATE-SERVER serves the accept loop and
    ;; never returns, so a binding there would swallow the session's output too.
~A))

(format t \"~~&Saving cached Slynk image to ~~A...~~%\" ~S)
(finish-output)
(egcl-ext:save-lisp-and-die ~S :toplevel #'icl-cached-slynk-main)"
          (generate-egcl-slynk-load-code slynk-dir)
          *icl-runtime-phase1*
          (format nil *icl-runtime-phase2-template* +version+)
          (generate-egcl-slynk-serve-code "port")
          (namestring output-path)
          (namestring output-path)))

(defmethod build-cached-image ((impl (eql :egcl)) program output-path)
  (let ((slynk-dir (find-bundled-slynk-directory)))
    (unless slynk-dir
      (warn "Cannot find Slynk directory for image caching")
      (return-from build-cached-image nil))

    (format t "~&; Creating cached EGCL+Slynk image (one-time setup)...~%")
    (force-output)

    ;; The build script goes through a file rather than --eval: EGCL's documented
    ;; build route is `egcl --load build.lisp', and a file keeps a multi-kilobyte
    ;; form out of argv.  The user's init file is deliberately NOT skipped — it
    ;; is baked into the image (and hashed into the cache key) so that an EGCL
    ;; session started from the image has the same ASDF/ocicl setup an ordinary
    ;; one would.
    (let ((script (merge-pathnames (format nil "icl-egcl-build-~D.lisp" (get-universal-time))
                                   (icl-cache-directory))))
      (unwind-protect
           (progn
             (with-open-file (out script :direction :output :if-exists :supersede)
               (write-string (generate-egcl-image-creation-code output-path slynk-dir) out)
               (terpri out))
             (let ((process (sb-ext:run-program program
                                                (list "--load" (namestring script))
                                                :search t
                                                :wait t
                                                :output *standard-output*
                                                :error *error-output*)))
               (if (and (zerop (sb-ext:process-exit-code process))
                        (probe-file output-path))
                   (progn
                     (format t "~&; Cached image created: ~A~%" output-path)
                     output-path)
                   (progn
                     (warn "Failed to create cached EGCL image")
                     nil))))
        (ignore-errors (delete-file script))))))

;;; -------------------------------------------------------------------------
;;; Miser
;;; -------------------------------------------------------------------------
;;;
;;; MISER-EXE:SAVE-THE-WORLD writes the running world to a file that `miser
;;; FILE ARG...' starts again, calling the toplevel named at save time.  Slynk
;;; loads through ASDF as it does uncached, so the image differs from an
;;; ordinary start only in having that load already done.
;;;
;;; A world cannot be saved while other threads run, which is why the image
;;; holds Slynk loaded but not serving: the server starts in the toplevel.

(defmethod image-cache-supported-p ((impl (eql :miser)))
  t)

(defmethod implementation-version-string ((impl (eql :miser)))
  "Miser's version and ABI fingerprint, e.g. \"dev-6B600ECA40823F49\".
   The version alone will not do: a development build reports \"dev\" however
   much it has changed, and a world only restarts on a VM with the ABI it was
   saved under.  The fingerprint is what Miser itself keys compiled files on."
  (let* ((program (or (find-lisp-program :miser) "miser"))
         (result (ignore-errors
                   (uiop:run-program
                    (list program "-e"
                          "(format t \"~A-~X\" (lisp-implementation-version) (miser-ext:abi-fingerprint))")
                    :output '(:string :stripped t)
                    :ignore-error-status t))))
    (if (and (stringp result)
             (plusp (length result))
             (every (lambda (char) (or (alphanumericp char) (find char "-._")))
                    result))
        result
        (program-version-token program))))

(defmethod cached-image-args ((impl (eql :miser)) image port extra-args)
  "The world first, then the port.  Miser takes no runtime options of its own
   ahead of the file, and a world with its own toplevel receives everything
   after it as program arguments, so EXTRA-ARGS follow the port where code
   running in the backend can read them."
  (append (list (namestring image) (princ-to-string port))
          extra-args))

(defun generate-miser-image-creation-code (output-path slynk-dir)
  "Generate Lisp code that saves the cached Miser+Slynk world."
  (format nil "(require :asdf)
(push ~S asdf:*central-registry*)
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream))
      (*trace-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system :slynk)))

;; Pre-configure Slynk (disable auth/secret), as the SBCL image does
(let ((secret (find-symbol \"SLY-SECRET\" :slynk)))
  (when secret (setf (symbol-function secret) (lambda () nil))))
(let ((auth (find-symbol \"AUTHENTICATE-CLIENT\" :slynk)))
  (when auth (setf (symbol-function auth) (lambda (stream) (declare (ignore stream)) nil))))
(let ((x (find-symbol \"*TRANSLATING-SWANK-TO-SLYNK*\" :slynk-rpc)))
  (when x (setf (symbol-value x) nil)))

(defun icl-cached-slynk-main ()
  \"Toplevel for the cached Miser Slynk world.  Reads the port from argv.\"
  (let ((port (let ((arg (first (miser-sys:program-arguments))))
                (and arg (parse-integer arg :junk-allowed t)))))
    (unless port
      (format *error-output* \"Usage: miser <world> <port>~~%\")
      (miser-sys:exit 1))
    ;; Add current working directory to ASDF registry (allows loading local .asd files)
    (push (uiop:getcwd) asdf:*central-registry*)
    ;; Send worker threads' debug and query I/O through stdout, which ICL reads
    (let ((bindings-var (find-symbol \"*DEFAULT-WORKER-THREAD-BINDINGS*\" :slynk)))
      (when bindings-var
        (let ((io (make-two-way-stream *standard-input* *standard-output*)))
          (setf (symbol-value bindings-var)
                (list (cons '*debug-io* io)
                      (cons '*query-io* io)
                      (cons '*terminal-io* io))))))
    ;; Start the server quietly.  Slynk's init hook points *log-output* at
    ;; *error-output*, so both are bound.
    (let* ((null-stream (make-broadcast-stream))
           (*standard-output* null-stream)
           (*error-output* null-stream))
      (funcall (find-symbol \"CREATE-SERVER\" :slynk) :port port :dont-close t))
    ;; The toplevel returning ends the process
    (loop (sleep 60))))

(format t \"~~&Saving cached Slynk image to ~~A...~~%\" ~S)
(finish-output)
(miser-exe:save-the-world ~S :toplevel 'icl-cached-slynk-main :exit t)"
          (uiop:unix-namestring slynk-dir)
          (namestring output-path)
          (namestring output-path)))

(defmethod build-cached-image ((impl (eql :miser)) program output-path)
  (let ((slynk-dir (find-slynk-asd)))
    (unless slynk-dir
      (warn "Cannot find Slynk directory for image caching")
      (return-from build-cached-image nil))

    (format t "~&; Creating cached Miser+Slynk image (one-time setup)...~%")
    (force-output)

    ;; The build script is a file because that is how Miser runs a program:
    ;; `miser FILE' runs it and exits.
    (let ((script (merge-pathnames (format nil "icl-miser-build-~D.lisp" (get-universal-time))
                                   (icl-cache-directory))))
      (unwind-protect
           (progn
             (with-open-file (out script :direction :output :if-exists :supersede)
               (write-string (generate-miser-image-creation-code output-path slynk-dir) out)
               (terpri out))
             (let ((process (sb-ext:run-program program
                                                (list (namestring script))
                                                :search t
                                                :wait t
                                                :output *standard-output*
                                                :error *error-output*)))
               (if (and (zerop (sb-ext:process-exit-code process))
                        (probe-file output-path))
                   (progn
                     (format t "~&; Cached image created: ~A~%" output-path)
                     output-path)
                   (progn
                     (warn "Failed to create cached Miser image")
                     nil))))
        (ignore-errors (delete-file script))))))
