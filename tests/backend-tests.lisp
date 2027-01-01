;;; tests/backend-tests.lisp --- Tests for backend functions
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2025  Anthony Green <green@moxielogic.com>

(in-package #:icl-tests)

(def-suite backend-tests
  :description "Tests for backend functions"
  :in icl-tests)

(in-suite backend-tests)

;;; port-in-use-p tests

(test port-in-use-p-returns-boolean
  "Test that port-in-use-p returns a boolean"
  (let ((result (icl::port-in-use-p 59999)))
    (is (typep result 'boolean))))

(test find-free-port-returns-integer
  "Test that find-free-port returns a valid port number"
  (let ((port (icl::find-free-port 50000)))
    (is (integerp port))
    (is (>= port 50000))
    (is (<= port 65535))))

(test find-free-port-different-starts
  "Test find-free-port with different starting points"
  (let ((port1 (icl::find-free-port 51000))
        (port2 (icl::find-free-port 52000)))
    (is (>= port1 51000))
    (is (>= port2 52000))))

;;; Lisp implementation detection tests

(test lisp-available-nil
  "Test that nil implementation returns nil"
  (is (not (icl::lisp-available-p nil))))

(test get-lisp-args-unknown
  "Test that get-lisp-args returns nil for unknown implementation"
  ;; Should return nil for unknown implementation
  (is (null (icl::get-lisp-args :nonexistent-lisp))))

(test get-lisp-eval-arg-defaults
  "Test that get-lisp-eval-arg returns default for known implementations"
  ;; SBCL should have --eval
  (is (stringp (icl::get-lisp-eval-arg :sbcl))))

(test configure-lisp-new-implementation
  "Test that configure-lisp builds a proper plist for unknown implementations (issue #44)"
  (let ((icl::*lisp-implementations* (copy-tree icl::*lisp-implementations*)))
    (icl:configure-lisp :test-lisp-44 :program "test-lisp")
    (let ((entry (assoc :test-lisp-44 icl::*lisp-implementations*)))
      (is (not (null entry)))
      ;; A dotted tail here would make getf signal "malformed property list"
      (is (string= "test-lisp" (getf (rest entry) :program)))
      (is (string= "--eval" (getf (rest entry) :eval-arg))))))

;;; --embed-origin: another loopback page may frame the browser interface

(test embed-origin-accepts-only-loopback-origins
  "Only a loopback page, such as a local dashboard, may be named."
  (is-true (icl::valid-embed-origin-p "http://127.0.0.1:8080"))
  (is-true (icl::valid-embed-origin-p "http://localhost:3000"))
  (is-true (icl::valid-embed-origin-p "https://[::1]:8443"))
  (is-true (icl::valid-embed-origin-p "http://127.0.0.1"))
  (is-false (icl::valid-embed-origin-p "http://example.com:8080"))
  (is-false (icl::valid-embed-origin-p "http://127.0.0.1:8080/path"))
  (is-false (icl::valid-embed-origin-p "http://127.0.0.1.evil.example"))
  (is-false (icl::valid-embed-origin-p "*"))
  (is-false (icl::valid-embed-origin-p "http://127.0.0.1:8080 https://evil.example")))

(test browser-policy-frames-only-self-unless-embedded
  "frame-ancestors names ICL itself, and each embed origin."
  (let ((icl::*embed-origins* nil))
    (is (search "frame-ancestors 'self';" (icl::browser-content-security-policy))))
  (let ((icl::*embed-origins* '("http://127.0.0.1:8080" "http://localhost:9090")))
    (is (search "frame-ancestors 'self' http://127.0.0.1:8080 http://localhost:9090;"
                (icl::browser-content-security-policy)))))

;;; Miser backend wiring

(test miser-implementation-entry
  "Miser is a known implementation, invoked as `miser --eval <form>'"
  (let ((entry (assoc :miser icl::*lisp-implementations*)))
    (is (not (null entry)))
    (is (string= "miser" (getf (rest entry) :program)))
    (is (string= "--eval" (icl::get-lisp-eval-arg :miser)))))

(test miser-in-autodetect-order
  "Miser can be auto-detected, but only after the conventional implementations"
  (let ((order icl::*lisp-implementation-order*))
    (is (member :miser order))
    (is (< (position :clasp order) (position :miser order)))))

(test miser-uses-the-asdf-bootstrap
  "Miser ships ASDF and Gray streams, so unlike EGCL it needs no bootstrap of
   its own"
  (let ((code (icl::generate-slynk-init :miser 4005)))
    (is (search "load-system" code))
    (is (search ":port 4005" code))))

(test miser-cached-image
  "Miser saves a world restarted as `miser <world> <port>', user args after"
  (is-true (icl::image-cache-supported-p :miser))
  (is (equal '("/tmp/x.core" "4005" "--flag")
             (icl::cached-image-args :miser #p"/tmp/x.core" 4005 '("--flag"))))
  (let ((code (icl::generate-miser-image-creation-code #p"/tmp/x.core" #p"/tmp/slynk/")))
    (is (search "/tmp/slynk/" code))
    (is (search "save-the-world \"/tmp/x.core\"" code))
    (is (search "program-arguments" code))))

;;; EGCL backend wiring

(test egcl-implementation-entry
  "EGCL is a known implementation, invoked as `egcl --eval <form>'"
  (let ((entry (assoc :egcl icl::*lisp-implementations*)))
    (is (not (null entry)))
    (is (string= "egcl" (getf (rest entry) :program)))
    (is (string= "--eval" (icl::get-lisp-eval-arg :egcl)))))

(test egcl-in-autodetect-order
  "EGCL can be auto-detected, and comes last so an experimental
   implementation never diverts a session away from a conventional one"
  (is (member :egcl icl::*lisp-implementation-order*))
  (is (eq :egcl (first (last icl::*lisp-implementation-order*)))))

(test egcl-slynk-load-code-covers-every-file
  "The EGCL bootstrap loads each of *egcl-slynk-files* from the Slynk directory"
  (let ((code (icl::generate-egcl-slynk-load-code #p"/tmp/slynk/")))
    (is (search "/tmp/slynk/" code))
    (dolist (file icl::*egcl-slynk-files*)
      (is (search file code)
          "Bootstrap code does not load ~A" file))
    ;; The EGCL backend proper, and the two shim files, are the point of the
    ;; fixed order: ASDF cannot supply them.
    (is (search "backend/egcl" code))))

(test egcl-serve-code-disables-indentation-sync
  "Slynk's per-reply indentation scan runs inline on EGCL's single-threaded
   connection and costs seconds, so the bootstrap turns it off"
  (let ((code (icl::generate-egcl-slynk-serve-code "4005")))
    (is (search "*CONFIGURE-EMACS-INDENTATION*" code))
    (is (search "*LOG-OUTPUT*" code))
    (is (search "CREATE-SERVER" code))
    (is (search ":port 4005" code))))

(test egcl-slynk-init-is-not-the-asdf-bootstrap
  "EGCL gets its own bootstrap; every other backend keeps the ASDF one"
  (let ((sbcl-code (icl::generate-slynk-init :sbcl 4005)))
    (is (search "load-system" sbcl-code))
    (is (not (search "backend/egcl" sbcl-code)))))

;;; Image cache protocol

(test image-cache-supported-implementations
  "SBCL and EGCL can dump a world ICL knows how to restart; others cannot"
  (is-true (icl::image-cache-supported-p :sbcl))
  (is-true (icl::image-cache-supported-p :egcl))
  (is-false (icl::image-cache-supported-p :ecl))
  (is-false (icl::image-cache-supported-p :ccl))
  (is-false (icl::image-cache-supported-p :nonexistent-lisp)))

(test sbcl-cached-image-args
  "SBCL restarts with --core, and user args land before it so that runtime
   options like --dynamic-space-size take effect"
  (let ((args (icl::cached-image-args :sbcl #p"/tmp/i.core" 4005
                                      '("--dynamic-space-size" "8192"))))
    (is (equal '("--noinform" "--dynamic-space-size" "8192"
                 "--core" "/tmp/i.core" "4005")
               args))))

(test egcl-cached-image-args
  "EGCL restarts with --image, and the port goes after -- so EGCL hands it to
   the application instead of interpreting it"
  (let ((args (icl::cached-image-args :egcl #p"/tmp/i.core" 4005
                                      '("--heap-size" "1G"))))
    (is (equal '("--heap-size" "1G" "--image" "/tmp/i.core" "--" "4005")
               args))))

(test cached-image-path-is-per-implementation
  "The cache key names the implementation, so two backends cannot collide"
  (let ((sbcl-path (file-namestring (icl::cached-image-path :sbcl)))
        (egcl-path (file-namestring (icl::cached-image-path :egcl))))
    (is (search "-sbcl-" sbcl-path))
    (is (search "-egcl-" egcl-path))
    (is (search icl::+version+ sbcl-path))
    (is (string/= sbcl-path egcl-path))))

(test program-version-token-unknown-program
  "A missing implementation reports \"unknown\" rather than erroring, so the
   cache key stays well-formed"
  (is (string= "unknown"
               (icl::program-version-token "icl-no-such-program-exists"))))

(test file-content-hash-missing-file
  "A user with no init file still gets a stable cache key"
  (is (string= "noinit" (icl::file-content-hash nil)))
  (is (string= "noinit" (icl::file-content-hash #p"/tmp/icl-no-such-file"))))
