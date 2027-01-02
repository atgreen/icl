;;; specials.lisp --- Special variables and constants for ICL
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2025  Anthony Green <green@moxielogic.com>

(in-package #:icl)

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Foreign Library Configuration
;;; ─────────────────────────────────────────────────────────────────────────────

;;; Close osicat's foreign library before image is saved.
;;; This prevents the absolute build path from being saved.
;;; The library will be reopened at runtime via ldconfig.
;;; Only needed on POSIX systems where osicat is used.
#+(and sbcl (not windows))
(pushnew
 (lambda ()
   (ignore-errors
     (cffi:close-foreign-library :libosicat)))
 sb-ext:*save-hooks*)

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Version
;;; ─────────────────────────────────────────────────────────────────────────────

(version-string:define-version-parameter +version+ :icl)

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Package Context
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *icl-package* (find-package :cl-user)
  "Current package context for evaluation (local package object, may be NIL for remote-only packages).")

(defvar *icl-package-name* "COMMON-LISP-USER"
  "Name of the current package for prompt display.
   This tracks the package in the inferior Lisp, which may not exist locally.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Prompts
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *prompt-string* "~A> "
  "Format string for primary prompt. ~A is replaced with package name.")

(defvar *continuation-prompt* ".. "
  "Prompt displayed for multi-line input continuation.")

(defvar *result-prefix* "=> "
  "Prefix for displaying evaluation results.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; History Variables (Standard CL Convention)
;;; ─────────────────────────────────────────────────────────────────────────────

;;; Note: We shadow these from CL package to maintain our own REPL history
;;; independent of any outer REPL.

(defvar icl-* nil "Most recent primary value.")
(defvar icl-** nil "Second most recent primary value.")
(defvar icl-*** nil "Third most recent primary value.")

;;; IRB-style shortcuts (easier to type than icl:icl-*)
(defvar _ nil "Most recent primary value (IRB-style).")
(defvar __ nil "Second most recent primary value (IRB-style).")
(defvar ___ nil "Third most recent primary value (IRB-style).")

(defvar icl-+ nil "Most recent input form.")
(defvar icl-++ nil "Second most recent input form.")
(defvar icl-+++ nil "Third most recent input form.")

(defvar icl-/ nil "Most recent list of all values returned.")
(defvar icl-// nil "Second most recent list of values.")
(defvar icl-/// nil "Third most recent list of values.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; EGCL's Slynk load order
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *egcl-slynk-files*
  '("slynk-match" "slynk-backend" "backend/egcl" "egcl-prelude"
    "slynk-rpc" "slynk" "slynk-completion" "slynk-apropos"
    "egcl-slynk-patch")
  "Slynk source files to LOAD, in order, to bring Slynk up under EGCL.

   EGCL is the one backend ICL cannot bootstrap through ASDF: slynk.asd has no
   #+egcl component, so `asdf:load-system :slynk' would load Slynk without its
   EGCL backend.  slynk-loader.lisp knows about EGCL but pulls in slynk-gray,
   which EGCL's native (non-Gray) streams cannot support — egcl-prelude.lisp
   stubs out the one Gray entry point Slynk actually calls instead.

   Shared by the uncached bootstrap and the cached-image build so the two cannot
   drift.  Both the backend and the two EGCL-specific files come from the sly
   fork ICL vendors (see ocicl.csv).")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Configuration
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *use-multiline-editor* t
  "If T (default), use the multiline editor when terminal supports it.
   If NIL, always use simple line-based input.")

(defvar *inline-hints-enabled* t
  "When T, show inline completion hints (ghost text) when there is exactly one match.")

(defvar *browser-terminal-active* nil
  "T when running the REPL against a browser-based terminal (xterm.js).")

(defvar *browser-terminal-cols* 80
  "Column count of the browser terminal, as last reported by the page.")

(defvar *want-mouse-tracking* nil
  "When T, enter-raw-mode enables SGR mouse tracking.")

(defvar *mouse-tracking-enabled* nil
  "T when mouse tracking sequences have been sent to the terminal.")

(defvar *embed-origins* nil
  "Loopback origins, besides ICL's own, whose pages may frame the browser
   interface (--embed-origin), such as a local dashboard that shows ICL in a tab.")

(defvar *unsafe-visualizations* nil
  "When T, disable security restrictions on visualizations (HTML, Mermaid, Vega).
   Allows JavaScript execution in custom visualize methods.
   Set via --unsafe-visualizations command line option.")

(defvar *viz-package-exclusions* nil
  "List of regex strings for packages to exclude from REGISTER-ICL-VIZ scanning.
   Packages whose names match any regex will be skipped.
   Example: (setf icl:*viz-package-exclusions* '(\"^SB-\" \"^ASDF\"))")

(defvar *capture-backend-output* nil
  "When T, capture backend stdout/stderr and print through the current REPL stream.")

(defvar *active-repl-output* nil
  "Output stream for the currently active REPL, or NIL to use *standard-output*.")

(defvar *active-repl-output-lock* (bt:make-lock "icl-active-repl-output"))

(defun active-repl-output-stream ()
  "Return the currently active REPL output stream."
  (bt:with-lock-held (*active-repl-output-lock*)
    *active-repl-output*))

(defun set-active-repl-output (stream)
  "Set STREAM as the active REPL output stream."
  (bt:with-lock-held (*active-repl-output-lock*)
    (setf *active-repl-output* stream)))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Session Management
;;; ─────────────────────────────────────────────────────────────────────────────

(defstruct (repl-session (:constructor %make-repl-session))
  "Represents an ICL REPL session."
  (id (gensym "SESSION-") :type symbol :read-only t)
  (name "unnamed" :type string)
  (output-stream nil :type (or null stream))
  (input-stream nil :type (or null stream))
  (active-p t :type boolean)
  (created-at (get-universal-time) :type integer :read-only t)
  ;; Per-session history (Phase 3)
  (history nil :type list)
  (history-index nil :type (or null integer))
  (history-saved-buffer nil :type (or null string))
  ;; Per-session search state (Phase 3)
  (search-mode nil :type boolean)
  (search-pattern "" :type string)
  (search-matches nil :type list)
  (search-match-index 0 :type integer)
  (prefix-search-prefix nil :type (or null string))
  (prefix-search-index nil :type (or null integer)))

(defvar *session-registry* (make-hash-table :test 'eq)
  "Registry of all active sessions, keyed by session ID.")

(defvar *session-registry-lock* (bt:make-lock "session-registry"))

(defvar *current-session* nil
  "The session for this thread. Dynamically bound per REPL thread.")

(defvar *primary-session* nil
  "The primary session (TUI) for fallback output routing.")

(defvar *evaluating-session* nil
  "Session that initiated the current Slynk evaluation.")

(defvar *evaluating-session-lock* (bt:make-lock "evaluating-session"))

(defun register-session (session)
  "Register SESSION in the global registry."
  (bt:with-lock-held (*session-registry-lock*)
    (setf (gethash (repl-session-id session) *session-registry*) session)
    (unless *primary-session*
      (setf *primary-session* session)))
  session)

(defun unregister-session (session)
  "Remove SESSION from the global registry."
  (bt:with-lock-held (*session-registry-lock*)
    (remhash (repl-session-id session) *session-registry*)
    (when (eq *primary-session* session)
      (setf *primary-session*
            (loop for s being the hash-values of *session-registry*
                  when (repl-session-active-p s) return s)))))

(defun make-repl-session (&key name output-stream input-stream)
  "Create and register a new REPL session."
  (let ((session (%make-repl-session
                  :name (or name "unnamed")
                  :output-stream output-stream
                  :input-stream input-stream)))
    (register-session session)
    session))

(defun evaluating-session-output-stream ()
  "Return output stream for the session that initiated current evaluation.
   Returns NIL if no session is currently evaluating, allowing callers
   to fall back to *active-repl-output* for async output routing."
  (bt:with-lock-held (*evaluating-session-lock*)
    (let ((session *evaluating-session*))
      (when (and session (repl-session-active-p session))
        (repl-session-output-stream session)))))

(defun browser-history-file ()
  "Return the shared browser history file path."
  (merge-pathnames "history-browser" (state-directory)))

(defun session-history-file (&optional (session *current-session*))
  "Return history file path for SESSION.
   TUI uses main history file, browser REPLs share history-browser."
  (if (or (null session)
          (string= (repl-session-name session) "TUI"))
      (history-file)
      (browser-history-file)))

(defvar *history-file* nil
  "Path to persistent command history file. Computed at runtime.")

(defvar *history-size* 1000
  "Maximum number of history entries to keep.")

(defvar *config-file* nil
  "User configuration file path. Computed at runtime.")

;;; Platform-specific configuration directories
;;; POSIX: XDG Base Directory Specification (https://specifications.freedesktop.org/basedir/latest/)
;;; Windows: %APPDATA% and %LOCALAPPDATA%

(defun config-directory ()
  "Return the configuration directory for ICL.
   Windows: %APPDATA%/icl/
   POSIX: $XDG_CONFIG_HOME/icl/ (default: ~/.config/icl/)"
  #+windows
  (let ((appdata (uiop:getenv "APPDATA")))
    (if (and appdata (> (length appdata) 0))
        (merge-pathnames "icl/" (pathname (concatenate 'string appdata "/")))
        (merge-pathnames "icl/" (user-homedir-pathname))))
  #-windows
  (let ((xdg (uiop:getenv "XDG_CONFIG_HOME")))
    (if (and xdg (> (length xdg) 0))
        (merge-pathnames "icl/" (pathname (concatenate 'string xdg "/")))
        (merge-pathnames ".config/icl/" (user-homedir-pathname)))))

(defun state-directory ()
  "Return the state directory for ICL (for history, logs, etc).
   Windows: %LOCALAPPDATA%/icl/
   POSIX: $XDG_STATE_HOME/icl/ (default: ~/.local/state/icl/)"
  #+windows
  (let ((localappdata (uiop:getenv "LOCALAPPDATA")))
    (if (and localappdata (> (length localappdata) 0))
        (merge-pathnames "icl/" (pathname (concatenate 'string localappdata "/")))
        (merge-pathnames "icl/" (user-homedir-pathname))))
  #-windows
  (let ((xdg (uiop:getenv "XDG_STATE_HOME")))
    (if (and xdg (> (length xdg) 0))
        (merge-pathnames "icl/" (pathname (concatenate 'string xdg "/")))
        (merge-pathnames ".local/state/icl/" (user-homedir-pathname)))))

(defun data-directory ()
  "Return the data directory for ICL (for extracted resources, etc).
   Windows: %LOCALAPPDATA%/icl/
   POSIX: $XDG_DATA_HOME/icl/ (default: ~/.local/share/icl/)"
  #+windows
  (let ((localappdata (uiop:getenv "LOCALAPPDATA")))
    (if (and localappdata (> (length localappdata) 0))
        (merge-pathnames "icl/" (pathname (concatenate 'string localappdata "/")))
        (merge-pathnames "icl/" (user-homedir-pathname))))
  #-windows
  (let ((xdg (uiop:getenv "XDG_DATA_HOME")))
    (if (and xdg (> (length xdg) 0))
        (merge-pathnames "icl/" (pathname (concatenate 'string xdg "/")))
        (merge-pathnames ".local/share/icl/" (user-homedir-pathname)))))

(defun config-file ()
  "Return the config file path, computing it if needed.
   Checks ~/.iclrc first for backwards compatibility, then XDG location."
  (or *config-file*
      (setf *config-file*
            (let ((legacy-config (merge-pathnames ".iclrc" (user-homedir-pathname))))
              (if (probe-file legacy-config)
                  legacy-config
                  (merge-pathnames "config.lisp" (config-directory)))))))

(defun history-file ()
  "Return the history file path, computing it if needed."
  (or *history-file*
      (setf *history-file*
            (merge-pathnames "history" (state-directory)))))

(defun program-exists-p (program)
  "Return T if PROGRAM can be found in PATH.
   Uses portable PATH search instead of shell commands."
  ;; First check if it's an absolute/relative path that exists
  (when (probe-file program)
    (return-from program-exists-p t))
  ;; Search PATH directories.  Note: we deliberately avoid
  ;; UIOP:GETENV-ABSOLUTE-DIRECTORIES here because it signals an error as
  ;; soon as $PATH contains a single relative entry (e.g. an unexpanded
  ;; "~/.dotnet/tools"), which would keep icl from starting at all.  We
  ;; don't actually need the entries to be absolute: MERGE-PATHNAMES /
  ;; PROBE-FILE below resolve a relative entry against the current
  ;; directory, exactly as a POSIX shell does with a relative PATH entry.
  ;; See https://github.com/atgreen/icl/issues/45
  (let ((path-dirs (remove nil (uiop:getenv-pathnames "PATH" :ensure-directory t)))
        ;; On Windows, check common executable extensions
        #+windows (extensions '("" ".exe" ".cmd" ".bat" ".com"))
        #-windows (extensions '("")))
    (dolist (dir path-dirs)
      (dolist (ext extensions)
        (let ((full-path (merge-pathnames (concatenate 'string program ext) dir)))
          (when (probe-file full-path)
            (return-from program-exists-p t)))))
    nil))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Hooks
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *before-eval-hook* nil
  "List of functions called before evaluation. Each receives the form.")

(defvar *after-eval-hook* nil
  "List of functions called after evaluation. Each receives form and values list.")

(defvar *prompt-hook* nil
  "Function to customize prompt. Receives package, returns prompt string.
   If NIL, uses default *prompt-string* format.")

(defvar *error-hook* nil
  "Function called on errors. Receives condition, can handle or decline.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; State
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *input-count* 0
  "Count of inputs processed in this session.")

(defvar *in-repl* nil
  "T when ICL REPL is active.")

(defvar *verbose* nil
  "When T, print verbose startup information.")

(defvar *external-slynk-connection* nil
  "T when connected to an external Slynk server via --connect.
   When NIL, we spawned our own inferior lisp process.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Command Output Capture
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *last-command-output* nil
  "The output from the last command (for use with ,explain).")

(defvar *last-command-name* nil
  "The name of the last command that produced output.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Command Registry
;;; ─────────────────────────────────────────────────────────────────────────────
;;; Defined here (rather than in commands/registry.lisp) so that completion.lisp,
;;; which is loaded earlier and inlines the COMMAND accessors, sees the structure
;;; definition at compile time.

(defvar *commands* (make-hash-table :test 'equal)
  "Registry of available commands, keyed by lowercase name.")

(defstruct (command (:constructor make-command))
  "A registered ICL command."
  (name nil :type symbol)
  (aliases nil :type list)
  (function nil :type function)
  (argspec nil :type list)
  (documentation nil :type (or null string)))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Last Action Tracking
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *last-was-error* nil
  "T if the last REPL action resulted in an error.")

(defvar *last-debug-info* nil
  "Structured debug info plist from last error:
   :condition-type, :condition-message, :restarts, :frames.")

(defvar *pending-debug-event* nil
  "Debug event from Slynk dispatcher thread, waiting for TUI handling.")
(defvar *debug-return-received* nil
  "T when :debug-return event received, signaling debugger session ended.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Extended REPL History (for MCP access)
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *repl-history* nil
  "List of recent REPL interactions: ((input result error-p) ...).
   Most recent first. Used by MCP server for get_repl_history tool.")

(defvar *repl-history-max* 50
  "Maximum number of REPL interactions to keep in *repl-history*.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; AI CLI Configuration
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *ai-cli* nil
  "AI CLI tool to use for ,explain command.
   Valid values: :claude, :gemini, :codex, or NIL for auto-detect.
   Auto-detection tries claude, gemini, codex in order.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Color Configuration (tuition complete-color objects)
;;; ─────────────────────────────────────────────────────────────────────────────

;;; Syntax highlighting colors — set by apply-terminal-theme
(defvar *hl-keyword-color* nil
  "Complete-color for keywords (like :foo).")
(defvar *hl-string-color* nil
  "Complete-color for string literals.")
(defvar *hl-comment-color* nil
  "Complete-color for comments.")
(defvar *hl-number-color* nil
  "Complete-color for numeric literals.")
(defvar *hl-symbol-color* nil
  "Complete-color for regular symbols.")
(defvar *hl-package-color* nil
  "Complete-color for package prefixes.")
(defvar *hl-special-color* nil
  "Complete-color for special forms and macros.")

;;; Paren colors — set by apply-terminal-theme
(defvar *hl-paren-color* nil
  "Complete-color for parentheses.")
(defvar *hl-paren-match-bg-color* nil
  "Complete-color for matching paren background.")
(defvar *hl-paren-mismatch-bg-color* nil
  "Complete-color for mismatched paren background.")

;;; Text style flags — set by apply-terminal-theme
(defvar *comment-italic* t
  "Whether comments should be rendered in italic.")
(defvar *special-bold* t
  "Whether special forms should be rendered in bold.")
(defvar *keyword-bold* nil
  "Whether keywords should be rendered in bold.")

;;; UI colors — set by apply-terminal-theme
(defvar *color-prompt* nil
  "Complete-color for main prompt.")
(defvar *color-package* nil
  "Complete-color for package name in prompt.")
(defvar *color-error* nil
  "Complete-color for error messages.")
(defvar *color-warning* nil
  "Complete-color for warning messages.")
(defvar *color-info* nil
  "Complete-color for info messages.")
(defvar *color-dim* nil
  "Complete-color for dimmed/secondary text.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; ANSI Escape Sequences
;;; ─────────────────────────────────────────────────────────────────────────────

;;; Common control sequences
(defvar *ansi-reset* (format nil "~C[0m" #\Escape)
  "Reset all text attributes.")
(defvar *ansi-bold* (format nil "~C[1m" #\Escape)
  "Bold text.")
(defvar *ansi-dim* (format nil "~C[2m" #\Escape)
  "Dim text.")
(defvar *ansi-reverse* (format nil "~C[7m" #\Escape)
  "Reverse video.")

;;; Color sequences (generated by refresh-ansi-codes from complete-color objects)
(defvar *ansi-prompt* nil
  "ANSI sequence for prompt color.")
(defvar *ansi-package* nil
  "ANSI sequence for package color.")
(defvar *ansi-error* nil
  "ANSI sequence for error color.")
(defvar *ansi-warning* nil
  "ANSI sequence for warning color.")
(defvar *ansi-info* nil
  "ANSI sequence for info color.")
(defvar *ansi-fg-gray* nil
  "ANSI sequence for gray text.")
