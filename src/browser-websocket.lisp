;;; browser-websocket.lisp --- WebSocket handlers and streams for ICL browser
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2025  Anthony Green <green@moxielogic.com>
;;;
;;; This module provides WebSocket resource classes, message handlers,
;;; send helpers, and Gray streams for the browser REPL.

(in-package #:icl)

;;; ─────────────────────────────────────────────────────────────────────────────
;;; HTML Sanitization for Visualizations
;;; ─────────────────────────────────────────────────────────────────────────────

(defparameter *visualization-html-policy*
  (sanitize-html:make-policy
   :allowed-tags '("html" "head" "body" "div" "span" "p" "br" "hr"
                   "b" "i" "em" "strong" "u" "s" "sub" "sup"
                   "h1" "h2" "h3" "h4" "h5" "h6"
                   "table" "thead" "tbody" "tfoot" "tr" "td" "th" "caption" "colgroup" "col"
                   "ul" "ol" "li" "dl" "dt" "dd"
                   "pre" "code" "blockquote"
                   "a" "img"
                   "style" "title" "meta")
   :allowed-attributes '("class" "id" "style" "href" "src" "alt" "title"
                         "width" "height" "colspan" "rowspan" "scope"
                         "border" "cellpadding" "cellspacing" "align" "valign"
                         "charset" "name" "content"))
  "Security policy for HTML visualizations. Allows safe formatting but blocks scripts and event handlers.")

(defun sanitize-visualization-html (html-content)
  "Sanitize HTML content for safe display in the browser.
   Removes scripts, event handlers, and other potentially dangerous content.
   When *unsafe-visualizations* is T, returns content unchanged."
  (if *unsafe-visualizations*
      html-content
      (handler-case
          (sanitize-html:sanitize html-content *visualization-html-policy*)
        (error (e)
          (declare (ignore e))
          ;; If sanitization fails, return a safe error message
          "<div style='color:red;'>Error: Could not safely render HTML content</div>"))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; WebSocket Resource
;;; ─────────────────────────────────────────────────────────────────────────────

(defclass repl-resource (hunchensocket:websocket-resource)
  ((repl-thread :accessor repl-thread :initform nil)
   (input-queue :accessor input-queue :initform (make-instance 'chanl:unbounded-channel)))
  (:documentation "WebSocket resource for REPL connections."))

;; Notebook per-cell editor registry (defined here so the message handler,
;; which references NB-EDITOR-CHANNEL, sees the structure at compile time).
(defstruct nb-editor cell-id channel in-stream out-stream thread)

(defvar *nb-editors* (make-hash-table :test 'equal)
  "Active notebook cell editors, keyed by cell id.")
(defvar *nb-editors-lock* (bt:make-lock "nb-editors"))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; WebSocket Keepalive
;;; ─────────────────────────────────────────────────────────────────────────────

(defun start-ws-keepalive ()
  "Start the WebSocket keepalive thread if not already running."
  (unless *ws-keepalive-thread*
    (setf *ws-keepalive-thread*
          (bt:make-thread
           (lambda ()
             (loop
               (sleep *ws-keepalive-interval*)
               (when *repl-resource*
                 (dolist (client (hunchensocket:clients *repl-resource*))
                   (ignore-errors
                     (hunchensocket:send-ping client))))))
           :name "ws-keepalive"))))

(defun stop-ws-keepalive ()
  "Stop the WebSocket keepalive thread."
  (when (and *ws-keepalive-thread* (bt:thread-alive-p *ws-keepalive-thread*))
    (bt:destroy-thread *ws-keepalive-thread*))
  (setf *ws-keepalive-thread* nil))

(defclass repl-client (hunchensocket:websocket-client)
  ()
  (:documentation "A connected REPL client."))

(defun websocket-origin-host (origin)
  "Extract the host from an Origin header value like \"scheme://host:port\".
   Handles bracketed IPv6 literals (e.g. \"[::1]\"). Returns the host string,
   or NIL if ORIGIN has no scheme separator."
  (let ((sep (search "://" origin)))
    (when sep
      ;; Authority is everything after \"://\"; an Origin carries no path, but
      ;; strip one defensively before splitting host from port.
      (let* ((authority (subseq origin (+ sep 3)))
             (authority (subseq authority 0 (position #\/ authority))))
        (if (and (plusp (length authority)) (char= (char authority 0) #\[))
            ;; IPv6 literal: host is up to and including the closing bracket.
            ;; The bracket must end the authority or be followed by ":port" —
            ;; reject trailing garbage like "[::1].evil.com".
            (let ((close (position #\] authority)))
              (when (and close
                         (or (= (1+ close) (length authority))
                             (char= (char authority (1+ close)) #\:)))
                (subseq authority 0 (1+ close))))
            ;; Host is everything up to the port separator.
            (subseq authority 0 (position #\: authority)))))))

(defun valid-websocket-origin-p (client)
  "Check if the WebSocket connection has a valid origin (localhost only).
   This prevents cross-site WebSocket hijacking attacks.  The host is matched
   exactly against the loopback allow-list, so a spoofed origin whose host
   merely contains a loopback substring (e.g. http://127.0.0.1.evil.com) is
   rejected (CWE-346)."
  (let ((origin (hunchentoot:header-in :origin (hunchensocket:client-request client))))
    (or (null origin)  ; No origin header (same-origin request)
        (let ((host (websocket-origin-host origin)))
          (and host
               (member host '("127.0.0.1" "localhost" "[::1]") :test #'string=))))))

(defmethod hunchensocket:client-connected ((resource repl-resource) client)
  ;; Validate WebSocket origin - prevent cross-site WebSocket hijacking
  (unless (valid-websocket-origin-p client)
    (hunchensocket:close-connection client :reason "Invalid origin")
    (return-from hunchensocket:client-connected))
  ;; Only allow one browser connection at a time
  (let ((existing-clients (remove client (hunchensocket:clients resource))))
    (when existing-clients
      ;; Close the new connection - only one browser allowed
      (hunchensocket:close-connection client :reason "Only one browser connection allowed")
      (return-from hunchensocket:client-connected)))
  ;; Start keepalive to prevent connection timeouts
  (start-ws-keepalive)
  ;; Send current theme to newly connected client
  ;; (The REPL thread starts later, when the terminal sends 'terminal-ready'.)
  (when *current-browser-theme*
    (send-browser-theme-to-client client *current-browser-theme*)))

(defmethod hunchensocket:client-disconnected ((resource repl-resource) client)
  (declare (ignore client))
  ;; Stop keepalive when no more clients are connected
  (unless (hunchensocket:clients resource)
    (stop-ws-keepalive)))

(defun parse-browser-message (message)
  "Parse a websocket MESSAGE from the browser into a hash-table, or NIL when it
is not a JSON object. A single string may be as long as the whole message:
jzon's default 1 MiB string limit silently dropped saves with large outputs
and uploads of files over ~768 KB."
  (handler-case
      (let ((json (com.inuoe.jzon:parse
                   message
                   :max-string-length (max 1 (min (1- array-dimension-limit)
                                                  (length message))))))
        (and (hash-table-p json) json))
    (error (e)
      (browser-log "WS message dropped (~:D chars): ~A" (length message) e)
      nil)))

(defmethod hunchensocket:text-message-received ((resource repl-resource) client message)
  "Handle incoming WebSocket messages."
  (let ((json (parse-browser-message message)))
    (when json
      (let ((type (gethash "type" json)))
        (browser-log "WS message received: type=~S" type)
        (cond
          ;; Terminal ready - start the REPL thread
          ((string= type "terminal-ready")
           (unless (repl-thread resource)
             (start-browser-repl-thread))
           ;; If a notebook is pending (e.g. ,notebook launched the browser
           ;; from the terminal), open it now that the page has connected.
           (when *current-notebook*
             (open-notebook-panel *current-notebook*)))

          ;; Terminal was fitted to its pane - remember the width for wrapping
          ((string= type "terminal-resize")
           (let ((cols (gethash "cols" json)))
             (when (and (integerp cols) (plusp cols))
               (setf *browser-terminal-cols* cols))))

          ;; Terminal input - send each character
          ((string= type "input")
           (let ((data (gethash "data" json)))
             (when data
               ;; Check for Ctrl-C (char code 3) during evaluation
               (when (and *eval-in-progress*
                          (find (code-char 3) data))
                 (interrupt-backend-eval))
               ;; Send each character to the input queue
               (loop for char across data
                     do (chanl:send (input-queue resource) char)))))

          ;; Paste - send as bracketed paste (ESC[200~ ... ESC[201~)
          ((string= type "paste")
           (let ((data (gethash "data" json)))
             (when data
               ;; Send bracketed paste start sequence
               (chanl:send (input-queue resource) #\Escape)
               (chanl:send (input-queue resource) #\[)
               (chanl:send (input-queue resource) #\2)
               (chanl:send (input-queue resource) #\0)
               (chanl:send (input-queue resource) #\0)
               (chanl:send (input-queue resource) #\~)
               ;; Send the pasted content
               (loop for char across data
                     do (chanl:send (input-queue resource) char))
               ;; Send bracketed paste end sequence
               (chanl:send (input-queue resource) #\Escape)
               (chanl:send (input-queue resource) #\[)
               (chanl:send (input-queue resource) #\2)
               (chanl:send (input-queue resource) #\0)
               (chanl:send (input-queue resource) #\1)
               (chanl:send (input-queue resource) #\~))))

          ;; Request packages list
          ((string= type "get-packages")
           (send-packages-list client))

          ;; Request symbols for a package
          ((string= type "get-symbols")
           (let ((pkg (gethash "package" json)))
             (when pkg
               (send-symbols-list client pkg))))

          ;; Request symbol info
          ((string= type "get-symbol-info")
           (let ((pkg (gethash "package" json))
                 (name (gethash "name" json)))
             (browser-log "WS get-symbol-info: pkg=~S name=~S" pkg name)
             (when (and pkg name)
               (send-symbol-info client pkg name))))

          ;; Inspect object (with panel ID for multi-inspector support)
          ((string= type "inspect")
           (let ((form (gethash "form" json))
                 (panel-id (gethash "panelId" json))
                 (pkg (gethash "package" json)))
             (browser-log "WS inspect: form=~S panel-id=~S pkg=~S" form panel-id pkg)
             (when form
               (bt:make-thread
                (lambda ()
                  (send-inspection client form panel-id pkg))
                :name "inspect-handler"))))

          ;; Inspector drill-down action
          ((string= type "inspector-action")
           (let ((index (gethash "index" json))
                 (panel-id (gethash "panelId" json)))
             (browser-log "WS inspector-action: index=~S panel-id=~S" index panel-id)
             (when index
               (bt:make-thread
                (lambda ()
                  (send-inspector-action client index panel-id))
                :name "inspector-action-handler"))))

          ;; Inspector go back
          ((string= type "inspector-pop")
           (let ((panel-id (gethash "panelId" json)))
             (browser-log "WS inspector-pop: panel-id=~S" panel-id)
             (bt:make-thread
              (lambda ()
                (send-inspector-pop client panel-id))
              :name "inspector-pop-handler")))

          ;; Inspector navigation (Phase 6)
          ((string= type "inspector-nav")
           (let ((panel-id (gethash "panelId" json))
                 (direction (gethash "direction" json))
                 (action-index (gethash "actionIndex" json)))
             (browser-log "WS inspector-nav: panel-id=~S direction=~S action=~S" panel-id direction action-index)
             (bt:make-thread
              (lambda ()
                (send-inspector-nav client panel-id direction action-index))
              :name "inspector-nav-handler")))

          ;; Inspector history navigation (Phase 6)
          ((string= type "inspector-history")
           (let ((panel-id (gethash "panelId" json))
                 (direction (gethash "direction" json)))
             (browser-log "WS inspector-history: panel-id=~S direction=~S" panel-id direction)
             (bt:make-thread
              (lambda ()
                (send-inspector-history client panel-id direction))
              :name "inspector-history-handler")))

          ;; Inspector context evaluation
          ((string= type "inspector-eval")
           (let ((panel-id (gethash "panelId" json))
                 (form (gethash "form" json)))
             (browser-log "WS inspector-eval: panel-id=~S form=~S" panel-id form)
             (bt:make-thread
              (lambda ()
                (send-inspector-eval client panel-id form))
              :name "inspector-eval-handler")))

          ;; Inspector expand (inline tree expansion)
          ((string= type "inspector-expand")
           (let ((panel-id (gethash "panelId" json))
                 (action-index (gethash "actionIndex" json))
                 (entry-id (gethash "entryId" json)))
             (browser-log "WS inspector-expand: panel-id=~S action-index=~S entry-id=~S"
                          panel-id action-index entry-id)
             (bt:make-thread
              (lambda ()
                (send-inspector-expand client panel-id action-index entry-id))
              :name "inspector-expand-handler")))

          ;; Click on symbol in REPL - update all panels
          ;; Run in separate thread to avoid blocking WebSocket handler
          ((string= type "symbol-click")
           (let ((symbol-string (gethash "symbol" json))
                 (source (gethash "source" json)))
             (browser-log "WS symbol-click: symbol=~S source=~S" symbol-string source)
             (when symbol-string
               (bt:make-thread
                (lambda ()
                  (send-symbol-click-response client symbol-string source))
                :name "symbol-click-handler"))))

          ;; Get source location for symbol (from Symbol Info panel)
          ((string= type "get-source")
           (let ((symbol-name (gethash "symbol" json)))
             (when symbol-name
               (bt:make-thread
                (lambda ()
                  (send-source-for-symbol symbol-name client))
                :name "get-source-handler"))))

          ;; Client reports dark mode preference
          ((string= type "dark-mode-preference")
           (multiple-value-bind (dark-p present-p) (gethash "dark" json)
             ;; Auto-select browser theme based on client preference
             ;; Pass :unknown if field missing, so we don't query the terminal
             (auto-select-browser-theme (if present-p dark-p :unknown))))

          ;; Request current theme
          ((string= type "get-theme")
           (when *current-browser-theme*
             (send-browser-theme-to-client client *current-browser-theme*)))

          ;; Request Lisp implementation info
          ((string= type "get-lisp-info")
           (send-lisp-info client))

          ;; Request class hierarchy graph
          ((string= type "get-class-graph")
           (let ((class-name (gethash "className" json))
                 (package-name (gethash "packageName" json))
                 (panel-id (gethash "panelId" json)))
             (when (and class-name package-name)
               (bt:make-thread
                (lambda ()
                  (send-class-graph client class-name package-name panel-id))
                :name "class-graph-handler"))))

          ;; Request class graph expansion (direct subclasses)
          ((string= type "expand-class-graph")
           (let ((class-name (gethash "className" json))
                 (package-name (gethash "packageName" json))
                 (panel-id (gethash "panelId" json)))
             (when (and class-name package-name)
               (bt:make-thread
                (lambda ()
                  (send-class-graph-expand client class-name package-name panel-id))
                :name "class-graph-expand-handler"))))

          ;; List children names only (for selector popup)
          ((string= type "list-class-children")
           (let ((class-name (gethash "className" json))
                 (package-name (gethash "packageName" json))
                 (panel-id (gethash "panelId" json)))
             (when (and class-name package-name)
               (bt:make-thread
                (lambda ()
                  (send-class-children-list client class-name package-name panel-id))
                :name "list-children-handler"))))

          ;; Add single child to graph
          ((string= type "add-class-child")
           (let ((parent-name (gethash "parentName" json))
                 (parent-pkg (gethash "parentPackage" json))
                 (child-name (gethash "childName" json))
                 (child-pkg (gethash "childPackage" json))
                 (panel-id (gethash "panelId" json)))
             (when (and parent-name child-name)
               (bt:make-thread
                (lambda ()
                  (send-single-child client parent-name parent-pkg child-name child-pkg panel-id))
                :name "add-child-handler"))))

          ;; Refresh hash-table data
          ((string= type "refresh-hashtable")
           (let ((source-expr (gethash "sourceExpr" json))
                 (panel-id (gethash "panelId" json)))
             (when source-expr
               (bt:make-thread
                (lambda ()
                  (send-hashtable-refresh client source-expr panel-id))
                :name "refresh-hashtable-handler"))))

          ;; Refresh Venn diagram data
          ((string= type "refresh-venn")
           (let ((source-expr (gethash "sourceExpr" json))
                 (panel-id (gethash "panelId" json)))
             (when source-expr
               (bt:make-thread
                (lambda ()
                  (send-venn-refresh client source-expr panel-id))
                :name "refresh-venn-handler"))))

          ;; Refresh HTML panel data
          ((string= type "refresh-html")
           (let ((source-expr (gethash "sourceExpr" json))
                 (panel-id (gethash "panelId" json)))
             (when source-expr
               (bt:make-thread
                (lambda ()
                  (send-html-refresh client source-expr panel-id))
                :name "refresh-html-handler"))))

          ;; Refresh SVG panel data
          ((string= type "refresh-svg")
           (let ((source-expr (gethash "sourceExpr" json))
                 (panel-id (gethash "panelId" json)))
             (when source-expr
               (bt:make-thread
                (lambda ()
                  (send-svg-refresh client source-expr panel-id))
                :name "refresh-svg-handler"))))

          ;; Unified viz refresh - evaluates expression and returns appropriate type
          ((string= type "refresh-viz")
           (let ((source-expr (gethash "sourceExpr" json))
                 (panel-id (gethash "panelId" json)))
             (when source-expr
               (bt:make-thread
                (lambda ()
                  (send-viz-refresh client source-expr panel-id))
                :name "refresh-viz-handler"))))

          ;; Hover documentation request from Monaco editor
          ((string= type "hover-doc")
           (let ((request-id (gethash "requestId" json))
                 (symbol-name (gethash "symbol" json)))
             (when (and request-id symbol-name)
               (bt:make-thread
                (lambda ()
                  (send-hover-doc-response client request-id symbol-name))
                :name "hover-doc-handler"))))

          ;; Notebook: run a single code cell and return its outputs
          ((string= type "run-cell")
           (let ((cell-id (gethash "cellId" json))
                 (kind (gethash "kind" json))
                 (source (gethash "source" json)))
             (when source
               ;; Queued, not a thread per message: cells must run in the
               ;; order sent (Run all), one at a time on the Slynk connection.
               (notebook-enqueue-run
                (lambda ()
                  (notebook-handle-run-cell client cell-id kind source))))))

          ;; Notebook: start the ICL editor for a code cell
          ((string= type "edit-cell")
           (let ((cell-id (gethash "cellId" json))
                 (source (gethash "source" json)))
             (when cell-id
               (notebook-start-cell-editor client cell-id (or source "")))))

          ;; Notebook: keystrokes for a cell editor
          ((string= type "cell-key")
           (let ((cell-id (gethash "cellId" json))
                 (data (gethash "data" json)))
             (when (and cell-id data)
               (let ((ed (gethash cell-id *nb-editors*)))
                 (when ed
                   (loop for ch across data
                         do (chanl:send (nb-editor-channel ed) ch)))))))

          ;; Notebook: cancel a cell editor
          ((string= type "stop-cell-edit")
           (let ((cell-id (gethash "cellId" json)))
             (when cell-id
               (notebook-stop-cell-editor cell-id))))

          ;; Notebook: restart the backend image (optionally then Run all)
          ((string= type "notebook-restart")
           (let ((run-all (gethash "runAll" json))
                 (run-below (gethash "runBelow" json)))
             (bt:make-thread
              (lambda ()
                (ignore-errors (restart-backend))
                ;; A fresh image starts counting cells from [1] again.
                (setf *notebook-exec-counter* 0)
                (dolist (c (hunchensocket:clients *repl-resource*))
                  (let ((obj (make-hash-table :test 'equal)))
                    (setf (gethash "type" obj) "notebook-restarted"
                          (gethash "runAll" obj) (and run-all t)
                          (gethash "runBelow" obj) (and run-below t))
                    (ignore-errors
                      (hunchensocket:send-text-message c (com.inuoe.jzon:stringify obj))))))
              :name "notebook-restart-handler")))

          ;; Notebook: interrupt the running cell evaluation
          ((string= type "notebook-interrupt")
           (bt:make-thread (lambda () (ignore-errors (interrupt-backend-eval)))
                           :name "notebook-interrupt-handler"))

          ;; Notebook: a widget control changed -> set its bound CL-USER symbol.
          ((string= type "widget-set")
           (let ((sym (gethash "symbol" json))
                 (val (gethash "value" json)))
             (when (stringp sym)
               (ignore-errors (notebook-widget-set sym val)))))

          ;; Notebook: variable inspector -> user-defined CL-USER bindings.
          ((string= type "notebook-vars")
           (bt:make-thread (lambda () (ignore-errors (notebook-send-vars client)))
                           :name "notebook-vars-handler"))

          ;; Notebook: export to a jupytext-style .lisp file
          ((string= type "export-notebook")
           (let ((path (gethash "path" json))
                 (cells (gethash "cells" json)))
             (when path
               (bt:make-thread
                (lambda () (notebook-handle-export-lisp client path cells))
                :name "notebook-export-handler"))))

          ;; Notebook: save the notebook to disk
          ((string= type "save-notebook")
           (let ((path (gethash "path" json))
                 (title (gethash "title" json))
                 (cells (gethash "cells" json))
                 (save-id (gethash "saveId" json))
                 (view (gethash "view" json)))
             (if (and (stringp path) (plusp (length path)))
                 (bt:make-thread
                  (lambda ()
                    (notebook-handle-save client path title cells save-id view))
                  :name "notebook-save-handler")
                 (%send-json client (%notebook-reply "notebook-error"
                                                     "message" "The notebook has no path to save to."
                                                     "saveId" save-id)))))

          ;; Notebook: New / Open / list files / upload / open a URL
          ((string= type "notebook-new")
           (bt:make-thread (lambda () (notebook-handle-open client (lambda () (notebook-for-path nil))))
                           :name "notebook-open-handler"))
          ((string= type "notebook-open")
           (let ((path (gethash "path" json)))
             (when (and (stringp path) (plusp (length path)))
               (bt:make-thread
                (lambda ()
                  (notebook-handle-open client
                                        (lambda ()
                                          (if (notebook-url-p path)
                                              (notebook-open-url path)
                                              (notebook-for-path (uiop:native-namestring
                                                                  (uiop:parse-native-namestring path)))))))
                :name "notebook-open-handler"))))
          ((string= type "notebook-list")
           (bt:make-thread (lambda () (notebook-handle-list client)) :name "notebook-list-handler"))
          ((string= type "notebook-upload")
           (let ((name (gethash "name" json))
                 (data (gethash "data" json)))
             (when (and (stringp name) (stringp data))
               (bt:make-thread
                (lambda ()
                  (notebook-handle-open client (lambda () (notebook-upload->notebook name data))))
                :name "notebook-upload-handler"))))

          ;; Get coverage file detail (on-demand parsing)
          ((string= type "get-coverage-file-detail")
           (browser-log "WS get-coverage-file-detail: hash=~S" (gethash "hash" json))
           (let ((hash (gethash "hash" json)))
             (when hash
               (bt:make-thread
                (lambda ()
                  (handler-case
                      (let ((detail-json (backend-coverage-file-detail hash)))
                        (browser-log "Got detail-json length: ~A" (if detail-json (length detail-json) "NIL"))
                        (when detail-json
                          (hunchensocket:send-text-message
                           client
                           (com.inuoe.jzon:stringify
                            (alexandria:plist-hash-table
                             (list "type" "coverage-file-detail"
                                   "hash" hash
                                   "data" detail-json)
                             :test 'equal)))))
                    (error (e)
                      (browser-log "Coverage file detail error: ~A" e))))
                :name "coverage-file-detail-handler")))))))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; WebSocket Send Helpers
;;; ─────────────────────────────────────────────────────────────────────────────

(defun plist-to-hash (plist)
  "Convert a plist to a hash table for JSON serialization."
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (key val) on plist by #'cddr
          do (setf (gethash (string-downcase (string key)) ht)
                   (if (and val (listp val) (keywordp (first val)))
                       (plist-to-hash val)  ; Nested plist
                       val)))
    ht))

(defun ws-send (client type &rest plist)
  "Send a JSON message to CLIENT with TYPE and additional PLIST data."
  (browser-log "ws-send: type=~S plist-keys=~S" type
               (loop for (k v) on plist by #'cddr collect k))
  (let ((obj (make-hash-table :test 'equal)))
    (setf (gethash "type" obj) type)
    (loop for (key val) on plist by #'cddr
          do (setf (gethash (string-downcase (string key)) obj)
                   (cond
                     ;; Convert nested plist to hash table
                     ((and val (listp val) (keywordp (first val)))
                      (plist-to-hash val))
                     ;; Convert alist of (name . type) to arrays for symbols
                     ;; Alist entries are (name . type) where cdr is an atom
                     ((and val (listp val) (consp (first val))
                           (atom (cdr (first val))))
                      (mapcar (lambda (pair)
                                (list (car pair) (string-downcase (string (cdr pair)))))
                              val))
                     (t val))))
    (let ((json-str (com.inuoe.jzon:stringify obj)))
      (browser-log "ws-send: json length=~D" (length json-str))
      (hunchensocket:send-text-message client json-str)
      (browser-log "ws-send: message sent successfully"))))

(defun send-hover-doc-response (client request-id symbol-name)
  "Send hover documentation for SYMBOL-NAME to CLIENT."
  (browser-log "send-hover-doc-response: request-id=~S symbol-name=~S" request-id symbol-name)
  (handler-case
      (let* ((doc-query (format nil
                                "(let* ((sym-name ~S)
                                        (sym (or (find-symbol (string-upcase sym-name))
                                                 (find-symbol (string-upcase sym-name) :cl))))
                                   (when sym
                                     (let ((doc (or (documentation sym 'function)
                                                    (documentation sym 'variable)
                                                    (documentation sym 'type)))
                                           (arglist (ignore-errors
                                                      (when (fboundp sym)
                                                        (slynk-backend:arglist sym)))))
                                       (when (or doc arglist)
                                         (with-output-to-string (s)
                                           (when arglist
                                             (format s \"(~~A~~{ ~~A~~})~~%\" sym-name arglist))
                                           (when doc
                                             (write-string doc s)))))))"
                                symbol-name))
             (documentation (browser-query doc-query))
             (obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "hover-doc-response")
        (setf (gethash "requestId" obj) request-id)
        (setf (gethash "documentation" obj) documentation)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))
    (error (e)
      (browser-log "send-hover-doc-response: ERROR ~A" e)
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "hover-doc-response")
        (setf (gethash "requestId" obj) request-id)
        (setf (gethash "documentation" obj) nil)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun send-notice (client text)
  "Show TEXT as a transient notice in the page.
Use this for replies to page actions: printing them would land on the REPL's
prompt line."
  (let ((obj (make-hash-table :test 'equal)))
    (setf (gethash "type" obj) "notice"
          (gethash "text" obj) text)
    (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))

(defun send-source-for-symbol (symbol-name client)
  "Find and open source for SYMBOL-NAME (triggered from Symbol Info panel)."
  (browser-log "send-source-for-symbol: symbol-name=~S" symbol-name)
  (handler-case
      (let ((locations (slynk-find-definitions symbol-name)))
        (if locations
            (open-source-for-definition (first locations) symbol-name)
            (send-notice client (format nil "No source location found for ~A" symbol-name))))
    (error (e)
      (browser-log "send-source-for-symbol: ERROR ~A" e)
      (ignore-errors
        (send-notice client (format nil "Error finding source: ~A" e))))))

(defun send-lisp-info (client)
  "Send Lisp implementation info to CLIENT."
  (let ((info (slynk-lisp-info)))
    (if info
        (ws-send client "lisp-info"
                 :lisp-type (getf info :type)
                 :lisp-version (getf info :version))
        (ws-send client "lisp-info"
                 :lisp-type nil
                 :lisp-version nil))))

(defun send-packages-list (client)
  "Send list of all packages to CLIENT."
  (let ((packages (browser-query
                   "(sort (mapcar #'package-name (list-all-packages)) #'string<)")))
    (ws-send client "packages" :data packages)))

(defun send-symbols-list (client package-name)
  "Send symbols from PACKAGE-NAME to CLIENT."
  (let ((symbols (get-package-symbols package-name)))
    (ws-send client "symbols" :package package-name :data symbols)))

(defun refresh-browser-lists ()
  "Refresh package lists for all connected browser clients.
   Called after REPL evaluation to pick up new definitions."
  (when *repl-resource*
    (let ((clients (hunchensocket:clients *repl-resource*)))
      (when clients
        (ignore-errors
          (dolist (client clients)
            (send-packages-list client)))))))

(defun refresh-browser-visualizations ()
  "Signal browser to refresh visualization panels (hash-tables, class graphs).
   Called after REPL evaluation to pick up data changes."
  (when *repl-resource*
    (let ((clients (hunchensocket:clients *repl-resource*)))
      (when clients
        (ignore-errors
          (dolist (client clients)
            (let ((obj (make-hash-table :test 'equal)))
              (setf (gethash "type" obj) "refresh-visualizations")
              (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))))))

(defun open-speedscope-panel (profile-id &optional title)
  "Send message to browser to open a Speedscope panel for PROFILE-ID."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-speedscope")
        (setf (gethash "profileId" obj) profile-id)
        (when title
          (setf (gethash "title" obj) title))
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun send-symbol-info (client package-name symbol-name)
  "Send symbol info to CLIENT."
  (browser-log "send-symbol-info: package=~S symbol=~S" package-name symbol-name)
  (handler-case
      (let ((info (get-symbol-info symbol-name package-name)))
        (browser-log "send-symbol-info: got info, type=~A null=~A"
                     (type-of info) (null info))
        (when info
          (browser-log "send-symbol-info: info keys: ~S"
                       (loop for (k v) on info by #'cddr collect k)))
        (browser-log "send-symbol-info: sending ws-send symbol-info message")
        (ws-send client "symbol-info" :package package-name :name symbol-name :data info)
        (browser-log "send-symbol-info: ws-send completed"))
    (error (e)
      (browser-log "send-symbol-info: ERROR ~A" e)
      (format *error-output* "~&; Error getting symbol info for ~A:~A: ~A~%"
              package-name symbol-name e))))

(defun send-class-graph (client class-name package-name panel-id)
  "Send class hierarchy graph data to CLIENT."
  (browser-log "send-class-graph: class=~S package=~S panel-id=~S"
               class-name package-name panel-id)
  (handler-case
      (let ((data (get-class-hierarchy class-name package-name)))
        (if data
            (ws-send client "class-graph"
                     :panel-id panel-id
                     :class-name class-name
                     :root (getf data :root)
                     :nodes (getf data :nodes)
                     :edges (getf data :edges))
            (ws-send client "class-graph"
                     :panel-id panel-id
                     :error "Class not found")))
    (error (e)
      (browser-log "send-class-graph: ERROR ~A" e)
      (ws-send client "class-graph"
               :panel-id panel-id
               :error (format nil "~A" e)))))

(defun send-class-graph-expand (client class-name package-name panel-id)
  "Send class graph expansion (direct subclasses) to CLIENT."
  (browser-log "send-class-graph-expand: class=~S package=~S panel-id=~S"
               class-name package-name panel-id)
  (handler-case
      (let ((data (get-class-children class-name package-name)))
        (if data
            (ws-send client "class-graph-expand"
                     :panel-id panel-id
                     :class-name class-name
                     :nodes (getf data :nodes)
                     :edges (getf data :edges))
            (ws-send client "class-graph-expand"
                     :panel-id panel-id
                     :error "Class not found")))
    (error (e)
      (browser-log "send-class-graph-expand: ERROR ~A" e)
      (ws-send client "class-graph-expand"
               :panel-id panel-id
               :error (format nil "~A" e)))))

(defun send-class-children-list (client class-name package-name panel-id)
  "Send list of direct subclass names for child selector popup."
  (browser-log "send-class-children-list: class=~S package=~S" class-name package-name)
  (handler-case
      (let* ((sym-ref (format-symbol-ref package-name class-name))
             (children (browser-query
                        (format nil
                                "(let ((root (find-class '~A nil)))
                                   (when root
                                     (mapcar (lambda (sub)
                                               (let ((name (class-name sub)))
                                                 (list (symbol-name name)
                                                       (package-name (symbol-package name)))))
                                             (sb-mop:class-direct-subclasses root))))"
                                sym-ref))))
        (ws-send client "class-children-list"
                 :panel-id panel-id
                 :parent-name class-name
                 :parent-package package-name
                 :children (or children nil)))
    (error (e)
      (browser-log "send-class-children-list: ERROR ~A" e)
      (ws-send client "class-children-list"
               :panel-id panel-id
               :error (format nil "~A" e)))))

(defun send-single-child (client parent-name parent-pkg child-name child-pkg panel-id)
  "Send a single child node and edge to the graph; the edge names each class by its
   key, PKG::NAME."
  (browser-log "send-single-child: parent=~S child=~S pkg=~S" parent-name child-name child-pkg)
  (handler-case
      (let* ((sym-ref (format-symbol-ref child-pkg child-name))
             (slots (browser-query
                     (format nil
                             "(let ((class (find-class '~A nil)))
                                (when class
                                  (handler-case
                                      (mapcar (lambda (s) (symbol-name (sb-mop:slot-definition-name s)))
                                              (sb-mop:class-direct-slots class))
                                    (error () nil))))"
                             sym-ref))))
        (ws-send client "class-graph-expand"
                 :panel-id panel-id
                 :class-name child-name
                 :nodes (list (list child-name child-pkg (or slots nil)))
                 :edges (list (list (format nil "~A::~A" parent-pkg parent-name)
                                    (format nil "~A::~A" child-pkg child-name)))))
    (error (e)
      (browser-log "send-single-child: ERROR ~A" e)
      (ws-send client "class-graph-expand"
               :panel-id panel-id
               :error (format nil "~A" e)))))

(defun send-hashtable-refresh (client source-expr panel-id)
  "Re-evaluate SOURCE-EXPR and send updated hash-table data to CLIENT."
  (browser-log "send-hashtable-refresh: expr=~S panel-id=~S" source-expr panel-id)
  (handler-case
      (let* ((query (format nil "(let ((obj ~A))
                                   (if (hash-table-p obj)
                                       (list :count (hash-table-count obj)
                                             :entries (loop for k being the hash-keys of obj using (hash-value v)
                                                            for i from 0 below 100
                                                            collect (list (princ-to-string k)
                                                                          (princ-to-string v))))
                                       (list :error \"No longer a hash-table\")))"
                            source-expr))
             (result (browser-query query)))
        (when result
          (let ((obj (make-hash-table :test 'equal)))
            (setf (gethash "type" obj) "hashtable-refresh")
            (setf (gethash "panelId" obj) panel-id)
            (if (getf result :error)
                (setf (gethash "error" obj) (getf result :error))
                (progn
                  (setf (gethash "count" obj) (getf result :count))
                  (setf (gethash "entries" obj) (getf result :entries))))
            (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))
    (error (e)
      (browser-log "send-hashtable-refresh: ERROR ~A" e))))

(defun send-venn-refresh (client source-expr panel-id)
  "Re-evaluate SOURCE-EXPR (space-separated set expressions) and send updated Venn data."
  (browser-log "send-venn-refresh: expr=~S panel-id=~S" source-expr panel-id)
  (handler-case
      ;; Parse the source expression to extract individual set expressions
      (let* ((expressions (uiop:split-string source-expr :separator " "))
             (expressions (remove-if (lambda (s) (zerop (length s))) expressions))
             (query (format nil "(let ((sets (list ~{~A~^ ~}))
                                   (fset-pkg (find-package :fset))
                                   (fset-set?-sym nil)
                                   (fset-convert-sym nil))
                                   (when fset-pkg
                                     (setf fset-set?-sym (intern \"SET?\" fset-pkg))
                                     (setf fset-convert-sym (intern \"CONVERT\" fset-pkg)))
                                   (if (and fset-set?-sym (fboundp fset-set?-sym)
                                            (every (lambda (s)
                                                     (funcall (symbol-function fset-set?-sym) s))
                                                   sets))
                                       (list :members
                                             (mapcar (lambda (s)
                                                       (loop for m in (funcall (symbol-function fset-convert-sym) 'list s)
                                                             for i from 0 below 50
                                                             collect (princ-to-string m)))
                                                     sets))
                                       (list :error \"Not all values are FSet sets\")))"
                            expressions))
             (result (browser-query query)))
        (when result
          (let ((obj (make-hash-table :test 'equal)))
            (setf (gethash "type" obj) "venn-refresh")
            (setf (gethash "panelId" obj) panel-id)
            (if (getf result :error)
                (setf (gethash "error" obj) (getf result :error))
                (setf (gethash "setMembers" obj)
                      (mapcar (lambda (members) (coerce members 'vector))
                              (getf result :members))))
            (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))
    (error (e)
      (browser-log "send-venn-refresh: ERROR ~A" e))))

(defun send-html-refresh (client source-expr panel-id)
  "Re-evaluate SOURCE-EXPR and send updated HTML content, or signal type change."
  (browser-log "send-html-refresh: expr=~S panel-id=~S" source-expr panel-id)
  (handler-case
      (let* ((query (format nil "(let ((obj ~A))
                                   (cond
                                     ((and (stringp obj)
                                           (let ((trimmed (string-left-trim '(#\\Space #\\Tab #\\Newline) obj)))
                                             (or (and (>= (length trimmed) 9)
                                                      (string-equal (subseq trimmed 0 9) \"<!DOCTYPE\"))
                                                 (and (>= (length trimmed) 5)
                                                      (string-equal (subseq trimmed 0 5) \"<html\")))))
                                      (list :html obj))
                                     ((hash-table-p obj)
                                      (list :hash-table
                                            (hash-table-count obj)
                                            (loop for k being the hash-keys of obj using (hash-value v)
                                                  for i from 0 below 100
                                                  collect (list (princ-to-string k) (princ-to-string v)))))
                                     (t (list :other (princ-to-string (type-of obj))))))"
                            source-expr))
             (result (browser-query query)))
        (when result
          (let ((obj (make-hash-table :test 'equal))
                (parsed (ignore-errors (read-from-string result))))
            (cond
              ((and parsed (eq (first parsed) :html))
               (setf (gethash "type" obj) "html-refresh")
               (setf (gethash "panelId" obj) panel-id)
               (setf (gethash "content" obj) (sanitize-visualization-html (second parsed))))
              ((and parsed (eq (first parsed) :hash-table))
               ;; Type changed to hash-table - signal panel replacement
               (setf (gethash "type" obj) "viz-type-changed")
               (setf (gethash "panelId" obj) panel-id)
               (setf (gethash "sourceExpr" obj) source-expr)
               (setf (gethash "newType" obj) "hash-table")
               (setf (gethash "count" obj) (second parsed))
               (setf (gethash "entries" obj) (third parsed)))
              (t
               (setf (gethash "type" obj) "html-refresh")
               (setf (gethash "panelId" obj) panel-id)
               (setf (gethash "error" obj) (format nil "Value changed to ~A" (second parsed)))))
            (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))
    (error (e)
      (browser-log "send-html-refresh: ERROR ~A" e))))

(defun send-svg-refresh (client source-expr panel-id)
  "Re-evaluate SOURCE-EXPR and send updated SVG content to panel."
  (browser-log "send-svg-refresh: expr=~S panel-id=~S" source-expr panel-id)
  (handler-case
      (let* ((query (format nil "(let ((obj ~A))
                                   (if (stringp obj) obj nil))"
                            source-expr))
             (result (browser-query query)))
        (let ((obj (make-hash-table :test 'equal)))
          (setf (gethash "type" obj) "svg-refresh")
          (setf (gethash "panelId" obj) panel-id)
          (if result
              (setf (gethash "content" obj) result)
              (setf (gethash "error" obj) "Expression did not evaluate to a string"))
          (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))
    (error (e)
      (browser-log "send-svg-refresh: ERROR ~A" e))))

(defun send-viz-refresh (client source-expr panel-id)
  "Re-evaluate SOURCE-EXPR, detect type, and send appropriate viz data."
  (browser-log "send-viz-refresh: expr=~S panel-id=~S" source-expr panel-id)
  (handler-case
      (let* ((query (format nil "(let ((obj ~A))
                                   (cond
                                     ;; HTML string
                                     ((and (stringp obj)
                                           (let ((trimmed (string-left-trim '(#\\Space #\\Tab #\\Newline) obj)))
                                             (or (and (>= (length trimmed) 9)
                                                      (string-equal (subseq trimmed 0 9) \"<!DOCTYPE\"))
                                                 (and (>= (length trimmed) 5)
                                                      (string-equal (subseq trimmed 0 5) \"<html\")))))
                                      (list :html obj))
                                     ;; SVG string
                                     ((and (stringp obj)
                                           (let ((trimmed (string-left-trim '(#\\Space #\\Tab #\\Newline) obj)))
                                             (or (and (>= (length trimmed) 5)
                                                      (string-equal (subseq trimmed 0 5) \"<?xml\"))
                                                 (and (>= (length trimmed) 4)
                                                      (string-equal (subseq trimmed 0 4) \"<svg\")))))
                                      (list :svg obj))
                                     ;; JSON string (starts with { or [)
                                     ((and (stringp obj)
                                           (let ((trimmed (string-left-trim '(#\\Space #\\Tab #\\Newline) obj)))
                                             (and (> (length trimmed) 0)
                                                  (or (char= (char trimmed 0) #\\{)
                                                      (char= (char trimmed 0) #\\[)))))
                                      (list :json obj))
                                     ;; Hash table
                                     ((hash-table-p obj)
                                      (list :hash-table
                                            (hash-table-count obj)
                                            (loop for k being the hash-keys of obj using (hash-value v)
                                                  for i from 0 below 100
                                                  collect (list (princ-to-string k) (princ-to-string v)))))
                                     ;; Function - show disassembly
                                     ((functionp obj)
                                      (let* ((name (or (ignore-errors (sb-impl::%fun-name obj)) \"anonymous\"))
                                             (disasm (with-output-to-string (*standard-output*) (disassemble obj))))
                                        (list :function (princ-to-string name) disasm)))
                                     ;; Image byte array (check magic bytes)
                                     ((and (typep obj '(simple-array (unsigned-byte 8) (*)))
                                           (>= (length obj) 4)
                                           (or ;; PNG
                                               (and (= (aref obj 0) #x89) (= (aref obj 1) #x50)
                                                    (= (aref obj 2) #x4E) (= (aref obj 3) #x47))
                                               ;; JPEG
                                               (and (= (aref obj 0) #xFF) (= (aref obj 1) #xD8) (= (aref obj 2) #xFF))
                                               ;; GIF
                                               (and (= (aref obj 0) #x47) (= (aref obj 1) #x49)
                                                    (= (aref obj 2) #x46) (= (aref obj 3) #x38))
                                               ;; WebP
                                               (and (>= (length obj) 12)
                                                    (= (aref obj 0) #x52) (= (aref obj 1) #x49)
                                                    (= (aref obj 2) #x46) (= (aref obj 3) #x46)
                                                    (= (aref obj 8) #x57) (= (aref obj 9) #x45)
                                                    (= (aref obj 10) #x42) (= (aref obj 11) #x50))))
                                      (let ((mime (cond
                                                    ((and (= (aref obj 0) #x89) (= (aref obj 1) #x50)) \"image/png\")
                                                    ((and (= (aref obj 0) #xFF) (= (aref obj 1) #xD8)) \"image/jpeg\")
                                                    ((and (= (aref obj 0) #x47) (= (aref obj 1) #x49)) \"image/gif\")
                                                    (t \"image/webp\"))))
                                        (list :image-bytes mime (icl-runtime:usb8-array-to-base64-string obj))))
                                     ;; Unknown type
                                     (t (list :unknown (princ-to-string (type-of obj))))))"
                            source-expr))
             (parsed (browser-query query)))  ; browser-query already parses
        (when parsed
          (let ((obj (make-hash-table :test 'equal)))
            (setf (gethash "type" obj) "viz-refresh")
            (setf (gethash "panelId" obj) panel-id)
            (setf (gethash "sourceExpr" obj) source-expr)
            (cond
              ((and (listp parsed) (eq (first parsed) :html))
               (setf (gethash "vizType" obj) "html")
               (setf (gethash "content" obj) (sanitize-visualization-html (second parsed))))
              ((and (listp parsed) (eq (first parsed) :svg))
               (setf (gethash "vizType" obj) "svg")
               (setf (gethash "content" obj) (second parsed)))
              ((and (listp parsed) (eq (first parsed) :json))
               (setf (gethash "vizType" obj) "json")
               (setf (gethash "content" obj) (second parsed)))
              ((and (listp parsed) (eq (first parsed) :hash-table))
               (setf (gethash "vizType" obj) "hash-table")
               (setf (gethash "count" obj) (second parsed))
               (setf (gethash "entries" obj) (third parsed)))
              ((and (listp parsed) (eq (first parsed) :image-bytes))
               (let* ((mime (second parsed))
                      (base64 (third parsed))
                      (data-url (format nil "data:~A;base64,~A" mime base64)))
                 (setf (gethash "vizType" obj) "image")
                 (setf (gethash "imageUrl" obj) data-url)))
              ((and (listp parsed) (eq (first parsed) :function))
               (let* ((name (second parsed))
                      (disasm (third parsed))
                      (escaped (with-output-to-string (s)
                                 (loop for c across disasm do
                                   (case c
                                     (#\< (write-string "&lt;" s))
                                     (#\> (write-string "&gt;" s))
                                     (#\& (write-string "&amp;" s))
                                     (otherwise (write-char c s))))))
                      (html (format nil "<html><head>
<style>
body { padding: 1em; margin: 0; }
h3 { margin-top: 0; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif; }
pre { margin: 0; font-family: 'SF Mono', Monaco, 'Cascadia Code', 'Roboto Mono', Consolas, monospace; font-size: 13px; line-height: 1.5; white-space: pre; overflow-x: auto; }
@media (prefers-color-scheme: dark) { body { background: #0d1117; color: #c9d1d9; } h3 { color: #58a6ff; } }
@media (prefers-color-scheme: light) { body { background: #ffffff; color: #24292f; } h3 { color: #0969da; } }
</style>
</head><body>
<h3>~A</h3>
<pre>~A</pre>
</body></html>" name escaped)))
                 (setf (gethash "vizType" obj) "html")
                 (setf (gethash "content" obj) html)))
              (t
               (setf (gethash "vizType" obj) "unknown")
               (setf (gethash "error" obj) (format nil "Unknown type: ~A" parsed))))
            (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))
    (error (e)
      (browser-log "send-viz-refresh: ERROR ~A" e))))

(defun open-class-graph-panel (class-name package-name)
  "Send message to browser to open a class graph panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-class-graph")
        (setf (gethash "className" obj) class-name)
        (setf (gethash "packageName" obj) package-name)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-hash-table-panel (title count entries &optional source-expr)
  "Send message to browser to open a hash-table visualization panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-hash-table")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "count" obj) count)
        (setf (gethash "entries" obj) entries)
        (when source-expr
          (setf (gethash "sourceExpr" obj) source-expr))
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-venn-panel (set-names set-members source-expr)
  "Send message to browser to open a Venn diagram panel.
   SET-NAMES is a list of expression strings (e.g., '(\"*foo*\" \"*bar*\")).
   SET-MEMBERS is a list of lists, each containing member strings for that set.
   SOURCE-EXPR is the original expression for refresh purposes."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-venn")
        (setf (gethash "setNames" obj) (coerce set-names 'vector))
        (setf (gethash "setMembers" obj)
              (mapcar (lambda (members) (coerce members 'vector)) set-members))
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-svg-panel (title content source-expr)
  "Send message to browser to open an SVG visualization panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-svg")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "content" obj) content)
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-html-panel (title content source-expr &key (sanitize t))
  "Send message to browser to open an HTML visualization panel.
   HTML content is sanitized by default to prevent XSS attacks from untrusted libraries.
   Set SANITIZE to NIL for trusted ICL-generated content."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-html")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "content" obj) (if sanitize
                                          (sanitize-visualization-html content)
                                          content))
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-json-panel (title content source-expr)
  "Send message to browser to open a JSON visualization panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-json")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "content" obj) content)
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Notebook
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *notebook-exec-counter* 0
  "Monotonic execution counter shown as [n] beside notebook cells.")

(defun notebook-output->wire (output)
  "Convert a notebook OUTPUT blob to a JSON-friendly hash-table."
  (let ((h (make-hash-table :test 'equal))
        (kind (cell-output-kind output))
        (payload (cell-output-payload output)))
    (setf (gethash "kind" h) (string-downcase (symbol-name kind)))
    (cond
      ((eq kind :hash-table)
       ;; Structured payload: (:count N :entries ((k v) ...)) -> count + [[k,v],...]
       (setf (gethash "count" h) (getf payload :count)
             (gethash "entries" h)
             (coerce (mapcar (lambda (e) (coerce e 'vector)) (getf payload :entries))
                     'vector)))
      ((eq kind :table)
       ;; Structured payload: (:columns (...) :rows ((...) ...)) -> columns + rows
       (setf (gethash "columns" h) (coerce (getf payload :columns) 'vector)
             (gethash "rows" h)
             (coerce (mapcar (lambda (r) (coerce r 'vector)) (getf payload :rows))
                     'vector)))
      ((eq kind :widget)
       ;; Descriptor plist -> flat JSON fields (control/symbol/value/min/max/step/
       ;; label/choices). List values (choices) become arrays.
       (loop for (k v) on payload by #'cddr
             do (setf (gethash (string-downcase (symbol-name k)) h)
                      (if (and (consp v)) (coerce v 'vector) v))))
      (t
       (setf (gethash "payload" h) (or payload ""))))
    h))

(defun notebook-outputs->wire (outputs)
  "Convert a list of OUTPUTS to a JSON array (vector)."
  (coerce (mapcar #'notebook-output->wire outputs) 'vector))

(defparameter +notebook-text-output-kinds+
  '(("value" . :value) ("stdout" . :stdout) ("error" . :error)
    ("markdown" . :markdown) ("html" . :html) ("svg" . :svg)
    ("vega-lite" . :vega-lite) ("mermaid" . :mermaid) ("json" . :json)
    ("image" . :image) ("arrow" . :arrow) ("omitted" . :omitted))
  "Output kinds whose wire form is just a string payload.")

(defparameter +notebook-widget-keys+
  '("control" "symbol" "value" "min" "max" "step" "label" "choices")
  "Fields a :widget output may carry on the wire.")

(defun %wire-atom (x)
  "A JSON scalar from the browser as a Lisp value: null -> NIL, others as is;
   anything structured becomes its printed text."
  (cond ((or (null x) (eq x 'null)) nil)
        ((or (stringp x) (realp x) (eq x t)) x)
        (t (princ-to-string x))))

(defun %wire-array-p (x)
  "T for a JSON array from the browser (a vector, but not a string)."
  (and (vectorp x) (not (stringp x))))

(defun %wire-list (x)
  "The elements of the JSON array X as a list, or NIL when X is not an array."
  (if (%wire-array-p x) (coerce x 'list) '()))

(defun notebook-wire->output (h)
  "The output blob for H, a parsed wire output from the browser (the reverse of
   NOTEBOOK-OUTPUT->WIRE), or NIL when H is not a well-formed output."
  (when (hash-table-p h)
    (let* ((kind (gethash "kind" h))
           (text-kind (and (stringp kind)
                           (rest (assoc kind +notebook-text-output-kinds+ :test #'string=)))))
      (cond
        (text-kind
         (let ((payload (gethash "payload" h)))
           (when (stringp payload) (make-cell-output text-kind payload))))
        ((equal kind "table")
         (make-cell-output
          :table (list :columns (mapcar #'%wire-atom (%wire-list (gethash "columns" h)))
                       :rows (mapcar (lambda (r) (mapcar #'%wire-atom (%wire-list r)))
                                     (%wire-list (gethash "rows" h))))))
        ((equal kind "hash-table")
         (make-cell-output
          :hash-table (list :count (let ((c (gethash "count" h))) (if (integerp c) c 0))
                            :entries (mapcar (lambda (e) (mapcar #'%wire-atom (%wire-list e)))
                                             (%wire-list (gethash "entries" h))))))
        ((equal kind "widget")
         (make-cell-output
          :widget (loop for k in +notebook-widget-keys+
                        for v = (gethash k h)
                        when (nth-value 1 (gethash k h))
                          append (list (intern (string-upcase k) :keyword)
                                       (if (%wire-array-p v) (mapcar #'%wire-atom (coerce v 'list))
                                           (%wire-atom v))))))
        (t nil)))))

(defun notebook-cell->wire (cell)
  "Convert a notebook CELL to a JSON-friendly hash-table."
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "id" h) (notebook-cell-id cell)
          (gethash "kind" h) (string-downcase (symbol-name (notebook-cell-kind cell)))
          (gethash "source" h) (notebook-cell-source cell)
          (gethash "execCount" h) (or (notebook-cell-exec-count cell) 0)
          (gethash "outputs" h) (notebook-outputs->wire (notebook-cell-outputs cell)))
    (when (notebook-cell-view-config cell)
      (setf (gethash "viewConfig" h) (notebook-cell-view-config cell)))
    (when (notebook-cell-tags cell)
      (setf (gethash "tags" h) (coerce (notebook-cell-tags cell) 'vector)))
    h))

(defun notebook-open-message (nb)
  "The open-notebook message (a hash-table) that shows NB in the browser."
  (let ((obj (make-hash-table :test 'equal)))
    (setf (gethash "type" obj) "open-notebook"
          (gethash "title" obj) (notebook-title nb)
          (gethash "path" obj) (let ((p (notebook-path nb)))
                                 (if p (namestring p) ""))
          ;; Where the notebook saves when it has no path yet (a URL preview).
          (gethash "defaultPath" obj) (namestring (notebook-default-path))
          (gethash "notebookDir" obj) (namestring (notebook-directory))
          (gethash "preview" obj) (and (notebook-preview nb) t)
          (gethash "view" obj) (if (eq (notebook-view nb) :report) "report" "edit")
          (gethash "source" obj) (or (notebook-source nb) "")
          (gethash "cells" obj) (coerce (mapcar #'notebook-cell->wire
                                                (notebook-cell-list nb))
                                        'vector))
    obj))

(defun open-notebook-panel (nb &key client)
  "Send a message to the browser to open NB as a notebook panel: to CLIENT, or
   to every connected client when CLIENT is NIL."
  (when *repl-resource*
    (let ((text (com.inuoe.jzon:stringify (notebook-open-message nb))))
      (dolist (c (if client (list client) (hunchensocket:clients *repl-resource*)))
        (hunchensocket:send-text-message c text)))))

(defvar *notebook-eval-lock* (bt:make-lock "notebook-eval")
  "Serializes cell evaluation so a cell's eval and the classification of its
   value (via the backend's *) are atomic and never race another cell.")

(defun notebook-store-out (n)
  "Store the backend's current value (*) under index N in cl-user::*icl-out*,
and lazily define cl-user::out so notebook cells can retrieve prior values with
(out N) — N being the execution [count] shown on a cell."
  (backend-eval-internal
   (format nil "(progn
                  (unless (and (boundp 'cl-user::*icl-out*) (hash-table-p cl-user::*icl-out*))
                    (defparameter cl-user::*icl-out* (make-hash-table)))
                  (unless (fboundp 'cl-user::out)
                    (setf (fdefinition 'cl-user::out)
                          (lambda (n) (values (gethash n cl-user::*icl-out*)
                                              (nth-value 1 (gethash n cl-user::*icl-out*))))))
                  (setf (gethash ~D cl-user::*icl-out*) *)
                  nil)"
           n)))

(defparameter *notebook-vars-query*
  "(let ((vars nil) (funs nil) (*print-length* 12) (*print-level* 3))
     (do-symbols (s :cl-user)
       (when (eq (symbol-package s) (find-package :cl-user))
         (when (and (boundp s)
                    (not (member (symbol-name s)
                                 '(\"*ICL-DISPLAYED*\" \"*ICL-WIDGETS*\" \"*ICL-OUT*\") :test 'string=)))
           (push (list (symbol-name s)
                       (let ((tp (type-of (symbol-value s))))
                         (string-downcase (princ-to-string (if (consp tp) (first tp) tp))))
                       (let ((v (ignore-errors (write-to-string (symbol-value s) :readably nil :pretty nil))))
                         (if (and v (> (length v) 120)) (concatenate 'string (subseq v 0 120) \" ...\") (or v \"\"))))
                 vars))
         (when (and (fboundp s)
                    (not (member (symbol-name s)
                                 '(\"DISPLAY\" \"OUT\" \"SLIDER\" \"DROPDOWN\" \"CHECKBOX\" \"TEXT-INPUT\" \"BUTTON\" \"%ICL-WIDGET\")
                                 :test 'string=)))
           (push (symbol-name s) funs))))
     (list (sort vars 'string< :key 'first) (sort funs 'string<)))"
  "Backend form: enumerate CL-USER-home symbols (the user's own defvars/defuns)
   as (vars funs), where each var is (name type short-value).")

(defun notebook-send-vars (client)
  "Query the inferior for the notebook's user-defined bindings and send them."
  (let* ((r (ignore-errors
              (let ((res (backend-eval-internal *notebook-vars-query*)))
                (and (consp res) (first res) (read-from-string (first res))))))
         (obj (make-hash-table :test 'equal)))
    (setf (gethash "type" obj) "notebook-vars-result"
          (gethash "vars" obj) (coerce (mapcar (lambda (v) (coerce v 'vector)) (first r)) 'vector)
          (gethash "funs" obj) (coerce (second r) 'vector))
    (ignore-errors
      (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))

(defun notebook-widget-set (symbol-name value)
  "Set the CL-USER symbol named SYMBOL-NAME (a widget's binding) to VALUE."
  (let ((lit (cond ((numberp value) (princ-to-string value))
                   ((stringp value) (prin1-to-string value))
                   ((eq value t) "t")
                   (t "nil"))))
    (backend-eval-internal
     (format nil "(setf (symbol-value (intern ~S (find-package :cl-user))) ~A)"
             (string-upcase symbol-name) lit))))

;;; Cell runs go through one FIFO queue served by one worker thread. A thread
;;; per run-cell message ran Run all's cells in whatever order the threads got
;;; scheduled, and let a cell's setup and refresh calls overlap another cell's
;;; evaluation on the Slynk connection, which could lose a reply.

(defvar *notebook-run-lock* (bt:make-lock "notebook-run-queue"))
(defvar *notebook-run-ready* (bt:make-condition-variable :name "notebook-run-ready"))
(defvar *notebook-run-jobs* '() "Pending run jobs (thunks), oldest first.")
(defvar *notebook-run-worker* nil "The thread that runs queued jobs, or NIL.")

(defun %notebook-run-worker-loop ()
  "Run queued jobs forever, oldest first, waiting while the queue is empty."
  (loop
    (let ((job (bt:with-lock-held (*notebook-run-lock*)
                 (loop until *notebook-run-jobs*
                       do (bt:condition-wait *notebook-run-ready* *notebook-run-lock*))
                 (pop *notebook-run-jobs*))))
      ;; One failing job must not stop the queue.
      (handler-case (funcall job)
        (error (e) (browser-log "notebook run job failed: ~A" e))))))

(defun notebook-enqueue-run (thunk)
  "Run THUNK after every run queued before it, on the notebook run worker."
  (bt:with-lock-held (*notebook-run-lock*)
    (setf *notebook-run-jobs* (append *notebook-run-jobs* (list thunk)))
    (unless (and *notebook-run-worker* (bt:thread-alive-p *notebook-run-worker*))
      (setf *notebook-run-worker*
            (bt:make-thread #'%notebook-run-worker-loop :name "notebook-run-worker")))
    (bt:condition-notify *notebook-run-ready*))
  thunk)

(defun notebook-handle-run-cell (client cell-id kind source)
  "Evaluate SOURCE as a cell and send a cell-result back to CLIENT."
  ;; Cell magic. A `,sql <query>' code cell is rewritten to a backend form that
  ;; runs DuckDB and returns rows (rendered as a grid), with this notebook's
  ;; `,attach' declarations (plus any global ones) attached. An `,attach' cell is
  ;; a notebook-local database declaration, gathered by the ,sql cells above/below
  ;; it; running it just shows a note.
  (unless (and kind (string-equal kind "markdown"))
    ;; Make the ICL-SQL protocol available to any code cell (,sql magic, or a
    ;; data-file template's icl-sql:read-source call). Guarded, so it injects at
    ;; most once per backend session.
    (ensure-sql-adaptors-injected)
    (multiple-value-bind (sqlp query) (sql-cell-magic-p source)
      (cond
        (sqlp
         (handler-case
             (if (duckdb-available-p)
                 (multiple-value-bind (adaptor q) (%strip-adaptor-flag query)
                   (let ((prologue (%sources-prologue
                                    (append (%global-sources)
                                            (notebook-sql-sources *current-notebook*)))))
                     (setf source (sql-cell-form (%interpolate-sql q) prologue adaptor))))
                 ;; Same guidance as the terminal ,sql command, shown as the
                 ;; cell's error rather than a raw exec failure.
                 (setf source
                       "(error \",sql needs the `duckdb' CLI on your PATH. Install it from https://duckdb.org/ and retry.\")"))
           ;; a bad ${...} form shows as the cell's error rather than crashing.
           (error (e) (setf source (format nil "(error ~S)" (princ-to-string e))))))
        (t
         (let ((decl (sql-source-magic-p source)))
           (when decl
             (setf source
                   (format nil "\"attached ~A (~(~A~)) - notebook-local; used by ,sql cells\""
                           (first decl) (second decl)))))))))
  (let ((cell (%make-notebook-cell
               :kind (if (and kind (string-equal kind "markdown")) :markdown :code)
               :source source))
        (exec-ms nil))
    ;; Hold the lock across eval + classify so the * we classify is this
    ;; cell's own value, even when several cells run at once (e.g. Run all).
    (bt:with-lock-held (*notebook-eval-lock*)
      ;; Time the evaluation itself (inside the lock, so queue-wait on Run-all
      ;; isn't counted). EXEC-MS holds the start tick, then the elapsed ms.
      (setf exec-ms (get-internal-real-time))
      ;; Notebook cells may hold several forms: evaluate all, last is the value.
      (notebook-eval-cell cell :evaluator #'backend-eval-all-capture)
      ;; Assemble outputs for a code cell:
      ;;   stdout, then each (display …) object in call order, then the value
      ;;   (and a rich rendering of it). Classifying * / *icl-displayed* under the
      ;;   lock keeps them this cell's own values.
      (when (eq (notebook-cell-kind cell) :code)
        (let* ((outs (notebook-cell-outputs cell))
               (stdout (remove-if-not (lambda (o) (eq (cell-output-kind o) :stdout)) outs))
               (value (remove-if-not (lambda (o) (eq (cell-output-kind o) :value)) outs))
               ;; A failed cell has an :error output and no value. Keep it last,
               ;; after whatever the cell printed before it failed.
               (errors (remove-if-not (lambda (o) (eq (cell-output-kind o) :error)) outs))
               (widgets (ignore-errors (notebook-widget-outputs)))
               (displayed (ignore-errors (notebook-displayed-outputs)))
               (rich (when value (ignore-errors (notebook-value-output "*")))))
          (setf (notebook-cell-outputs cell)
                (append widgets stdout displayed value (when rich (list rich)) errors))))
      ;; Remember the value under its execution index so later cells can (out N),
      ;; where N is the [count] shown on the cell.
      ;; A failed cell has no value of its own; * is still the previous cell's.
      (when (and (eq (notebook-cell-kind cell) :code)
                 (notany (lambda (o) (eq (cell-output-kind o) :error))
                         (notebook-cell-outputs cell)))
        (ignore-errors (notebook-store-out (1+ *notebook-exec-counter*))))
      (setf exec-ms (round (* 1000 (- (get-internal-real-time) exec-ms))
                           internal-time-units-per-second)))
    (incf *notebook-exec-counter*)
    (let ((obj (make-hash-table :test 'equal)))
      (setf (gethash "type" obj) "cell-result"
            (gethash "cellId" obj) cell-id
            (gethash "execCount" obj) *notebook-exec-counter*
            (gethash "execMs" obj) exec-ms
            (gethash "outputs" obj) (notebook-outputs->wire (notebook-cell-outputs cell)))
      (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))
    ;; A cell may have loaded systems / defined packages; refresh the browser's
    ;; package & symbol lists and any live visualizations, as the REPL does.
    (ignore-errors (refresh-browser-lists))
    (ignore-errors (refresh-browser-visualizations))))

(defun notebook-handle-export-lisp (client path cells)
  "Export CELLS to a loadable .lisp file with ;; %% cell markers.
   Markdown cells become comment blocks; code cells are emitted verbatim."
  (handler-case
      (progn
        (with-open-file (out path :direction :output
                                  :if-exists :supersede :if-does-not-exist :create)
          (loop for c across cells
                for kind = (gethash "kind" c "code")
                for src = (or (gethash "source" c) "")
                do (if (string-equal kind "markdown")
                       (progn
                         (format out "~&;; %% [markdown]~%")
                         (dolist (line (uiop:split-string src :separator '(#\Newline)))
                           (format out ";; ~A~%" line)))
                       (format out "~&;; %% [code]~%~A~%" src))
                   (terpri out)))
        (let ((obj (make-hash-table :test 'equal)))
          (setf (gethash "type" obj) "notebook-saved"
                (gethash "path" obj) (namestring (pathname path)))
          (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))
    (error (e)
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "notebook-error"
              (gethash "message" obj) (princ-to-string e))
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun %wire-tags (tg)
  "Distinct, non-empty tag strings from the browser's TG array."
  (when (and tg (or (vectorp tg) (listp tg)))
    (remove-duplicates
     (loop for x across (coerce tg 'vector)
           when (and (stringp x) (plusp (length x))) collect x)
     :test #'string=)))

(defun notebook-from-wire (path title cells)
  "Build a notebook for PATH from the browser's CELLS payload (a vector of
   hash-tables with kind/source/viewConfig/tags/execCount/outputs)."
  (let ((nb (make-notebook
             :title (unless (or (null title) (not (stringp title)) (string= title "Untitled"))
                      title)
             :path path)))
    (loop for c across (if (vectorp cells) cells #())
          when (hash-table-p c)
            do (let ((cell (notebook-add-cell
                            nb
                            :kind (if (equal (gethash "kind" c "code") "markdown")
                                      :markdown :code)
                            :source (let ((src (gethash "source" c))) (if (stringp src) src ""))
                            :view-config (let ((vc (gethash "viewConfig" c)))
                                           (and vc (stringp vc) (plusp (length vc)) vc))
                            :tags (%wire-tags (gethash "tags" c)))))
                 (let ((n (gethash "execCount" c)))
                   (when (and (integerp n) (typep n 'fixnum) (plusp n))
                     (setf (notebook-cell-exec-count cell) n)))
                 (setf (notebook-cell-outputs cell)
                       (remove nil (map 'list #'notebook-wire->output
                                        (let ((o (gethash "outputs" c)))
                                          (if (vectorp o) o #())))))))
    nb))

(defun %notebook-reply (type &rest kv)
  "A reply message of TYPE with the KV pairs whose values are non-NIL."
  (let ((obj (make-hash-table :test 'equal)))
    (setf (gethash "type" obj) type)
    (loop for (k v) on kv by #'cddr when v do (setf (gethash k obj) v))
    obj))

(defun notebook-save-from-wire (path title cells save-id &optional view)
  "Save the browser's notebook (CELLS) to PATH and return the reply message: a
   notebook-saved, or a notebook-error, each echoing SAVE-ID so the browser can
   tell which save it answers. VIEW is \"report\" when the notebook should
   reopen in the report view."
  (handler-case
      (let ((nb (notebook-from-wire path title cells)))
        (setf (notebook-view nb) (and (equal view "report") :report))
        (save-notebook nb path)
        (setf *current-notebook* nb)
        (%notebook-reply "notebook-saved"
                         "path" (namestring (notebook-path nb))
                         "saveId" save-id))
    (error (e)
      (%notebook-reply "notebook-error"
                       "message" (princ-to-string e)
                       "saveId" save-id))))

(defun %send-json (client obj)
  "Send OBJ to CLIENT as JSON text."
  (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))

(defun notebook-handle-save (client path title cells &optional save-id view)
  "Save the notebook the browser sent and answer CLIENT."
  (%send-json client (notebook-save-from-wire path title cells save-id view)))

(defun notebook-handle-open (client thunk)
  "Open the notebook THUNK returns in CLIENT's browser, or report its error."
  (handler-case
      (let ((nb (funcall thunk)))
        (setf *current-notebook* nb)
        (open-notebook-panel nb :client client))
    (error (e)
      (%send-json client (%notebook-reply "notebook-error"
                                          "message" (princ-to-string e)
                                          "context" "open")))))

(defun notebook-handle-list (client)
  "Send CLIENT the notebooks and data files it can open."
  (handler-case
      (%send-json
       client
       (%notebook-reply
        "notebook-files"
        "dir" (namestring (notebook-directory))
        "files" (coerce (mapcar (lambda (e)
                                  (let ((h (make-hash-table :test 'equal)))
                                    (setf (gethash "name" h) (getf e :name)
                                          (gethash "path" h) (getf e :path)
                                          (gethash "kind" h) (getf e :kind)
                                          (gethash "dir" h) (getf e :dir))
                                    h))
                                (notebook-list-files))
                        'vector)))
    (error (e)
      (%send-json client (%notebook-reply "notebook-error" "message" (princ-to-string e))))))

(defun notebook-upload->notebook (name base64)
  "Store an uploaded file (NAME, contents BASE64) in the notebook directory and
   return the notebook that opens it."
  (let ((octets (cl-base64:base64-string-to-usb8-array base64)))
    (when (> (length octets) *notebook-url-max-bytes*)
      (error "~A is larger than ~:D bytes." name *notebook-url-max-bytes*))
    (let ((path (notebook-store-upload name octets)))
      (handler-case (notebook-for-path path)
        (error (e)
          ;; Not something we can open: don't leave the copy lying around.
          (ignore-errors (delete-file path))
          (error e))))))

(defun open-image-panel (title image-url content-type source-expr)
  "Send message to browser to open an image visualization panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-image")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "imageUrl" obj) image-url)
        (setf (gethash "contentType" obj) content-type)
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-vega-lite-panel (title spec source-expr)
  "Send message to browser to open a Vega-Lite visualization panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-vega-lite")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "spec" obj) spec)
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-mermaid-panel (title definition source-expr)
  "Send message to browser to open a Mermaid diagram panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-mermaid")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "definition" obj) definition)
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-regexp-panel (title pattern source-expr)
  "Send message to browser to open a Regexp railroad diagram panel."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "open-regexp")
        (setf (gethash "title" obj) (format nil "viz: ~A" title))
        (setf (gethash "pattern" obj) pattern)
        (setf (gethash "sourceExpr" obj) source-expr)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun open-source-panel (title file-path &key position line content)
  "Send message to browser to open a Monaco source viewer panel.
   FILE-PATH is the path to the source file.
   POSITION is the character position (1-based) to highlight/scroll to.
   LINE is the line number (1-based) to scroll to (alternative to position).
   CONTENT is optional pre-fetched file content (for remote files)."
  (when *repl-resource*
    (let ((source-content (or content
                              (when (probe-file file-path)
                                (uiop:read-file-string file-path)))))
      (when source-content
        (dolist (client (hunchensocket:clients *repl-resource*))
          (let ((obj (make-hash-table :test 'equal)))
            (setf (gethash "type" obj) "open-source")
            (setf (gethash "title" obj) title)
            (setf (gethash "path" obj) (if (pathnamep file-path)
                                           (namestring file-path)
                                           file-path))
            (setf (gethash "content" obj) source-content)
            (when position
              (setf (gethash "position" obj) position))
            (when line
              (setf (gethash "line" obj) line))
            (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))))

(defun open-source-panel-multi (title definitions)
  "Send message to browser to open Monaco source viewer with multiple DEFINITIONS.
   DEFINITIONS is a list of plists with :label :path :content :line keys."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (let ((obj (make-hash-table :test 'equal))
            (defs-array (mapcar (lambda (def)
                                  (let ((h (make-hash-table :test 'equal)))
                                    (setf (gethash "label" h) (getf def :label))
                                    (setf (gethash "path" h) (getf def :path))
                                    (setf (gethash "content" h) (getf def :content))
                                    (when (getf def :line)
                                      (setf (gethash "line" h) (getf def :line)))
                                    h))
                                definitions)))
        (setf (gethash "type" obj) "open-source")
        (setf (gethash "title" obj) title)
        (setf (gethash "definitions" obj) (coerce defs-array 'vector))
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun needs-case-escape-p (str)
  "Return T if STR contains lowercase letters that would be upcased by the reader."
  (and (stringp str)
       (some #'lower-case-p str)))

(defun escape-symbol-case (form)
  "Escape symbol names in FORM that contain lowercase letters.
   Finds all PKG::symbol patterns and escapes the symbol part if needed.
   Works on both simple symbols and complex expressions."
  (browser-log "escape-symbol-case: input=~S" form)
  (let ((result form)
        (start 0))
    ;; Find all PKG::sym patterns and escape sym if it has lowercase
    (loop
      (let ((pos (search "::" result :start2 start)))
        (unless pos (return))
        ;; Find the package name (go backwards to find start)
        (let ((pkg-start pos))
          (loop while (and (> pkg-start 0)
                           (let ((c (char result (1- pkg-start))))
                             (or (alphanumericp c)
                                 (char= c #\/)
                                 (char= c #\-)
                                 (char= c #\_)
                                 (char= c #\.))))
                do (decf pkg-start))
          ;; Find the symbol name (go forwards to find end)
          ;; Track paren depth to only include balanced parens
          (let ((sym-start (+ pos 2))
                (sym-end (+ pos 2))
                (paren-depth 0))
            (loop while (< sym-end (length result))
                  for c = (char result sym-end)
                  do (cond
                       ;; Opening paren increases depth
                       ((char= c #\()
                        (incf paren-depth)
                        (incf sym-end))
                       ;; Closing paren: only include if we have matching open
                       ((char= c #\))
                        (if (> paren-depth 0)
                            (progn (decf paren-depth) (incf sym-end))
                            (return)))  ; Unmatched ), stop here
                       ;; Other valid symbol chars
                       ((or (alphanumericp c)
                            (char= c #\/)
                            (char= c #\-)
                            (char= c #\_)
                            (char= c #\.)
                            (char= c #\;)
                            (char= c #\[)
                            (char= c #\]))
                        (incf sym-end))
                       ;; Invalid char, stop
                       (t (return))))
            (let* ((pkg (if (> sym-end sym-start) (subseq result pkg-start pos) ""))
                   (sym (if (> sym-end sym-start) (subseq result sym-start sym-end) "")))
              (if (and (> (length pkg) 0)
                       (> (length sym) 0)
                       (needs-case-escape-p sym))
                  ;; Replace this occurrence
                  (let ((replacement (concatenate 'string pkg "::|" sym "|")))
                    (setf result (concatenate 'string
                                              (subseq result 0 pkg-start)
                                              replacement
                                              (subseq result sym-end)))
                    ;; Adjust start for the replacement
                    (setf start (+ pkg-start (length replacement))))
                  ;; No replacement, just advance
                  (setf start (+ pos 2))))))))
    (browser-log "escape-symbol-case: output=~S" result)
    result))

(defun qualify-symbol-form (form &optional package-name)
  "If FORM looks like an unqualified symbol, qualify it with its home package.
   If PACKAGE-NAME is provided, use it for qualification.
   Returns the qualified form string, or the original form if not a simple symbol."
  (browser-log "qualify-symbol-form: form=~S package-name=~S" form package-name)
  (let ((trimmed (string-trim '(#\Space #\Tab) form)))
    (browser-log "qualify-symbol-form: trimmed=~S" trimmed)
    ;; Check if it looks like a simple symbol (no special chars except symbol chars)
    (let ((is-simple (and (> (length trimmed) 0)
                          (not (find #\( trimmed))      ; not an expression
                          (not (find #\' trimmed))      ; not quoted
                          (not (find #\" trimmed))      ; not a string
                          (not (find #\# trimmed))      ; not reader macro
                          (not (find #\: trimmed)))))   ; already qualified
      (browser-log "qualify-symbol-form: is-simple-symbol=~A" is-simple)
      (if is-simple
          (if package-name
              (let ((result (format nil "~A::~A" package-name trimmed)))
                (browser-log "qualify-symbol-form: using provided package -> ~S" result)
                result)
              ;; Try to resolve as a symbol
              (let ((resolved (find-symbol-home-package trimmed)))
                (browser-log "qualify-symbol-form: find-symbol-home-package returned ~S" resolved)
                (if resolved
                    ;; Return package-qualified form
                    (let ((result (format nil "~A::~A" (car resolved) (cdr resolved))))
                      (browser-log "qualify-symbol-form: resolved to ~S" result)
                      result)
                    ;; Not found, return original
                    (progn
                      (browser-log "qualify-symbol-form: not resolved, returning original")
                      form))))
          ;; Not a simple symbol, return as-is
          (progn
            (browser-log "qualify-symbol-form: not a simple symbol, returning as-is")
            form)))))

(defun send-inspection (client form &optional panel-id package-name)
  "Send inspection data for FORM to CLIENT."
  (browser-log "send-inspection: form=~S panel-id=~S package-name=~S" form panel-id package-name)
  (handler-case
      (let* ((qualified-form (qualify-symbol-form form package-name))
             (escaped-form (escape-symbol-case qualified-form)))
        (browser-log "send-inspection: qualified-form=~S" qualified-form)
        (browser-log "send-inspection: escaped-form=~S" escaped-form)
        (multiple-value-bind (data err) (slynk-inspect-object escaped-form)
          (browser-log "send-inspection: slynk-inspect-object returned data=~A err=~S"
                       (if data "non-nil" "NIL") err)
          (if data
              (let* ((raw-content (getf data :content))
                     (content (if (and (listp raw-content) (listp (first raw-content)))
                                  (first raw-content)
                                  raw-content))
                     (parsed (when (listp content)
                               (parse-inspector-content content))))
                (browser-log "send-inspection: title=~S raw-content-type=~A content-type=~A"
                             (getf data :title) (type-of raw-content) (type-of content))
                (browser-log "send-inspection: parsed entries count=~A"
                             (if parsed (length parsed) 0))
                (when parsed
                  (browser-log "send-inspection: first entry=~S" (first parsed)))
                (let ((car-action (find-inspector-entry-action parsed "car"))
                      (cdr-action (find-inspector-entry-action parsed "cdr")))
                  (browser-log "send-inspection: car-action=~S cdr-action=~S" car-action cdr-action)
                  (browser-log "send-inspection: sending ws-send inspection message (new)")
                  (ws-send client "inspection"
                           :title (getf data :title)
                           :action "new"
                           :panel-id panel-id
                           :entries (or parsed nil)
                           :car-action car-action
                           :cdr-action cdr-action)
                  (browser-log "send-inspection: ws-send completed")))
              (let ((msg (or err "Inspector returned no data")))
                (browser-log "send-inspection: NO DATA - sending error message: ~S" msg)
                (ws-send client "inspection"
                         :title "Inspector unavailable"
                         :action "new"
                         :panel-id panel-id
                         :entries (list (list "Error" msg nil)))))))
    (error (e)
      (browser-log "send-inspection: EXCEPTION: ~A" e)
      (format *error-output* "~&; Error inspecting ~A: ~A~%" form e))))

(defun send-inspector-action (client index &optional panel-id)
  "Drill down into inspector item at INDEX and send result to CLIENT."
  (browser-log "send-inspector-action: index=~D panel-id=~S" index panel-id)
  (handler-case
      (let ((data (slynk-inspector-action index)))
        (browser-log "send-inspector-action: slynk-inspector-action returned data=~A"
                     (if data "non-nil" "NIL"))
        (if data
            (let* ((raw-content (getf data :content))
                   (content (if (and (listp raw-content) (listp (first raw-content)))
                                (first raw-content)
                                raw-content))
                   (parsed (when (listp content)
                             (parse-inspector-content content))))
              (let ((car-action (find-inspector-entry-action parsed "car"))
                    (cdr-action (find-inspector-entry-action parsed "cdr")))
                (browser-log "send-inspector-action: title=~S parsed-count=~A"
                             (getf data :title) (if parsed (length parsed) 0))
                (browser-log "send-inspector-action: sending ws-send inspection message (push)")
                (ws-send client "inspection"
                         :title (getf data :title)
                         :action "push"
                         :panel-id panel-id
                         :entries (or parsed nil)
                         :car-action car-action
                         :cdr-action cdr-action)
                (browser-log "send-inspector-action: ws-send completed")))
            (browser-log "send-inspector-action: NO DATA returned from slynk-inspector-action")))
    (error (e)
      (browser-log "send-inspector-action: EXCEPTION: ~A" e)
      (format *error-output* "~&; Error in inspector action ~A: ~A~%" index e))))

(defun send-inspector-pop (client &optional panel-id)
  "Go back in inspector and send result to CLIENT."
  (browser-log "send-inspector-pop: panel-id=~S" panel-id)
  (handler-case
      (let ((data (slynk-inspector-pop)))
        (browser-log "send-inspector-pop: slynk-inspector-pop returned data=~A"
                     (if data "non-nil" "NIL"))
        (if data
            (let* ((raw-content (getf data :content))
                   (content (if (and (listp raw-content) (listp (first raw-content)))
                                (first raw-content)
                                raw-content))
                   (parsed (when (listp content)
                             (parse-inspector-content content))))
              (let ((car-action (find-inspector-entry-action parsed "car"))
                    (cdr-action (find-inspector-entry-action parsed "cdr")))
                (browser-log "send-inspector-pop: title=~S parsed-count=~A"
                             (getf data :title) (if parsed (length parsed) 0))
                (browser-log "send-inspector-pop: sending ws-send inspection message (pop)")
                (ws-send client "inspection"
                         :title (getf data :title)
                         :action "pop"
                         :panel-id panel-id
                         :entries (or parsed nil)
                         :car-action car-action
                         :cdr-action cdr-action)
                (browser-log "send-inspector-pop: ws-send completed")))
            (browser-log "send-inspector-pop: NO DATA returned from slynk-inspector-pop")))
    (error (e)
      (browser-log "send-inspector-pop: EXCEPTION: ~A" e)
      (format *error-output* "~&; Error in inspector pop: ~A~%" e))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Phase 6: Advanced Inspector Navigation
;;; ─────────────────────────────────────────────────────────────────────────────

(defun find-inspector-entry-action (entries label)
  "Find action index for entry with LABEL in parsed ENTRIES."
  (let ((label-up (string-upcase label)))
    (dolist (entry entries)
      (when (and (listp entry)
                 (>= (length entry) 3)
                 (string-equal (string-upcase (or (first entry) "")) label-up))
        (return-from find-inspector-entry-action (third entry)))))
  nil)

(defun send-inspector-nav (client panel-id direction action-index)
  "Handle inspector navigation in DIRECTION for PANEL-ID.
   DIRECTION is one of: car, cdr, up.
   ACTION-INDEX is the action index for car/cdr navigation (sent by browser)."
  (browser-log "send-inspector-nav: panel-id=~S direction=~S action-index=~S"
               panel-id direction action-index)
  (handler-case
      (let* ((dir-key (intern (string-upcase direction) :keyword))
             ;; For car/cdr, use the action-index from client
             ;; For up, use slynk-inspector-pop
             (new-data (case dir-key
                         (:up (slynk-inspector-pop))
                         ((:car :cdr)
                          (when action-index
                            (slynk-inspector-action action-index)))
                         (t nil))))
        (if new-data
            (let* ((raw-content (getf new-data :content))
                   (content (if (and (listp raw-content) (listp (first raw-content)))
                                (first raw-content)
                                raw-content))
                   (parsed (when (listp content)
                             (parse-inspector-content content)))
                   (car-action (find-inspector-entry-action parsed "car"))
                   (cdr-action (find-inspector-entry-action parsed "cdr")))
              (ws-send client "inspection"
                       :title (getf new-data :title)
                       :action "push"  ; Use push for navigation (updates depth)
                       :panel-id panel-id
                       :entries (or parsed nil)
                       :car-action car-action
                       :cdr-action cdr-action))
            ;; Send error if no action index provided for car/cdr
            (let ((obj (make-hash-table :test 'equal)))
              (setf (gethash "type" obj) "inspector-nav-result")
              (setf (gethash "panelId" obj) panel-id)
              (setf (gethash "status" obj) "error")
              (setf (gethash "message" obj)
                    (format nil "Navigation ~A requires action index" direction))
              (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))
    (error (e)
      (browser-log "send-inspector-nav: EXCEPTION: ~A" e))))

(defun send-inspector-history (client panel-id direction)
  "Handle inspector history navigation in DIRECTION for PANEL-ID.
   DIRECTION is one of: back, forward."
  (browser-log "send-inspector-history: panel-id=~S direction=~S" panel-id direction)
  (handler-case
      ;; Placeholder - full implementation requires per-panel history tracking
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "inspector-history-result")
        (setf (gethash "panelId" obj) panel-id)
        (setf (gethash "direction" obj) direction)
        (setf (gethash "status" obj) "pending")
        (setf (gethash "message" obj)
              (format nil "History ~A: Per-panel history pending implementation" direction))
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))
    (error (e)
      (browser-log "send-inspector-history: EXCEPTION: ~A" e))))

(defun send-inspector-eval (client panel-id form)
  "Evaluate FORM in inspector context (* = current object, ** = root)."
  (browser-log "send-inspector-eval: panel-id=~S form=~S" panel-id form)
  (handler-case
      (let* ((obj (make-hash-table :test 'equal))
             ;; Build code that evaluates with bindings
             ;; Use symbol-macrolet to avoid style warnings about special variable names
             (eval-code
               (format nil
                       "(let* ((current-obj (slynk::istate.object (slynk::current-istate)))
                               (hist (slynk::inspector-%history (slynk::current-inspector)))
                               (root-obj (if (plusp (length hist))
                                             (slynk::istate.object (aref hist 0))
                                             current-obj)))
                          (symbol-macrolet ((* current-obj) (** root-obj))
                            ~A))"
                       form))
             (result-string (handler-case
                                (first (backend-eval-internal eval-code))
                              (error (e)
                                (format nil "Error: ~A" e)))))
        (setf (gethash "type" obj) "inspector-eval-result")
        (setf (gethash "panelId" obj) panel-id)
        (setf (gethash "result" obj) result-string)
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))
    (error (e)
      (browser-log "send-inspector-eval: EXCEPTION: ~A" e)
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "inspector-eval-result")
        (setf (gethash "panelId" obj) panel-id)
        (setf (gethash "result" obj) (format nil "Error: ~A" e))
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

(defun send-inspector-expand (client panel-id action-index entry-id)
  "Fetch children for ENTRY-ID without changing inspector root.
   This preserves the parent context while expanding inline.
   After fetching children, we pop back to restore the parent context."
  (browser-log "send-inspector-expand: panel-id=~S action-index=~S entry-id=~S"
               panel-id action-index entry-id)
  (handler-case
      (let ((data (slynk-inspector-action action-index)))
        (if data
            (let* ((raw-content (getf data :content))
                   (content (if (and (listp raw-content) (listp (first raw-content)))
                                (first raw-content)
                                raw-content))
                   (parsed (when (listp content)
                             (parse-inspector-content content)))
                   (obj (make-hash-table :test 'equal)))
              ;; Pop back to parent so multiple expansions at same level work
              (slynk-inspector-pop)
              (setf (gethash "type" obj) "inspector-expand-result")
              (setf (gethash "panelId" obj) panel-id)
              (setf (gethash "entryId" obj) entry-id)
              (setf (gethash "title" obj) (getf data :title))
              (setf (gethash "entries" obj) (or parsed nil))
              (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))
            ;; No data returned
            (let ((obj (make-hash-table :test 'equal)))
              (setf (gethash "type" obj) "inspector-expand-result")
              (setf (gethash "panelId" obj) panel-id)
              (setf (gethash "entryId" obj) entry-id)
              (setf (gethash "error" obj) "No inspector data returned")
              (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))
    (error (e)
      (browser-log "send-inspector-expand: EXCEPTION: ~A" e)
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "inspector-expand-result")
        (setf (gethash "panelId" obj) panel-id)
        (setf (gethash "entryId" obj) entry-id)
        (setf (gethash "error" obj) (format nil "Error: ~A" e))
        (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Theme Helpers
;;; ─────────────────────────────────────────────────────────────────────────────

(defun send-browser-theme-to-client (client theme)
  "Send THEME to a specific WebSocket CLIENT."
  (handler-case
      (let ((json-str (browser-theme-to-json theme)))
        (let ((msg (make-hash-table :test 'equal)))
          (setf (gethash "type" msg) "theme")
          (setf (gethash "data" msg) (com.inuoe.jzon:parse json-str))
          (hunchensocket:send-text-message client (com.inuoe.jzon:stringify msg))))
    (error (e)
      (format *error-output* "~&; Error sending theme: ~A~%" e))))

(defun broadcast-browser-theme-impl (theme)
  "Broadcast THEME to all connected WebSocket clients.
   This is the real implementation called from themes.lisp."
  (when *repl-resource*
    (dolist (client (hunchensocket:clients *repl-resource*))
      (send-browser-theme-to-client client theme))))

;; Replace the placeholder in themes.lisp with this implementation
(setf (symbol-function 'broadcast-browser-theme) #'broadcast-browser-theme-impl)

(defun find-symbol-home-package (symbol-string)
  "Find a symbol and return (package-name . symbol-name) for its HOME package.
   For unqualified symbols, finds the symbol and returns its symbol-package."
  (browser-log "find-symbol-home-package: symbol-string=~S" symbol-string)
  (let ((result (browser-query
   (format nil
           "(let* ((str ~S)
                   (colon (position #\\: str)))
              (if colon
                  ;; Qualified - parse and find
                  (let* ((pkg-name (subseq str 0 colon))
                         (sym-start (position-if-not (lambda (c) (char= c #\\:)) str :start colon))
                         (sym-name (if sym-start (subseq str sym-start) \"\"))
                         (pkg (find-package (string-upcase pkg-name))))
                    (when pkg
                      (cons (package-name pkg) (string-upcase sym-name))))
                  ;; Unqualified - find in current package and get home package
                  (let ((sym (find-symbol (string-upcase str))))
                    (when sym
                      (let ((home-pkg (symbol-package sym)))
                        (cons (if home-pkg (package-name home-pkg) \"COMMON-LISP-USER\")
                              (symbol-name sym)))))))"
           symbol-string))))
    (browser-log "find-symbol-home-package: result=~S" result)
    result))

(defun send-symbol-click-response (client symbol-string &optional source)
  "Handle a click on a symbol in the REPL.
   Updates all three panels: Packages, Symbols, and Inspector.
   SOURCE indicates where the click originated (e.g., 'class-graph')."
  (browser-log "send-symbol-click-response: symbol-string=~S source=~S" symbol-string source)
  (handler-case
      (let* ((parsed (find-symbol-home-package symbol-string))
             (pkg-name (if parsed (car parsed) nil))
             (sym-name (if parsed (cdr parsed) (string-upcase symbol-string))))
        (browser-log "send-symbol-click-response: parsed=~S pkg-name=~S sym-name=~S"
                     parsed pkg-name sym-name)
        (unless pkg-name
          ;; Not a known symbol. A click must never evaluate arbitrary
          ;; terminal text, so do nothing (ctrl+click still inspects).
          (browser-log "send-symbol-click-response: package not found, ignoring click")
          (return-from send-symbol-click-response))
        ;; Send combined response with all panel data
        ;; Use get-symbol-info for consistent display with Symbol list clicks
        (let* ((symbols (get-package-symbols pkg-name))
               (symbol-info (get-symbol-info sym-name pkg-name)))
          (browser-log "send-symbol-click-response: got ~D symbols from package"
                       (if symbols (length symbols) 0))
          (browser-log "send-symbol-click-response: symbol-info=~A"
                       (if symbol-info "non-nil" "NIL"))
          (when symbol-info
            (browser-log "send-symbol-click-response: symbol-info keys: ~S"
                         (loop for (k v) on symbol-info by #'cddr collect k)))
          ;; Send symbol-click response with all data
          (let ((obj (make-hash-table :test 'equal)))
            (setf (gethash "type" obj) "symbol-clicked")
            (setf (gethash "package" obj) pkg-name)
            (setf (gethash "symbol" obj) sym-name)
            (setf (gethash "symbols" obj)
                  (mapcar (lambda (pair)
                            (list (car pair) (string-downcase (string (cdr pair)))))
                          symbols))
            ;; Include symbol info (same format as Symbol list click)
            ;; Convert plist to hash table for JSON serialization
            (when symbol-info
              (setf (gethash "symbolInfo" obj) (plist-to-hash symbol-info)))
            ;; Pass through source to prevent tab switching for class-graph clicks
            (when source
              (setf (gethash "source" obj) source))
            (browser-log "send-symbol-click-response: sending symbol-clicked message")
            (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj))
            (browser-log "send-symbol-click-response: message sent"))))
    (error (e)
      (browser-log "send-symbol-click-response: EXCEPTION: ~A" e)
      (format *error-output* "~&; Error handling symbol click for ~A: ~A~%"
              symbol-string e))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; REPL I/O Streams
;;; ─────────────────────────────────────────────────────────────────────────────

(defclass ws-input-stream (trivial-gray-streams:fundamental-character-input-stream)
  ((resource :accessor stream-resource :initarg :resource)
   (unread-char-slot :initform nil))
  (:documentation "Input stream that reads from WebSocket via channel."))

(defclass ws-output-stream (trivial-gray-streams:fundamental-character-output-stream)
  ((client :accessor stream-client :initarg :client)
   (buffer :accessor buffer-of :initform (make-string-output-stream))
   (lock :accessor stream-lock :initform (bt:make-lock "ws-output-lock")))
  (:documentation "Output stream that writes to WebSocket."))

(defmethod trivial-gray-streams:stream-read-char ((stream ws-input-stream))
  (with-slots (resource unread-char-slot) stream
    ;; Check for unread character first
    (if unread-char-slot
        (prog1 unread-char-slot
          (setf unread-char-slot nil))
        ;; Read a character directly from the queue
        (let ((char (chanl:recv (input-queue resource))))
          (if char char :eof)))))

(defmethod trivial-gray-streams:stream-unread-char ((stream ws-input-stream) char)
  (with-slots (resource unread-char-slot) stream
    ;; Push the character back - we'll read it next time
    ;; Use a simple slot for unreading
    (setf (slot-value stream 'unread-char-slot) char)))

(defmethod trivial-gray-streams:stream-listen ((stream ws-input-stream))
  (with-slots (resource unread-char-slot) stream
    (or unread-char-slot
        (not (chanl:recv-blocks-p (input-queue resource))))))

(defmethod backend-read-line ((in ws-input-stream) (out t))
  "Read one line from the browser terminal for a backend :read-string
   request (e.g. READ-LINE evaluated in a browser session; issue #42).
   The browser terminal is raw: keystrokes arrive one character at a time
   with no local echo, and Enter sends #\\Return, so echoing and minimal
   line editing (backspace) are handled here."
  (let ((chars (make-array 0 :element-type 'character
                             :adjustable t :fill-pointer t)))
    (flet ((echo (string)
             (when out
               (ignore-errors
                 (write-string string out)
                 (force-output out)))))
      (loop
        (cond
          ((not *eval-in-progress*)
           (return nil))
          ((listen in)
           (let ((char (read-char in nil nil)))
             (cond
               ((null char)
                (return ""))
               ((or (char= char #\Return) (char= char #\Newline))
                (echo (coerce '(#\Return #\Newline) 'string))
                (return (concatenate 'string chars (string #\Newline))))
               ((or (char= char #\Backspace) (char= char #\Rubout))
                (when (plusp (fill-pointer chars))
                  (vector-pop chars)
                  ;; Erase the character on screen: back, overwrite, back.
                  (echo (coerce '(#\Backspace #\Space #\Backspace) 'string))))
               ;; Ctrl-D on an empty line: end-of-file.
               ((char= char (code-char 4))
                (when (zerop (fill-pointer chars))
                  (return "")))
               ;; Swallow escape sequences (arrow keys etc.): ESC [ ... up
               ;; to a final byte in @..~. History/cursor keys are not
               ;; supported while the backend is reading.
               ((char= char #\Escape)
                (when (and (listen in) (eql (peek-char nil in nil nil) #\[))
                  (read-char in nil nil)
                  (loop while (listen in)
                        for c = (read-char in nil nil)
                        until (or (null c)
                                  (char<= #\@ c #\~)))))
               ((graphic-char-p char)
                (vector-push-extend char chars)
                (echo (string char)))
               ;; Ignore other control characters (Ctrl-C is handled by the
               ;; websocket message handler before it reaches the queue).
               (t nil))))
          (t (sleep 0.02)))))))

(defun ws-schedule-flush (stream)
  "Schedule a delayed flush for non-newline output."
  (bt:with-lock-held (*ws-flush-timer-lock*)
    (unless *ws-flush-timer*
      (setf *ws-flush-timer*
            (bt:make-thread
             (lambda ()
               (sleep 0.05)
               (bt:with-lock-held (*ws-flush-timer-lock*)
                 (setf *ws-flush-timer* nil))
               (trivial-gray-streams:stream-force-output stream))
             :name "ws-flush-timer")))))

(defmethod trivial-gray-streams:stream-write-char ((stream ws-output-stream) char)
  (bt:with-lock-held ((stream-lock stream))
    (write-char char (buffer-of stream)))
  ;; Flush on newline or schedule a flush for prompt-like output
  (if (char= char #\Newline)
      (trivial-gray-streams:stream-force-output stream)
      (ws-schedule-flush stream)))

(defmethod trivial-gray-streams:stream-write-string ((stream ws-output-stream) string &optional start end)
  (bt:with-lock-held ((stream-lock stream))
    (write-string string (buffer-of stream) :start (or start 0) :end end))
  ;; Check if string contains newline to flush
  (let ((s (subseq string (or start 0) end)))
    (if (find #\Newline s)
        (trivial-gray-streams:stream-force-output stream)
        (ws-schedule-flush stream)))
  string)

(defmethod trivial-gray-streams:stream-force-output ((stream ws-output-stream))
  (let ((text (bt:with-lock-held ((stream-lock stream))
                (prog1 (get-output-stream-string (buffer-of stream))
                  (setf (buffer-of stream) (make-string-output-stream))))))
    (when (and (plusp (length text)) *repl-resource*)
      ;; Send to all connected clients
      (dolist (client (hunchensocket:clients *repl-resource*))
        (ws-send client "output" :data text)))))

(defmethod trivial-gray-streams:stream-finish-output ((stream ws-output-stream))
  (trivial-gray-streams:stream-force-output stream))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Notebook per-cell editor sessions
;;;
;;; A code cell edited in the browser runs the real ICL editor in its own
;;; thread over private streams: keystrokes arrive as "cell-key" and the
;;; editor's ANSI output is sent as "cell-term", both tagged with the cell id.
;;; The editor's global rendering state is dynamically bound so a cell editor
;;; can run concurrently with the main REPL editor without corrupting it.
;;; ─────────────────────────────────────────────────────────────────────────────

(defclass ws-cell-input-stream (trivial-gray-streams:fundamental-character-input-stream)
  ((channel :accessor cell-in-channel :initarg :channel)
   (unread-char-slot :initform nil))
  (:documentation "Input stream for a notebook cell editor, backed by a private channel."))

(defmethod trivial-gray-streams:stream-read-char ((stream ws-cell-input-stream))
  (with-slots (channel unread-char-slot) stream
    (if unread-char-slot
        (prog1 unread-char-slot (setf unread-char-slot nil))
        (let ((char (chanl:recv channel)))
          (if char char :eof)))))

(defmethod trivial-gray-streams:stream-unread-char ((stream ws-cell-input-stream) char)
  (setf (slot-value stream 'unread-char-slot) char))

(defmethod trivial-gray-streams:stream-listen ((stream ws-cell-input-stream))
  (with-slots (channel unread-char-slot) stream
    (or unread-char-slot (not (chanl:recv-blocks-p channel)))))

(defclass ws-cell-output-stream (ws-output-stream)
  ((cell-id :accessor cell-out-id :initarg :cell-id))
  (:documentation "Output stream that tags each flush with a notebook cell id."))

(defmethod trivial-gray-streams:stream-force-output ((stream ws-cell-output-stream))
  (let ((text (bt:with-lock-held ((stream-lock stream))
                (prog1 (get-output-stream-string (buffer-of stream))
                  (setf (buffer-of stream) (make-string-output-stream)))))
        (client (stream-client stream)))
    (when (and (plusp (length text)) client)
      (let ((obj (make-hash-table :test 'equal)))
        (setf (gethash "type" obj) "cell-term"
              (gethash "cellId" obj) (cell-out-id stream)
              (gethash "data" obj) text)
        (ignore-errors
          (hunchensocket:send-text-message client (com.inuoe.jzon:stringify obj)))))))

(defun notebook-stop-cell-editor (cell-id)
  "Stop the editor for CELL-ID, unblocking its thread. Returns T if one existed."
  (let ((ed (bt:with-lock-held (*nb-editors-lock*)
              (prog1 (gethash cell-id *nb-editors*)
                (remhash cell-id *nb-editors*)))))
    (when ed
      ;; Send EOF (NIL) so a blocked STREAM-READ-CHAR returns and the editor exits.
      (ignore-errors (chanl:send (nb-editor-channel ed) nil))
      t)))

(defun notebook-start-cell-editor (client cell-id source)
  "Start the real ICL editor for CELL-ID over private streams, seeded with SOURCE."
  (notebook-stop-cell-editor cell-id)
  (let* ((channel (make-instance 'chanl:unbounded-channel))
         (in (make-instance 'ws-cell-input-stream :channel channel))
         (out (make-instance 'ws-cell-output-stream :client client :cell-id cell-id))
         (ed (make-nb-editor :cell-id cell-id :channel channel :in-stream in :out-stream out)))
    (bt:with-lock-held (*nb-editors-lock*)
      (setf (gethash cell-id *nb-editors*) ed))
    (setf (nb-editor-thread ed)
          (bt:make-thread
           (lambda ()
             (unwind-protect
                  (let* ((session (make-repl-session
                                   :name (format nil "nb-cell-~A" cell-id)
                                   :input-stream in :output-stream out))
                         (*current-session* session)
                         (*standard-input* in)
                         (*standard-output* out)
                         (*error-output* out)
                         (*trace-output* out)
                         (*terminal-io* (make-two-way-stream in out))
                         (*query-io* (make-two-way-stream in out))
                         (*browser-terminal-active* t)
                         ;; Notebook cells: Enter = newline, Shift-Enter = submit.
                         (*notebook-editor-mode* t)
                         ;; Report the editor's height so the client sizes the xterm.
                         (*editor-render-hook*
                          (lambda (b)
                            (multiple-value-bind (rows cursor-visual-row)
                                (buffer-visual-info b (safe-term-width))
                              ;; When the completion dropdown is open it draws
                              ;; extra lines below the cursor; grow the cell so
                              ;; the menu isn't clipped.
                              (let* ((menu-lines (completion-menu-visible-line-count))
                                     (rows (if (plusp menu-lines)
                                               (max rows (+ cursor-visual-row 1 menu-lines))
                                               rows))
                                     (obj (make-hash-table :test 'equal)))
                                (setf (gethash "type" obj) "cell-rows"
                                      (gethash "cellId" obj) cell-id
                                      (gethash "rows" obj) rows)
                                (ignore-errors
                                  (hunchensocket:send-text-message
                                   client (com.inuoe.jzon:stringify obj)))))))
                         ;; Isolate editor render state from the main REPL editor.
                         (*terminal-raw-p* nil)
                         (*want-mouse-tracking* nil)
                         (*mouse-tracking-enabled* nil)
                         (*screen-row* 0)
                         (*editor-origin-row* 1)
                         (*inline-hint* nil)
                         (*last-key-was-tab* nil)
                         (*completion-line-col* nil))
                    (let ((result (run-editor "" "" session source)))
                      (let ((obj (make-hash-table :test 'equal)))
                        (setf (gethash "type" obj) "cell-edited"
                              (gethash "cellId" obj) cell-id
                              (gethash "source" obj) (if (stringp result) result source)
                              (gethash "submitted" obj) (and (stringp result) t))
                        (ignore-errors
                          (hunchensocket:send-text-message
                           client (com.inuoe.jzon:stringify obj))))))
               (bt:with-lock-held (*nb-editors-lock*)
                 (remhash cell-id *nb-editors*))))
           :name (format nil "nb-cell-editor-~A" cell-id)))))

