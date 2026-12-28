;;; editor.lisp --- Multi-line editor for ICL
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2025  Anthony Green <green@moxielogic.com>

(in-package #:icl)

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Editor State
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *editor-history* nil
  "List of previous inputs for history navigation.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Persistent History
;;; ─────────────────────────────────────────────────────────────────────────────

(defun load-history (&optional (session *current-session*))
  "Load history from history file into SESSION.
   If SESSION is nil, loads into global *editor-history* for backward compatibility."
  (let ((hfile (session-history-file session)))
    (when (and hfile (probe-file hfile))
      (handler-case
          (with-open-file (in hfile :direction :input
                                    :if-does-not-exist nil)
            (when in
              (let ((entries nil))
                (loop for line = (read-line in nil nil)
                      while line
                      ;; Decode the entry (restore newlines)
                      do (push (decode-history-entry line) entries))
                ;; History is stored oldest-first in file, we need newest-first
                (if session
                    (setf (repl-session-history session) entries)
                    (setf *editor-history* entries))
                ;; Trim to max size
                (let ((hist (if session (repl-session-history session) *editor-history*)))
                  (when (> (length hist) *history-size*)
                    (let ((trimmed (subseq hist 0 *history-size*)))
                      (if session
                          (setf (repl-session-history session) trimmed)
                          (setf *editor-history* trimmed))))))))
        (error (e)
          (declare (ignore e))
          nil)))))

(defun save-history (&optional (session *current-session*))
  "Save SESSION's history to history file.
   If SESSION is nil, saves global *editor-history* for backward compatibility."
  (let ((hfile (session-history-file session))
        (hist (if session (repl-session-history session) *editor-history*)))
    (when (and hfile hist)
      (handler-case
          (ensure-directories-exist hfile)
        (error () nil))
      (handler-case
          (with-open-file (out hfile :direction :output
                                     :if-exists :supersede
                                     :if-does-not-exist :create)
            ;; Save newest-first (reverse to get oldest-first in file)
            (let ((to-save (if (> (length hist) *history-size*)
                               (subseq hist 0 *history-size*)
                               hist)))
              (dolist (entry (reverse to-save))
                ;; Replace newlines with escaped version for storage
                (write-line (encode-history-entry entry) out))))
        (error (e)
          (declare (ignore e))
          nil)))))

(defun encode-history-entry (entry)
  "Encode a history entry for file storage (handle multi-line)."
  ;; Replace actual newlines with literal \\n for single-line storage
  (with-output-to-string (out)
    (loop for char across entry
          do (if (char= char #\Newline)
                 (write-string "\\n" out)
                 (write-char char out)))))

(defun decode-history-entry (line)
  "Decode a history entry from file storage."
  ;; Replace literal \\n with actual newlines
  (with-output-to-string (out)
    (let ((i 0)
          (len (length line)))
      (loop while (< i len)
            do (cond
                 ((and (< (1+ i) len)
                       (char= (char line i) #\\)
                       (char= (char line (1+ i)) #\n))
                  (write-char #\Newline out)
                  (incf i 2))
                 (t
                  (write-char (char line i) out)
                  (incf i)))))))

(defvar *history-index* nil
  "Current position in history during navigation.")

(defvar *history-saved-buffer* nil
  "Saved buffer state when navigating history.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Reverse Search State
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *search-mode* nil
  "T when in reverse-search mode.")

(defvar *search-pattern* ""
  "Current search pattern.")

(defvar *search-match-index* 0
  "Index of current match in *search-matches*.")

(defvar *search-matches* nil
  "List of history indices matching the current pattern.")

(defvar *prefix-search-prefix* nil
  "The prefix for history-search-backward/forward (text before cursor when started).")

(defvar *prefix-search-index* nil
  "Current history index in prefix search.")

(defvar *screen-row* 0
  "Current screen row relative to line 0 of the buffer.")

(defvar *editor-origin-row* 1
  "1-based terminal row of the first editor line.")

(defvar *notebook-editor-mode* nil
  "When T (notebook cell editing), Enter always inserts a newline and
   Shift-Enter submits, instead of the REPL's Enter-submits-when-complete.")

(defvar *editor-render-hook* nil
  "When bound to a function, RENDER-BUFFER calls it with the buffer after each
   full render. Used by notebook cell editors to report their height.")

(defvar *last-key-was-tab* nil
  "T if the last key pressed was Tab (for completion cycling).")

(defvar *completion-line-col* nil
  "Cons of (line . col) at start of completion for tracking changes.")

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Inline Hints (Ghost Text)
;;; ─────────────────────────────────────────────────────────────────────────────

(defvar *inline-hint* nil
  "Current inline hint string to display as ghost text, or NIL if no hint.")

(defun dismiss-inline-hint ()
  "Clear the current inline hint."
  (setf *inline-hint* nil))

(defun compute-inline-hint (buf &optional (session *current-session*))
  "Compute an inline hint for the current cursor position.
   Shows the common prefix extension of all completions as ghost text.
   When there is exactly one match, shows the full remaining suffix."
  (setf *inline-hint* nil)
  (when (and *inline-hints-enabled*
             (not (completion-menu-active-p))
             (not (buffer-has-selection-p buf))
             (not (if session
                      (repl-session-search-mode session)
                      *search-mode*)))
    (let* ((col (edit-buffer-col buf))
           (line (buffer-current-line buf)))
      ;; Only show hints when cursor is at end of line
      (when (= col (length line))
        (multiple-value-bind (prefix start type) (extract-completion-prefix line col)
          (declare (ignore start))
          (when (and (plusp (length prefix))
                     (not (eql type :none)))
            (handler-case
                (let ((candidates (compute-completions prefix type)))
                  (when candidates
                    (let* ((common (find-common-prefix candidates))
                           (suffix (when (> (length common) (length prefix))
                                     (subseq common (length prefix)))))
                      (when (and suffix (plusp (length suffix)))
                        (setf *inline-hint* suffix)))))
              (error () nil))))))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Rendering
;;; ─────────────────────────────────────────────────────────────────────────────

(defun calculate-visual-rows (visible-len term-width)
  "Calculate the number of visual rows a line of VISIBLE-LEN chars occupies in a terminal of TERM-WIDTH.
   Returns at least 1 row even for empty lines."
  (if (<= visible-len 0)
      1
      (ceiling visible-len term-width)))

(defun safe-term-width ()
  "Return a non-zero terminal width for wrapping calculations."
  (if *browser-terminal-active*
      500  ; Browser terminal uses 500 cols for horizontal scrolling
      (let ((w (or (get-terminal-size) 80)))
        (if (and (integerp w) (> w 0)) w 80))))

(defun calculate-cursor-visual-position (prompt-len col term-width)
  "Calculate the visual row offset and column for cursor at logical COL.
   PROMPT-LEN is the visible length of the prompt.
   Returns (values visual-row-offset visual-col) where visual-row-offset is 0-indexed
   from the start of this logical line."
  (let* ((total-offset (+ prompt-len col))
         (visual-row (floor total-offset term-width))
         (visual-col (mod total-offset term-width)))
    (values visual-row visual-col)))

(defun buffer-visual-info (buf term-width)
  "Return (values total-rows cursor-visual-row cursor-visual-col) for BUF."
  (let* ((line-count (buffer-line-count buf))
         (cursor-row (edit-buffer-row buf))
         (cursor-col (edit-buffer-col buf))
         (total-rows 0)
         (cursor-visual-row 0)
         (cursor-visual-col 0))
    (dotimes (i line-count)
      (let* ((prompt-len (visible-string-length (buffer-prompt-for-line buf i)))
             (line-len (visible-string-length (buffer-line buf i)))
             (line-total (+ prompt-len line-len))
             (line-rows (calculate-visual-rows line-total term-width)))
        (when (= i cursor-row)
          (multiple-value-bind (row-offset col)
              (calculate-cursor-visual-position prompt-len cursor-col term-width)
            (setf cursor-visual-row (+ total-rows row-offset)
                  cursor-visual-col col)))
        (incf total-rows line-rows)))
    (values total-rows cursor-visual-row cursor-visual-col)))

(defun screen-to-buffer-position (buf screen-x screen-y
                                  &key (origin-row *editor-origin-row*)
                                       (term-width (safe-term-width)))
  "Map 1-based terminal coordinates to a buffer (row, col), clamped to valid text.
   Clicks on a prompt land at column 0 of that line; clicks below the buffer
   land at the end."
  (let ((visual-row (- screen-y origin-row))
        (visual-col (max 0 (1- screen-x)))
        (line-count (buffer-line-count buf)))
    (when (minusp visual-row)
      (return-from screen-to-buffer-position (values 0 0)))
    (let ((row-acc 0))
      (dotimes (i line-count)
        (let* ((prompt-len (visible-string-length (buffer-prompt-for-line buf i)))
               (line-len (length (buffer-line buf i)))
               (line-total (+ prompt-len line-len))
               (line-rows (calculate-visual-rows line-total term-width)))
          (when (< visual-row (+ row-acc line-rows))
            (let* ((row-offset (- visual-row row-acc))
                   (abs-col (+ (* row-offset term-width) visual-col))
                   (text-col (- abs-col prompt-len)))
              (return-from screen-to-buffer-position
                (values i (max 0 (min line-len text-col))))))
          (incf row-acc line-rows)))
      (values (1- line-count) (buffer-line-length buf (1- line-count))))))

(defun adjust-editor-origin (buf)
  "Slide *editor-origin-row* up if the buffer would draw past the screen bottom."
  (multiple-value-bind (cols rows) (get-terminal-size)
    (declare (ignore cols))
    (when (and (integerp rows) (plusp rows))
      (multiple-value-bind (total-rows vis-row vis-col)
          (buffer-visual-info buf (safe-term-width))
        (declare (ignore vis-row vis-col))
        (let ((last-row (+ *editor-origin-row* total-rows -1)))
          (when (> last-row rows)
            (setf *editor-origin-row*
                  (max 1 (- *editor-origin-row* (- last-row rows))))))))))

(defun line-selection-cols (line-index line-length r1 c1 r2 c2)
  "Return (values from-col to-col) of the selection on LINE-INDEX, or NIL.
   TO-COL is exclusive."
  (cond
    ((or (< line-index r1) (> line-index r2))
     (values nil nil))
    ((= r1 r2)
     (values c1 c2))
    ((= line-index r1)
     (values c1 line-length))
    ((= line-index r2)
     (values 0 c2))
    (t
     (values 0 line-length))))

(defun %ansi-sequence-end (string start)
  "If STRING has an ANSI CSI sequence at START, return the index after it."
  (when (and (< start (length string))
             (char= (char string start) #\Escape))
    (let ((j (1+ start))
          (len (length string)))
      (when (and (< j len) (char= (char string j) #\[))
        (incf j)
        (loop while (and (< j len)
                         (not (char<= #\@ (char string j) #\~)))
              do (incf j))
        (when (< j len) (incf j)))
      j)))

(defun apply-reverse-range (ansi-line from-col to-col)
  "Wrap visible characters [FROM-COL, TO-COL) of ANSI-LINE in reverse video.
   Syntax highlighting emits SGR 0 resets between tokens; those clear reverse
   video, so reverse is re-applied after any ANSI sequence still inside the
   selection."
  (when (or (null from-col) (>= from-col to-col))
    (return-from apply-reverse-range ansi-line))
  (let ((reverse-off (format nil "~C[27m" #\Escape)))
    (with-output-to-string (out)
      (let ((i 0)
            (len (length ansi-line))
            (vis 0)
            (in-reverse nil))
        (loop while (< i len) do
          (let ((seq-end (%ansi-sequence-end ansi-line i)))
            (cond
              (seq-end
               (write-string (subseq ansi-line i seq-end) out)
               ;; SGR 0 (and other SGR) drop reverse; restore it while selected.
               (when (and in-reverse (< vis to-col))
                 (write-string *ansi-reverse* out))
               (setf i seq-end))
              (t
               (when (and (not in-reverse) (= vis from-col))
                 (write-string *ansi-reverse* out)
                 (setf in-reverse t))
               (when (and in-reverse (= vis to-col))
                 (write-string reverse-off out)
                 (setf in-reverse nil))
               (write-char (char ansi-line i) out)
               (incf vis)
               (incf i)))))
        (when in-reverse
          (write-string reverse-off out))))))

(defun overlay-selection (highlighted buf)
  "Apply reverse-video to the selected region of HIGHLIGHTED (ANSI) text."
  (unless (buffer-has-selection-p buf)
    (return-from overlay-selection highlighted))
  (multiple-value-bind (r1 c1 r2 c2) (buffer-selection-bounds buf)
    (let ((hl-lines (split-sequence:split-sequence #\Newline highlighted))
          (line-count (buffer-line-count buf)))
      (format nil "~{~A~^~%~}"
              (loop for i from 0
                    for hl-line in hl-lines
                    collect (if (>= i line-count)
                                hl-line
                                (multiple-value-bind (from to)
                                    (line-selection-cols i (length (buffer-line buf i))
                                                         r1 c1 r2 c2)
                                  (apply-reverse-range hl-line from to))))))))

(defun report-editor-height (buf)
  "Fire *EDITOR-RENDER-HOOK* (if any) so the client can resize to fit BUF.
   Call after rendering the completion menu: the hook accounts for the menu's
   extra lines, and RENDER-CURRENT-LINE's single-line fast path never fires it."
  (when *editor-render-hook*
    (funcall *editor-render-hook* buf)))

(defun render-buffer (buf)
  "Render the buffer to the terminal, using *screen-row* to know current position."
  (let ((line-count (buffer-line-count buf))
        (cursor-row (edit-buffer-row buf))
        (cursor-col (edit-buffer-col buf))
        ;; Get full buffer content for multi-line highlighting
        (full-content (buffer-contents buf))
        ;; Get absolute cursor position for paren matching
        (cursor-pos (buffer-cursor-position buf))
        ;; Get terminal width for wrapping calculations
        (term-width (safe-term-width)))
    ;; Move up to line 0 from current screen position
    (when (plusp *screen-row*)
      (cursor-up *screen-row*))
    (cursor-to-column 1)
    ;; Highlight the full content. Skip paren-match backgrounds while a
    ;; selection is active — they fight reverse-video and look wrong.
    (let* ((highlighted (overlay-selection
                         (highlight-string full-content
                                           (unless (buffer-has-selection-p buf)
                                             cursor-pos))
                         buf))
           (highlighted-lines (split-sequence:split-sequence #\Newline highlighted)))
      ;; Draw each line
      (dotimes (i line-count)
        (let* ((prompt (buffer-prompt-for-line buf i))
               (hl-line (if (< i (length highlighted-lines))
                            (nth i highlighted-lines)
                            "")))
          (clear-line)
          (format t "~A~A" prompt hl-line)
          ;; Show inline hint as ghost text on the cursor line
          (when (and *inline-hint*
                     (not (buffer-has-selection-p buf))
                     (= i cursor-row)
                     (= cursor-col (length (buffer-line buf i))))
            (format t "~A~A~A" *ansi-dim* *inline-hint* *ansi-reset*))
          (when (< i (1- line-count))
            (format t "~%")))))
    ;; Clear any lines below (from previous longer input)
    (clear-below)
    ;; Position cursor accounting for line wrapping
    (multiple-value-bind (total-rows cursor-visual-row cursor-visual-col)
        (buffer-visual-info buf term-width)
      (let ((rows-up (- total-rows 1 cursor-visual-row)))
        (when (plusp rows-up)
          (cursor-up rows-up))
        (cursor-to-column (1+ cursor-visual-col))
        (setf *screen-row* cursor-visual-row)))
    (adjust-editor-origin buf)
    (when *editor-render-hook*
      (funcall *editor-render-hook* buf))
    (force-output)))

(defun render-buffer-final (buf)
  "Render the buffer without paren matching (for final display after submission)."
  (let ((line-count (buffer-line-count buf))
        (full-content (buffer-contents buf))
        (term-width (safe-term-width)))
    ;; Move up to line 0 from current screen position
    (when (plusp *screen-row*)
      (cursor-up *screen-row*))
    (cursor-to-column 1)
    ;; Highlight without cursor position (no paren matching)
    (let* ((highlighted (highlight-string full-content nil))
           (highlighted-lines (split-sequence:split-sequence #\Newline highlighted)))
      ;; Draw each line
      (dotimes (i line-count)
        (let ((prompt (buffer-prompt-for-line buf i))
              (hl-line (if (< i (length highlighted-lines))
                           (nth i highlighted-lines)
                           "")))
          (clear-line)
          (format t "~A~A" prompt hl-line)
          (when (< i (1- line-count))
            (format t "~%")))))
    ;; Clear any lines below
    (clear-below)
    ;; Position cursor at end, accounting for wrapping
    (multiple-value-bind (total-rows cursor-visual-row cursor-visual-col)
        (buffer-visual-info buf term-width)
      (let ((rows-up (- total-rows 1 cursor-visual-row)))
        (when (plusp rows-up)
          (cursor-up rows-up))
        (cursor-to-column (1+ cursor-visual-col))
        (setf *screen-row* cursor-visual-row)))
    (force-output)))

(defun render-current-line (buf)
  "Render just the current line (optimization for single-line edits).
   For wrapped lines, this does a full redraw to handle visual row changes."
  (let* ((row (edit-buffer-row buf))
         (col (edit-buffer-col buf))
         (prompt (buffer-prompt-for-line buf row))
         (line (buffer-line buf row))
         (prompt-len (visible-string-length prompt))
         (term-width (safe-term-width))
         (line-total-len (+ prompt-len (visible-string-length line))))
    ;; If line wraps or a selection is visible, do a full redraw
    (if (or (buffer-has-selection-p buf) (> line-total-len term-width))
        (render-buffer buf)
        ;; Simple case: line fits in one visual row
        (let* ((full-content (buffer-contents buf))
               (cursor-pos (buffer-cursor-position buf))
               (highlighted (highlight-string full-content cursor-pos))
               (highlighted-lines (split-sequence:split-sequence #\Newline highlighted))
               (hl-line (if (< row (length highlighted-lines))
                            (nth row highlighted-lines)
                            line)))
          (cursor-to-column 1)
          (clear-line)
          (format t "~A~A" prompt hl-line)
          ;; Show inline hint as ghost text after the line
          (when (and *inline-hint* (= col (length line)))
            (format t "~A~A~A" *ansi-dim* *inline-hint* *ansi-reset*))
          (cursor-to-column (+ prompt-len col 1))
          (force-output)))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; History
;;; ─────────────────────────────────────────────────────────────────────────────

(defun history-add (input &optional (session *current-session*))
  "Add INPUT to SESSION's history if non-empty and different from last entry."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) input))
        (hist (if session (repl-session-history session) *editor-history*)))
    (when (and (plusp (length trimmed))
               (or (null hist)
                   (string/= trimmed (first hist))))
      (if session
          (push trimmed (repl-session-history session))
          (push trimmed *editor-history*)))))

(defun history-previous (buf &optional (session *current-session*))
  "Navigate to previous history entry in SESSION."
  (let ((hist (if session (repl-session-history session) *editor-history*))
        (idx (if session (repl-session-history-index session) *history-index*)))
    ;; Don't initialize if history is empty
    (when (and (null hist) (null idx))
      (return-from history-previous nil))
    (when (null idx)
      ;; Save current buffer
      (if session
          (setf (repl-session-history-saved-buffer session) (buffer-contents buf)
                (repl-session-history-index session) -1)
          (setf *history-saved-buffer* (buffer-contents buf)
                *history-index* -1))
      (setf idx -1))
    (when (< (1+ idx) (length hist))
      (incf idx)
      (if session
          (setf (repl-session-history-index session) idx)
          (setf *history-index* idx))
      (buffer-set-contents buf (nth idx hist))
      t)))

(defun history-next (buf &optional (session *current-session*))
  "Navigate to next history entry (or back to current input) in SESSION."
  (let ((idx (if session (repl-session-history-index session) *history-index*))
        (saved (if session (repl-session-history-saved-buffer session) *history-saved-buffer*))
        (hist (if session (repl-session-history session) *editor-history*)))
    (when (and idx (>= idx 0))  ; Safety check for valid index
      (cond
        ((zerop idx)
         ;; Restore original input
         (when saved  ; Only restore if we have saved content
           (buffer-set-contents buf saved))
         (if session
             (setf (repl-session-history-index session) nil
                   (repl-session-history-saved-buffer session) nil)
             (setf *history-index* nil
                   *history-saved-buffer* nil))
         t)
        (t
         (decf idx)
         (when (and (>= idx 0) (< idx (length hist)))  ; Bounds check
           (if session
               (setf (repl-session-history-index session) idx)
               (setf *history-index* idx))
           (buffer-set-contents buf (nth idx hist)))
         t)))))

(defun reset-prefix-search (&optional (session *current-session*))
  "Reset prefix search state for SESSION."
  (if session
      (setf (repl-session-prefix-search-prefix session) nil
            (repl-session-prefix-search-index session) nil)
      (setf *prefix-search-prefix* nil
            *prefix-search-index* nil)))

(defun history-search-backward (buf &optional (session *current-session*))
  "Search backward for history entry starting with current line content in SESSION.
   On first call, saves the prefix. Subsequent calls find older matches."
  (let ((current-content (buffer-contents buf))
        (hist (if session (repl-session-history session) *editor-history*))
        (prefix-search-prefix (if session (repl-session-prefix-search-prefix session) *prefix-search-prefix*))
        (prefix-search-index (if session (repl-session-prefix-search-index session) *prefix-search-index*))
        (saved-buffer (if session (repl-session-history-saved-buffer session) *history-saved-buffer*)))
    ;; Initialize search on first call or if content changed
    (when (or (null prefix-search-prefix)
              (not (and prefix-search-index
                        (alexandria:starts-with-subseq prefix-search-prefix current-content))))
      ;; Save current buffer if starting fresh
      (unless saved-buffer
        (if session
            (setf (repl-session-history-saved-buffer session) current-content)
            (setf *history-saved-buffer* current-content)))
      (if session
          (setf (repl-session-prefix-search-prefix session) current-content
                (repl-session-prefix-search-index session) -1)
          (setf *prefix-search-prefix* current-content
                *prefix-search-index* -1))
      (setf prefix-search-prefix current-content
            prefix-search-index -1))
    ;; Search for next match
    (let ((prefix (string-downcase prefix-search-prefix)))
      (loop for i from (1+ prefix-search-index) below (length hist)
            for entry = (nth i hist)
            when (alexandria:starts-with-subseq prefix (string-downcase entry))
            do (if session
                   (setf (repl-session-prefix-search-index session) i)
                   (setf *prefix-search-index* i))
               (buffer-set-contents buf entry)
               (return t)
            finally (return nil)))))

(defun history-search-forward (buf &optional (session *current-session*))
  "Search forward for history entry starting with the prefix in SESSION.
   Moves toward more recent entries."
  (let ((prefix-search-prefix (if session (repl-session-prefix-search-prefix session) *prefix-search-prefix*))
        (prefix-search-index (if session (repl-session-prefix-search-index session) *prefix-search-index*))
        (saved-buffer (if session (repl-session-history-saved-buffer session) *history-saved-buffer*))
        (hist (if session (repl-session-history session) *editor-history*)))
    (when (and prefix-search-prefix prefix-search-index)
      (if (zerop prefix-search-index)
          ;; Restore original input
          (progn
            (buffer-set-contents buf saved-buffer)
            (reset-prefix-search session)
            (if session
                (setf (repl-session-history-saved-buffer session) nil)
                (setf *history-saved-buffer* nil))
            t)
          ;; Search for previous (more recent) match
          (let ((prefix (string-downcase prefix-search-prefix)))
            (loop for i from (1- prefix-search-index) downto 0
                  for entry = (nth i hist)
                  when (alexandria:starts-with-subseq prefix (string-downcase entry))
                  do (if session
                         (setf (repl-session-prefix-search-index session) i)
                         (setf *prefix-search-index* i))
                     (buffer-set-contents buf entry)
                     (return t)
                  finally
                  ;; No more matches - restore original
                  (buffer-set-contents buf saved-buffer)
                  (reset-prefix-search session)
                  (if session
                      (setf (repl-session-history-saved-buffer session) nil)
                      (setf *history-saved-buffer* nil))
                  (return t)))))))

(defun buffer-set-contents (buf string)
  "Set buffer contents from STRING, splitting on newlines."
  (let* ((lines (split-string-by-newline string))
         (vec (make-array (length lines)
                          :initial-contents lines
                          :adjustable t
                          :fill-pointer (length lines))))
    (setf (edit-buffer-lines buf) vec)
    (setf (edit-buffer-row buf) (1- (length lines)))
    (setf (edit-buffer-col buf) (length (aref vec (1- (length lines)))))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Reverse History Search
;;; ─────────────────────────────────────────────────────────────────────────────

(defun search-history-for (pattern &optional (session *current-session*))
  "Find all history entries containing PATTERN (case-insensitive) in SESSION.
   Returns list of indices into session's history."
  (when (plusp (length pattern))
    (let ((pat (string-downcase pattern))
          (hist (if session (repl-session-history session) *editor-history*))
          (matches nil))
      (loop for entry in hist
            for i from 0
            when (search pat (string-downcase entry))
            do (push i matches))
      (nreverse matches))))

(defun enter-search-mode (buf &optional (session *current-session*))
  "Enter reverse-search mode for SESSION."
  (if session
      (setf (repl-session-search-mode session) t
            (repl-session-search-pattern session) ""
            (repl-session-search-match-index session) 0
            (repl-session-search-matches session) nil)
      (setf *search-mode* t
            *search-pattern* ""
            *search-match-index* 0
            *search-matches* nil))
  (setf *search-display-lines* 0)
  ;; Save current buffer
  (let ((saved (if session (repl-session-history-saved-buffer session) *history-saved-buffer*)))
    (unless saved
      (if session
          (setf (repl-session-history-saved-buffer session) (buffer-contents buf))
          (setf *history-saved-buffer* (buffer-contents buf))))))

(defun clear-search-display ()
  "Clear the search display area and move cursor to start."
  ;; Move up past the buffer lines to the search prompt line
  (when (plusp *search-display-lines*)
    (cursor-up *search-display-lines*))
  (cursor-to-column 1)
  ;; Clear the search prompt line and everything below
  (clear-line)
  (clear-below)
  (setf *search-display-lines* 0))

(defun exit-search-mode (buf accept &optional (session *current-session*))
  "Exit reverse-search mode for SESSION.
   If ACCEPT is T, keep the current match in buffer."
  (let ((matches (if session (repl-session-search-matches session) *search-matches*))
        (match-idx (if session (repl-session-search-match-index session) *search-match-index*))
        (hist (if session (repl-session-history session) *editor-history*)))
    (when (and accept matches (< match-idx (length matches)))
      (let* ((hist-idx (nth match-idx matches))
             (entry (nth hist-idx hist)))
        (buffer-set-contents buf entry))))
  ;; Clear the search display before exiting
  (clear-search-display)
  (if session
      (setf (repl-session-search-mode session) nil
            (repl-session-search-pattern session) ""
            (repl-session-search-match-index session) 0
            (repl-session-search-matches session) nil
            (repl-session-history-saved-buffer session) nil)
      (setf *search-mode* nil
            *search-pattern* ""
            *search-match-index* 0
            *search-matches* nil
            *history-saved-buffer* nil)))

(defun update-search (buf &optional (session *current-session*))
  "Update search matches based on current pattern and update buffer for SESSION."
  (let* ((pattern (if session (repl-session-search-pattern session) *search-pattern*))
         (hist (if session (repl-session-history session) *editor-history*))
         (saved (if session (repl-session-history-saved-buffer session) *history-saved-buffer*))
         (matches (search-history-for pattern session)))
    (if session
        (setf (repl-session-search-matches session) matches
              (repl-session-search-match-index session) 0)
        (setf *search-matches* matches
              *search-match-index* 0))
    (if matches
        (let* ((hist-idx (first matches))
               (entry (nth hist-idx hist)))
          (buffer-set-contents buf entry))
        ;; No matches - restore original
        (when saved
          (buffer-set-contents buf saved)))))

(defun search-next-match (buf &optional (session *current-session*))
  "Move to next match in search results for SESSION."
  (let ((matches (if session (repl-session-search-matches session) *search-matches*))
        (match-idx (if session (repl-session-search-match-index session) *search-match-index*))
        (hist (if session (repl-session-history session) *editor-history*)))
    (when (and matches (< (1+ match-idx) (length matches)))
      (incf match-idx)
      (if session
          (setf (repl-session-search-match-index session) match-idx)
          (setf *search-match-index* match-idx))
      (let* ((hist-idx (nth match-idx matches))
             (entry (nth hist-idx hist)))
        (buffer-set-contents buf entry)))))

(defvar *search-display-lines* 0
  "Number of lines used by current search display (for redrawing in place).")

(defun render-search-prompt (&optional (session *current-session*))
  "Render just the search prompt (for initial entry into search mode)."
  (let ((pattern (if session (repl-session-search-pattern session) *search-pattern*)))
    ;; Move up to clear previous display if any
    (when (plusp *search-display-lines*)
      (cursor-up *search-display-lines*))
    (cursor-to-column 1)
    (clear-line)
    (format t "~A`~A'~A"
            (colorize "(reverse-i-search)" *color-dim*)
            pattern
            (colorize "[no match]" *color-red*))
    (clear-below)
    (setf *search-display-lines* 0)
    (force-output)))

(defun render-search-with-buffer (buf &optional (session *current-session*))
  "Render the search prompt and full buffer content, updating in place."
  ;; Move up to start of our display area
  (when (plusp *search-display-lines*)
    (cursor-up *search-display-lines*))
  (cursor-to-column 1)

  ;; Line 0: Search prompt
  (clear-line)
  (let* ((matches (if session (repl-session-search-matches session) *search-matches*))
         (match-idx (if session (repl-session-search-match-index session) *search-match-index*))
         (pattern (if session (repl-session-search-pattern session) *search-pattern*))
         (status (if matches
                     (format nil "~D/~D" (1+ match-idx) (length matches))
                     "no match")))
    (format t "~A`~A'~A"
            (colorize "(reverse-i-search)" *color-dim*)
            pattern
            (colorize (format nil "[~A]" status)
                      (if matches *color-green* *color-red*))))

  ;; Buffer content with syntax highlighting
  (let* ((full-content (buffer-contents buf))
         (highlighted (highlight-string full-content nil))
         (highlighted-lines (split-sequence:split-sequence #\Newline highlighted))
         (line-count (length highlighted-lines)))
    ;; Draw each buffer line
    (dotimes (i line-count)
      (format t "~%")
      (clear-line)
      (let ((prompt (buffer-prompt-for-line buf i))
            (hl-line (nth i highlighted-lines)))
        (format t "~A~A" prompt hl-line)))
    ;; Clear any leftover lines from previous longer content
    (clear-below)
    ;; Track lines: search prompt doesn't count since we start there,
    ;; just count buffer lines we moved down
    (setf *search-display-lines* line-count))
  (force-output))

(defun handle-search-key (buf key &optional (session *current-session*))
  "Handle KEY in reverse-search mode for SESSION.
   Returns :continue, :accept, :cancel, or :next."
  (cond
    ;; Ctrl-R - next match
    ((eql key :reverse-search)
     (search-next-match buf session)
     :next)
    ;; Enter - accept and exit
    ((eql key :enter)
     :accept)
    ;; Escape or Ctrl-G - cancel
    ((or (eql key :escape) (eql key :cancel-search))
     :cancel)
    ;; Backspace - delete from pattern
    ((eql key :backspace)
     (let ((pattern (if session (repl-session-search-pattern session) *search-pattern*)))
       (when (plusp (length pattern))
         (let ((new-pattern (subseq pattern 0 (1- (length pattern)))))
           (if session
               (setf (repl-session-search-pattern session) new-pattern)
               (setf *search-pattern* new-pattern)))
         (update-search buf session)))
     :continue)
    ;; Regular character - add to pattern
    ((characterp key)
     (let ((pattern (if session (repl-session-search-pattern session) *search-pattern*)))
       (let ((new-pattern (concatenate 'string pattern (string key))))
         (if session
             (setf (repl-session-search-pattern session) new-pattern)
             (setf *search-pattern* new-pattern))))
     (update-search buf session)
     :continue)
    ;; Any other key - accept and pass through
    (t :accept-and-pass)))

(defun split-string-by-newline (string)
  "Split STRING by newlines, returning a list of strings."
  (let ((lines nil)
        (start 0))
    (loop for i from 0 below (length string)
          when (char= (char string i) #\Newline)
          do (push (subseq string start i) lines)
             (setf start (1+ i)))
    (push (subseq string start) lines)
    (nreverse lines)))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Form Completion Check
;;; ─────────────────────────────────────────────────────────────────────────────

(defun form-complete-p (string)
  "Check if STRING contains a complete Lisp form."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) string)))
    (when (zerop (length trimmed))
      (return-from form-complete-p nil))
    (handler-case
        (progn
          (read-from-string trimmed)
          t)
      (end-of-file () nil)
      ;; Reader errors, package-lock violations, etc. - only complete if parens are balanced
      (error ()
        (zerop (count-unmatched-delimiters trimmed))))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Completion Menu Handling
;;; ─────────────────────────────────────────────────────────────────────────────

(defun handle-completion-tab (buf)
  "Handle Tab key for completion.
   Opens dropdown menu if multiple candidates."
  (let* ((col (edit-buffer-col buf))
         (line (buffer-current-line buf)))
    (if (completion-menu-active-p)
        ;; Menu is open - Tab accepts current selection
        (progn
          (multiple-value-bind (new-line new-col)
              (apply-selected-completion line col)
            (when new-line
              (setf (buffer-current-line buf) new-line)
              (setf (edit-buffer-col buf) new-col)))
          (close-completion-menu)
          :menu-closed)
        ;; Menu not open - try to complete
        (multiple-value-bind (prefix start type)
            (extract-completion-prefix line col)
          (declare (ignore type))
          (multiple-value-bind (new-line new-col candidates)
              (attempt-completion line col)
            (cond
              ;; No completions
              ((and (string= new-line line) (null candidates))
               :continue)
              ;; Single completion - insert directly
              ((null candidates)
               (setf (buffer-current-line buf) new-line)
               (setf (edit-buffer-col buf) new-col)
               :continue)
              ;; Multiple completions - open dropdown menu
              (t
               (setf (buffer-current-line buf) new-line)
               (setf (edit-buffer-col buf) new-col)
               (open-completion-menu candidates prefix start)
               :menu-opened)))))))

(defun handle-menu-key (buf key)
  "Handle KEY when completion menu is active.
   Returns :menu-nav, :menu-closed, or nil to pass through."
  (cond
    ;; Down arrow - next item
    ((eql key :down)
     (menu-select-next)
     :menu-nav)
    ;; Up arrow - previous item
    ((eql key :up)
     (menu-select-previous)
     :menu-nav)
    ;; Enter - accept selection
    ((eql key :enter)
     (let* ((col (edit-buffer-col buf))
            (line (buffer-current-line buf)))
       (multiple-value-bind (new-line new-col)
           (apply-selected-completion line col)
         (when new-line
           (setf (buffer-current-line buf) new-line)
           (setf (edit-buffer-col buf) new-col))))
     (close-completion-menu)
     :menu-closed)
    ;; Tab - also accept selection
    ((eql key :tab)
     (let* ((col (edit-buffer-col buf))
            (line (buffer-current-line buf)))
       (multiple-value-bind (new-line new-col)
           (apply-selected-completion line col)
         (when new-line
           (setf (buffer-current-line buf) new-line)
           (setf (edit-buffer-col buf) new-col))))
     (close-completion-menu)
     :menu-closed)
    ;; Escape - cancel
    ((eql key :escape)
     (close-completion-menu)
     :menu-closed)
    ;; Any other key - close menu, clear display, and let key be processed
    ;; Return :menu-dismissed so caller knows to do full redraw after processing
    (t
     (close-completion-menu)
     (clear-completion-menu 12)
     :menu-dismissed)))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Clipboard
;;; ─────────────────────────────────────────────────────────────────────────────

(defun %base64-utf8 (string)
  "Encode STRING as Base64 of its UTF-8 octets."
  (cl-base64:usb8-array-to-base64-string
   (flexi-streams:string-to-octets string :external-format :utf-8)))

(defun %clipboard-command ()
  "Return a list of program + args for writing the system clipboard, or NIL."
  #+darwin '("pbcopy")
  #+(or win32 windows) '("clip")
  #-(or darwin win32 windows)
  (cond
    ((program-exists-p "wl-copy") '("wl-copy"))
    ((program-exists-p "xclip") '("xclip" "-selection" "clipboard"))
    (t nil)))

(defvar *system-clipboard-p* t
  "When true, copies also go to the system clipboard through wl-copy, xclip,
pbcopy or clip. Tests bind it to NIL so they leave the real clipboard alone.")

(defun copy-text-to-clipboard (text)
  "Copy TEXT to the clipboard via OSC 52 and, when available, a platform tool."
  (when (and text (plusp (length text)))
    (when *terminal-raw-p*
      (ignore-errors
        (format t "~C]52;c;~A~C\\" #\Escape (%base64-utf8 text) #\Escape)
        (force-output)))
    (when *system-clipboard-p*
      (ignore-errors
        (let ((cmd (%clipboard-command)))
          (when cmd
            ;; Don't wait for the tool: wl-copy and xclip keep running to own
            ;; the selection, and waiting on them froze the editor (icl-mlz).
            ;; Feed it the text, close its input, and reap it on a thread.
            (let ((proc (uiop:launch-program cmd :input :stream
                                                 :output nil :error-output nil)))
              (with-open-stream (in (uiop:process-info-input proc))
                (write-string text in))
              (bt:make-thread (lambda () (ignore-errors (uiop:wait-process proc)))
                              :name "clipboard-reaper")))))))
  t)

(defun handle-mouse (buf key)
  "Handle a (:mouse action button x y) event. Returns :redraw or :continue."
  (destructuring-bind (tag action button x y) key
    (declare (ignore tag))
    (case button
      (:left
       (multiple-value-bind (row col)
           (screen-to-buffer-position buf x y)
         (case action
           (:press
            (buffer-move-to buf row col)
            (buffer-set-mark buf row col)
            :redraw)
           (:drag
            (buffer-move-to buf row col)
            (unless (edit-buffer-mark-row buf)
              (buffer-set-mark buf row col))
            :redraw)
           (:release
            (buffer-move-to buf row col)
            (if (buffer-has-selection-p buf)
                ;; Drag-release copies the selection to the clipboard,
                ;; leaving it highlighted until the next edit or move.
                (copy-text-to-clipboard (buffer-selection-text buf))
                (buffer-clear-mark buf))
            :redraw)
           (t :continue))))
      (otherwise :continue))))

(defun delete-selection-or-nil (buf)
  "If BUF has a selection, delete it and return T. Otherwise return NIL."
  (when (buffer-has-selection-p buf)
    (buffer-delete-selection buf)
    t))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Key Handling
;;; ─────────────────────────────────────────────────────────────────────────────

(defun mutating-key-p (key)
  "Return T if KEY will mutate the buffer contents."
  (or (characterp key)
      (member key '(:enter :shift-enter :backspace :delete :ctrl-d
                    :kill-line :clear-line :transpose :open-line :tab :cut))
      (and (consp key) (eql (car key) :paste))
      (and (consp key) (eql (first key) :alt)
           (member (rest key) '(#\q #\d) :test #'char-equal))
      (and (consp key) (eql (first key) :alt) (eql (rest key) #\Rubout))))

(defun handle-key (buf key &optional (session *current-session*))
  "Handle KEY input, updating BUF for SESSION. Returns :done, :cancel, :continue, or :redraw."
  ;; Mouse events never mutate the buffer text
  (when (and (consp key) (eq (first key) :mouse))
    (return-from handle-key (handle-mouse buf key)))
  ;; Push undo snapshot before mutating operations
  (when (mutating-key-p key)
    (buffer-push-undo buf))
  (cond
    ;; EOF
    ((eql key :eof)
     (if (buffer-empty-p buf)
         :eof
         :continue))
    ;; Interrupt
    ((eql key :interrupt)
     :cancel)
    ;; Suspend (Ctrl-\)
    ((eql key :suspend)
     (suspend-process)
     :redraw)
    ;; Undo (Ctrl-Z)
    ((eql key :undo)
     (when (buffer-undo buf)
       :redraw))
    ;; Redo (Ctrl-Y)
    ((eql key :redo)
     (when (buffer-redo buf)
       :redraw))
    ;; Cut selection (Ctrl-X)
    ((eql key :cut)
     (reset-prefix-search session)
     (let ((text (buffer-selection-text buf)))
       (if text
           (progn
             (copy-text-to-clipboard text)
             (buffer-delete-selection buf)
             :redraw)
           :continue)))
    ;; Enter - submit a complete form only at the end of the buffer.
    ;; An active selection is cancelled without changing the buffer first.
    ((eql key :enter)
     (when (buffer-has-selection-p buf)
       (buffer-clear-mark buf))
     (if *notebook-editor-mode*
         ;; Notebook cell: Enter always inserts a newline; Shift-Enter submits.
         (progn (buffer-insert-newline buf) :newline)
         (let ((contents (buffer-contents buf)))
           (if (and (form-complete-p contents)
                    (buffer-at-end-p buf))
               :done
               (progn
                 (buffer-insert-newline buf)
                 :newline)))))  ; Special case - just need to show new line
    ;; Shift+Enter: submit in a notebook cell, otherwise insert a newline
    ;; (don't submit even if the form is complete).
    ((eql key :shift-enter)
     (buffer-clear-mark buf)
     (if *notebook-editor-mode*
         :done
         (progn
           (delete-selection-or-nil buf)
           (buffer-insert-newline buf)
           :newline)))
    ;; Alt+Enter - always insert newline
    ((and (consp key)
          (eql (first key) :alt)
          (member (rest key) '(#\Return #\Newline) :test #'char=))
     (delete-selection-or-nil buf)
     (buffer-insert-newline buf)
     :newline)
    ;; Navigation - need full redraw for multi-line to update paren highlighting
    ((eql key :left)
     (let ((had (buffer-clear-mark buf)))
       (buffer-move-left buf)
       (if (or had (> (buffer-line-count buf) 1)) :redraw :continue)))
    ((eql key :right)
     (let ((had (buffer-clear-mark buf)))
       (if *inline-hint*
           ;; Accept the inline hint
           (progn
             (loop for c across *inline-hint* do (buffer-insert-char buf c))
             (dismiss-inline-hint)
             :redraw)
           (progn
             (buffer-move-right buf)
             (if (or had (> (buffer-line-count buf) 1)) :redraw :continue)))))
    ((eql key :up)
     (buffer-clear-mark buf)
     (if (zerop (edit-buffer-row buf))
         ;; At first line - try history
         (when (history-previous buf session)
           :redraw)
         (progn
           (buffer-move-up buf)
           :redraw)))
    ((eql key :down)
     (buffer-clear-mark buf)
     (if (= (edit-buffer-row buf) (1- (buffer-line-count buf)))
         ;; At last line - try history forward
         (when (history-next buf session)
           :redraw)
         (progn
           (buffer-move-down buf)
           :redraw)))
    ;; Ctrl+P - previous line (pure line movement, no history)
    ((eql key :ctrl-p)
     (buffer-clear-mark buf)
     (when (plusp (edit-buffer-row buf))
       (buffer-move-up buf)
       :redraw))
    ;; Ctrl+N - next line (pure line movement, no history)
    ((eql key :ctrl-n)
     (buffer-clear-mark buf)
     (when (< (edit-buffer-row buf) (1- (buffer-line-count buf)))
       (buffer-move-down buf)
       :redraw))
    ((eql key :home)
     (let ((had (buffer-clear-mark buf)))
       (buffer-move-to-line-start buf)
       (if (or had (> (buffer-line-count buf) 1)) :redraw :continue)))
    ((eql key :end)
     (let ((had (buffer-clear-mark buf)))
       (if *inline-hint*
           ;; Accept the inline hint
           (progn
             (loop for c across *inline-hint* do (buffer-insert-char buf c))
             (dismiss-inline-hint)
             :redraw)
           (progn
             (buffer-move-to-line-end buf)
             (if (or had (> (buffer-line-count buf) 1)) :redraw :continue)))))
    ;; Deletion (with paredit support)
    ((eql key :backspace)
     (reset-prefix-search session)
     (cond
       ((delete-selection-or-nil buf) :redraw)
       ((if *paredit-mode*
            (paredit-backspace buf)
            (buffer-delete-char-before buf))
        :redraw)
       (t :continue)))
    ((eql key :delete)
     (reset-prefix-search session)
     (cond
       ((delete-selection-or-nil buf) :redraw)
       ((if *paredit-mode*
            (paredit-delete buf)
            (buffer-delete-char-at buf))
        :redraw)
       (t :continue)))
    ;; Ctrl-D: delete char at cursor, or EOF if buffer empty (Emacs behavior)
    ((eql key :ctrl-d)
     (reset-prefix-search session)
     (cond
       ((delete-selection-or-nil buf) :redraw)
       ((buffer-empty-p buf) :eof)
       ((if *paredit-mode*
            (paredit-delete buf)
            (buffer-delete-char-at buf))
        :redraw)
       (t :continue)))
    ((eql key :kill-line)
     (reset-prefix-search session)
     (if (delete-selection-or-nil buf)
         :redraw
         (progn
           (buffer-kill-line buf)
           :redraw)))
    ((eql key :clear-line)
     (buffer-clear-line buf)
     (buffer-clear-mark buf)
     :redraw)
    ((eql key :clear-screen)
     (clear-screen-full)
     (cursor-position 1 1)
     (setf *editor-origin-row* 1
           *screen-row* 0)
     :redraw)
    ;; Ctrl+T - transpose characters
    ((eql key :transpose)
     (when (buffer-transpose-chars buf)
       :redraw))
    ;; Ctrl+O - open line (insert newline, cursor stays)
    ((eql key :open-line)
     (buffer-open-line buf)
     :redraw)
    ;; Tab - completion
    ((eql key :tab)
     (handle-completion-tab buf))
    ;; Alt+Q - reformat/reindent
    ((and (consp key) (eql (first key) :alt) (char-equal (rest key) #\q))
     (buffer-reindent buf)
     :redraw)
    ;; Alt+F - forward sexp (paredit)
    ((and (consp key) (eql (first key) :alt) (char-equal (rest key) #\f))
     (when (buffer-forward-sexp buf)
       :redraw))
    ;; Alt+B - backward sexp (paredit)
    ((and (consp key) (eql (first key) :alt) (char-equal (rest key) #\b))
     (when (buffer-backward-sexp buf)
       :redraw))
    ;; Alt+D - kill word forward
    ((and (consp key) (eql (first key) :alt) (char-equal (rest key) #\d))
     (reset-prefix-search session)
     (when (buffer-kill-word-forward buf)
       :redraw))
    ;; Alt+Backspace - kill word backward
    ((and (consp key) (eql (first key) :alt) (eql (rest key) #\Rubout))
     (reset-prefix-search session)
     (when (buffer-kill-word-backward buf)
       :redraw))
    ;; Alt+P - history search backward (prefix match)
    ((and (consp key) (eql (first key) :alt) (char-equal (rest key) #\p))
     (when (history-search-backward buf session)
       :redraw))
    ;; Alt+N - history search forward (prefix match)
    ((and (consp key) (eql (first key) :alt) (char-equal (rest key) #\n))
     (when (history-search-forward buf session)
       :redraw))
    ;; Ctrl-R - enter reverse search mode
    ((eql key :reverse-search)
     (enter-search-mode buf session)
     :search-mode)
    ;; Bracketed paste - insert entire string at once
    ((and (consp key) (eql (car key) :paste))
     (delete-selection-or-nil buf)
     (let ((text (cdr key)))
       (dotimes (i (length text))
         (let ((c (char text i)))
           (cond
             ;; Convert CR or CRLF to newline (no auto-indent - pasted text has its own)
             ((char= c #\Return)
              ;; Skip if followed by LF
              (unless (and (< (1+ i) (length text))
                           (char= (char text (1+ i)) #\Newline))
                (buffer-insert-newline buf :auto-indent nil)))
             ((char= c #\Newline)
              (buffer-insert-newline buf :auto-indent nil))
             ;; Regular character - skip paredit during paste to preserve formatting
             (t
              (buffer-insert-char buf c))))))
     :redraw)
    ;; Regular character (with paredit support)
    ((characterp key)
     ;; Reset prefix search since buffer is being modified
     (reset-prefix-search session)
     (delete-selection-or-nil buf)
     (if (and *paredit-mode*
              (eql (paredit-handle-char buf key) :handled))
         ;; Paredit handled it
         (if (> (buffer-line-count buf) 1) :redraw :continue)
         ;; Normal character insertion
         (progn
           (buffer-insert-char buf key)
           (if (> (buffer-line-count buf) 1)
               :redraw
               :continue))))
    ;; Unknown - ignore
    (t :continue)))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Main Editor Loop
;;; ─────────────────────────────────────────────────────────────────────────────

(defun run-editor (prompt continuation-prompt &optional (session *current-session*)
                                                        initial-content)
  "Run the multi-line editor for SESSION.
   Returns the input string, :EOF on EOF, :CANCEL on interrupt, or :NOT-A-TTY if raw mode fails.
   INITIAL-CONTENT, when given, pre-populates the buffer for editing."
  (let ((buf (make-edit-buffer :prompt prompt
                               :continuation-prompt continuation-prompt))
        (*want-mouse-tracking* (not *browser-terminal-active*)))
    (when (and initial-content (plusp (length initial-content)))
      (buffer-set-contents buf initial-content)
      (buffer-move-to-end buf))
    ;; Reset global editor state (non-session-specific)
    (setf *screen-row* 0
          *editor-origin-row* 1
          *last-key-was-tab* nil
          *completion-line-col* nil
          *inline-hint* nil)
    ;; Reset session-local state
    (if session
        (setf (repl-session-history-index session) nil
              (repl-session-history-saved-buffer session) nil
              (repl-session-search-mode session) nil)
        (setf *history-index* nil
              *history-saved-buffer* nil
              *search-mode* nil))
    (reset-completion-state)
    ;; Try to enter raw mode
    (let ((entered (enter-raw-mode)))
      (unless entered
        (return-from run-editor :not-a-tty))
      (unwind-protect
           (progn
             ;; Drain any stale input (e.g. late OSC 11 responses)
             (loop while (char-available-p) do (read-char-raw))
             ;; Initial render
             (format t "~A" prompt)
             (force-output)
             (unless *browser-terminal-active*
               (multiple-value-bind (row col)
                   (get-cursor-position)
                 (declare (ignore col))
                 (setf *editor-origin-row* row)))
             ;; Draw pre-populated content, if any
             (when (and initial-content (plusp (length initial-content)))
               (render-buffer buf))
             ;; Main loop
             (loop
               (let ((key (read-key))
                     (process-normal-key t)
                     (search-mode (if session (repl-session-search-mode session) *search-mode*)))
                 ;; Handle search mode separately
                 (when search-mode
                   (let ((search-result (handle-search-key buf key session)))
                     (cond
                       ((eql search-result :continue)
                        (render-search-with-buffer buf session)
                        (setf process-normal-key nil))
                       ((eql search-result :next)
                        (render-search-with-buffer buf session)
                        (setf process-normal-key nil))
                       ((eql search-result :accept)
                        (exit-search-mode buf t session)
                        (render-buffer buf)
                        (setf process-normal-key nil))
                       ((eql search-result :cancel)
                        ;; Restore original buffer
                        (let ((saved (if session (repl-session-history-saved-buffer session) *history-saved-buffer*)))
                          (when saved
                            (buffer-set-contents buf saved)))
                        (exit-search-mode buf nil session)
                        (render-buffer buf)
                        (setf process-normal-key nil))
                       ((eql search-result :accept-and-pass)
                        ;; Accept current match and process key normally
                        (exit-search-mode buf t session)
                        (render-buffer buf)
                        ;; Let key be processed below
                        (setf process-normal-key t)))))
                 ;; Process key normally if not consumed by search mode
                 (when process-normal-key
                   (let* ((prompt-len (visible-string-length (buffer-prompt-for-line buf (edit-buffer-row buf))))
                          ;; Check if completion menu is active
                          (menu-result (when (completion-menu-active-p)
                                         (handle-menu-key buf key)))
                          ;; Handle key normally if menu didn't consume it
                          ;; For :menu-dismissed, process the key then force redraw
                          (dismissed (eql menu-result :menu-dismissed))
                          (result (cond
                                    (dismissed
                                     ;; Menu was dismissed by this key - process key and force redraw
                                     (handle-key buf key session)
                                     :redraw)
                                    (menu-result menu-result)
                                    (t (handle-key buf key session)))))
                     ;; Compute inline hint after key processing
                     (dismiss-inline-hint)
                     (when (and (member result '(:continue :redraw :newline))
                                (not (completion-menu-active-p)))
                       (compute-inline-hint buf session))
                     ;; Handle result
                     (cond
                       ;; Search mode entered
                       ((eql result :search-mode)
                        (render-search-prompt session))
                       ;; Menu navigation - redraw line and menu
                       ((eql result :menu-nav)
                        (render-current-line buf)
                        (render-completion-menu prompt-len (edit-buffer-col buf))
                        (report-editor-height buf))
                       ;; Menu opened - render line and show menu
                       ((eql result :menu-opened)
                        (render-current-line buf)
                        (render-completion-menu prompt-len (edit-buffer-col buf))
                        (report-editor-height buf))
                       ;; Menu closed - clear menu area and redraw
                       ((eql result :menu-closed)
                        (clear-completion-menu 12)
                        (render-buffer buf))
                       ;; Standard cases
                       ((eql result :done)
                        (dismiss-inline-hint)
                        ;; Close menu if open
                        (when (completion-menu-active-p)
                          (clear-completion-menu 12)
                          (close-completion-menu))
                        ;; Move to end, render without paren matching, print newline
                        (buffer-move-to-end buf)
                        (render-buffer-final buf)
                        (format t "~%")
                        (force-output)
                        (let ((contents (buffer-contents buf)))
                          (history-add contents session)
                          (return contents)))
                       ((eql result :eof)
                        (when (completion-menu-active-p)
                          (clear-completion-menu 12))
                        (format t "~%")
                        (force-output)
                        (return :eof))
                       ((eql result :cancel)
                        (when (completion-menu-active-p)
                          (clear-completion-menu 12))
                        (format t "~%")
                        (force-output)
                        (return :cancel))
                       ((eql result :redraw)
                        (render-buffer buf)
                        ;; Re-render menu if still active
                        (when (completion-menu-active-p)
                          (render-completion-menu prompt-len (edit-buffer-col buf))
                          (report-editor-height buf)))
                       ((eql result :newline)
                        ;; Close menu on newline
                        (when (completion-menu-active-p)
                          (clear-completion-menu 12)
                          (close-completion-menu))
                        ;; Full redraw to update paren highlighting on all lines
                        (render-buffer buf))
                       ((eql result :continue)
                        (render-current-line buf)
                        ;; Re-render menu if still active
                        (when (completion-menu-active-p)
                          (render-completion-menu prompt-len (edit-buffer-col buf))
                          (report-editor-height buf)))
                       (t nil)))))))
        (exit-raw-mode)))))

;;; ─────────────────────────────────────────────────────────────────────────────
;;; Public Interface
;;; ─────────────────────────────────────────────────────────────────────────────

(defun multiline-edit (&key (prompt "") (continuation-prompt "") (session *current-session*))
  "Read a complete Lisp form with multi-line editing for SESSION.
   Returns the input string, NIL on EOF, :CANCEL on interrupt, or :NOT-A-TTY if not a terminal."
  (if (terminal-capable-p)
      (handler-case
          (let ((result (run-editor prompt continuation-prompt session)))
            (case result
              (:eof nil)           ; Convert :eof to nil for consistency
              (:not-a-tty :not-a-tty)
              (:cancel :cancel)
              (otherwise result)))
        (error (e)
          (if *browser-terminal-active*
              (progn
                (format *error-output* "~&;; Browser REPL editor error: ~A~%" e)
                :cancel)
              ;; Fall back on any error for non-browser terminals
              :not-a-tty)))
      ;; Non-interactive: signal to use fallback
      :not-a-tty))
