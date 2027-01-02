(in-package #:autolith)

;;;; -- External Edit Previews --

(-> edit-diff-render (keyword &key (:path pathname) (:before string) (:after string)) list)
(defun edit-diff-render (tool &key path before after)
  "Compare the complete texts BEFORE and AFTER for PATH with TOOL.
Return styled rows or NIL to use the built-in preview."
  (unless (or (eq tool ':builtin) (string= before after))
    ;; Editing does not depend on the availability of the display program.
    (handler-case
        (let ((directory (platform-make-temporary-directory
                          *platform* (uiop:temporary-directory) "autolith-edit-")))
          (unwind-protect
               (let* ((name   (file-namestring path))
                      (old    (edit-diff/write-file directory (concatenate 'string "a/" name) before))
                      (new    (edit-diff/write-file directory (concatenate 'string "b/" name) after))
                      (output (edit-diff/run tool directory (list old new))))
                 (when output
                   (edit-diff/rows tool output)))
            (platform-delete-directory-tree *platform* directory
                                            :validate          t
                                            :if-does-not-exist ':ignore)))
      (error ()
        nil))))

(-> edit-diff/write-file (pathname string string) string)
(defun edit-diff/write-file (directory name text)
  "Write TEXT under DIRECTORY and return the relative file name NAME."
  (let ((path (merge-pathnames (uiop:parse-native-namestring name) directory)))
    (ensure-directories-exist path)
    (with-open-file (stream path :direction ':output :if-exists ':error :external-format ':utf-8)
      (write-string text stream)))
  name)

(-> edit-diff/run (keyword pathname list) (option string))
(defun edit-diff/run (tool directory files)
  "Run TOOL in DIRECTORY on FILES or their unified diff. Return the output on success."
  (let ((environment (append '("GIT_CONFIG_NOSYSTEM=1" "GIT_CONFIG_GLOBAL=/dev/null")
                             ;; Supply the terminal type for tput and keep the signs in uncolored transcripts.
                             (when (eq tool ':diff-so-fancy)
                               '("TERM=xterm-256color" "GIT_CONFIG_COUNT=1"
                                 "GIT_CONFIG_KEY_0=diff-so-fancy.stripLeadingSymbols" "GIT_CONFIG_VALUE_0=false"))
                             (supervised-process-environment))))
    (flet ((run (command &key input (output ':string))
             (uiop:run-program command :directory directory :environment environment
                                       :input input :output output :error-output nil
                                       :external-format ':utf-8 :ignore-error-status t)))
      (multiple-value-bind (output errors status)
          (ecase tool
            (:difftastic
             (run (append '("difft" "--color" "always" "--display" "inline" "--skip-unchanged") files)))
            ((:delta :diff-so-fancy)
             (let* ((patch   (merge-pathnames "edit.diff" directory))
                    (fancy-p (eq tool ':diff-so-fancy))
                    (command (append '("git" "diff" "--no-index" "--no-ext-diff" "--no-textconv" "--no-prefix")
                                     (list (if fancy-p "--color=always" "--no-color") "--") files)))
               ;; Git exits with status 1 if the files differ.
               (when (eql 1 (nth-value 2 (run command :output patch)))
                 (run (if fancy-p
                          '("diff-so-fancy")
                          '("delta" "--no-gitconfig" "--paging=never" "--width=variable"
                            "--file-style=omit" "--hunk-header-style=omit" "--line-numbers"
                            "--keep-plus-minus-markers" "--zero-style=normal"
                            "--minus-style=red" "--minus-emph-style=red reverse"
                            "--plus-style=green" "--plus-emph-style=green reverse"))
                      :input patch)))))
        (declare (ignore errors))
        (when (eql 0 status) output)))))


;;;; -- Display Rows --

(-> edit-diff/style (keyword keyword string) keyword)
(defun edit-diff/style (tool style parameters)
  "Apply the SGR PARAMETERS from TOOL to the semantic STYLE of a span."
  (let ((codes (mapcar (lambda (field) (if (zerop (length field)) 0 (parse-integer field)))
                       (uiop:split-string parameters :separator '(#\;)))))
    (loop while codes
          for code = (pop codes)
          do (case code
               ((0 39)
                (setf style ':plain))
               ((1 2)
                (when (eq style ':plain)
                  (setf style (if (= code 1) ':strong ':dim))))
               ((31 91)
                (setf style (if (eq tool ':difftastic) ':remove-highlight ':remove)))
               ((32 92)
                (setf style (if (eq tool ':difftastic) ':add-highlight ':add)))
               ((7 38 48)
                ;; Delta uses reverse video. Diff-so-fancy uses a background color.
                (unless (= code 38)
                  (case style
                    (:add
                     (setf style ':add-highlight))
                    (:remove
                     (setf style ':remove-highlight))))
                (unless (= code 7)
                  (setf codes (nthcdr (if (eql 2 (pop codes)) 3 1) codes))))))
    style))

(-> edit-diff/rows (keyword string) list)
(defun edit-diff/rows (tool text)
  "Convert TEXT from TOOL to rows of style and text pairs. Discard terminal controls."
  (let ((style ':plain) (start 0) (row nil) (rows nil))
    (labels ((emit (end)
               (when (< start end)
                 (let ((span (sanitize-text (subseq text start end) :single-line-p t)))
                   (when (plusp (length span))
                     (push (list style span) row)))))

             (finish-row ()
               (push (nreverse row) rows)
               (setf row nil)))
      (loop with index = 0
            while (< index (length text))
            for end = (cl-colorist:ansi-control-end text index)
            do (cond
                 (end
                  (emit index)
                  (when (and (>= (- end index) 3)
                             (char= (char text index) #\Escape)
                             (char= (char text (1+ index)) #\[)
                             (char= (char text (1- end)) #\m))
                    (setf style (edit-diff/style tool style (subseq text (+ index 2) (1- end)))))
                  (setf index end start end))
                 ((char= (char text index) #\Newline)
                  (emit index)
                  (finish-row)
                  (setf start (incf index)))
                 (t
                  (incf index))))
      (emit (length text))
      (finish-row)
      (member-if #'identity (nreverse (member-if #'identity rows))))))