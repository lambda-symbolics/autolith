(in-package #:autolith)

(defparameter *api-key-output-styled-p* nil
  "Whether API-key prompts use trusted semantic terminal styling.")

(-> api-key--input-file-descriptor (stream (option integer)) (option integer))
(defun api-key--input-file-descriptor (input configured)
  "Return INPUT's configured or direct file descriptor."
  (or configured
      (handler-case (#+sbcl sb-sys:fd-stream-fd
                     #+miser miser-sys:fd-stream-fd input)
        (type-error ()
          nil))))

(-> api-key--read-concealed (stream stream (option integer)) (option string))
(defun api-key--read-concealed (input output configured-descriptor)
  "Read one API-key line from INPUT through clinedi with terminal echo off.

The read fails closed: without a known descriptor, input is read only when the
bound transport already suppresses echo, and a terminal that cannot be
concealed signals AUTHENTICATION-ERROR before anything is read."
  (let ((descriptor (api-key--input-file-descriptor input configured-descriptor)))
    (when (and (null descriptor) (not *api-key-input-echo-disabled-p*))
      (error 'authentication-error
             :message
             "Could not identify the input descriptor for API-key entry; no key was read."))
    (handler-case
        (clinedi:terminal-read-concealed-line
         (stream-terminal-create :input-stream          input
                                 :output-stream         output
                                 :input-file-descriptor (or descriptor -1)))
      (clinedi:terminal-error (condition)
        (if (eq (clinedi:terminal-error-operation condition) ':conceal)
            (error 'authentication-error
                   :message
                   "Could not disable terminal echo for API-key entry; no key was read.")
            (error condition))))))

(-> api-key--prompt-spans (string &key (:note (option string))) list)
(defun api-key--prompt-spans (provider-name &key note)
  "Return the native API-key prompt as sanitized semantic spans."
  (let ((label   (sanitize-text provider-name :single-line-p t))
        (newline (string #\Newline)))
    (append
     (list (terminal-span ':brand (format nil "╭─ ~A authentication" label))
           (terminal-span ':plain newline)
           (terminal-span ':brand "│ ")
           (terminal-span ':dim (format nil "Paste the ~A API key below, then press Enter." label))
           (terminal-span ':plain newline)
           (terminal-span ':brand "│ ")
           (terminal-span ':dim "Input is hidden. Nothing will appear while you type or paste.")
           (terminal-span ':plain newline))
     (if (non-empty-string-p note)
         (list (terminal-span ':brand "│ ")
               (terminal-span ':hint (sanitize-text note :single-line-p t))
               (terminal-span ':plain newline)))
     (list (terminal-span ':brand "╰─ ")
           (terminal-span ':user "API key › ")))))

(-> api-key--write-prompt-span (stream terminal-style string) null)
(defun api-key--write-prompt-span (stream style text)
  "Write sanitized API-key prompt TEXT to STREAM in STYLE when enabled."
  (let ((sequence (and *api-key-output-styled-p*
                       (terminal-style-sequence style))))
    (when sequence
      (write-string sequence stream))
    (write-string (sanitize-text text :single-line-p t) stream)
    (when sequence
      (write-string (terminal-style-reset-sequence) stream)))
  nil)

(-> terminal-read-api-key
    (string &key (:note (option string)) (:input stream) (:stream stream)
            (:input-file-descriptor (option integer)))
    (option string))
(defun terminal-read-api-key (provider-name &key note input stream input-file-descriptor)
  "Write the prompt for PROVIDER-NAME and optional NOTE to STREAM.
Use INPUT-FILE-DESCRIPTOR to conceal input. Return the line from INPUT or NIL at end of input."
  (fresh-line stream)
  (dolist (span (api-key--prompt-spans provider-name :note note))
    (if (eq (terminal-span-style span) ':plain)
        (write-string (terminal-span-text span) stream)
        (api-key--write-prompt-span stream (terminal-span-style span) (terminal-span-text span))))
  (finish-output stream)
  (unwind-protect
       (api-key--read-concealed input stream input-file-descriptor)
    (terpri stream)
    (finish-output stream)))

(setf *api-key-prompt-function* 'terminal-read-api-key)
