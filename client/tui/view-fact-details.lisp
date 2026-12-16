(in-package #:autolith)

;;;; -- Local Fact Details --

(-> fact-manager--status-style (keyword) keyword)
(defun fact-manager--status-style (status)
  "Return the terminal style for STATUS."
  (case status
    ((:current :supported :holds)
     ':success)
    (:conflicted
     ':failure)
    ((:stale :expired :changed :missing :failed)
     ':notice)
    ((:pending :unverified)
     ':hint)
    (otherwise
     ':dim)))

(-> fact-manager--link (string) t)
(defun fact-manager--link (id)
  "Return a fact link that inserts a literal lookup."
  (termdown:make-widget ':link (resource-item-uri "fact" id) (list ':insert (format nil "(fact ~S)" id))))

(-> fact-manager--field (string list) list)
(defun fact-manager--field (label spans)
  "Return an aligned metadata row for LABEL and SPANS."
  (append (list (terminal-span ':dim (format nil "  ~12A  " label)))
          spans (list (terminal-span ':plain (string #\Newline)))))

(-> fact-manager--timestamp (string integer) list)
(defun fact-manager--timestamp (label time)
  "Return a local date and time metadata row."
  (when (plusp time)
    (multiple-value-bind (second minute hour day month year) (decode-universal-time time)
      (declare (ignore second))
      (fact-manager--field label
                           (list (terminal-span ':syntax-number (format nil "~4,'0D-~2,'0D-~2,'0D" year month day))
                                 (terminal-span ':dim "  ")
                                 (terminal-span ':timestamp-time (format nil "~2,'0D:~2,'0D" hour minute))
                                 (terminal-span ':dim " local"))))))

(-> fact-manager--source (list) list)
(defun fact-manager--source (outcome)
  "Return a source label, quote and assessment note as local spans."
  (multiple-value-bind (label quote note) (fact-resource--source-parts outcome)
    (let ((style (fact-manager--status-style (getf outcome :outcome))))
      (append (list (terminal-span ':dim "  • ") (terminal-span style (sanitize-text label :single-line-p t)))
              (when quote (list (terminal-span ':code (format nil " \"~A\"" (sanitize-text quote)))))
              (list (terminal-span style (format nil "~A~%" note)))))))

(-> fact-manager--proof (list &key (:indent integer) (:root-p boolean)) list)
(defun fact-manager--proof (tree &key (indent 2) root-p)
  "Return a proof tree with linked premises and assessed evidence."
  (let ((padding (make-string indent :initial-element #\Space)))
    (append
     (unless root-p
       (list (terminal-span ':dim padding) (fact-manager--link (getf tree :claim))
             (terminal-span ':plain (format nil " ~A~%" (sanitize-text (or (getf tree :text) "") :single-line-p t)))))
     (cond
       ((or (getf tree :repeated) (getf tree :more))
        (list (terminal-span ':hint (format nil "~A  ~A~%" padding
                                           (if (getf tree :repeated) "shown above" "open the fact to continue")))))
       (t
        (append
         (unless root-p
           (list (terminal-span (fact-manager--status-style (getf tree :status))
                                (format nil "~A  ~(~A~) · ~(~A~)~%" padding (getf tree :status) (getf tree :applicability)))))
         (loop for support in (getf tree :supports)
               for state = (getf support :state)
               append (list (terminal-span ':dim (format nil "~A• " padding))
                            (terminal-span ':syntax-keyword (format nil "~(~A~)" (getf support :basis)))
                            (terminal-span ':dim " · ")
                            (terminal-span (fact-manager--status-style state)
                                           (case state
                                             (:current
                                               "holds")
                                             (:changed
                                               "changed")
                                             (:missing
                                               (if (eq (getf support :reason) ':forgotten) "was forgotten" "is missing"))
                                             (:expired
                                               "expired")
                                             (:retracted
                                               "was retracted")
                                             (:pending
                                               "is not valid yet")
                                             (otherwise
                                               "could not be checked")))
                            (terminal-span ':dim (format nil " · ~A~%" (sanitize-text (getf support :support) :single-line-p t)))
                            (terminal-span (if (eq state ':current) ':emphasis ':dim)
                                           (format nil "~A  ~A~%" padding (sanitize-text (getf support :text))))))
         (loop for justification in (getf tree :justifications)
               append (append
                       (list (terminal-span ':dim (format nil "~Aderived by " padding))
                             (terminal-span ':code
                                            (sanitize-text (format nil "~@[~(~A~) ~]~A v~D" (first (getf justification :owner))
                                                                   (getf justification :rule) (getf justification :version))
                                                           :single-line-p t))
                             (terminal-span ':dim
                                            (format nil "~@[ with ~{~A~^, ~}~]~%"
                                                    (loop for binding in (getf justification :bindings)
                                                          collect (sanitize-text (format nil "~A = ~A"
                                                                                         (getf binding :name) (getf binding :text))
                                                                                 :single-line-p t)))))
                       (loop for premise in (getf justification :premises)
                             append (fact-manager--proof premise :indent (+ indent 2)))))
         (when (getf tree :conflicts)
           (append (list (terminal-span ':failure (format nil "~Aconflicts with~%" padding)))
                   (loop for id in (getf tree :conflicts)
                         append (list (terminal-span ':dim (format nil "~A  " padding))
                                      (fact-manager--link id) (terminal-span ':plain (string #\Newline))))))
         (when (plusp (getf tree :archived-supports 0))
           (list (terminal-span ':dim (format nil "~A~D archived support~:P~%" padding (getf tree :archived-supports)))))))))))

(-> fact-manager--record-spans (list) list)
(defun fact-manager--record-spans (record)
  "Render the full semantic fact RECORD in the detail pane."
  (let ((assessment (getf record :assessment))
        (scope      (getf record :scope)))
    (append
     (list (terminal-span ':brand (format nil "# fact  ~A~%" (sanitize-text (getf record :label) :single-line-p t)))
           (terminal-span ':dim "  ") (fact-manager--link (getf record :id))
           (terminal-span ':dim (format nil " · ~(~A~)~%  status: " scope))
           (terminal-span (fact-manager--status-style (getf record :status)) (string-downcase (symbol-name (getf record :status))))
           (terminal-span ':dim (if (eq (getf assessment :status) ':current) (string #\Newline)
                                   (format nil " (~A)~%" (sanitize-text (getf assessment :summary))))))
     (when (getf record :content)
       (list (terminal-span ':plain (format nil "~%~A~%" (sanitize-text (getf record :content))))))
     (when (getf record :proposition-text)
       (list (terminal-span ':brand (format nil "~%Proposition~%"))
             (terminal-span ':code (format nil "  ~A~%" (sanitize-text (getf record :proposition-text))))))
     (when (getf assessment :sources)
       (append (list (terminal-span ':brand (format nil "~%Sources~%")))
               (loop for outcome in (getf assessment :sources) append (fact-manager--source outcome))))
     (when (getf assessment :premises)
       (cons (terminal-span ':brand (format nil "~%Premises~%"))
             (loop for outcome in (getf assessment :premises)
                   collect (termdown:make-widget
                            (fact-manager--status-style (getf outcome :outcome))
                            (sanitize-text (fact-resource--premise-line outcome :bullet "•"))
                            (list ':insert (format nil "(fact ~S)" (getf outcome :id)))))))
     (when (getf record :dependents)
       (cons (terminal-span ':brand (format nil "~%Relied on by~%"))
             (loop for dependent in (getf record :dependents)
                   append (list (terminal-span ':dim "  ") (fact-manager--link (getf dependent :id))
                                (terminal-span ':plain (format nil "  ~A~%" (sanitize-text (getf dependent :title))))))))
     (when (getf (getf record :proof) :text)
       (cons (terminal-span ':brand (format nil "~%Proof~%")) (fact-manager--proof (getf record :proof) :root-p t)))
     (list (terminal-span ':brand (format nil "~%Details~%")))
     (fact-manager--field "scope" (list (terminal-span ':code
                                                      (sanitize-text
                                                       (case scope
                                                         (:workspace
                                                           (format nil "workspace ~A" (getf record :workspace)))
                                                         (:personal
                                                           "personal")
                                                         (otherwise
                                                           "global")) :single-line-p t))))
     (fact-manager--timestamp "created" (getf record :created-at))
     (fact-manager--timestamp "updated" (getf record :updated-at))
     (when (getf record :source-conversation)
       (fact-manager--field "conversation" (list (terminal-span ':code
                                                               (sanitize-text (conversation-identifier-display
                                                                               (getf record :source-conversation)) :single-line-p t)))))
     (when (getf record :tags)
       (fact-manager--field "tags" (list (terminal-span ':syntax-keyword
                                                       (sanitize-text (format nil "~{~A~^, ~}" (getf record :tags)) :single-line-p t))))))))

(-> fact-manager--retraction-spans (list) list)
(defun fact-manager--retraction-spans (result)
  "Render the retracted fact and the dependent impact from RESULT."
  (append
   (list (terminal-span ':success (format nil "✓ forgot  ~A~%" (sanitize-text (getf result :title) :single-line-p t))))
   (when (getf result :dependents)
     (cons (terminal-span ':notice (format nil "  Dependent facts may now be stale:~%"))
           (loop for dependent in (getf result :dependents)
                 collect (terminal-span ':plain
                                        (format nil "    ~A · ~A~%" (sanitize-text (getf dependent :title) :single-line-p t)
                                                (resource-item-uri "fact" (getf dependent :id)))))))
   (when (getf result :changes)
     (cons (terminal-span ':notice (format nil "  ~D fact~:P changed or stopped holding:~%" (length (getf result :changes))))
           (loop for change in (getf result :changes)
                 collect (terminal-span ':plain (format nil "    ~A~%" (sanitize-text (or (getf change :from) (getf change :text))
                                                                                    :single-line-p t))))))))
