(in-package #:autolith)

;;;; -- Interaction Data --

(-> application-interaction--preview (string) string)
(defun application-interaction--preview (text)
  "Return the explanatory preview of TEXT used in tool argument fields."
  (bounded-string text :limit 2000))

(-> application-interaction--public-fields (list) list)
(defun application-interaction--public-fields (fields)
  "Return named field previews using the existing tool field count."
  (loop for field in fields
        repeat *application-tool-structure-items*
        collect (list :name (application-interaction--preview (getf field :name))
                      :value (application-interaction--preview (getf field :value)))))

(-> application-interaction-public-descriptor (list) list)
(defun application-interaction-public-descriptor (descriptor)
  "Return semantic prompt previews with access to the full live detail."
  (if (member (getf descriptor :kind) '(:approval :restart))
      (let* ((copy      (copy-list descriptor))
             (content   (copy-list (getf descriptor :content)))
             (condition (copy-list (getf content :condition))))
        (setf (getf copy :title) (application-interaction--preview (getf descriptor :title)))
        (dolist (field '(:entry :hint :tool-name :description :message))
          (when (stringp (getf content field))
            (setf (getf content field) (application-interaction--preview (getf content field)))))
        (setf (getf content :choices)
              (loop for choice in (getf content :choices)
                    collect (let ((row (copy-list choice)))
                              (dolist (field '(:label :name :report :description))
                                (when (stringp (getf row field))
                                  (setf (getf row field) (application-interaction--preview (getf row field)))))
                              row)))
        (when (getf content :fields)
          (let* ((fields (getf content :fields))
                 (public (application-interaction--public-fields fields)))
            (setf (getf content :field-count) (length fields)
                  (getf content :fields-cut-p) (not (equal fields public))
                  (getf content :fields) public)))
        (when condition
          (dolist (field '(:type :report))
            (when (stringp (getf condition field))
              (setf (getf condition field) (application-interaction--preview (getf condition field)))))
          (setf (getf condition :field-count) (length (getf condition :fields))
                (getf condition :fields) (application-interaction--public-fields (getf condition :fields)))
          (when-let ((location (getf condition :location)))
            (let ((copy (copy-list location)))
              (when (getf copy :pathname)
                (setf (getf copy :pathname) (application-interaction--preview (getf copy :pathname))))
              (setf (getf condition :location) copy)))
          (setf (getf content :condition) condition))
        (setf (getf copy :content) content
              (getf copy :detail-available-p) t)
        copy)
      descriptor))

(-> application-interaction--detail-text (list) string)
(defun application-interaction--detail-text (descriptor)
  "Return the complete plain report of the semantic prompt in DESCRIPTOR."
  (let* ((content   (getf descriptor :content))
         (condition (getf content :condition)))
    (with-output-to-string (stream)
      (write-line (getf descriptor :title) stream)
      (dolist (field '(:entry :tool-name :description :message))
        (when-let ((text (getf content field)))
          (write-line text stream)))
      (when condition
        (format stream "~A~%~A~%" (getf condition :type) (getf condition :report))
        (dolist (field (getf condition :fields))
          (format stream "~A: ~A~%" (getf field :name) (getf field :value)))
        (when-let ((location (getf condition :location)))
          (format stream "location: ~A~@[:~D~]~@[:~D~]~@[ at stream position ~D~]~%"
                  (or (getf location :pathname) "input") (getf location :line)
                  (getf location :column) (getf location :position))))
      (dolist (field (getf content :fields))
        (format stream "~A: ~A~%" (getf field :name) (getf field :value)))
      (dolist (choice (getf content :choices))
        (format stream "~A~@[  ~A~]~%" (or (getf choice :name) (getf choice :label))
                (or (getf choice :report) (getf choice :description))))
      (when-let ((hint (getf content :hint)))
        (write-line hint stream)))))

(-> application-client-interaction-detail
    (application &key (:interaction-id string) (:revision (integer 1)) (:offset integer) (:limit (option integer))
     (:field-index (option (integer 0))) (:entry-only-p boolean)
     &allow-other-keys) list)
(defun application-client-interaction-detail
    (application &key interaction-id revision (offset 0) limit field-index entry-only-p &allow-other-keys)
  "Read a window of the live report, the original request or one named field."
  (unless (and (typep offset '(integer 0)) (or (null limit) (typep limit '(integer 1))))
    (world-mux-reject ':invalid-arguments "Use a nonnegative offset and a positive detail limit."))
  (let* ((hub        (application-client-hub application))
         (route      *application-client-route*)
         (descriptor
           (with-lock-held ((client-hub-lock hub))
             (let* ((interaction (gethash interaction-id (client-hub-interactions hub)))
                    (descriptor  (when interaction (application-interaction-descriptor interaction))))
               (unless (and interaction route (member route (client-hub-routes hub))
                            (member (getf descriptor :kind) '(:approval :restart))
                            (eql revision (getf descriptor :revision))
                            (application-interaction--route-matches-p
                             interaction route (world-mux-route-principal route)))
                 (world-mux-reject ':conflict "The interaction revision is unavailable."))
               descriptor)))
         (field      (when field-index
                       (or (nth field-index (getf (getf descriptor :content) :fields))
                           (world-mux-reject ':invalid-arguments "The request has no such field."))))
         (text       (cond
                       (field
                        (concatenate 'string (getf field :name) (getf field :value)))
                       (entry-only-p
                        (or (getf (getf descriptor :content) :entry)
                            (world-mux-reject ':invalid-arguments "The interaction has no request text.")))
                       (t
                        (application-interaction--detail-text descriptor))))
         (length     (length text))
         (limit      (min (or limit (application-transcript-source-window-limit))
                          (application-transcript-source-window-limit))))
    (when (> offset length)
      (world-mux-reject ':invalid-arguments "The detail offset is past the end of the report."))
    (let ((end (min length (+ offset limit))))
      (list :interaction-id interaction-id :revision revision :length length
            :name-end (when field (length (getf field :name)))
            :start offset :end end :text (subseq text offset end) :next (when (< end length) end)))))
