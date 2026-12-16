(in-package #:autolith)

;;;; -- Context Inspection --

(-> application-context-document (application) list)
(defun application-context-document (application)
  "Return the document of the context contributors and the payload-free delivery diagnostics."
  (let ((registrations (context-contributor-registrations)))
    (multiple-value-bind (identifier delivery)
        (context--diagnostic-delivery (application-conversation application))
      (document
       (append
        (list (document-heading "context contributors")
              (if registrations
                  (document-table
                   '("contributor" "source" "function")
                   (mapcar
                    (lambda (registration)
                      (list (document-span ':code (princ-to-string (getf registration :identifier)))
                            (format nil "~(~A~)" (getf registration :source))
                            (context--function-label
                             (or (getf registration :definition-name)
                                 (getf registration :function)))))
                    registrations))
                  (document-paragraph (document-span ':detail "none")))
              (document-heading
               (list "request-local context"
                     (if identifier
                         (document-span ':detail
                                        (format nil " · conversation ~A"
                                                (conversation-identifier-display identifier)))
                         ""))))
        (cond
          ((null delivery)
           (list (document-paragraph (document-span ':detail "none assembled"))))
          ((not (or (context-delivery-diagnostic-contributions delivery)
                    (context-delivery-diagnostic-omitted delivery)
                    (context-delivery-diagnostic-failures delivery)))
           (list (document-paragraph (document-span ':detail "none active"))))
          (t
           (append
            (application-context--contribution-blocks
             "active" (context-delivery-diagnostic-contributions delivery))
            (application-context--contribution-blocks
             "omitted by budget" (context-delivery-diagnostic-omitted delivery))
            (when (context-delivery-diagnostic-failures delivery)
              (list (document-paragraph (document-span ':failure "contributor failures"))
                    (document-table
                     '("contributor" "failure")
                     (mapcar (lambda (failure)
                               (list (document-span ':code (princ-to-string (first failure)))
                                     (princ-to-string (rest failure))))
                             (context-delivery-diagnostic-failures delivery)))))))))))))

(-> application-context--contribution-blocks (string list) list)
(defun application-context--contribution-blocks (heading contributions)
  "Return the blocks of the sizes and the policies of CONTRIBUTIONS under HEADING.

Returns NIL if CONTRIBUTIONS is empty."
  (when contributions
    (list
     (document-paragraph
      (document-span ':warning
                     (format nil "~A · ~D estimated tokens"
                             heading
                             (reduce #'+ contributions
                                     :key #'context-contribution-diagnostic-token-estimate))))
     (document-table
      '("contribution" "tokens ≈" "instruction chars" "evidence chars"
        "source" "class" "lifetime" "priority" "contributor")
      (mapcar
       (lambda (contribution)
         (list (document-span ':code
                              (princ-to-string (context-contribution-diagnostic-identifier contribution)))
               (princ-to-string (context-contribution-diagnostic-token-estimate contribution))
               (princ-to-string
                (context-contribution-diagnostic-instruction-character-count contribution))
               (princ-to-string
                (context-contribution-diagnostic-evidence-character-count contribution))
               (format nil "~(~A~)" (context-contribution-diagnostic-source contribution))
               (format nil "~(~A~)" (context-contribution-diagnostic-class contribution))
               (format nil "~(~A~)" (context-contribution-diagnostic-lifetime contribution))
               (princ-to-string (context-contribution-diagnostic-priority contribution))
               (princ-to-string (context-contribution-diagnostic-contributor contribution))))
       contributions)))))
