(in-package #:autolith)

;;;; -- Lode Image Layers --

;; The lode image ladder is data here. Building, caching, and saving the images
;; belongs to the later image-layer work.

(deftype lode-image-rung ()
  "One rung of the lode image ladder."
  '(member 1 2 3))

(define-condition lode-image-layer-error (autolith-error)
  ((rung
    :initarg       :rung
    :reader        lode-image-layer-error-rung
    :type          (option lode-image-rung)
    :documentation "The rung whose data is invalid.")
   (field
    :initarg       :field
    :reader        lode-image-layer-error-field
    :type          keyword
    :documentation "The layer field that failed validation."))
  (:documentation "One lode image layer cannot be constructed.")
  (:report
   (lambda (condition stream)
     (format stream "Lode image layer ~S field ~S is invalid: ~A"
             (lode-image-layer-error-rung condition)
             (lode-image-layer-error-field condition)
             (autolith-error-message condition)))))

(defclass lode-image-layer ()
  ((rung
    :initarg       :rung
    :reader        lode-image-layer-rung
    :type          lode-image-rung
    :documentation "1 for the base, 2 for global and site, 3 for one project.")
   (source-commit
    :initarg       :source-commit
    :reader        lode-image-layer-source-commit
    :type          non-empty-string
    :documentation "The tracked source revision in this layer.")
   (mutation-commit
    :initarg       :mutation-commit
    :initform      nil
    :reader        lode-image-layer-mutation-commit
    :type          (option non-empty-string)
    :documentation "The selected private mutation commit, when one exists.")
   (global-lodes
    :initarg       :global-lodes
    :initform      nil
    :reader        lode-image-layer-global-lodes
    :type          list
    :documentation "The global lode identities in this layer.")
   (site-lodes
    :initarg       :site-lodes
    :initform      nil
    :reader        lode-image-layer-site-lodes
    :type          list
    :documentation "The site lode identities in this layer.")
   (project-lodes
    :initarg       :project-lodes
    :initform      nil
    :reader        lode-image-layer-project-lodes
    :type          list
    :documentation "The project lode identities in this layer.")
   (project
    :initarg       :project
    :initform      nil
    :reader        lode-image-layer-project
    :type          (option non-empty-string)
    :documentation "The project directory for rung 3."))
  (:documentation "One rung of the lode image ladder as data.

Rung 1 is the tracked source plus the selected mutation commit. Rung 2 adds
global and site lodes. Rung 3 adds the lodes of one project."))

(-> lode-image-layer-p (t) boolean)
(defun lode-image-layer-p (value)
  "Return true when VALUE is a lode image layer."
  (typep value 'lode-image-layer))

(-> lode-image-layer--check-lodes
    (lode-image-rung keyword list)
    null)
(defun lode-image-layer--check-lodes (rung field lodes)
  "Signal a layer condition unless LODES is a list of lode identities."
  (unless (and (listp lodes)
               (every #'lode-identity-p lodes))
    (error 'lode-image-layer-error
           :message "expected a list of resolved lode identities"
           :rung    rung
           :field   field))
  nil)

(-> lode-image-layer-1
    (string &key (:mutation-commit (option string)))
    lode-image-layer)
(defun lode-image-layer-1 (source-commit &key mutation-commit)
  "Return rung 1: tracked source plus the selected mutation commit."
  (make-instance 'lode-image-layer
                 :rung            1
                 :source-commit   source-commit
                 :mutation-commit mutation-commit))

(-> lode-image-layer-2
    (string &key (:mutation-commit (option string))
                (:global-lodes list)
                (:site-lodes list))
    lode-image-layer)
(defun lode-image-layer-2 (source-commit &key mutation-commit
                                           (global-lodes nil)
                                           (site-lodes nil))
  "Return rung 2: rung 1 plus global and site lodes."
  (lode-image-layer--check-lodes 2 ':global-lodes global-lodes)
  (lode-image-layer--check-lodes 2 ':site-lodes site-lodes)
  (make-instance 'lode-image-layer
                 :rung            2
                 :source-commit   source-commit
                 :mutation-commit mutation-commit
                 :global-lodes    global-lodes
                 :site-lodes      site-lodes))

(-> lode-image-layer-3
    (string string &key (:mutation-commit (option string))
                        (:global-lodes list)
                        (:site-lodes list)
                        (:project-lodes list))
    lode-image-layer)
(defun lode-image-layer-3 (source-commit project &key mutation-commit
                                                        (global-lodes nil)
                                                        (site-lodes nil)
                                                        (project-lodes nil))
  "Return rung 3: rung 2 plus the lodes of PROJECT."
  (lode-image-layer--check-lodes 3 ':global-lodes global-lodes)
  (lode-image-layer--check-lodes 3 ':site-lodes site-lodes)
  (lode-image-layer--check-lodes 3 ':project-lodes project-lodes)
  (make-instance 'lode-image-layer
                 :rung            3
                 :source-commit   source-commit
                 :mutation-commit mutation-commit
                 :project         project
                 :global-lodes    global-lodes
                 :site-lodes      site-lodes
                 :project-lodes   project-lodes))

(-> lode-image-layer-lodes (lode-image-layer) list)
(defun lode-image-layer-lodes (layer)
  "Return LAYER's lode identities in load order."
  (append (lode-image-layer-global-lodes layer)
          (lode-image-layer-site-lodes layer)
          (lode-image-layer-project-lodes layer)))

(defmethod print-object ((layer lode-image-layer) stream)
  "Print LAYER with its rung, source commit, and lode count."
  (print-unreadable-object (layer stream :type t)
    (format stream "rung ~D ~S ~D lode~:P~@[ ~S~]"
            (lode-image-layer-rung layer)
            (lode-image-layer-source-commit layer)
            (length (lode-image-layer-lodes layer))
            (lode-image-layer-project layer))))

(-> lode-image-layer-key (lode-image-layer) list)
(defun lode-image-layer-key (layer)
  "Return LAYER's content key.
The key names the rung, the source and mutation commits, and the lode
identities. It never contains a workspace path."
  (list :lode-image-layer
        (lode-image-layer-rung layer)
        (lode-image-layer-source-commit layer)
        (lode-image-layer-mutation-commit layer)
        (mapcar #'lode-identity->form (lode-image-layer-lodes layer))))
