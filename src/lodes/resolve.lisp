(in-package #:autolith)

;;;; -- Lode Resolution --
;;;;
;;;; A declaration owns the origin of its name. Candidates from one origin are
;;;; filtered by every requirement and the highest version wins. Candidates from
;;;; different origins are rejected and both origins are reported. A per-lode
;;;; problem becomes a failure in the resolution; it never aborts startup.


;;;; -- Resolution Data --

(defclass lode-demand ()
  ((name
    :initarg       :name
    :reader        lode-demand-name
    :type          non-empty-string
    :documentation "The lode system name this demand asks for.")
   (kind
    :initarg       :kind
    :initform      ':git
    :reader        lode-demand-kind
    :type          keyword
    :documentation "The source kind the demand names.")
   (location
    :initarg       :location
    :reader        lode-demand-location
    :type          non-empty-string
    :documentation "The source location that owns this name.")
   (min-version
    :initarg       :min-version
    :initform      nil
    :reader        lode-demand-min-version
    :type          (option non-empty-string)
    :documentation "The lowest version the demand accepts, when it names one.")
   (scope
    :initarg       :scope
    :initform      ':user
    :reader        lode-demand-scope
    :type          lode-requirement-scope
    :documentation "The precedence scope that made this demand.")
   (requester
    :initarg       :requester
    :initform      nil
    :reader        lode-demand-requester
    :type          (option non-empty-string)
    :documentation "The lode name that requires this one, when a lode requires it."))
  (:documentation "One requirement for one lode name from one origin."))

(defclass lode-candidate ()
  ((name
    :initarg       :name
    :reader        lode-candidate-name
    :type          non-empty-string
    :documentation "The lode system name this candidate provides.")
   (kind
    :initarg       :kind
    :reader        lode-candidate-kind
    :type          keyword
    :documentation "The source kind of the candidate.")
   (location
    :initarg       :location
    :reader        lode-candidate-location
    :type          non-empty-string
    :documentation "The source location of the candidate.")
   (revision
    :initarg       :revision
    :reader        lode-candidate-revision
    :type          non-empty-string
    :documentation "The exact revision of the candidate.")
   (version
    :initarg       :version
    :initform      nil
    :reader        lode-candidate-version
    :type          (option non-empty-string)
    :documentation "The version of the candidate, when it names one.")
   (checkout
    :initarg       :checkout
    :initform      nil
    :reader        lode-candidate-checkout
    :type          (option non-empty-string)
    :documentation "The checkout path of the candidate, when it has one.")
   (live-p
    :initarg       :live-p
    :initform      nil
    :reader        lode-candidate-live-p
    :type          boolean
    :documentation "Whether the candidate reads its location in place."))
  (:documentation "One fetchable revision of one lode name from one origin."))

(defclass lode-resolution-failure ()
  ((name
    :initarg       :name
    :reader        lode-resolution-failure-name
    :type          non-empty-string
    :documentation "The lode system name that could not resolve.")
   (type
    :initarg       :type
    :reader        lode-resolution-failure-type
    :type          keyword
    :documentation "The failure kind, such as :origin-conflict or :name-conflict.")
   (reason
    :initarg       :reason
    :reader        lode-resolution-failure-reason
    :type          string
    :documentation "Why this name could not resolve.")
   (origins
    :initarg       :origins
    :initform      nil
    :reader        lode-resolution-failure-origins
    :type          list
    :documentation "The origins of an origin conflict, or the revisions of a name conflict."))
  (:documentation "One lode name that resolution could not settle."))

(defclass lode-resolution ()
  ((records
    :initarg       :records
    :initform      nil
    :reader        lode-resolution-records
    :type          list
    :documentation "The settled lock records, one per name.")
   (failures
    :initarg       :failures
    :initform      nil
    :reader        lode-resolution-failures
    :type          list
    :documentation "The names resolution could not settle."))
  (:documentation "The outcome of one resolution pass."))


;;;; -- Predicates --

(-> lode-demand-p (t) boolean)
(defun lode-demand-p (value)
  "Return true when VALUE is a lode demand."
  (typep value 'lode-demand))

(-> lode-candidate-p (t) boolean)
(defun lode-candidate-p (value)
  "Return true when VALUE is a lode candidate."
  (typep value 'lode-candidate))

(-> lode-resolution-failure-p (t) boolean)
(defun lode-resolution-failure-p (value)
  "Return true when VALUE is a resolution failure."
  (typep value 'lode-resolution-failure))

(-> lode-resolution-p (t) boolean)
(defun lode-resolution-p (value)
  "Return true when VALUE is a lode resolution."
  (typep value 'lode-resolution))


;;;; -- Versions --

(-> lode--version-segments (string) list)
(defun lode--version-segments (version)
  "Return the dotted numeric segments of VERSION.

A segment that does not start with a number counts as zero."
  (mapcar (lambda (segment)
            (or (ignore-errors (parse-integer segment :junk-allowed t)) 0))
          (uiop:split-string version :separator ".")))

(-> lode-version-compare (string string) integer)
(defun lode-version-compare (left right)
  "Return -1, 0, or 1 when LEFT sorts before, equal to, or after RIGHT."
  (let* ((left-segments  (lode--version-segments left))
         (right-segments (lode--version-segments right))
         (count          (max (length left-segments) (length right-segments))))
    (loop for index from 0 below count
          for left-segment = (or (nth index left-segments) 0)
          for right-segment = (or (nth index right-segments) 0)
          do (cond ((< left-segment right-segment)
                    (return -1))
                   ((> left-segment right-segment)
                    (return 1)))
          finally (return 0))))

(-> lode-version-satisfies-p ((option string) (option string)) boolean)
(defun lode-version-satisfies-p (version min-version)
  "Return true when VERSION satisfies MIN-VERSION.

A missing minimum accepts any version. A missing version never satisfies a
minimum."
  (cond
    ((null min-version)
     t)
    ((null version)
     nil)
    (t
     (>= (lode-version-compare version min-version) 0))))

(-> lode--candidate-higher-p (lode-candidate lode-candidate) boolean)
(defun lode--candidate-higher-p (left right)
  "Return true when LEFT names a higher version than RIGHT."
  (let ((left-version  (lode-candidate-version left))
        (right-version (lode-candidate-version right)))
    (cond
      ((and left-version right-version)
       (plusp (lode-version-compare left-version right-version)))
      (t
       (and left-version (null right-version) t)))))


;;;; -- Queries --

(-> lode-resolution-record (lode-resolution string) (option lode-lock-record))
(defun lode-resolution-record (resolution name)
  "Return RESOLUTION's record named NAME, or NIL."
  (find name (lode-resolution-records resolution)
        :test #'string=
        :key  #'lode-lock-record-name))

(-> lode-resolution-failure-find (lode-resolution string) (option lode-resolution-failure))
(defun lode-resolution-failure-find (resolution name)
  "Return RESOLUTION's failure named NAME, or NIL."
  (find name (lode-resolution-failures resolution)
        :test #'string=
        :key  #'lode-resolution-failure-name))


;;;; -- Resolution --

(-> lode--demand-names (list) list)
(defun lode--demand-names (demands)
  "Return the distinct lode names of DEMANDS in first-seen order."
  (let ((names nil))
    (dolist (demand demands)
      (let ((name (lode-demand-name demand)))
        (unless (member name names :test #'string=)
          (setf names (append names (list name))))))
    names))

(-> lode--demands-named (list string) list)
(defun lode--demands-named (demands name)
  "Return the demands of DEMANDS that name NAME."
  (remove-if-not (lambda (demand)
                   (string= name (lode-demand-name demand)))
                 demands))

(-> lode--demand-requirer (lode-demand) lode-lock-requirer)
(defun lode--demand-requirer (demand)
  "Return the lock requirer that DEMAND records."
  (make-instance 'lode-lock-requirer
                 :scope       (lode-demand-scope demand)
                 :requester   (lode-demand-requester demand)
                 :min-version (lode-demand-min-version demand)))

(-> lode--demand-minimums (list) list)
(defun lode--demand-minimums (demands)
  "Return the distinct minimum versions that DEMANDS name, sorted."
  (sort (remove-duplicates
         (loop for demand in demands
               for minimum = (lode-demand-min-version demand)
               when minimum
                 collect minimum)
         :test #'string=)
        #'string<))

(-> lode--demand-requirements-satisfied-p (lode-candidate list) boolean)
(defun lode--demand-requirements-satisfied-p (candidate demands)
  "Return true when CANDIDATE satisfies every minimum version of DEMANDS."
  (every (lambda (demand)
           (lode-version-satisfies-p (lode-candidate-version candidate)
                                     (lode-demand-min-version demand)))
         demands))

(-> lode--rejection (lode-candidate list) lode-lock-rejection)
(defun lode--rejection (candidate demands)
  "Return the rejection of CANDIDATE under DEMANDS."
  (make-instance
   'lode-lock-rejection
   :revision (lode-candidate-revision candidate)
   :version  (lode-candidate-version candidate)
   :reason
   (if (lode--demand-requirements-satisfied-p candidate demands)
       (format nil "A higher version than ~A satisfies the same requirements."
               (or (lode-candidate-version candidate)
                   (lode-candidate-revision candidate)))
       (format nil "The revision does not satisfy the required version ~{>= ~A~^, ~}."
               (lode--demand-minimums demands)))))

(-> lode--record-from-candidate (lode-candidate list list) lode-lock-record)
(defun lode--record-from-candidate (candidate demands rejected)
  "Return the lock record for CANDIDATE under DEMANDS with REJECTED alternatives."
  (make-instance 'lode-lock-record
                 :name      (lode-candidate-name candidate)
                 :kind      (lode-candidate-kind candidate)
                 :location  (lode-candidate-location candidate)
                 :revision  (lode-candidate-revision candidate)
                 :version   (lode-candidate-version candidate)
                 :checkout  (lode-candidate-checkout candidate)
                 :requirers (mapcar #'lode--demand-requirer demands)
                 :strengths (lode--demand-minimums demands)
                 :rejected  (mapcar (lambda (other)
                                      (lode--rejection other demands))
                                    rejected)))

(-> lode--failure
    (string &key (:type keyword) (:reason string) (:origins list))
    lode-resolution-failure)
(defun lode--failure (name &key type reason origins)
  "Return one resolution failure for NAME."
  (make-instance 'lode-resolution-failure
                 :name    name
                 :type    type
                 :reason  reason
                 :origins origins))

(-> lode--resolve-name
    (string list list)
    (values (option lode-lock-record) (option lode-resolution-failure)))
(defun lode--resolve-name (name demands candidates)
  "Resolve NAME from DEMANDS over CANDIDATES.

Return the settled record and NIL, or NIL and the failure that keeps the name
unsettled."
  (let* ((origins   (remove-duplicates (mapcar #'lode-demand-location demands)
                                       :test #'string=))
         (minimums  (lode--demand-minimums demands)))
    (if (> (length origins) 1)
          (values nil
                  (lode--failure name
                                 :type    ':origin-conflict
                                 :reason  (format nil "The declarations of ~A name different origins: ~{~A~^, ~}."
                                                  name origins)
                                 :origins origins))
        (let* ((origin     (first origins))
               (available  (remove-if-not
                            (lambda (candidate)
                              (and (string= name (lode-candidate-name candidate))
                                   (string= origin (lode-candidate-location candidate))))
                            candidates))
               (satisfying (remove-if-not
                            (lambda (candidate)
                              (lode--demand-requirements-satisfied-p candidate demands))
                            available)))
          (cond
            ((null available)
               (values nil
                       (lode--failure name
                                      :type    ':missing-candidate
                                      :reason  (format nil "The origin ~A provides no revision of ~A."
                                                       origin name)
                                      :origins (list origin))))
            ((null satisfying)
               (values nil
                       (lode--failure name
                                      :type    ':unsatisfied-requirement
                                      :reason  (format nil "No revision of ~A from ~A satisfies the required version ~{>= ~A~^, ~}."
                                                       name origin minimums)
                                      :origins (list origin))))
            (t
             (let* ((revision    (reduce (lambda (best candidate)
                                           (if (lode--candidate-higher-p candidate best)
                                               candidate
                                               best))
                                         satisfying))
                    (best        (remove-if-not
                                  (lambda (candidate)
                                    (let ((candidate-version (lode-candidate-version candidate))
                                          (highest-version   (lode-candidate-version revision)))
                                      (cond
                                        ((and candidate-version highest-version)
                                         (zerop (lode-version-compare candidate-version
                                                                      highest-version)))
                                        (t
                                         (and (null candidate-version)
                                              (null highest-version))))))
                                  satisfying))
                    (revisions   (remove-duplicates
                                  (mapcar #'lode-candidate-revision best)
                                  :test #'string=)))
               (if (> (length revisions) 1)
                     (values nil
                             (lode--failure name
                                            :type    ':name-conflict
                                            :reason  (format nil "~A resolves to more than one revision at version ~A: ~{~A~^, ~}."
                                                             name
                                                             (or (lode-candidate-version revision) "unknown")
                                                             revisions)
                                            :origins revisions))
                   (let ((rejected (set-difference satisfying best :test #'eq)))
                     (values (lode--record-from-candidate revision demands rejected)
                             nil))))))))))

(-> lode-resolve (&key (:demands list) (:candidates list)) lode-resolution)
(defun lode-resolve (&key demands candidates)
  "Resolve DEMANDS over CANDIDATES and return the outcome.

One origin owns each name. The highest version that satisfies every requirement
wins. A name that different origins claim, that no candidate satisfies, or that
resolves to more than one revision becomes a failure. Every other record stays
settled, so a violated requirement fails its own lode and leaves startup intact."
  (let ((records  nil)
        (failures nil))
    (dolist (name (lode--demand-names demands))
      (multiple-value-bind (record failure)
          (lode--resolve-name name (lode--demands-named demands name) candidates)
        (if record
            (setf records (append records (list record)))
            (setf failures (append failures (list failure))))))
    (make-instance 'lode-resolution
                   :records  records
                   :failures failures)))
