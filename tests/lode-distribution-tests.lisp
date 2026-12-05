(in-package #:autolith)

;;;; -- Lode Distribution Tests --

(-> lode-distribution-tests--write-file (pathname string) pathname)
(defun lode-distribution-tests--write-file (pathname content)
  "Write CONTENT to PATHNAME and return PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname
                          :direction         :output
                          :if-exists         :supersede
                          :if-does-not-exist :create)
    (write-string content stream))
  pathname)

(-> lode-distribution-tests--demand
    (string &key (:location string)
                (:kind keyword)
                (:min-version (option string))
                (:scope keyword)
                (:requester (option string)))
    lode-demand)
(defun lode-distribution-tests--demand
    (name &key location (kind ':git) min-version (scope ':user) requester)
  "Return one lode demand for the tests."
  (make-instance 'lode-demand
                 :name        name
                 :kind        kind
                 :location    (or location (format nil "example/~A" name))
                 :min-version min-version
                 :scope       scope
                 :requester   requester))

(-> lode-distribution-tests--candidate
    (string string &key (:location string) (:version (option string)))
    lode-candidate)
(defun lode-distribution-tests--candidate
    (name revision &key location version)
  "Return one lode candidate for the tests."
  (make-instance 'lode-candidate
                 :name     name
                 :kind     ':git
                 :location (or location (format nil "example/~A" name))
                 :revision revision
                 :version  version))

(-> lode-distribution-tests--versions () list)
(defun lode-distribution-tests--versions ()
  "Return one candidate set with two versions and one foreign origin."
  (list (lode-distribution-tests--candidate "utils" "aaa111" :version "1.0.0")
        (lode-distribution-tests--candidate "utils" "bbb222" :version "1.2.0")
        (lode-distribution-tests--candidate "utils" "ccc333" :version "1.4.0")
        (lode-distribution-tests--candidate "logging" "ddd444" :version "2.0.0")
        (lode-distribution-tests--candidate "logging" "eee555"
                                             :location "example/logging-fork"
                                             :version  "2.1.0")))

(-> lode-distribution-tests--lock-record () list)
(defun lode-distribution-tests--lock-record ()
  "Return one complete resolved record form."
  '(:record
    :name "utils"
    :kind :git
    :location "example/utils"
    :revision "ccc333"
    :version "1.4.0"
    :checkout "plugins/checkouts/example-utils-ccc333/"
    :requirers ((:requirer :scope :user :requester nil :min-version "1.0.0")
                (:requirer :scope :plugin :requester "demo" :min-version "1.2.0"))
    :strengths ("1.0.0" "1.2.0")
    :rejected ((:rejected
                :revision "bbb222"
                :version "1.2.0"
                :reason  "A higher version than 1.2.0 satisfies the same requirements."))))

(-> test-lode-environment-resolution () null)
(defun test-lode-environment-resolution ()
  "Test that resolution picks the highest satisfying version per origin."
  (let* ((demands    (list (lode-distribution-tests--demand "utils" :min-version "1.0.0")
                           (lode-distribution-tests--demand "utils"
                                                             :min-version "1.2.0"
                                                             :scope       ':plugin
                                                             :requester   "demo")))
         (resolution (lode-resolve :demands    demands
                                   :candidates (lode-distribution-tests--versions)))
         (record     (lode-resolution-record resolution "utils")))
    (test-assert (lode-resolution-p resolution)
                 "resolution returns a resolution")
    (test-assert (and record
                      (string= (lode-lock-record-revision record) "ccc333"))
                 "the highest version that satisfies every requirement wins")
    (test-assert (eq (lode-lock-record-kind record) ':git)
                 "the record keeps the source kind")
    (test-assert (equal (lode-lock-record-strengths record) '("1.0.0" "1.2.0"))
                 "the record keeps the satisfied strengths")
    (test-assert (= (length (lode-lock-record-requirers record)) 2)
                 "the record keeps every requirer")
    (test-assert (= (length (lode-lock-record-rejected record)) 1)
                 "the record keeps the rejected alternative")
    (test-assert (and (zerop (lode-version-compare "1.2.0" "1.2.0"))
                      (minusp (lode-version-compare "1.2.0" "1.4.0"))
                      (plusp (lode-version-compare "2.0.0" "1.9.9")))
                 "versions compare by dotted segments")
    (test-assert (and (lode-version-satisfies-p "1.4.0" "1.2.0")
                      (not (lode-version-satisfies-p "1.0.0" "1.2.0"))
                      (not (lode-version-satisfies-p nil "1.2.0"))
                      (lode-version-satisfies-p nil nil))
                 "version satisfaction follows the minimum version"))
  (let* ((demands    (list (lode-distribution-tests--demand "logging"
                                                             :location "example/logging")
                           (lode-distribution-tests--demand "logging"
                                                             :location "example/logging-fork")))
         (resolution (lode-resolve :demands    demands
                                   :candidates (lode-distribution-tests--versions)))
         (failure    (lode-resolution-failure-find resolution "logging")))
    (test-assert (null (lode-resolution-record resolution "logging"))
                 "a name that different origins claim resolves to no record")
    (test-assert (and failure
                      (eq (lode-resolution-failure-type failure) ':origin-conflict))
                 "different origins are an origin conflict")
    (test-assert (equal (lode-resolution-failure-origins failure)
                        '("example/logging" "example/logging-fork"))
                 "the failure reports both origins"))
  (let* ((demands    (list (lode-distribution-tests--demand "utils" :min-version "9.0.0")
                           (lode-distribution-tests--demand "logging")))
         (resolution (lode-resolve :demands    demands
                                   :candidates (lode-distribution-tests--versions)))
         (failure    (lode-resolution-failure-find resolution "utils")))
    (test-assert (null (lode-resolution-record resolution "utils"))
                 "a violated requirement fails its lode")
    (test-assert (and failure
                      (eq (lode-resolution-failure-type failure)
                          ':unsatisfied-requirement))
                 "a violated requirement is an unsatisfied requirement")
    (test-assert (lode-resolution-record resolution "logging")
                 "the other lode stays resolved")))

(-> test-lode-lock-conflicts () null)
(defun test-lode-lock-conflicts ()
  "Test that the lock keeps requirers, strengths, and rejected alternatives."
  (let* ((form   (list :plugins-lock
                       :version 2
                       :records (list (lode-distribution-tests--lock-record))))
         (lock   (form->lode-lock form))
         (record (lode-lock-record-find lock "utils")))
    (test-assert (lode-lock-form-p form)
                 "the complete lock form is supported")
    (test-assert (equal form (lode-lock->form lock))
                 "the lock form round-trips through the data model")
    (test-assert (and record (lode-lock-record-p record))
                 "a record is found by lode name")
    (test-assert (and record
                      (string= (lode-lock-record-location record) "example/utils")
                      (string= (lode-lock-record-version record) "1.4.0")
                      (equal (lode-lock-record-checkout record)
                             "plugins/checkouts/example-utils-ccc333/"))
                 "the record keeps its source, version, and checkout")
    (test-assert (equal (mapcar #'lode-lock-requirer-scope
                                (lode-lock-record-requirers record))
                        '(:user :plugin))
                 "the record keeps the requirer scopes")
    (test-assert (string= (lode-lock-requirer-requester
                           (second (lode-lock-record-requirers record)))
                          "demo")
                 "a lode-scope requirer keeps its requester")
    (let ((rejection (first (lode-lock-record-rejected record))))
      (test-assert (and (string= (lode-lock-rejection-revision rejection) "bbb222")
                        (string= (lode-lock-rejection-version rejection) "1.2.0")
                        (search "higher version"
                                (lode-lock-rejection-reason rejection)))
                   "a rejected alternative keeps its revision, version, and reason")))
  (let ((record (lode-distribution-tests--lock-record)))
    (dolist (case
             (list
              (list "a rejection without a reason is rejected"
                    (list :plugins-lock
                          :version 2
                          :records
                          (list (append (butlast record 2)
                                        (list :rejected
                                              (list (list :rejected
                                                          :revision "bbb222"
                                                          :version "1.2.0")))))))
              (list "a lode-scope requirer without a requester is rejected"
                    (list :plugins-lock
                          :version 2
                          :records
                          (list (append (butlast record 10)
                                        (list :requirers
                                              (list (list :requirer
                                                          :scope ':plugin
                                                          :requester   nil
                                                          :min-version "1.2.0")))
                                        (last record 6)))))
              (list "an unsupported lock version is rejected"
                    (list :plugins-lock :version 1 :records nil))
              (list "duplicate record names are rejected"
                    (list :plugins-lock :version 2 :records (list record record)))))
      (destructuring-bind (description form) case
        (test-assert (not (lode-lock-form-p form)) description)))))

(-> test-lode-file-fetcher-digest () null)
(defun test-lode-file-fetcher-digest ()
  "Test that a :file source is live and that its digest follows its manifest."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((directory (merge-pathnames "live-lode/" root))
           (manifest  (merge-pathnames "live-lode.asd" directory)))
      (lode-distribution-tests--write-file manifest "(defsystem \"live-lode\")\n")
      (let* ((specification (list :file (namestring directory)))
             (source        (lode-source-fetch specification)))
        (test-assert (lode-source-record-live-p source)
                     "a :file source is a live source")
        (test-assert (= (length (lode-source-record-digest source)) 64)
                     "a :file source reports a SHA-256 content digest")
        (test-assert (string= (lode-source-record-digest source)
                              (lode-source-digest directory))
                     "the record digest is the manifest digest")
        (test-assert (and (string= (lode-file-digest manifest)
                                   (string-downcase
                                    (ironclad:byte-array-to-hex-string
                                     (ironclad:digest-file ':sha256 manifest))))
                          (= (length (lode-file-digest manifest)) 64))
                     "the file digest is the SHA-256 of the manifest bytes")
        (lode-distribution-tests--write-file
         manifest "(defsystem \"live-lode\" :version \"2\")\n")
        (let ((updated (lode-source-fetch specification)))
          (test-assert (not (string= (lode-source-record-digest source)
                                     (lode-source-record-digest updated)))
                       "changed manifest content changes the live digest")))
      (multiple-value-bind (available-p warning)
          (lode-source-preflight (list :file (namestring directory)))
        (test-assert available-p
                     "preflight accepts an existing live location")
        (test-assert (and warning (search "live" (string-downcase warning)))
                     "preflight warns that a :file source is live"))
      (multiple-value-bind (available-p warning)
          (lode-source-preflight
           (list :file (namestring (merge-pathnames "absent/" root))))
        (test-assert (not available-p)
                     "preflight skips a missing live location")
        (test-assert (and warning (search "skipped" (string-downcase warning)))
                     "preflight reports the skipped live location")))))

(-> test-lode-permission-reprompt () null)
(defun test-lode-permission-reprompt ()
  "Test that a pinned permission asks again on a new revision."
  (with-test-configuration (configuration)
    (let* ((permissions (lode-permission-approve (make-instance 'lode-permissions)
                                                 :system       "demo"
                                                 :source       "example/demo"
                                                 :revision     "aaa111"
                                                 :capabilities '("tool")
                                                 :kind         ':pinned))
           (permission  (lode-permissions-find permissions
                                               :system "demo"
                                               :source "example/demo")))
      (test-assert (and permission (eq (lode-permission-kind permission) ':pinned))
                   "approval records a pinned permission")
      (test-assert (multiple-value-bind (approved-p reason)
                       (lode-permission-check permissions
                                              :system       "demo"
                                              :source       "example/demo"
                                              :revision     "aaa111"
                                              :capabilities '("tool"))
                     (and approved-p (null reason)))
                   "the approved revision is accepted")
      (test-assert (multiple-value-bind (approved-p reason)
                       (lode-permission-check permissions
                                              :system       "demo"
                                              :source       "example/demo"
                                              :revision     "bbb222"
                                              :capabilities '("tool"))
                     (and (not approved-p) (eq reason ':revision-changed)))
                   "a new revision of a pinned source asks again")
      (test-assert (multiple-value-bind (approved-p reason)
                       (lode-permission-check permissions
                                              :system       "other"
                                              :source       "example/other"
                                              :revision     "aaa111"
                                              :capabilities '("tool"))
                     (and (not approved-p) (eq reason ':missing)))
                   "an unapproved source asks again")
      (lode-permissions-save configuration permissions)
      (test-assert (equal (lode-permissions->form permissions)
                          (lode-permissions->form (lode-permissions-load configuration)))
                   "the permission store round-trips through a file")
      (let ((live (lode-permission-approve permissions
                                           :system       "demo"
                                           :source       "example/demo"
                                           :revision     nil
                                           :capabilities '("tool")
                                           :kind         ':live)))
        (test-assert (multiple-value-bind (approved-p reason)
                         (lode-permission-check live
                                                :system       "demo"
                                                :source       "example/demo"
                                                :revision     "ccc333"
                                                :capabilities '("tool"))
                       (and approved-p (null reason)))
                     "a live permission covers a new revision")))))

(-> test-lode-permission-capability-growth () null)
(defun test-lode-permission-capability-growth ()
  "Test that a live permission asks again when its capability set grows."
  (let* ((permissions (lode-permission-approve (make-instance 'lode-permissions)
                                               :system       "demo"
                                               :source       "example/demo"
                                               :capabilities '("tool")
                                               :kind         ':live)))
    (test-assert (multiple-value-bind (approved-p reason)
                     (lode-permission-check permissions
                                            :system       "demo"
                                            :source       "example/demo"
                                            :revision     "bbb222"
                                            :capabilities '("TOOL"))
                   (and approved-p (null reason)))
                 "capability names compare with STRING-EQUAL")
    (test-assert (multiple-value-bind (approved-p reason)
                     (lode-permission-check permissions
                                            :system       "demo"
                                            :source       "example/demo"
                                            :revision     "bbb222"
                                            :capabilities '("tool" "skill"))
                   (and (not approved-p) (eq reason ':capability-growth)))
                 "a grown capability set asks again")
    (let ((grown (lode-permission-approve permissions
                                          :system       "demo"
                                          :source       "example/demo"
                                          :capabilities '("tool" "skill")
                                          :kind         ':live)))
      (test-assert (multiple-value-bind (approved-p reason)
                       (lode-permission-check grown
                                              :system       "demo"
                                              :source       "example/demo"
                                              :revision     "ccc333"
                                              :capabilities '("tool" "skill"))
                     (and approved-p (null reason)))
                   "approving the grown set covers it")
      (test-assert (= (length (lode-permissions-permissions grown)) 1)
                   "approval replaces the earlier permission"))))
