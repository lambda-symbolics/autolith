(in-package #:autolith)

;;;; -- Usage Collection Tests --

(-> test-usage-storage-union () null)
(defun test-usage-storage-union ()
  "Measure metadata only, deduplicating hard links and overlapping roots."
  (let ((total (make-hash-table :test #'equal)))
    (test-call-with-function-replacements
     (list
      (list 'platform-path-status
            (lambda (platform path &key follow-links-p)
              (declare (ignore platform))
              (test-assert (not follow-links-p) "storage status does not follow links")
              (let ((name (file-namestring path)))
                (cond
                  ((member name '("usage" "nested") :test #'string=)
                   (make-instance 'platform-file-status
                                  :kind ':directory :identity (if (string= name "usage") 1 2)
                                  :size 0))
                  ((member name '("a" "hardlink") :test #'string=)
                   (make-instance 'platform-file-status :kind ':file :identity 3 :size 17))
                  ((string= name "b")
                   (make-instance 'platform-file-status :kind ':file :identity 4 :size 5))
                  ((string= name "link")
                   (make-instance 'platform-file-status :kind ':symbolic-link
                                  :identity 5 :size 1000))
                  (t
                   nil)))))
      (list 'platform-list-directory
            (lambda (platform path &key limit)
              (declare (ignore platform limit))
              (values (if (equal (last (pathname-directory path)) '("nested"))
                          '("b")
                          '("a" "hardlink" "nested" "link" "vanished"))
                      nil))))
     (lambda ()
       (multiple-value-bind (storage added)
           (usage--storage-scan "Data" #P"/usage/" total)
         (test-assert (= (usage-storage-bytes storage) 22) "hard links count once per root")
         (test-assert (= (usage-storage-files storage) 2) "unique regular files are counted")
         (test-assert (= (usage-storage-links storage) 1) "links are reported without traversal")
         (test-assert (= (usage-storage-errors storage) 1) "disappearing entries mark partial data")
         (test-assert (= added 22) "union starts with unique logical file bytes"))
       (multiple-value-bind (storage added)
           (usage--storage-scan "Overlap" #P"/usage/" total)
         (test-assert (= (usage-storage-bytes storage) 22) "root measurements are independent")
         (test-assert (zerop added) "overlapping roots add no duplicate bytes")))))
  nil)

(-> test-usage-storage-failures () null)
(defun test-usage-storage-failures ()
  "Distinguish an absent root from an inaccessible directory."
  (dolist (inaccessible-p '(nil t))
    (test-call-with-function-replacements
     (list (list 'platform-path-status
                 (lambda (platform path &key follow-links-p)
                   (declare (ignore platform path follow-links-p))
                   (when inaccessible-p
                     (error 'platform-error :operation ':status :pathname #P"/usage/"
                                            :message "Unavailable")))))
     (lambda ()
       (let ((storage (usage--storage-scan "Data" #P"/usage/" (make-hash-table :test #'equal))))
         (test-assert (zerop (usage-storage-bytes storage)) "no bytes were observed")
         (test-assert (= (usage-storage-errors storage) (if inaccessible-p 1 0))
                      "inaccessible storage is partial, absent storage is empty")))))
  nil)

(-> test-usage-storage-root-link () null)
(defun test-usage-storage-root-link ()
  "Skip a linked configured root even when its pathname has directory form."
  (with-test-fixture (':symbolic-links "usage root metadata")
    (with-test-configuration (configuration root)
      (declare (ignore configuration))
      (let ((target (merge-pathnames "target/" root))
            (link   (merge-pathnames "linked" root)))
        (ensure-directories-exist target)
        (with-open-file (stream (merge-pathnames "contents" target) :direction ':output)
          (write-string "outside" stream))
        (test-fixture-make-symbolic-link *platform* (uiop:native-namestring target)
                                         (uiop:native-namestring link))
        (let ((storage (usage--storage-scan
                        "Linked" (uiop:ensure-directory-pathname link)
                        (make-hash-table :test #'equal))))
          (test-assert (= (usage-storage-links storage) 1) "the root link is observed itself")
          (test-assert (zerop (usage-storage-files storage)) "linked contents are not traversed")
          (test-assert (zerop (usage-storage-bytes storage)) "linked bytes are excluded")
          (test-assert (zerop (usage-storage-errors storage)) "skipping a root link is complete")))))
  nil)

(-> test-usage-process-snapshot () null)
(defun test-usage-process-snapshot ()
  "Test that usage counts hosted catalogue rows and measures the process tree of the server."
  (with-test-configuration (configuration)
    (dolist (scenario '(:paged :empty :stale :absent))
      (let ((running-p (not (eq scenario ':absent)))
            (measured  nil)
            (offsets   nil)
            (closed-p  nil)
            (report    (make-usage-report)))
        (flet ((catalogue-page (fields)
                 "Return the catalogue page for the requested offset."
                 (let ((offset (getf fields :offset)))
                   (push offset offsets)
                   (ecase offset
                     (0
                      (if (eq scenario ':empty)
                          '(:revision 7 :topology-revision 3
                            :records ((:kind :channel :channel-id "saved")))
                          '(:revision 7 :topology-revision 3 :next-offset 2
                            :records ((:kind :channel :channel-id "one")
                                      (:kind :status :channel-id "one" :state :ready)))))
                     (2
                      (test-assert (and (eql (getf fields :revision) 7)
                                        (eql (getf fields :topology-revision) 3))
                                   "continue the same catalogue snapshot")
                      (if (eq scenario ':stale)
                          '(:stale-p t)
                          '(:revision 7 :topology-revision 3
                            :records ((:kind :status :channel-id "two" :state :starting)))))))))
          (test-call-with-function-replacements
           (list (list 'current-process-id (lambda () 99))
                 (list 'world-startup-connect
                       (lambda (requested-configuration &key start-p)
                         (test-assert (eq requested-configuration configuration)
                                      "connect to the configured world")
                         (test-assert (not start-p) "usage does not start the world")
                         (when running-p ':connection)))
                 (list 'world-mux-close
                       (lambda (connection &key reason)
                         (declare (ignore reason))
                         (setf closed-p (eq connection ':connection))
                         nil))
                 (list 'world-mux-call
                       (lambda (connection method &key fields)
                         (test-assert (eq connection ':connection) "use the same connection for status and catalogue")
                         (ecase method
                           (:status
                            '(:pid 10))
                           (:catalogue
                            (catalogue-page fields)))))
                 (list 'platform-process-parent-snapshot
                       (lambda (platform)
                         (declare (ignore platform))
                         (values '((10 . 12) (11 . 10) (11 . 10) (12 . 11) (99 . 10) (100 . 99)) t)))
                 (list 'platform-process-resident-bytes
                       (lambda (platform pid)
                         (declare (ignore platform))
                         (push pid measured)
                         (case pid
                           (10
                            1024)
                           (11
                            0)
                           (99
                            4096)))))
           (lambda () (usage--collect-processes configuration report))))
        (test-assert (eql (usage-report-channels report)
                          (case scenario
                            (:paged
                             2)
                            (:empty
                             0)))
                     "count hosted rows across all pages, or report the count as unavailable")
        (test-assert (equal (nreverse offsets)
                            (case scenario
                              ((:paged :stale)
                               '(0 2))
                              (:empty
                               '(0))))
                     "read the available pages")
        (test-assert (eq closed-p running-p) "close the connection even if the catalogue expires")
        (test-assert (eq (not (null (usage-report-warnings report))) (eq scenario ':stale))
                     "warn if the catalogue expires")
        (test-assert (eql (usage-report-processes report) (and running-p 3))
                     "the world owner and cyclic descendants count once without the reporter")
        (test-assert (eql (usage-report-resident-bytes report) (and running-p 1024))
                     "measure world RSS independently of the catalogue")
        (test-assert (= (usage-report-resident-missing report) (if running-p 1 0))
                     "a missing measurement is explicit")
        (test-assert (= (usage-report-reporter-bytes report) 4096) "reporter RSS is separate")
        (test-assert (not (member 100 measured)) "reporter descendants are excluded")
        (test-assert (= (length measured) (length (remove-duplicates measured)))
                     "each PID is queried once"))))
  nil)

(-> test-usage-stored-counts () null)
(defun test-usage-stored-counts ()
  "Count stored facts and agenda entries without rule evaluation; expose store failures."
  (with-test-configuration (configuration)
    (let ((report  (make-usage-report))
          (removed (fact-remember configuration :title "Removed" :content "Old note")))
      (fact-forget configuration (node-identifier removed))
      (fact-remember configuration :title "Global note" :content "One" :scope ':global)
      (fact-remember configuration :title "Workspace note" :content "Two")
      (agenda-add :configuration configuration :state (agenda-load configuration) :text "One item")
      (usage--collect-counts configuration report)
      (flet ((count-of (label)
               (rest (assoc label (usage-report-counts report) :test #'string=))))
        (test-assert (= (count-of "Facts") 2) "forgotten facts do not count")
        (test-assert (= (count-of "Agenda items") 1) "agenda item count is current")
        (test-assert (eql (count-of "Conversations") 0) "absent conversation store is measured empty")
        (test-assert (eql (count-of "Task conversations") 0) "absent task store is measured empty")))
    (let ((report (make-usage-report)))
      (test-call-with-function-replacements
       (list (list 'knowledge-base-read
                   (lambda (configuration)
                     (error 'file-error :pathname (configuration-fact-path configuration)))))
       (lambda () (usage--collect-counts configuration report)))
      (test-assert (null (rest (assoc "Facts" (usage-report-counts report) :test #'string=)))
                   "unreadable facts are unavailable rather than empty")
      (test-assert (member "Facts" (usage-report-warnings report) :test #'string=)
                   "the shared store failure is visible")))
  nil)

(-> test-usage-task-counts () null)
(defun test-usage-task-counts ()
  "Count nonempty primary and task stores from metadata without parsing records."
  (with-test-configuration (configuration)
    (dolist (task-p '(nil t))
      (dolist (layout '(:legacy :chunk))
        (let* ((directory (if task-p
                              (merge-pathnames (format nil "tasks/group/~(~A~)/" layout)
                                               (config :data-root configuration))
                              (configuration-conversation-root configuration)))
               (identity  (merge-pathnames (format nil "~(~A~).sexp" layout) directory))
               (segment   (if (eq layout ':chunk)
                              (conversation-chunk-pathname identity 1)
                              identity)))
          (ensure-directories-exist segment)
          (with-open-file (stream segment :direction ':output)
            (write-string "metadata-only fixture" stream))
          (when (eq layout ':legacy)
            (let ((chunk (conversation-chunk-pathname identity 2)))
              (ensure-directories-exist chunk)
              (with-open-file (stream chunk :direction ':output)
                (write-string "metadata-only fixture" stream)))))))
    (ensure-directories-exist (merge-pathnames "tasks/group/empty/empty/"
                                              (config :data-root configuration)))
    (ensure-directories-exist (merge-pathnames "empty/"
                                              (configuration-conversation-root configuration)))
    (let ((report (make-usage-report)))
      (usage--collect-counts configuration report)
      (dolist (label '("Conversations" "Task conversations"))
        (test-assert (eql (rest (assoc label (usage-report-counts report) :test #'string=)) 2)
                     "nonempty stores count once across legacy and chunked layouts"))))
  nil)
