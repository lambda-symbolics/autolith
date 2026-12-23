(in-package #:autolith)

;;;; -- World Sidebar --

;;; The side panel a terminal client shows beside its channel: the person's
;;; home channel first, with the messages waiting there unread, then every
;;; other channel beneath it, grouped by workspace, with what runs there, who
;;; is attached, and what arrived since this client last looked. Channel unread
;;; and mention baselines are client-local and start at the current counts.
;;; Read catalogue pages on a dedicated sidebar thread. In the terminal, use
;;; the latest complete observation without waiting for a request.

(defparameter *world-sidebar-filter-character-limit* 64
  "The most characters the sidebar's filter keeps.")

(defclass world-sidebar ()
  ((request-function
    :initarg       :request-function
    :reader        world-sidebar-request-function
    :type          function
    :documentation "Requests a decoded catalogue reply on the current connection.")
   (current
    :initform      nil
    :accessor      world-sidebar-current
    :type          (option string)
    :documentation "The channel this terminal is attached to, or NIL.")
   (shown-p
    :initform      t
    :accessor      world-sidebar-shown-p
    :type          boolean
    :documentation "Whether the person wants the sidebar beside the session, kept across the terminal's attachments.")
   (visible-p
    :initform      t
    :accessor      world-sidebar-visible-p
    :type          boolean
    :documentation "Whether the screen displays the sidebar. A standalone sidebar is visible.")
   (index
    :initform      nil
    :accessor      world-sidebar-index
    :documentation "The current catalogue, in ranking and tree order.")
   (result
    :initform      #()
    :accessor      world-sidebar-result
    :type          vector
    :documentation "The current filter or fold result, with line offsets for navigation.")
   (result-lines
    :initform      0
    :accessor      world-sidebar-result-lines
    :type          (integer 0)
    :documentation "The total lines in RESULT.")
   (result-revision
    :initform      0
    :accessor      world-sidebar-result-revision
    :type          (integer 0)
    :documentation "Changes when the visible result changes, without keeping it alive in the paint cache.")
   (inputs
    :initform      nil
    :accessor      world-sidebar-inputs
    :type          list
    :documentation "The latest accepted observation, used to rebuild the index on a channel change.")
   (rendered
    :initform      nil
    :accessor      world-sidebar-rendered
    :type          list
    :documentation "The rows last rendered after the state they show, or NIL; a frame beside an unchanged sidebar reuses them.")
   (toggled
    :initform      (make-hash-table :test #'equal)
    :accessor      world-sidebar-toggled
    :type          hash-table
    :documentation "The tree nodes the person opened or closed, as :OPEN or :CLOSED, workspaces by path and channels by identifier.")
   (filter
    :initform      ""
    :accessor      world-sidebar-filter
    :type          string
    :documentation "What the person typed to narrow the channels, or the empty string.")
   (actions
    :initform      #()
    :accessor      world-sidebar-actions
    :type          vector
    :documentation "What a click on each row of the last rendering does.")
   (selected
    :initform      0
    :accessor      world-sidebar-selected
    :type          (integer 0)
    :documentation "The index of the selected entry, independent of scrolling.")
   (scroll-offset
    :initform      0
    :accessor      world-sidebar-scroll-offset
    :type          (integer 0)
    :documentation "The first entry line in the tree viewport.")
   (viewport-height
    :initform      0
    :accessor      world-sidebar-viewport-height
    :type          (integer 0)
    :documentation "The number of tree rows in the last rendering.")
   (seen
    :initform      (make-hash-table :test #'equal)
    :accessor      world-sidebar-seen
    :type          hash-table
    :documentation "Message counts by channel as of this client's last look, the unread baselines.")
   (mentions-seen
    :initform      (make-hash-table :test #'equal)
    :accessor      world-sidebar-mentions-seen
    :type          hash-table
    :documentation "Mention counts by channel as of this client's last look.")
   (last-success-at
    :initform      nil
    :accessor      world-sidebar-last-success-at
    :type          (option real)
    :documentation "The monotonic time of the last successful runtime observation.")
   (failure
    :initform      nil
    :accessor      world-sidebar-failure
    :type          (option string)
    :documentation "A bounded condition class for the latest failed observation, without remote text.")
   (clock-function
    :initarg       :clock-function
    :initform      #'get-internal-real-time
    :reader        world-sidebar-clock-function
    :type          function
    :documentation "Returns the internal real time, replaceable by tests.")
   (lock
    :initform      (make-lock "Autolith world sidebar")
    :reader        world-sidebar-lock
    :type          t
    :documentation "Protects the gathered entries and the gatherer's stop request.")
   (condition-variable
    :initform      (make-condition-variable :name "Autolith world sidebar")
    :reader        world-sidebar-condition-variable
    :type          t
    :documentation "Wakes the gatherer for changes, disconnection or shutdown.")
   (connected-p
    :initform      nil
    :accessor      world-sidebar-connected-p
    :type          boolean
    :documentation "Whether the owner has provided a connected request route.")
   (connection-epoch
    :initform      0
    :accessor      world-sidebar-connection-epoch
    :type          (integer 0)
    :documentation "Distinguishes in-flight requests across connection changes.")
   (dirty-p
    :initform      nil
    :accessor      world-sidebar-dirty-p
    :type          boolean
    :documentation "Whether the connection reported a change since the last read.")
   (full-p
    :initform      t
    :accessor      world-sidebar-full-p
    :type          boolean
    :documentation "Whether the next read must ignore earlier revisions.")
   (gatherer
    :initform      nil
    :accessor      world-sidebar-gatherer
    :type          t
    :documentation "The thread reading catalogue pages, or NIL when stopped.")
   (observation
    :initform nil :accessor world-sidebar-observation :type list
    :documentation "The latest (INPUTS TIME FAILURE), retained under LOCK for partial refreshes.")
   (projection-pending-p
    :initform      nil
    :accessor      world-sidebar-projection-pending-p
    :type          boolean
    :documentation "Whether the latest observation needs projection on the gatherer.")
   (prepared
    :initform      nil
    :accessor      world-sidebar-prepared
    :documentation "The latest projected observation awaiting publication by the terminal.")
   (view-revision
    :initform      0
    :accessor      world-sidebar-view-revision
    :type          (integer 0)
    :documentation "Distinguishes in-flight projections across view changes.")
   (stopping-p
    :initform      nil
    :accessor      world-sidebar-stopping-p
    :type          boolean
    :documentation "Whether the gatherer was asked to stop."))
  (:documentation "A client's view of the world's channels beside its own."))

(-> world-sidebar-create (function &key (:clock-function function)) world-sidebar)
(defun world-sidebar-create (request-function &key (clock-function #'get-internal-real-time))
  "Return a sidebar using REQUEST-FUNCTION to read catalogue pages."
  (make-instance 'world-sidebar :request-function request-function :clock-function clock-function))


;;;; -- Entries --

(defclass sidebar-entry ()
  ()
  (:documentation "One row group of the sidebar's tree: the home channel at its root, a workspace or a channel."))

(defclass sidebar-fold ()
  ((children-p
    :initform      nil
    :accessor      sidebar-fold-children-p
    :type          boolean
    :documentation "Whether entries nest below this one.")
   (open-p
    :initform      nil
    :accessor      sidebar-fold-open-p
    :type          boolean
    :documentation "Whether the nested entries show.")
   (hidden-unread
    :initform      0
    :accessor      sidebar-fold-hidden-unread
    :type          (integer 0)
    :documentation "The unread messages of the entries a closed node hides.")
   (hidden-mentions
    :initform      0
    :accessor      sidebar-fold-hidden-mentions
    :type          (integer 0)
    :documentation "The unread mentions of the entries a closed node hides.")
   (nested
    :initform      0
    :accessor      sidebar-fold-nested
    :type          (integer 0)
    :documentation "How many entries nest below this one, shown or not."))
  (:documentation "The folding state of a tree node."))

(defclass sidebar-home (sidebar-entry sidebar-fold)
  ((identifier
    :initarg       :identifier
    :reader        sidebar-entry-identifier
    :type          string
    :documentation "The person's inbox channel.")
   (current-p
    :initarg       :current-p
    :reader        sidebar-entry-current-p
    :type          boolean
    :documentation "Whether this terminal shows the inbox.")
   (unread
    :initarg       :unread
    :reader        sidebar-entry-unread
    :type          (integer 0)
    :documentation "The messages waiting unread for the person."))
  (:documentation "The person's home channel, the root every workspace and channel nests below."))

(defclass sidebar-workspace (sidebar-entry sidebar-fold)
  ((key
    :initarg       :key
    :reader        sidebar-workspace-key
    :type          string
    :documentation "The repository or exact workspace the group stands for.")
   (name
    :initarg       :name
    :reader        sidebar-entry-name
    :type          string
    :documentation "The last directory name of the workspace.")
   (path
    :initarg       :path
    :reader        sidebar-workspace-path
    :type          string
    :documentation "The workspace with the home directory as a tilde."))
  (:documentation "A group of channels that work in one repository or directory."))

(defclass sidebar-channel (sidebar-entry sidebar-fold)
  ((identifier
    :initarg       :identifier
    :reader        sidebar-entry-identifier
    :type          string
    :documentation "The channel's identifier.")
   (parent
    :initarg       :parent
    :reader        sidebar-channel-parent
    :type          (option string)
    :documentation "The durable parent channel, or NIL for a root.")
   (name
    :initarg       :name
    :reader        sidebar-entry-name
    :type          (option string)
    :documentation "The name of the agent residing in the channel, or NIL.")
   (title
    :initarg       :title
    :reader        sidebar-channel-title
    :type          (option string)
    :documentation "The conversation's title, or NIL.")
   (path
    :initarg       :path
    :reader        sidebar-channel-path
    :type          string
    :documentation "The channel's workspace with the home directory as a tilde.")
   (depth
    :initarg       :depth
    :reader        sidebar-channel-depth
    :type          (integer 0)
    :documentation "How deep the channel nests below its workspace's roots.")
   (state
    :initarg       :state
    :reader        sidebar-channel-state
    :type          keyword
    :documentation "The hosted agent's state, or :ABSENT when no process serves the channel.")
   (waiting-for-jobs-p
    :initarg       :waiting-for-jobs-p
    :reader        sidebar-channel-waiting-for-jobs-p
    :type          boolean
    :documentation "Whether an idle agent still has jobs running.")
   (waiting-for-agents-p
    :initarg       :waiting-for-agents-p
    :initform      nil
    :reader        sidebar-channel-waiting-for-agents-p
    :type          boolean
    :documentation "Whether an idle agent awaits subscribed working peers.")
   (attached-p
    :initarg       :attached-p
    :reader        sidebar-channel-attached-p
    :type          boolean
    :documentation "Whether a terminal controls the channel.")
   (current-p
    :initarg       :current-p
    :reader        sidebar-entry-current-p
    :type          boolean
    :documentation "Whether this terminal shows the channel.")
   (unread
    :initarg       :unread
    :reader        sidebar-entry-unread
    :type          (integer 0)
    :documentation "The messages that arrived since this client last looked.")
   (mentions
    :initarg       :mentions
    :reader        sidebar-channel-mentions
    :type          (integer 0)
    :documentation "The mentions that arrived since this client last looked.")
   (pending
    :initarg       :pending
    :reader        sidebar-channel-pending
    :type          (integer 0)
    :documentation "The deliveries waiting in the channel's inbox."))
  (:documentation "One channel, named by the agent that resides in it."))

(defgeneric sidebar-entry-key (entry)
  (:documentation "Identify ENTRY independently of its position, title and tree state."))

(defmethod sidebar-entry-key ((entry sidebar-workspace))
  "A workspace is its group key."
  (list ':workspace (sidebar-workspace-key entry)))

(defmethod sidebar-entry-key ((entry sidebar-entry))
  "A channel, the inbox included, is its identifier."
  (list ':channel (sidebar-entry-identifier entry)))

(defstruct sidebar-node
  "One indexed home, workspace or channel. Descendant totals exclude the node itself."
  (type 'sidebar-channel :type symbol)
  (key nil :type list)
  (arguments nil :type list)
  (fields nil :type list)
  (depth 0 :type (integer 0))
  (children nil :type list)
  (nested 0 :type (integer 0))
  (hidden-unread 0 :type (integer 0))
  (hidden-mentions 0 :type (integer 0))
  (contains-current-p nil :type boolean))

(defstruct sidebar-topology
  "The catalogue order, workspace forest and home node without runtime state."
  (channels nil :type list)
  (workspaces nil :type list)
  (home nil :type (option sidebar-node)))

(defstruct sidebar-index
  "The accepted current channel, catalogue order for ranking, and roots for tree traversal."
  (topology (make-sidebar-topology) :type sidebar-topology)
  (current nil :type (option string))
  (channels nil :type list)
  (roots nil :type list))

(defstruct sidebar-item
  "A node's position and folding state in the current result."
  (node (make-sidebar-node) :type sidebar-node)
  (line 0 :type (integer 0))
  (height 1 :type (integer 1 2))
  (open-p nil :type boolean)
  (filtered-p nil :type boolean))

(defstruct sidebar-projection
  "The view and row data captured or prepared off the terminal thread."
  (current nil :type (option string))
  (filter "" :type string)
  (toggled (make-hash-table :test #'equal) :type hash-table)
  (seen (make-hash-table :test #'equal) :type hash-table)
  (mentions-seen (make-hash-table :test #'equal) :type hash-table)
  (inputs nil :type list)
  (index nil :type (option sidebar-index))
  (result #() :type vector)
  (lines 0 :type (integer 0))
  (positions nil :type (option hash-table))
  (time nil :type (option real))
  (failure nil :type (option string)))

(-> sidebar-item-equal-p (sidebar-item sidebar-item) boolean)
(defun sidebar-item-equal-p (left right)
  "Return whether two result items present the same entry."
  (let ((a (sidebar-item-node left))
        (b (sidebar-item-node right)))
    (and (equal (sidebar-node-key a) (sidebar-node-key b))
         (eq (sidebar-node-type a) (sidebar-node-type b))
         (equal (sidebar-node-arguments a) (sidebar-node-arguments b))
         (eql (sidebar-item-filtered-p left) (sidebar-item-filtered-p right))
         (or (sidebar-item-filtered-p left)
             (and (= (sidebar-node-depth a) (sidebar-node-depth b))
                  (eql (not (sidebar-node-children a)) (not (sidebar-node-children b)))
                  (= (sidebar-node-nested a) (sidebar-node-nested b))
                  (eql (sidebar-item-open-p left) (sidebar-item-open-p right))
                  (or (sidebar-item-open-p left)
                      (and (= (sidebar-node-hidden-unread a) (sidebar-node-hidden-unread b))
                           (= (sidebar-node-hidden-mentions a) (sidebar-node-hidden-mentions b)))))))))

(-> sidebar-item-entry (sidebar-item) sidebar-entry)
(defun sidebar-item-entry (item)
  "Materialize ITEM for painting, activation or inspection."
  (let* ((node  (sidebar-item-node item))
         (entry (apply #'make-instance (sidebar-node-type node) (sidebar-node-arguments node))))
    (unless (sidebar-item-filtered-p item)
      (when (typep entry 'sidebar-channel)
        (setf (slot-value entry 'depth) (sidebar-node-depth node)))
      (when (sidebar-node-children node)
        (setf (sidebar-fold-children-p entry) t
              (sidebar-fold-open-p entry) (sidebar-item-open-p item)
              (sidebar-fold-nested entry) (sidebar-node-nested node))
        (unless (sidebar-item-open-p item)
          (setf (sidebar-fold-hidden-unread entry) (sidebar-node-hidden-unread node)
                (sidebar-fold-hidden-mentions entry) (sidebar-node-hidden-mentions node)))))
    entry))

(-> world-sidebar--item (world-sidebar (integer 0)) (option sidebar-item))
(defun world-sidebar--item (sidebar index)
  "Return SIDEBAR's result item at INDEX, or NIL outside the result."
  (let ((result (world-sidebar-result sidebar)))
    (when (< index (length result))
      (aref result index))))


;;;; -- Gathering --

(-> world-sidebar-start (world-sidebar) null)
(defun world-sidebar-start (sidebar)
  "Gather SIDEBAR's entries on a thread of its own from now on, until `world-sidebar-stop'."
  (with-lock-held ((world-sidebar-lock sidebar))
    (unless (world-sidebar-gatherer sidebar)
      (setf (world-sidebar-stopping-p sidebar) nil
            (world-sidebar-gatherer sidebar)
            (make-thread (lambda () (world-sidebar--gather-loop sidebar))
                         :name "Autolith world sidebar"))))
  nil)

(-> world-sidebar-stop (world-sidebar) null)
(defun world-sidebar-stop (sidebar)
  "Stop the worker for SIDEBAR. Withdraw the request route before calling this function."
  (let ((thread (with-lock-held ((world-sidebar-lock sidebar))
                  (setf (world-sidebar-stopping-p sidebar) t)
                  (sb-thread:condition-broadcast (world-sidebar-condition-variable sidebar))
                  (world-sidebar-gatherer sidebar))))
    (when thread
      (sb-thread:join-thread thread :default nil))
    (with-lock-held ((world-sidebar-lock sidebar))
      (when (eq thread (world-sidebar-gatherer sidebar))
        (setf (world-sidebar-gatherer sidebar) nil
              (world-sidebar-connected-p sidebar) nil
              (world-sidebar-observation sidebar) nil
              (world-sidebar-projection-pending-p sidebar) nil
              (world-sidebar-prepared sidebar) nil
              (world-sidebar-inputs sidebar) nil
              (world-sidebar-index sidebar) nil
              (world-sidebar-result sidebar) #()
              (world-sidebar-result-lines sidebar) 0
              (world-sidebar-rendered sidebar) nil
              (world-sidebar-actions sidebar) #()))))
  nil)

(-> world-sidebar-invalidate (world-sidebar list) null)
(defun world-sidebar-invalidate (sidebar domains)
  "Request a refresh of SIDEBAR. NIL DOMAINS starts a new connection epoch and requests a full read."
  (with-lock-held ((world-sidebar-lock sidebar))
    (when (null domains)
      (incf (world-sidebar-connection-epoch sidebar))
      (setf (world-sidebar-connected-p sidebar) t
            (world-sidebar-full-p sidebar) t
            (world-sidebar-projection-pending-p sidebar) nil
            (world-sidebar-prepared sidebar) nil))
    (setf (world-sidebar-dirty-p sidebar) t)
    (sb-thread:condition-broadcast (world-sidebar-condition-variable sidebar)))
  nil)

(-> world-sidebar-disconnected (world-sidebar) null)
(defun world-sidebar-disconnected (sidebar)
  "Retain the last complete rows, mark live status unknown and await a connection."
  (with-lock-held ((world-sidebar-lock sidebar))
    (incf (world-sidebar-connection-epoch sidebar))
    (setf (world-sidebar-connected-p sidebar) nil
          (world-sidebar-observation sidebar)
          (list (first (world-sidebar-observation sidebar)) nil "runtime-unavailable")
          (world-sidebar-prepared sidebar) nil
          (world-sidebar-projection-pending-p sidebar) t)
    (sb-thread:condition-broadcast (world-sidebar-condition-variable sidebar)))
  nil)

(-> world-sidebar--gather-loop (world-sidebar) null)
(defun world-sidebar--gather-loop (sidebar)
  "Read pages and prepare rows without holding the terminal lock."
  (loop with retry-epoch = nil
        do (multiple-value-bind (epoch work previous)
               (with-lock-held ((world-sidebar-lock sidebar))
                 (loop
                   (when (world-sidebar-stopping-p sidebar)
                     (return-from world-sidebar--gather-loop nil))
                   (when (world-sidebar-visible-p sidebar)
                     (let ((epoch (world-sidebar-connection-epoch sidebar)))
                       (when (shiftf (world-sidebar-projection-pending-p sidebar) nil)
                         (return (values epoch ':project nil)))
                       (when (world-sidebar-connected-p sidebar)
                         (let* ((dirty-p (shiftf (world-sidebar-dirty-p sidebar) nil))
                                (work    (cond (dirty-p
                                                ':read)
                                               ((eql epoch retry-epoch)
                                                ':retry))))
                           (when work
                             (setf retry-epoch nil)
                             (return (values epoch work (unless (world-sidebar-full-p sidebar)
                                                          (first (world-sidebar-observation sidebar))))))))))
                   (condition-wait (world-sidebar-condition-variable sidebar) (world-sidebar-lock sidebar))))
             (ecase work
               (:project
                (world-sidebar--stage sidebar epoch))
               ((:read :retry)
                (multiple-value-bind (inputs failure)
                    (handler-case (values (world-sidebar--read-catalogue sidebar epoch previous) nil)
                      (error (condition) (values nil (world-sidebar--failure-name condition))))
                  (let ((time (and inputs (funcall (world-sidebar-clock-function sidebar)))))
                    (with-lock-held ((world-sidebar-lock sidebar))
                      (when (and (eql epoch (world-sidebar-connection-epoch sidebar))
                                 (not (world-sidebar-stopping-p sidebar))
                                 (or inputs failure))
                        (when inputs (setf (world-sidebar-full-p sidebar) nil))
                        (when (and failure (eq work ':read))
                          (setf retry-epoch epoch))
                        (setf (world-sidebar-observation sidebar)
                              (list (or inputs (first (world-sidebar-observation sidebar))) time failure)
                              (world-sidebar-projection-pending-p sidebar) t))))))))))

(-> world-sidebar--failure-name (condition) string)
(defun world-sidebar--failure-name (condition)
  "Return a bounded condition class, never the failed response or its contents."
  (bounded-string (symbol-name (class-name (class-of condition))) :limit 80))

(-> world-sidebar--stage (world-sidebar (integer 0)) null)
(defun world-sidebar--stage (sidebar epoch)
  "Prepare a complete observation against a snapshot of the terminal view."
  (multiple-value-bind (view revision observation)
      (with-lock-held ((world-sidebar-lock sidebar))
        (unless (and (eql epoch (world-sidebar-connection-epoch sidebar))
                     (not (world-sidebar-stopping-p sidebar)))
          (return-from world-sidebar--stage nil))
        (values (world-sidebar--view sidebar) (world-sidebar-view-revision sidebar)
                (world-sidebar-observation sidebar)))
    (destructuring-bind (observed time failure) observation
      (let ((inputs     (if failure (list* :runtime-unknown-p t observed) observed))
            (rejected-p nil))
        (handler-case
            (let ((candidate (copy-sidebar-projection view)))
              (world-sidebar--prepare candidate inputs :prune-p (not failure))
              (setf view candidate))
          (error (condition)
            (setf rejected-p t failure (world-sidebar--failure-name condition))
            (let ((candidate (copy-sidebar-projection view)))
              (handler-case
                  (progn
                    (world-sidebar--prepare candidate (list* :runtime-unknown-p t (sidebar-projection-inputs view)))
                    (setf view candidate))
                (error () nil)))))
        (setf (sidebar-projection-time view) time
              (sidebar-projection-failure view) failure)
        (with-lock-held ((world-sidebar-lock sidebar))
          (when (and (eql epoch (world-sidebar-connection-epoch sidebar))
                     (not (world-sidebar-stopping-p sidebar)))
            (when rejected-p
              (setf (world-sidebar-full-p sidebar) t
                    (world-sidebar-observation sidebar) (list (world-sidebar-inputs sidebar) nil failure)))
            (if (eql revision (world-sidebar-view-revision sidebar))
                (setf (world-sidebar-prepared sidebar) view)
                (setf (world-sidebar-projection-pending-p sidebar) t)))))))
  nil)

(-> world-sidebar--view (world-sidebar) sidebar-projection)
(defun world-sidebar--view (sidebar)
  "Capture the current view with references to the published, read-only data."
  (make-sidebar-projection :current (world-sidebar-current sidebar) :filter (world-sidebar-filter sidebar)
                           :toggled (world-sidebar-toggled sidebar) :seen (world-sidebar-seen sidebar)
                           :mentions-seen (world-sidebar-mentions-seen sidebar) :inputs (world-sidebar-inputs sidebar)
                           :index (world-sidebar-index sidebar) :result (world-sidebar-result sidebar)
                           :lines (world-sidebar-result-lines sidebar)))

(-> world-sidebar--copy-table (hash-table) hash-table)
(defun world-sidebar--copy-table (table)
  "Return a shallow copy of TABLE."
  (let ((copy (make-hash-table :test (hash-table-test table) :size (hash-table-count table))))
    (maphash (lambda (key value) (setf (gethash key copy) value)) table)
    copy))

(-> world-sidebar--prune-view-state (sidebar-projection list) null)
(defun world-sidebar--prune-view-state (view inputs)
  "Drop counts and fold choices for channels and groups absent from a complete catalogue."
  (let ((live (make-hash-table :test #'equal)))
    (flet ((prune (table)
             (maphash (lambda (key value)
                        (declare (ignore value))
                        (unless (gethash key live) (remhash key table)))
                      table)))
      (dolist (record (getf inputs :topology))
        (case (getf record :kind)
          ((:home :channel)
           (setf (gethash (getf record :channel-id) live) t))))
      (prune (sidebar-projection-seen view))
      (prune (sidebar-projection-mentions-seen view))
      (dolist (record (getf inputs :topology))
        (when (eq (getf record :kind) ':workspace)
          (setf (gethash (getf record :key) live) t)))
      (setf (sidebar-projection-toggled view) (world-sidebar--copy-table (sidebar-projection-toggled view)))
      (prune (sidebar-projection-toggled view))))
  nil)

(-> world-sidebar--take (world-sidebar list) boolean)
(defun world-sidebar--take (sidebar inputs)
  "Reproject a local view edit using already accepted catalogue records."
  (let ((view (world-sidebar--view sidebar)))
    (world-sidebar--prepare view inputs)
    (when (shiftf (world-sidebar-prepared sidebar) nil)
      (setf (world-sidebar-projection-pending-p sidebar) t)
      (sb-thread:condition-broadcast (world-sidebar-condition-variable sidebar)))
    (world-sidebar--publish sidebar view)))

(-> world-sidebar--prepare (sidebar-projection list &key (:prune-p boolean)) null)
(defun world-sidebar--prepare (view inputs &key prune-p)
  "Project INPUTS and prepare a selection lookup only when visible rows changed."
  (let* ((old-inputs (sidebar-projection-inputs view))
         (current    (sidebar-projection-current view))
         (index      (sidebar-projection-index view))
         (topology   (and index
                          (eq (getf inputs :topology) (getf old-inputs :topology))
                          (sidebar-index-topology index))))
    (unless (and topology (equal current (sidebar-index-current index))
                 (loop for key in '(:statuses :runtime-unknown-p)
                       always (equal (getf inputs key) (getf old-inputs key))))
      (setf (sidebar-projection-seen view) (world-sidebar--copy-table (sidebar-projection-seen view))
            (sidebar-projection-mentions-seen view) (world-sidebar--copy-table (sidebar-projection-mentions-seen view)))
      (when (and prune-p (or (not topology) (getf old-inputs :runtime-unknown-p)))
        (world-sidebar--prune-view-state view inputs))
      (setf (sidebar-projection-index view)
            (world-sidebar--index view (or topology (getf inputs :projected-topology)
                                           (world-sidebar--topology inputs)) inputs)))
    (multiple-value-bind (result lines) (world-sidebar--result view (sidebar-projection-index view))
      (let ((previous (sidebar-projection-result view)))
        (unless (and (= (length result) (length previous)) (every #'sidebar-item-equal-p result previous))
          (let ((positions (make-hash-table :test #'equal :size (length result))))
            (loop for item across result for index from 0
                  do (setf (gethash (sidebar-node-key (sidebar-item-node item)) positions) index))
            (setf (sidebar-projection-positions view) positions))))
      (setf (sidebar-projection-inputs view) inputs
            (sidebar-projection-result view) result
            (sidebar-projection-lines view) lines)))
  nil)

(-> world-sidebar--publish (world-sidebar sidebar-projection) boolean)
(defun world-sidebar--publish (sidebar view)
  "Install prepared rows and preserve the current selection by key under the sidebar lock."
  (let ((selected (world-sidebar--item sidebar (world-sidebar-selected sidebar))))
    (setf (world-sidebar-inputs sidebar) (sidebar-projection-inputs view)
          (world-sidebar-index sidebar) (sidebar-projection-index view)
          (world-sidebar-result sidebar) (sidebar-projection-result view)
          (world-sidebar-result-lines sidebar) (sidebar-projection-lines view)
          (world-sidebar-seen sidebar) (sidebar-projection-seen view)
          (world-sidebar-mentions-seen sidebar) (sidebar-projection-mentions-seen view)
          (world-sidebar-toggled sidebar) (sidebar-projection-toggled view))
    (incf (world-sidebar-view-revision sidebar))
    (when-let ((positions (sidebar-projection-positions view)))
      (setf (world-sidebar-selected sidebar)
            (if selected (gethash (sidebar-node-key (sidebar-item-node selected)) positions 0) 0))
      (incf (world-sidebar-result-revision sidebar))
      t)))

(-> world-sidebar--toggle (world-sidebar sidebar-fold) null)
(defun world-sidebar--toggle (sidebar node)
  "Open or close NODE, retaining the choice when the terminal switches channels."
  (with-lock-held ((world-sidebar-lock sidebar))
    (setf (world-sidebar-toggled sidebar) (world-sidebar--copy-table (world-sidebar-toggled sidebar)))
    (setf (gethash (second (sidebar-entry-key node)) (world-sidebar-toggled sidebar))
          (if (sidebar-fold-open-p node) ':closed ':open))
    (world-sidebar--take sidebar (world-sidebar-inputs sidebar)))
  nil)

(-> world-sidebar-set-filter (world-sidebar string) null)
(defun world-sidebar-set-filter (sidebar filter)
  "Narrow SIDEBAR to the channels FILTER matches, or show the tree again for an empty one."
  (with-lock-held ((world-sidebar-lock sidebar))
    (setf (world-sidebar-filter sidebar)
          (subseq filter 0 (min (length filter) *world-sidebar-filter-character-limit*))
          (world-sidebar-scroll-offset sidebar) 0)
    (world-sidebar--take sidebar (world-sidebar-inputs sidebar))
    (setf (world-sidebar-selected sidebar) 0))
  nil)

(-> world-sidebar-agent-name (world-sidebar string) (option string))
(defun world-sidebar-agent-name (sidebar identifier)
  "Look up the display name for the resident agent of IDENTIFIER in the catalogue."
  (loop for record in (getf (world-sidebar-inputs sidebar) :topology)
        when (and (eq (getf record :kind) ':channel) (equal (getf record :channel-id) identifier))
          return (getf record :name)))

(-> world-sidebar--topology (list) sidebar-topology)
(defun world-sidebar--topology (inputs)
  "Link the display rows from the server and index them by catalogue rank."
  (let ((home       nil)
        (workspaces nil)
        (ancestors  nil)
        (level      0)
        (ranks      nil))
    (dolist (record (getf inputs :topology))
      (let ((identifier (getf record :channel-id))
            (name       (getf record :name))
            (path       (getf record :path)))
        (case (getf record :kind)
          (:home
           (setf home (make-sidebar-node :type 'sidebar-home :key (list ':channel identifier)
                                         :arguments (list :identifier identifier))))
          (:workspace
           (let* ((key  (getf record :key))
                  (node (make-sidebar-node :type 'sidebar-workspace :key (list ':workspace key)
                                           :arguments (list :key key :name name :path path))))
             (push node workspaces)
             (setf ancestors (list node) level 0)))
          (:channel
           (let* ((depth (getf record :depth))
                  (title (getf record :title))
                  (node  (make-sidebar-node
                          :key (list ':channel identifier) :depth depth
                          :fields    (list name (getf record :display-id) title path)
                          :arguments (list :identifier identifier :parent (getf record :parent)
                                           :name name :title title :path path :depth 0))))
             (loop while (> level depth) do (pop ancestors) (decf level))
             (unless (and ancestors (= level depth))
               (error 'autolith-error :message "Invalid catalogue display depth."))
             (push node (sidebar-node-children (first ancestors)))
             (push node ancestors)
             (incf level)
             (push (cons (getf record :rank) node) ranks))))))
    (setf workspaces (nreverse workspaces))
    (when home
      (setf (sidebar-node-children home) (reverse workspaces)))
    (labels ((finish (node)
               "Restore preorder and count the descendant channels of NODE."
               (setf (sidebar-node-children node) (nreverse (sidebar-node-children node))
                     (sidebar-node-nested node)
                     (loop for child in (sidebar-node-children node)
                           sum (+ (finish child) (if (eq (sidebar-node-type child) 'sidebar-channel) 1 0))))))
      (if home
          (finish home)
          (mapc #'finish workspaces)))
    (make-sidebar-topology :home home :workspaces workspaces
                           :channels (mapcar #'rest (sort ranks #'< :key #'first)))))

(-> world-sidebar--index (sidebar-projection sidebar-topology list) sidebar-index)
(defun world-sidebar--index (view topology inputs)
  "Project runtime state onto fresh nodes and sum unread counts for all descendants."
  (let ((current       (sidebar-projection-current view))
        (unknown-p     (getf inputs :runtime-unknown-p))
        (status-by-id  (make-hash-table :test #'equal))
        (pending-by-id (make-hash-table :test #'equal))
        (projected     (make-hash-table :test #'eq)))
    (loop for status in (getf inputs :statuses)
          for identifier = (getf status :channel-id)
          do (setf (gethash identifier pending-by-id) (getf status :pending 0)
                   (gethash identifier status-by-id) status))
    (labels ((channel-node (source)
               "Project SOURCE and update unread baselines, including those of folded channels."
               (let* ((node       (copy-sidebar-node source))
                      (identifier (second (sidebar-node-key source)))
                      (status     (gethash identifier status-by-id))
                      (current-p  (equal identifier current)))
                 (setf (sidebar-node-arguments node)
                       (append (sidebar-node-arguments source)
                               (list :state                (cond (unknown-p
                                                                  ':unknown)
                                                                 ((keywordp (getf status :state))
                                                                  (getf status :state))
                                                                 (t
                                                                  ':absent))
                                     :waiting-for-jobs-p   (and (not unknown-p) (getf status :waiting-for-input-p)
                                                                (getf status :waiting-for-jobs-p) t)
                                     :waiting-for-agents-p (and (not unknown-p) (getf status :waiting-for-input-p)
                                                                 (getf status :waiting-for-agents-p) t)
                                     :attached-p           (and (not unknown-p) (getf status :terminal-attached-p) t)
                                     :current-p            current-p
                                      :unread              (world-sidebar--unread (sidebar-projection-seen view) identifier
                                                                                 :count       (getf status :message-count)
                                                                                 :caught-up-p current-p)
                                      :mentions            (world-sidebar--unread (sidebar-projection-mentions-seen view) identifier
                                                                                 :count       (getf status :mention-count)
                                                                                 :caught-up-p current-p)
                                     :pending              (gethash identifier pending-by-id 0))))
                 (setf (gethash source projected) node)))

             (nest (node children)
               "Set the children of NODE and sum their unread and mention counts."
               (setf (sidebar-node-children node) children)
               (dolist (child children node)
                 (let ((arguments (sidebar-node-arguments child)))
                   (incf (sidebar-node-hidden-unread node)
                         (+ (sidebar-node-hidden-unread child) (getf arguments :unread 0)))
                   (incf (sidebar-node-hidden-mentions node)
                         (+ (sidebar-node-hidden-mentions child) (getf arguments :mentions 0)))
                   (when (or (getf arguments :current-p) (sidebar-node-contains-current-p child))
                     (setf (sidebar-node-contains-current-p node) t)))))

             (tree-node (source)
               "Project SOURCE and the nodes below it."
               (nest (or (gethash source projected) (copy-sidebar-node source))
                     (mapcar #'tree-node (sidebar-node-children source)))))
      (let* ((ranked     (mapcar #'channel-node (sidebar-topology-channels topology)))
             (workspaces (mapcar #'tree-node (sidebar-topology-workspaces topology)))
             (first      (find-if #'sidebar-node-contains-current-p workspaces))
             (roots      (if first (cons first (remove first workspaces)) workspaces)))
        (when-let ((source (sidebar-topology-home topology)))
          (let* ((node       (copy-sidebar-node source))
                 (identifier (second (sidebar-node-key source))))
            (setf (sidebar-node-arguments node)
                  (list :identifier identifier :current-p (equal identifier current)
                        :unread (gethash identifier pending-by-id 0))
                  roots (list (nest node roots)))))
        (make-sidebar-index :topology topology :current current :channels ranked :roots roots)))))

(-> world-sidebar--result (sidebar-projection sidebar-index) (values vector (integer 0)))
(defun world-sidebar--result (view index)
  "Project INDEX into lightweight entries for navigation; return them and their total line count."
  (let* ((filter     (sidebar-projection-filter view))
         (filtered-p (plusp (length filter)))
         (line       0)
         (items      (make-array 0 :adjustable t :fill-pointer 0)))
    (labels ((emit (node open-p)
               "Record NODE's line and height without materializing its row object."
               (let* ((arguments (sidebar-node-arguments node))
                      (height    (if (and (eq (sidebar-node-type node) 'sidebar-channel)
                                          (or filtered-p (and (getf arguments :name) (getf arguments :title))))
                                     2
                                     1)))
                 (vector-push-extend (make-sidebar-item :node node :line line :height height
                                                        :open-p open-p :filtered-p filtered-p)
                                     items)
                 (incf line height)))

             (visit (node first-group-p)
               "Emit NODE and descend only into the requested branches."
               (let* ((children (sidebar-node-children node))
                      (open-p   (and children
                                     (ecase (gethash (second (sidebar-node-key node))
                                                     (sidebar-projection-toggled view) ':default)
                                       (:open
                                        t)
                                       (:closed
                                        nil)
                                       (:default
                                        (ecase (sidebar-node-type node)
                                          (sidebar-home
                                           t)
                                          (sidebar-workspace
                                           first-group-p)
                                          (sidebar-channel
                                           (sidebar-node-contains-current-p node))))))))
                 (emit node open-p)
                 (when open-p
                   (loop for child in children
                         for first-p = t then nil
                         do (visit child first-p))))))
      (if filtered-p
          (dolist (node (sito:rank filter (sidebar-index-channels index) :key #'sidebar-node-fields))
            (emit node nil))
          (loop for root in (sidebar-index-roots index)
                for first-p = t then nil
                do (visit root first-p))))
    (values items line)))

(-> world-sidebar--read-catalogue (world-sidebar (integer 0) list) list)
(defun world-sidebar--read-catalogue (sidebar epoch previous)
  "Read one catalogue, restarting from full pages if a continuation expires."
  (let ((offset            0)
        (revision          (getf previous :revision))
        (topology-revision (getf previous :topology-revision))
        (status-only-p     (not (null previous)))
        (topology          nil)
        (statuses          nil)
        (restarted-p       nil))
    (loop
      (unless (with-lock-held ((world-sidebar-lock sidebar))
                (and (eql epoch (world-sidebar-connection-epoch sidebar))
                     (not (world-sidebar-stopping-p sidebar))))
        (return nil))
      (let* ((reply   (funcall (world-sidebar-request-function sidebar) ':catalogue
                               (list :revision revision :topology-revision topology-revision
                                     :offset offset :status-only-p status-only-p)))
             (kind    (getf reply :kind))
             (next    (getf reply :next-offset))
             (records (getf reply :records)))
        (unless (and (member kind '(:full :status))
                     (typep (getf reply :revision) '(integer 1))
                     (typep (getf reply :topology-revision) '(integer 1))
                     (eql offset (getf reply :offset))
                     (or (null next) (and records (eql next (+ offset (length records))))))
          (error 'autolith-error :message "Invalid catalogue page."))
        (cond
          ((getf reply :stale-p)
           (unless (and (plusp offset) (not (eql revision (getf reply :revision)))
                        (not (or next records (getf reply :unchanged-p))))
             (error 'autolith-error :message "Invalid stale catalogue page."))
           (when restarted-p
             (error 'autolith-error :message "Catalogue changed twice before the read completed."))
           (setf restarted-p t)
           (setf offset 0 revision nil topology-revision nil status-only-p nil topology nil statuses nil))
          ((getf reply :unchanged-p)
           (unless (and (zerop offset) previous (not (or next records))
                        (eql revision (getf reply :revision))
                        (eql topology-revision (getf reply :topology-revision)))
             (error 'autolith-error :message "Invalid unchanged catalogue page."))
           (return previous))
          (t
           (unless (or (zerop offset)
                       (and (eql revision (getf reply :revision))
                            (eql topology-revision (getf reply :topology-revision))
                            (eq kind (if status-only-p ':status ':full))))
             (error 'autolith-error :message "Inconsistent catalogue page."))
           (when (and (eq kind ':status)
                      (not (and status-only-p previous
                                (eql topology-revision (getf reply :topology-revision)))))
             (error 'autolith-error :message "Status page has no matching catalogue topology."))
           (setf revision (getf reply :revision)
                 topology-revision (getf reply :topology-revision)
                 status-only-p (eq kind ':status))
           (dolist (record records)
             (let ((record-kind (getf record :kind)))
               (when (and status-only-p (not (eq record-kind ':status)))
                 (error 'autolith-error :message "Topology record in a catalogue status page."))
               (unless (world-sidebar--record-fields-p record-kind record)
                 (error 'autolith-error :message "Invalid catalogue row fields."))
               (ecase record-kind
                 ((:home :workspace :channel)
                  (push record topology))
                 (:status
                  (push record statuses))
                 (:participant
                  nil))))
           (unless next
             (return (let ((inputs (list :revision revision :topology-revision topology-revision
                                         :topology (if status-only-p (getf previous :topology) (nreverse topology))
                                         :statuses (nreverse statuses))))
                       (setf (getf inputs :projected-topology)
                             (if status-only-p (getf previous :projected-topology) (world-sidebar--topology inputs)))
                       inputs)))
           (setf offset next)))))))

(-> world-sidebar--record-fields-p (t list) boolean)
(defun world-sidebar--record-fields-p (kind record)
  "Return whether the fields in RECORD can be used to project and render a sidebar row."
  (case kind
    (:home
     (stringp (getf record :channel-id)))
    (:workspace
     (every (lambda (key) (stringp (getf record key))) '(:key :name :path)))
    (:channel
     (and (every (lambda (key) (stringp (getf record key))) '(:channel-id :display-id :path))
          (every (lambda (key) (typep (getf record key) '(option string))) '(:parent :name :title))
          (every (lambda (key) (typep (getf record key) '(integer 0))) '(:depth :rank))))
    (:status
     (and (stringp (getf record :channel-id))
          (typep (getf record :state) '(option keyword))
          (typep (getf record :pending 0) '(integer 0))
          (every (lambda (key) (typep (getf record key) '(option (integer 0))))
                 '(:message-count :mention-count))))
    (:participant
     t)))

(-> world-sidebar--unread
    (hash-table string &key (:count (option integer)) (:caught-up-p boolean))
    (integer 0))
(defun world-sidebar--unread (baselines identifier &key count caught-up-p)
  "Return how far COUNT of channel IDENTIFIER rose above its baseline in BASELINES.

A channel seen for the first time starts caught up, and so does one that is
CAUGHT-UP-P because this client looks at it. Without a COUNT nothing is known."
  (cond
    ((null count)
     0)
    (t
     (when (or caught-up-p (null (gethash identifier baselines)))
       (setf (gethash identifier baselines) count))
     (max 0 (- count (gethash identifier baselines))))))


;;;; -- Panel Lifecycle --

(defmethod screen-panel-set-visible ((panel world-sidebar) visible-p)
  "Resume gathering while visible and request fresh rows after a failed observation."
  (with-lock-held ((world-sidebar-lock panel))
    (unless (eq visible-p (world-sidebar-visible-p panel))
      (setf (world-sidebar-visible-p panel) visible-p)
      (when visible-p
        (when (and (world-sidebar-connected-p panel) (third (world-sidebar-observation panel)))
          (setf (world-sidebar-dirty-p panel) t))
        (sb-thread:condition-broadcast (world-sidebar-condition-variable panel)))))
  nil)

(defmethod screen-panel-refresh ((panel world-sidebar))
  "Publish prepared rows without waiting for the worker."
  (with-lock-held ((world-sidebar-lock panel))
    (when (and (world-sidebar-visible-p panel) (not (world-sidebar-stopping-p panel)))
      (when-let ((view (shiftf (world-sidebar-prepared panel) nil)))
        (if (equal (sidebar-projection-current view) (world-sidebar-current panel))
            (let* ((failure   (sidebar-projection-failure view))
                   (changed-p (not (equal failure (world-sidebar-failure panel)))))
              (setf (world-sidebar-failure panel) failure)
              (unless failure
                (setf (world-sidebar-last-success-at panel) (sidebar-projection-time view)))
              (return-from screen-panel-refresh (or (world-sidebar--publish panel view) changed-p)))
            (progn
              (setf (world-sidebar-projection-pending-p panel) t)
              (sb-thread:condition-broadcast (world-sidebar-condition-variable panel)))))
      (when-let ((index (world-sidebar-index panel)))
        (unless (equal (sidebar-index-current index) (world-sidebar-current panel))
          (world-sidebar--take panel (world-sidebar-inputs panel)))))))


;;;; -- Row Inspection --

(defmethod sidebar-entry-current-p ((entry sidebar-workspace))
  "A workspace is never the channel a terminal shows."
  (declare (ignore entry))
  nil)

(defgeneric sidebar-entry-level (entry)
  (:documentation "Return how deep ENTRY sits in the tree, the home channel at its root."))

(defmethod sidebar-entry-level ((entry sidebar-home))
  "The home channel is the root."
  (declare (ignore entry))
  0)

(defmethod sidebar-entry-level ((entry sidebar-workspace))
  "A workspace nests below the home channel."
  (declare (ignore entry))
  1)

(defmethod sidebar-entry-level ((entry sidebar-channel))
  "A channel nests below its workspace, deeper for each parent channel."
  (+ 2 (sidebar-channel-depth entry)))
