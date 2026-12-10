(in-package #:autolith)

;;;; -- World Sidebar --

;;; The side panel a terminal client shows beside its channel: the person's
;;; home channel first, with the messages waiting there unread, then every
;;; other channel beneath it, grouped by workspace, with what runs there, who
;;; is attached, and what arrived since this client last looked. Channel unread
;;; and mention baselines are client-local and start at the current counts.
;;; A started sidebar subscribes to world changes and gathers on its own thread.
;;; The terminal takes the latest result without filesystem or endpoint reads.

(defparameter *world-sidebar-share* 22/100
  "The share of the terminal's columns the sidebar takes left of the channel.")

(defparameter *world-sidebar-minimum-width* 24
  "The fewest columns the sidebar takes beside the channel.")

(defparameter *world-sidebar-minimum-columns* 90
  "The minimum transcript width beside the sidebar; below it Ctrl-S opens a fullscreen drawer.")

(defparameter *world-sidebar-filter-character-limit* 64
  "The most characters the sidebar's filter keeps.")

(defparameter *world-sidebar-repository-seconds* 30
  "How long the sidebar trusts what Git said about a workspace before asking again.")

(defparameter *world-sidebar-refresh-seconds* 1
  "The retry delay after a failed subscription, and the unstarted panel's explicit observation interval.")

(defclass world-sidebar ()
  ((configuration
    :initarg       :configuration
    :reader        world-sidebar-configuration
    :type          configuration
    :documentation "The configuration whose world and server the sidebar shows.")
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
    :reader        world-sidebar-toggled
    :type          hash-table
    :documentation "The tree nodes the person opened or closed, as :OPEN or :CLOSED, workspaces by path and channels by identifier.")
   (pathnames
    :initform      (make-hash-table :test #'equal)
    :reader        world-sidebar-pathnames
    :type          hash-table
    :documentation "Active storage identities cached by the shared conversation locator.")
   (repository-memo
    :initform      nil
    :accessor      world-sidebar-repository-memo
    :type          list
    :documentation "The observation time, saved channel identities and Git memo, as (TIME IDENTITIES MEMO), or NIL.")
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
    :reader        world-sidebar-seen
    :type          hash-table
    :documentation "Message counts by channel as of this client's last look, the unread baselines.")
   (mentions-seen
    :initform      (make-hash-table :test #'equal)
    :reader        world-sidebar-mentions-seen
    :type          hash-table
    :documentation "Mention counts by channel as of this client's last look.")
   (refreshed-at
    :initform      nil
    :accessor      world-sidebar-refreshed-at
    :type          (option real)
    :documentation "The internal real time of the last refresh, or NIL before the first.")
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
   (connection
    :initform nil :accessor world-sidebar-connection :type (option world-terminal-client-connection)
    :documentation "The world's read-only notification subscription, owned by the gathering thread.")
   (connection-closed-p
    :initform t :accessor world-sidebar-connection-closed-p :type boolean
    :documentation "Whether the feed reader reported disconnection.")
   (dirty-domains
    :initform *world-change-domains* :accessor world-sidebar-dirty-domains :type list
    :documentation "Domains not yet gathered; bursts coalesce under LOCK.")
   (feed-revision
    :initform nil :accessor world-sidebar-feed-revision :type (option integer)
    :documentation "The latest revision received on the current subscription.")
   (gatherer
    :initform      nil
    :accessor      world-sidebar-gatherer
    :type          t
    :documentation "The thread gathering entries, or NIL when the panel gathers as it refreshes.")
   (observation
    :initform nil :accessor world-sidebar-observation :type list
    :documentation "The latest (INPUTS TIME FAILURE), retained under LOCK for partial refreshes.")
   (observation-pending-p
    :initform nil :accessor world-sidebar-observation-pending-p :type boolean
    :documentation "Whether the terminal has yet to accept OBSERVATION.")
   (stopping-p
    :initform      nil
    :accessor      world-sidebar-stopping-p
    :type          boolean
    :documentation "Whether the gatherer was asked to stop."))
  (:documentation "A client's view of the world's channels beside its own."))

(-> world-sidebar-create (configuration &key (:clock-function function)) world-sidebar)
(defun world-sidebar-create (configuration &key (clock-function #'get-internal-real-time))
  "Return a sidebar of CONFIGURATION's world, timed by CLOCK-FUNCTION."
  (make-instance 'world-sidebar :configuration configuration :clock-function clock-function))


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
  "Stop SIDEBAR's gathering thread and wait for it; the panel gathers itself again afterwards."
  (multiple-value-bind (thread connection)
      (with-lock-held ((world-sidebar-lock sidebar))
        (when-let ((thread (world-sidebar-gatherer sidebar)))
          (setf (world-sidebar-stopping-p sidebar) t
                (world-sidebar-connection-closed-p sidebar) t)
          (sb-thread:condition-broadcast (world-sidebar-condition-variable sidebar))
          (values thread (shiftf (world-sidebar-connection sidebar) nil))))
    (when thread
      (when connection
        (world-terminal-client-close connection))
      (sb-thread:join-thread thread :default nil))
    (with-lock-held ((world-sidebar-lock sidebar))
      (when (eq thread (world-sidebar-gatherer sidebar))
        (setf (world-sidebar-gatherer sidebar) nil
              (world-sidebar-observation sidebar) nil
              (world-sidebar-observation-pending-p sidebar) nil
              (world-sidebar-inputs sidebar) nil
              (world-sidebar-index sidebar) nil
              (world-sidebar-result sidebar) #()
              (world-sidebar-result-lines sidebar) 0
              (world-sidebar-rendered sidebar) nil
              (world-sidebar-actions sidebar) #()
              (world-sidebar-refreshed-at sidebar) nil))))
  nil)

(-> world-sidebar--invalidate (world-sidebar list) null)
(defun world-sidebar--invalidate (sidebar event)
  "Coalesce change domains, treating disconnection, missing revisions and gaps as full invalidations."
  (when (member (first event) '(:world-changed :closed))
    (with-lock-held ((world-sidebar-lock sidebar))
      (let* ((closed-p (eq (first event) ':closed))
             (revision (getf (rest event) :revision))
             (previous (world-sidebar-feed-revision sidebar))
             (domains  (if (and (not closed-p) (typep revision '(integer 0)) previous (= revision (1+ previous)))
                           (world-change-domains (getf (rest event) :domains))
                           *world-change-domains*)))
        (setf (world-sidebar-feed-revision sidebar) (if (typep revision '(integer 0)) revision)
              (world-sidebar-dirty-domains sidebar) (union domains (world-sidebar-dirty-domains sidebar)))
        (when closed-p
          (setf (world-sidebar-connection-closed-p sidebar) t)))
      (sb-thread:condition-broadcast (world-sidebar-condition-variable sidebar))))
  nil)

(-> world-sidebar--close-feed (world-sidebar) null)
(defun world-sidebar--close-feed (sidebar)
  "Close SIDEBAR's subscription outside its state lock and reap the reader."
  (when-let ((connection (with-lock-held ((world-sidebar-lock sidebar))
                          (setf (world-sidebar-connection-closed-p sidebar) t)
                          (shiftf (world-sidebar-connection sidebar) nil))))
    (world-terminal-client-close connection))
  nil)

(-> world-sidebar--connect (world-sidebar) null)
(defun world-sidebar--connect (sidebar)
  "Subscribe before gathering, so a concurrent change requests another observation."
  (world-sidebar--close-feed sidebar)
  (let ((entry (or (world-client-entry (world-sidebar-configuration sidebar))
                   (error 'world-terminal-error :operation ':watch-world
                          :message                         "The world notification endpoint is unavailable."))))
    (world-terminal-client-connect
     entry :name "world sidebar" :operation ':watch-world :approves-p nil
     :cancelled-p    (lambda () (world-sidebar-stopping-p sidebar))
     :initialize-function
     (lambda (connection)
       (with-lock-held ((world-sidebar-lock sidebar))
         (let ((revision (getf (rest (world-terminal-client-connection-attached connection)) :revision)))
           (setf (world-sidebar-connection sidebar) connection
                 (world-sidebar-connection-closed-p sidebar) nil
                 (world-sidebar-feed-revision sidebar) (if (typep revision '(integer 0)) revision)
                 (world-sidebar-dirty-domains sidebar) *world-change-domains*))))
     :event-function (lambda (event) (world-sidebar--invalidate sidebar event))))
  nil)

(-> world-sidebar--gather-loop (world-sidebar) null)
(defun world-sidebar--gather-loop (sidebar)
  "Gather once after subscription and after coalesced changes; retry a failed connection."
  (unwind-protect
       (loop
         (when (world-sidebar-stopping-p sidebar)
           (return))
         (handler-case
             (progn
               (when (world-sidebar-connection-closed-p sidebar)
                 (world-sidebar--connect sidebar))
               (multiple-value-bind (domains previous)
                   (with-lock-held ((world-sidebar-lock sidebar))
                     (loop until (or (world-sidebar-stopping-p sidebar)
                                     (world-sidebar-connection-closed-p sidebar)
                                     (and (world-sidebar-visible-p sidebar) (world-sidebar-dirty-domains sidebar)))
                           do (condition-wait (world-sidebar-condition-variable sidebar) (world-sidebar-lock sidebar)))
                     (when (world-sidebar-stopping-p sidebar)
                       (return))
                     (when (world-sidebar-connection-closed-p sidebar)
                       (error 'world-terminal-error :operation ':watch-world
                                                    :message   "The world notification subscription disconnected."))
                     (values (shiftf (world-sidebar-dirty-domains sidebar) nil)
                             (first (world-sidebar-observation sidebar))))
                 (let ((inputs (world-sidebar--gather sidebar :domains domains :previous previous))
                       (time   (funcall (world-sidebar-clock-function sidebar))))
                   (with-lock-held ((world-sidebar-lock sidebar))
                     (setf (world-sidebar-observation sidebar) (list inputs time nil)
                           (world-sidebar-observation-pending-p sidebar) t)))))
           (error (condition)
             (world-sidebar--close-feed sidebar)
             (with-lock-held ((world-sidebar-lock sidebar))
               (destructuring-bind (&optional inputs time failure) (world-sidebar-observation sidebar)
                 (declare (ignore failure))
                 (setf (world-sidebar-observation sidebar)
                       (list inputs time (world-sidebar--failure-name condition))
                       (world-sidebar-observation-pending-p sidebar) t))
               (unless (world-sidebar-stopping-p sidebar)
                 (condition-wait (world-sidebar-condition-variable sidebar)
                                 (world-sidebar-lock sidebar) :timeout *world-sidebar-refresh-seconds*))))))
    (world-sidebar--close-feed sidebar))
  nil)

(-> world-sidebar--failure-name (condition) string)
(defun world-sidebar--failure-name (condition)
  "Return a bounded condition class, never the failed response or its contents."
  (bounded-string (symbol-name (class-name (class-of condition))) :limit 80))

(-> world-sidebar--mark-stale (world-sidebar &optional (option string) list) boolean)
(defun world-sidebar--mark-stale (sidebar &optional failure (observed (world-sidebar-inputs sidebar)))
  "Show the latest durable rows and keep selection while marking runtime observations unknown."
  (let* ((inputs    (copy-list observed))
         (changed-p (not (getf (world-sidebar-inputs sidebar) :runtime-unknown-p))))
    (setf (getf inputs :runtime-unknown-p) t
          (world-sidebar-failure sidebar) (or failure "runtime-unavailable"))
    (or (world-sidebar--take sidebar inputs) changed-p)))

(-> world-sidebar--accept (world-sidebar list &optional (option real)) boolean)
(defun world-sidebar--accept (sidebar inputs &optional observed-at)
  "Accept gathered INPUTS with their observation time, independently of local tree clicks."
  (let ((changed-p (not (eql (getf (world-sidebar-inputs sidebar) :runtime-unknown-p)
                             (getf inputs :runtime-unknown-p)))))
    (if (getf inputs :runtime-unknown-p)
        (setf (world-sidebar-failure sidebar) "runtime-unavailable")
        (setf (world-sidebar-last-success-at sidebar)
              (or observed-at (funcall (world-sidebar-clock-function sidebar)))
              (world-sidebar-failure sidebar) nil))
    (let ((previous (world-sidebar-inputs sidebar)))
      (when (and (not (getf inputs :runtime-unknown-p))
                 (or (getf previous :runtime-unknown-p)
                     (not (eq (getf inputs :channels) (getf previous :channels)))
                     (not (eq (getf inputs :groups) (getf previous :groups)))
                     (not (eq (getf inputs :inbox) (getf previous :inbox)))))
        (world-sidebar--prune-view-state sidebar inputs)))
    (or (world-sidebar--take sidebar inputs) changed-p)))

(-> world-sidebar--prune-view-state (world-sidebar list) null)
(defun world-sidebar--prune-view-state (sidebar inputs)
  "Drop counts and fold choices for channels and groups absent from a complete catalogue."
  (let ((live (make-hash-table :test #'equal)))
    (flet ((prune (table)
             (maphash (lambda (key value)
                        (declare (ignore value))
                        (unless (gethash key live) (remhash key table)))
                      table)))
      (dolist (channel (getf inputs :channels))
        (setf (gethash (channel-identifier channel) live) t))
      (when (getf inputs :inbox)
        (setf (gethash (channel-identifier (getf inputs :inbox)) live) t))
      (prune (world-sidebar-seen sidebar))
      (prune (world-sidebar-mentions-seen sidebar))
      (dolist (group (getf inputs :groups))
        (setf (gethash (world-repository-group-key group) live) t))
      (prune (world-sidebar-toggled sidebar))))
  nil)

(-> world-sidebar--take (world-sidebar list) boolean)
(defun world-sidebar--take (sidebar inputs)
  "Publish INPUTS and the corresponding result, preserving selection by key.

The caller holds the sidebar lock when the gatherer is active."
  (let* ((previous (world-sidebar-result sidebar))
         (selected (world-sidebar--item sidebar (world-sidebar-selected sidebar)))
         (current  (world-sidebar-current sidebar))
         (index    (world-sidebar-index sidebar)))
    (let* ((old-inputs (world-sidebar-inputs sidebar))
           (topology   (and index
                            (loop for key in '(:inbox :channels :groups :names)
                                  always (eq (getf inputs key) (getf old-inputs key)))
                            (sidebar-index-topology index))))
      (unless (and topology (equal current (sidebar-index-current index))
                   (loop for key in '(:statuses :pending :runtime-unknown-p)
                         always (equal (getf inputs key) (getf old-inputs key))))
        (setf index (world-sidebar--index sidebar (or topology (world-sidebar--topology inputs)) inputs))))
    (multiple-value-bind (result lines) (world-sidebar--result sidebar index)
      (setf (world-sidebar-inputs sidebar) inputs
            (world-sidebar-index sidebar) index
            (world-sidebar-result sidebar) result
            (world-sidebar-result-lines sidebar) lines)
      (unless (and (= (length result) (length previous))
                   (every #'sidebar-item-equal-p result previous))
        (setf (world-sidebar-selected sidebar)
              (or (and selected
                       (position (sidebar-node-key (sidebar-item-node selected)) result
                                 :test #'equal
                                 :key  (lambda (item) (sidebar-node-key (sidebar-item-node item)))))
                  0))
        (incf (world-sidebar-result-revision sidebar))
        t))))

(-> world-sidebar--toggle (world-sidebar sidebar-fold) null)
(defun world-sidebar--toggle (sidebar node)
  "Open or close NODE, retaining the choice when the terminal switches channels."
  (with-lock-held ((world-sidebar-lock sidebar))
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

(-> world-sidebar-tree (world-sidebar) list)
(defun world-sidebar-tree (sidebar)
  "Materialize SIDEBAR's complete gathered tree, including descendants of closed nodes."
  (with-lock-held ((world-sidebar-lock sidebar))
    (when-let ((index (world-sidebar-index sidebar)))
      (let ((result (world-sidebar--result sidebar index :include-closed-p t)))
        (map 'list #'sidebar-item-entry result)))))

(-> world-sidebar-entries (world-sidebar) list)
(defun world-sidebar-entries (sidebar)
  "Materialize all entries in the current filter or fold result for inspection."
  (map 'list #'sidebar-item-entry (world-sidebar-result sidebar)))

(-> world-sidebar-agent-name (world-sidebar string) (option string))
(defun world-sidebar-agent-name (sidebar identifier)
  "Return the resident agent's display name for IDENTIFIER, when known.

Use the sidebar's catalogue first. A command may open a channel the sidebar
has not seen yet; check the durable world in that case."
  (or (rest (assoc identifier (getf (world-sidebar-inputs sidebar) :names) :test #'equal))
      (handler-case
          (rest (assoc identifier
                       (world-sidebar--names (world-load (world-sidebar-configuration sidebar)))
                       :test #'equal))
        (autolith-error ()
          nil))))

(-> world-sidebar--topology (list) sidebar-topology)
(defun world-sidebar--topology (inputs)
  "Index catalogue order and workspace trees without runtime state."
  (destructuring-bind (&key inbox channels groups names &allow-other-keys) inputs
    (let ((by-id      (make-hash-table :test #'equal))
          (name-by-id (make-hash-table :test #'equal)))
      (loop for (identifier . name) in names
            do (setf (gethash identifier name-by-id) name))
      (labels ((channel-node (channel)
                 "Index the display fields of CHANNEL."
                 (let* ((identifier (channel-identifier channel))
                        (name       (gethash identifier name-by-id))
                        (title      (channel-title channel))
                        (path       (world-sidebar--short-path (channel-workspace channel))))
                   (setf (gethash identifier by-id)
                         (make-sidebar-node
                          :key       (list ':channel identifier)
                          :fields    (list name (conversation-identifier-display identifier) title path)
                          :arguments (list :identifier identifier :parent (channel-parent channel)
                                           :name name :title title :path path :depth 0)))))

               (nest (node children)
                 "Set the children and count the descendant channels of NODE."
                 (setf (sidebar-node-children node) children
                       (sidebar-node-nested node)
                       (loop for child in children
                             sum (+ (sidebar-node-nested child)
                                    (if (eq (sidebar-node-type child) 'sidebar-channel) 1 0))))
                 node)

               (tree-node (tree depth)
                 "Link the indexed nodes in TREE and assign their tree depths."
                 (let ((node (gethash (channel-identifier (first tree)) by-id)))
                   (setf (sidebar-node-depth node) depth)
                   (nest node (loop for child in (rest tree) collect (tree-node child (1+ depth))))))

               (group-node (group)
                 "Index the workspace heading and channel trees of GROUP."
                 (let* ((directory (world-repository-group-directory group))
                        (key       (world-repository-group-key group))
                        (node      (make-sidebar-node
                                    :type      'sidebar-workspace
                                    :key       (list ':workspace key)
                                    :arguments (list :key key :name (world-workspace-leaf directory)
                                                     :path (world-sidebar--short-path directory)))))
                   (nest node (loop for tree in (world-channel-forest (world-repository-group-channels group))
                                    collect (tree-node tree 0))))))
        (let* ((ranked     (mapcar #'channel-node channels))
               (workspaces (mapcar #'group-node (or groups (world-repository-workspace-groups channels nil))))
               (home       (when inbox
                             (let ((identifier (channel-identifier inbox)))
                               (nest (make-sidebar-node :type      'sidebar-home
                                                        :key       (list ':channel identifier)
                                                        :arguments (list :identifier identifier))
                                     workspaces)))))
          (make-sidebar-topology :channels ranked :workspaces workspaces :home home))))))

(-> world-sidebar--index (world-sidebar sidebar-topology list) sidebar-index)
(defun world-sidebar--index (sidebar topology inputs)
  "Project runtime state onto fresh nodes and sum unread counts for all descendants."
  (let ((current       (world-sidebar-current sidebar))
        (unknown-p     (getf inputs :runtime-unknown-p))
        (status-by-id  (make-hash-table :test #'equal))
        (pending-by-id (make-hash-table :test #'equal))
        (projected     (make-hash-table :test #'eq)))
    (loop for (identifier . count) in (getf inputs :pending)
          do (setf (gethash identifier pending-by-id) count))
    (unless unknown-p
      (loop for status in (getf inputs :statuses)
            for identifier = (getf status :session-id)
            when (stringp identifier)
              do (setf (gethash identifier status-by-id) status)))
    (labels ((channel-node (source)
               "Project SOURCE and update unread baselines, including those of folded channels."
               (let* ((node       (copy-sidebar-node source))
                      (identifier (second (sidebar-node-key source)))
                      (status     (gethash identifier status-by-id))
                      (current-p  (equal identifier current)))
                 (setf (sidebar-node-arguments node)
                       (append (sidebar-node-arguments source)
                               (list :state              (cond (unknown-p
                                                                ':unknown)
                                                               (status
                                                                (getf status :state))
                                                               (t
                                                                ':absent))
                                     :waiting-for-jobs-p (and (getf status :waiting-for-input-p)
                                                              (getf status :waiting-for-jobs-p) t)
                                     :attached-p         (and (getf status :terminal-attached-p) t)
                                     :current-p          current-p
                                     :unread             (world-sidebar--unread (world-sidebar-seen sidebar) identifier
                                                                                :count       (getf status :message-count)
                                                                                :caught-up-p current-p)
                                     :mentions           (world-sidebar--unread (world-sidebar-mentions-seen sidebar) identifier
                                                                                :count       (getf status :mention-count)
                                                                                :caught-up-p current-p)
                                     :pending            (gethash identifier pending-by-id 0))))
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
                        :unread (or (rest (assoc identifier (getf inputs :pending) :test #'string=)) 0))
                  roots (list (nest node roots)))))
        (make-sidebar-index :topology topology :current current :channels ranked :roots roots)))))

(-> world-sidebar--result (world-sidebar sidebar-index &key (:include-closed-p boolean))
    (values vector (integer 0)))
(defun world-sidebar--result (sidebar index &key include-closed-p)
  "Project INDEX into lightweight entries for navigation; return them and their total line count."
  (let* ((filter     (world-sidebar-filter sidebar))
         (filtered-p (and (not include-closed-p) (plusp (length filter))))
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
                                                     (world-sidebar-toggled sidebar) ':default)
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
                 (when (or open-p include-closed-p)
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

(-> world-sidebar--gather
    (world-sidebar &key (:domains list) (:previous list)) list)
(defun world-sidebar--gather (sidebar &key (domains *world-change-domains*) previous)
  "Refresh DOMAINS against the gatherer's latest observation, not the terminal's displayed rows."
  (let* ((configuration (world-sidebar-configuration sidebar))
         (complete-p    (or (null previous) (getf previous :runtime-unknown-p)))
         (catalogue-p   (or complete-p (member ':catalogue domains) (member ':history domains)))
         (inputs        (copy-list previous)))
    (when (or catalogue-p (member ':status domains))
      (multiple-value-bind (statuses known-p) (world-sidebar--statuses sidebar)
        (setf (getf inputs :statuses) statuses
              (getf inputs :runtime-unknown-p) (not known-p))))
    (when catalogue-p
      (let* ((world      (world-channel-catalogue configuration :statuses (getf inputs :statuses)))
             (channels   (world-sidebar--channels sidebar world :complete-p (not (getf inputs :runtime-unknown-p))))
             (memo       (world-sidebar--repository-memo sidebar channels))
             (groups     (world-repository-groups channels nil :memo memo))
             (remembered (handler-case (world-repository-remember configuration channels groups)
                           (autolith-error () channels))))
        (unless (eq remembered channels)
          (setf channels remembered
                groups (world-repository-groups channels nil :memo memo)))
        (setf (getf inputs :inbox) (world-inbox-channel world)
              (getf inputs :channels) channels
              (getf inputs :groups) groups
              (getf inputs :names) (world-sidebar--names world))))
    (when (or complete-p (member ':inbox domains))
      (setf (getf inputs :pending) (world-sidebar--pending configuration)))
    inputs))

(-> world-sidebar--repository-memo (world-sidebar list) list)
(defun world-sidebar--repository-memo (sidebar channels)
  "Return cached Git metadata while its age and CHANNELS' saved identities permit it.

A newly captured repository identity invalidates older Git observations before
those observations can replace the durable pair. Channel presentation order is
not part of that identity."
  (let* ((now        (funcall (world-sidebar-clock-function sidebar)))
         (identities (sort (loop for channel in channels
                                 collect (list (channel-identifier channel) (channel-workspace channel)
                                               (channel-repository-key channel)
                                               (channel-repository-directory channel)))
                           #'string< :key #'first))
         (kept       (world-sidebar-repository-memo sidebar)))
    (if (and kept
             (equal identities (second kept))
             (< (- now (first kept))
                (* *world-sidebar-repository-seconds* internal-time-units-per-second)))
        (third kept)
        (third (setf (world-sidebar-repository-memo sidebar)
                     (list now identities (world-repository-make-memo)))))))

(-> world-sidebar--names (world) list)
(defun world-sidebar--names (world)
  "Return (CHANNEL-ID . NAME) pairs naming the agent that resides in each of WORLD's channels.

An agent still called by its channel's identifier has no name worth showing."
  (loop for participant in (world-participants world)
        for residence = (participant-residence participant)
        when (and (eq (participant-kind participant) ':agent)
                  residence
                  (not (string-equal (participant-name participant)
                                     (conversation-identifier-display residence))))
          collect (cons residence (participant-name participant))))

(-> world-sidebar--channels (world-sidebar world &key (:complete-p boolean)) list)
(defun world-sidebar--channels (sidebar world &key (complete-p t))
  "Return catalogue channels except the inbox, newest history first.

A newly hosted channel without durable history sorts by its creation time."
  (let ((channels (remove-if #'channel-inbox-p (world-channels world)))
        (active   (make-hash-table :test #'equal)))
    (conversation-pathnames-for-ids (world-sidebar-configuration sidebar) (mapcar #'channel-identifier channels)
                                    :cache            (world-sidebar-pathnames sidebar)
                                    :active-pathnames active)
    ;; Only the gathering thread owns the locator cache. Its keys pair the
    ;; lookup precedence with a channel identifier.
    (when complete-p
      (maphash (lambda (key pathname)
                 (declare (ignore pathname))
                 (unless (world-channel-find world (rest key))
                   (remhash key (world-sidebar-pathnames sidebar))))
               (world-sidebar-pathnames sidebar)))
    (mapcar #'rest
            (stable-sort
             (mapcar (lambda (channel)
                       (let* ((pathname (gethash (channel-identifier channel) active))
                              (date     (and pathname (file-write-date pathname))))
                         (cons (or date (channel-created-at channel)) channel)))
                     channels)
             #'> :key #'first))))

(-> world-sidebar--statuses (world-sidebar) (values list boolean))
(defun world-sidebar--statuses (sidebar)
  "Return live statuses and whether the endpoint answered; signal query failures."
  (if-let ((entry (world-client-entry (world-sidebar-configuration sidebar))))
      (values (mapcar #'rest (getf (rest (world-terminal-query-record entry ':channels)) :channels)) t)
      (values nil nil)))

(-> world-sidebar--pending (configuration) list)
(defun world-sidebar--pending (configuration)
  "Return (CHANNEL-ID . COUNT) pairs for the channels with deliveries waiting in their inbox."
  (let ((directory (merge-pathnames "world/inbox/" (config :data-root configuration))))
    (if (uiop:directory-exists-p directory)
        (loop for pathname in (uiop:directory-files directory "*.sexp")
              for identifier = (pathname-name pathname)
              for count = (handler-case
                              (length (world-inbox-deliveries configuration identifier))
                            (autolith-error ()
                              0))
              when (plusp count)
                collect (cons identifier count))
        nil)))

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

(-> world-sidebar--short-path (string) string)
(defun world-sidebar--short-path (workspace)
  "Return WORKSPACE without its trailing slash, with the home directory as a tilde."
  (let* ((home    (namestring (user-homedir-pathname)))
         (trimmed (string-right-trim "/" workspace)))
    (if (and (> (length home) 1)
             (>= (length workspace) (length home))
             (string= home workspace :end2 (length home)))
        (concatenate 'string "~/" (string-right-trim "/" (subseq workspace (length home))))
        trimmed)))
