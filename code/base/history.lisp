(defpackage :yogi/base/history
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/base/paths
                #:data-directory)
  (:export #:history
           #:make-history
           #:history-root
           #:history-current
           #:history-outline
           #:history-size
           #:prune-history
           #:node
           #:node-path
           #:node-parent
           #:node-children
           #:node-active
           #:visit
           #:step-back
           #:step-forward
           #:jump-to
           #:can-step-back-p
           #:can-step-forward-p
           #:history-file
           #:save-history
           #:load-history)
  (:documentation "The places a user has been, kept as a tree.

Going somewhere from a place adds a child to it. Going back and then
somewhere else does not throw the way forward away, as a list would; it
adds a branch, and the old way stays in the tree. Back and forward walk
the branch that is active, and JUMP-TO makes any place the current one.

A history is saved as one s-expression in the data directory, so it can
be read, and mended, by hand."))

(in-package :yogi/base/history)


;;; Code:

(defstruct (node (:constructor make-node (path parent)) (:copier nil)
                 (:predicate nil))
  "One place in a history. PARENT is the place it was reached from, and
is NIL at the root. CHILDREN holds the places reached from here, oldest
first, and ACTIVE is the one of them that going forward leads to."
  (path "/" :type string :read-only t)
  (parent nil :read-only t)
  (children '() :type list)
  (active nil))

(defmethod print-object ((node node) stream)
  "Print NODE as its path alone, since its links run in circles."
  (print-unreadable-object (node stream :type t)
    (write-string (node-path node) stream)))

(defstruct (history (:constructor %make-history) (:copier nil))
  "A tree of places. ROOT is the first place and CURRENT the one the user
is at now."
  (root nil :read-only t)
  (current nil))

(defun make-history (path)
  "Return a history that holds the one place PATH."
  (let ((root (make-node path nil)))
    (%make-history :root root :current root)))

(defun can-step-back-p (history)
  "True when the current place of HISTORY was reached from another."
  (and (node-parent (history-current history)) t))

(defun can-step-forward-p (history)
  "True when a way forward from the current place of HISTORY is kept."
  (and (node-active (history-current history)) t))

(defun visit (history path)
  "Go to PATH from the current place of HISTORY. If a place with that
path is already a child of the current one, it is the one reached, so
going the same way twice adds nothing. Going where one already is adds
nothing either. Return HISTORY."
  (let ((here (history-current history)))
    (unless (string= path (node-path here))
      (let ((next (or (find path (node-children here)
                            :key #'node-path :test #'string=)
                      (let ((child (make-node path here)))
                        (setf (node-children here)
                              (append (node-children here) (list child)))
                        child))))
        (setf (node-active here) next
              (history-current history) next))))
  history)

(defun step-back (history)
  "Make the place the current one was reached from the current one, if
there is one. Return HISTORY."
  (let ((parent (node-parent (history-current history))))
    (when parent
      (setf (history-current history) parent)))
  history)

(defun step-forward (history)
  "Make the active child of the current place the current one, if there
is one. Return HISTORY."
  (let ((next (node-active (history-current history))))
    (when next
      (setf (history-current history) next)))
  history)

(defun top-of (node)
  "Return the root of the tree that NODE is in."
  (loop :while (node-parent node)
        :do (setf node (node-parent node)))
  node)

(defun jump-to (history node)
  "Make NODE, a place in HISTORY, the current one. The branch that leads
to it becomes the active one, so going forward from an ancestor leads
to it. Signal an error when NODE is not in HISTORY. Return HISTORY."
  (unless (eq (top-of node) (history-root history))
    (error "~S is not a place in ~S." node history))
  (loop :for child := node :then parent
        :for parent := (node-parent child)
        :while parent
        :do (setf (node-active parent) child))
  (setf (history-current history) node)
  history)

(defun history-outline (history)
  "Return the places of HISTORY as a list of (DEPTH . NODE) pairs, each
place before the ones reached from it, the oldest branch first."
  (let ((outline '()))
    (labels ((walk (node depth)
               (push (cons depth node) outline)
               (dolist (child (node-children node))
                 (walk child (1+ depth)))))
      (walk (history-root history) 0))
    (nreverse outline)))

(defun history-size (history)
  "Return how many places HISTORY holds."
  (length (history-outline history)))

(defun kept-places (history)
  "Return the places of HISTORY that pruning must leave: the current
one, the ones it was reached from, and the ones that going forward from
it leads through."
  (let ((kept '()))
    (loop :for node := (history-current history) :then (node-parent node)
          :while node
          :do (push node kept))
    (loop :for node := (node-active (history-current history))
            :then (node-active node)
          :while node
          :do (push node kept))
    kept))

(defun oldest-droppable (history kept)
  "Return the oldest place of HISTORY that nothing was reached from and
that is not one of KEPT, or NIL when there is none."
  (cdr (find-if (lambda (item)
                  (let ((node (cdr item)))
                    (and (null (node-children node))
                         (not (member node kept)))))
                (history-outline history))))

(defun drop-place (node)
  "Cut NODE, a place that nothing was reached from, off its parent. When
it was the one that going forward led to, that is now the newest of the
others, if there is one."
  (let ((parent (node-parent node)))
    (setf (node-children parent) (remove node (node-children parent)))
    (when (eq (node-active parent) node)
      (setf (node-active parent) (first (last (node-children parent)))))))

(defun prune-history (history limit)
  "Drop the oldest places of HISTORY until it holds no more than LIMIT,
which is at least 1. Only places that nothing was reached from are
dropped, so a branch is cut from its tip, and the current place, the
ones that lead to it and the way forward from it always stay; HISTORY
may then hold more than LIMIT. A place is older than another when it
comes before it in HISTORY-OUTLINE. Return HISTORY."
  (check-type limit (integer 1))
  (let ((kept (kept-places history)))
    (loop :repeat (- (history-size history) limit)
          :for victim := (oldest-droppable history kept)
          :while victim
          :do (drop-place victim)))
  history)


;;; The File

(defun history-file ()
  "Return the name of the file that holds the history."
  (concatenate 'string (data-directory) "/history.sexp"))

(defun indent (stream column)
  "Start a new line on STREAM, and move to COLUMN."
  (terpri stream)
  (loop :repeat column :do (write-char #\space stream)))

(defun write-node (node stream column)
  "Write NODE and what was reached from it to STREAM as a property list,
the first character of which is at COLUMN."
  (format stream "(:path ~S" (node-path node))
  (let ((active (position (node-active node) (node-children node))))
    (when active
      (format stream " :active ~D" active)))
  (when (node-children node)
    (indent stream (1+ column))
    (write-string ":children" stream)
    (indent stream (1+ column))
    (write-char #\( stream)
    (loop :for first := t :then nil
          :for child :in (node-children node)
          :do (unless first
                (indent stream (+ column 2)))
              (write-node child stream (+ column 2)))
    (write-char #\) stream))
  (write-char #\) stream))

(defun current-route (history)
  "Return where the current place of HISTORY is as a list of numbers:
which child to take at each place on the way down from the root."
  (let ((route '()))
    (loop :for node := (history-current history) :then parent
          :for parent := (node-parent node)
          :while parent
          :do (push (position node (node-children parent)) route))
    route))

(defun save-history (history file)
  "Write HISTORY to FILE, making the directory if need be. The old file
stays whole until the new one is complete. Return HISTORY."
  (let ((part (concatenate 'string file ".part")))
    (ensure-directories-exist (sb-ext:parse-native-namestring file))
    (with-open-file (out (sb-ext:parse-native-namestring part)
                         :direction :output :if-exists :supersede
                         :external-format :utf-8)
      (with-standard-io-syntax
        ;; Standard syntax prints base strings as arrays, which no one
        ;; wants to read or mend by hand.
        (setf *print-readably* nil)
        (format out "(:yogi-history~% :version 1")
        (format out "~% :current ~:S" (current-route history))
        (format out "~% :tree")
        (indent out 1)
        (write-node (history-root history) out 1)
        (format out ")~%")))
    (psx:rename part file))
  history)

(defun read-node (plist parent)
  "Return the node that the property list PLIST describes, with what was
reached from it, under PARENT. Signal an error if PLIST is not one."
  (let* ((path (getf plist :path))
         (node (make-node (progn (check-type path string) path) parent))
         (active (getf plist :active)))
    (setf (node-children node)
          (mapcar (lambda (child) (read-node child node))
                  (getf plist :children)))
    (when active
      (setf (node-active node) (nth active (node-children node))))
    node))

(defun read-history (data)
  "Return the history that DATA, as read from a file, describes. Signal
an error if it describes none."
  (unless (and (consp data)
               (eq (first data) :yogi-history)
               (eql (getf (rest data) :version) 1))
    (error "Not a history."))
  (let* ((root (read-node (getf (rest data) :tree) nil))
         (current (reduce (lambda (node index)
                            (or (nth index (node-children node))
                                (error "No such place.")))
                          (getf (rest data) :current)
                          :initial-value root)))
    (%make-history :root root :current current)))

(defun load-history (file)
  "Return the history saved in FILE, or NIL when there is no such file or
it holds no history, so a bad file never keeps yogi from starting."
  (handler-case
      (with-open-file (in (sb-ext:parse-native-namestring file)
                          :external-format :utf-8 :if-does-not-exist nil)
        (when in
          (read-history
           (with-standard-io-syntax
             (let ((*read-eval* nil))
               (read in))))))
    (error () nil)))
