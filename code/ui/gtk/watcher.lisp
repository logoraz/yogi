(defpackage :yogi/ui/gtk/watcher
  (:use :cl)
  (:import-from :yogi/core/process
                #:run-on-main)
  (:import-from :gtk
                #:connect)
  (:import-from :yogi/core/basket
                #:notify-basket
                #:watch-basket)
  (:import-from :yogi/core/yogit
                #:run-git
                #:yogit-basket-repository)
  (:import-from :yogi/ui/gtk/disk-watch
                #:file-base-name
                #:make-disk-watch
                #:stop-disk-watch
                #:watch-directories)
  (:export #:follow-repository
           #:follow-tree
           #:follow-mounts))

(in-package :yogi/ui/gtk/watcher)

(defparameter *settle* 300
  "How many milliseconds without a change it takes before what is mounted
is looked at again, so that a burst of changes is one look.")

(defparameter *repository-interval* 250
  "The fewest milliseconds between two looks at a repository while its
files change, as a look runs git.")

(defparameter *git-names*
  '("index" "HEAD" "ORIG_HEAD" "MERGE_HEAD" "COMMIT_EDITMSG" "packed-refs")
  "The files of the .git directory whose change matters.")

(defparameter *structure-types* '(2 3 8 9 10)
  "The kinds of events of GIO that change which files there are: deleted,
created, renamed, moved in and moved out. Only those can bring a directory
that is to be watched, or take one away.")

(defstruct (tree-watch (:constructor %make-tree-watch (root function)))
  "The watch of the repository at ROOT: the FUNCTION to call when something
changed, the DISK watch of its directories, and whether the files that there
are STRUCTURE changed, so that the directories to watch are looked for."
  root
  function
  disk
  (structure t))

(defun split-nul (text)
  "Return the pieces of TEXT that are between the NUL characters."
  (loop :for start := 0 :then (1+ end)
        :for end := (position (code-char 0) text :start start)
        :when (< start (or end (length text)))
          :collect (subseq text start end)
        :while end))

(defun watched-directories (root)
  "Return the names of the directories of the repository at ROOT that hold
a file that is not ignored, and all the directories above them, as paths
that start with ROOT, which is a directory name."
  (let ((seen (make-hash-table :test #'equal))
        (top (string-right-trim "/" root)))
    (setf (gethash top seen) t)
    (dolist (path (split-nul (run-git root "ls-files" "-z" "-c" "-o"
                                      "--exclude-standard")))
      (loop :for slash := (position #\/ path :from-end t)
              :then (position #\/ path :from-end t :end slash)
            :while slash
            :do (setf (gethash (format nil "~A/~A" top (subseq path 0 slash))
                               seen)
                      t)))
    (loop :for directory :being :the :hash-keys :of seen
          :collect directory)))

(defun git-directory (root)
  "Return the .git directory of the repository at ROOT."
  (format nil "~A/.git" (string-right-trim "/" root)))

(defun interesting-p (watch directory file type)
  "Say whether the change TYPE of FILE in DIRECTORY, a GFile in a directory
of the repository of WATCH, is one to look again for. A change of which
files there are is noted, for the directories to be looked for again."
  (let* ((name (file-base-name file))
         (git-p (string= directory (git-directory (tree-watch-root watch)))))
    (and (not (member type '(4 6 7)))
         (not (and (>= (length name) 5)
                   (string= ".lock" name :start2 (- (length name) 5))))
         (if git-p
             (member name *git-names* :test #'string=)
             (string/= name ".git"))
         (progn
           (when (or git-p (member type *structure-types*))
             (setf (tree-watch-structure watch) t))
           t))))

(defun sync-monitors (watch)
  "Watch the directories of the repository of WATCH that are there now, and
no others, when the files that there are changed since they were looked for."
  (when (tree-watch-structure watch)
    (setf (tree-watch-structure watch) nil)
    (let ((root (tree-watch-root watch)))
      (watch-directories (tree-watch-disk watch)
                         (cons (git-directory root)
                               (watched-directories root))))))

(defun make-tree-watch (root function)
  "Return the watch of the repository at ROOT, which calls FUNCTION, soon
after a change, as the disk watch does, and watches nothing yet."
  (let ((watch (%make-tree-watch root function)))
    (setf (tree-watch-disk watch)
          (make-disk-watch (lambda ()
                             (sync-monitors watch)
                             (funcall function))
                           :interval *repository-interval*
                           :filter (lambda (directory file type)
                                     (interesting-p watch directory file
                                                    type))))
    watch))

(defun stop-watch (watch)
  "Stop watching what WATCH watches."
  (stop-disk-watch (tree-watch-disk watch)))

(defun follow-repository (basket widget function &optional noticed)
  "Call FUNCTION, soon after a change in the files or the history of the
repository that the Yogit BASKET looks at, while its WIDGET is shown, and
once when it becomes shown, for what changed while it was not. NOTICED, a
function with no arguments, is called after a change whether the WIDGET is
shown or not, and when the repository is another. The watch goes to
another repository when the basket does. Return a function with no
arguments that looks for the repository again, and goes there when it is
another, as the directory of the window may have changed."
  (let ((watch nil)
        (shown nil))
    (labels ((changed ()
               (when shown
                 (funcall function))
               (when noticed
                 (funcall noticed)))
             (stop ()
               (when watch
                 (stop-watch watch)
                 (setf watch nil)))
             (retarget ()
               (let ((root (ignore-errors (yogit-basket-repository basket))))
                 (unless (and watch (equal root (tree-watch-root watch)))
                   (stop)
                   (when root
                     (setf watch (make-tree-watch root #'changed))
                     (sync-monitors watch))
                   (when noticed
                     (funcall noticed))))))
      (connect widget "map"
               (lambda (widget)
                 (declare (ignore widget))
                 (setf shown t)
                 (retarget)
                 (funcall function)))
      (connect widget "unmap"
               (lambda (widget)
                 (declare (ignore widget))
                 (setf shown nil)))
      (watch-basket basket #'retarget)
      (glib:idle-add (lambda () (retarget) nil))
      #'retarget)))


;;; The files of a tree

(defun follow-tree (basket widget directories)
  "Make the tree of BASKET show what is on disk as soon as it changes, while
the window of WIDGET lives. DIRECTORIES is a function of the basket that
returns the directories that are shown now: the watch goes to the ones that
are, as they are opened and shut. A change while WIDGET is not shown is
shown once it is."
  (let ((shown (and (gir:invoke (widget 'get-mapped)) t))
        (stale nil)
        (watch nil))
    (labels ((retarget ()
               (watch-directories watch (funcall directories basket)))
             (changed ()
               (retarget)
               (if shown
                   (notify-basket basket)
                   (setf stale t))))
      (setf watch (make-disk-watch #'changed))
      (retarget)
      (watch-basket basket #'retarget)
      (connect widget "map"
               (lambda (widget)
                 (declare (ignore widget))
                 (setf shown t)
                 (retarget)
                 (when stale
                   (setf stale nil)
                   (notify-basket basket))))
      (connect widget "unmap"
               (lambda (widget)
                 (declare (ignore widget))
                 (setf shown nil)))
      (connect widget "destroy"
               (lambda (widget)
                 (declare (ignore widget))
                 (stop-disk-watch watch))))))


;;; Mounts

(defparameter *mount-table* "/proc/self/mountinfo"
  "The file that the kernel changes when something is mounted or
unmounted, and says so to a poll.")

(defconstant +poll-priority+ 2
  "The event of poll that asks to be told of urgent data, which is what the
mount table says a change with.")

(cffi:defcstruct poll-descriptor
  (descriptor :int)
  (events :short)
  (returned :short))

(cffi:defcfun ("poll" %poll) :int
  (descriptors :pointer)
  (count :unsigned-long)
  (milliseconds :int))

(defun wait-for-mounts (descriptor milliseconds)
  "Wait for up to MILLISECONDS for the mount table, open as DESCRIPTOR, to
change. Return true if it did."
  (cffi:with-foreign-object (entry '(:struct poll-descriptor))
    (setf (cffi:foreign-slot-value entry '(:struct poll-descriptor)
                                   'descriptor) descriptor
          (cffi:foreign-slot-value entry '(:struct poll-descriptor)
                                   'events) +poll-priority+
          (cffi:foreign-slot-value entry '(:struct poll-descriptor)
                                   'returned) 0)
    (let ((result (%poll entry 1 milliseconds)))
      (and (plusp result)
           (plusp (cffi:foreign-slot-value
                   entry '(:struct poll-descriptor) 'returned))))))

(defun watch-mounts (function &key (file *mount-table*))
  "Call FUNCTION, on the main loop, soon after what is mounted changes,
once for a burst of changes. Return a function with no arguments that stops
the watch."
  (let ((descriptor (cffi:foreign-funcall "open" :string file :int 0 :int))
        (stopped nil)
        (noted 0))
    (when (minusp descriptor)
      (return-from watch-mounts (lambda ())))
    (bt2:make-thread
     (lambda ()
       (unwind-protect
            (loop :until stopped
                  :do (when (wait-for-mounts descriptor 500)
                        (run-on-main
                         (lambda ()
                           (let ((mine (incf noted)))
                             (glib:timeout-add
                              *settle*
                              (lambda ()
                                (when (and (= mine noted) (not stopped))
                                  (funcall function))
                                nil))
                             nil)))))
         (cffi:foreign-funcall "close" :int descriptor :int)))
     :name "yogi-mounts")
    (lambda () (setf stopped t))))

(defun follow-mounts (basket widget)
  "Make the drives BASKET list again as soon as something is mounted or
unmounted, while the window of WIDGET lives, and when WIDGET is shown, for
what changed while it was not."
  (let ((stop (watch-mounts (lambda () (notify-basket basket)))))
    (connect widget "map"
             (lambda (widget)
               (declare (ignore widget))
               (notify-basket basket)))
    (connect widget "destroy"
             (lambda (widget)
               (declare (ignore widget))
               (funcall stop)))))
