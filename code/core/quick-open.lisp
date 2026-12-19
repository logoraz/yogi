(defpackage :yogi/core/quick-open
  (:use :cl)
  (:import-from :yogi/core/completion
                #:fuzzy-match)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-hidden-p
                #:entry-link-p
                #:entry-path
                #:home-directory
                #:inside-p
                #:list-directory
                #:parent-directory
                #:resolve-path
                #:unreadable-directory)
  (:export #:*recent-limit*
           #:*project-file-limit*
           #:*skipped-directories*
           #:candidate
           #:candidate-path
           #:candidate-text
           #:candidate-places
           #:candidate-recent-p
           #:note-recent-file
           #:recent-files
           #:list-project-files
           #:new-file-path
           #:existing-file-path
           #:create-first-p
           #:display-path
           #:quick-open-candidates
           #:quick-open-matches)
  (:documentation "The files that Quick Open offers: the ones opened last,
and the files under the root of the project, matched with what is typed,
as the fuzzy matching of the history does, and the path of a new file
that what is typed names."))

(in-package :yogi/core/quick-open)

;;; Code:

(define-setting :recent-files '()
  :type 'list
  :documentation "The files that were opened last, the newest first, which
Quick Open lists before the others.")

(defvar *recent-limit* 50
  "How many files are kept as the ones opened last.")

(defvar *project-file-limit* 20000
  "How many files the listing of a project stops at.")

(defvar *project-time-limit* 1.5
  "How many seconds the listing of a project may take.")

(defvar *skipped-directories* '(".git" ".hg" ".svn" "node_modules")
  "The directories that the listing of a project does not go into.")

(defstruct (candidate (:copier nil))
  "A file that Quick Open offers: its PATH, the TEXT shown for it, the
PLACES in the text of the letters that matched, and RECENT-P, true when
it is one of the files opened last."
  (path "" :read-only t)
  (text "" :read-only t)
  (places '())
  (recent-p nil :read-only t))

(defun recent-files ()
  "Return the paths of the files opened last, the newest first."
  (copy-list (setting :recent-files)))

(defun note-recent-file (path)
  "Put PATH first among the files opened last."
  (let ((list (cons path (remove path (setting :recent-files)
                                 :test #'string=))))
    (setf (setting :recent-files)
          (if (> (length list) *recent-limit*)
              (subseq list 0 *recent-limit*)
              list))))

(defun display-path (path root)
  "Return PATH as it is shown: from ROOT when it is below it, from the
home directory as ~/ when it is below that, else as it is."
  (let ((home (home-directory)))
    (cond ((and root (inside-p path root) (string/= path root))
           (string-left-trim "/" (subseq path (length root))))
          ((and home (inside-p path home) (string/= path home))
           (concatenate 'string "~" (subseq path (length home))))
          (t path))))

(defun list-project-files (root)
  "Return the paths of the files under the directory ROOT, those near it
first, as a list. Hidden files and the *SKIPPED-DIRECTORIES* are left out.
The listing stops at *PROJECT-FILE-LIMIT* files or after
*PROJECT-TIME-LIMIT* seconds, whatever comes first."
  (let ((queue (list root))
        (files '())
        (count 0)
        (stop (+ (get-internal-real-time)
                 (* *project-time-limit* internal-time-units-per-second))))
    (loop :while (and queue (< count *project-file-limit*)
                      (< (get-internal-real-time) stop))
          :do (let ((entries (handler-case
                                 (list-directory (pop queue))
                               (unreadable-directory () '()))))
                (dolist (entry entries)
                  (cond
                    ((entry-hidden-p entry))
                    ((and (entry-directory-p entry)
                          (not (entry-link-p entry)))
                     (unless (member (file-namestring-of (entry-path entry))
                                     *skipped-directories* :test #'string=)
                       (setf queue (nconc queue (list (entry-path entry))))))
                    ((not (entry-directory-p entry))
                     (push (entry-path entry) files)
                     (incf count))))))
    (nreverse files)))

(defun file-namestring-of (path)
  "Return the last part of PATH."
  (let ((slash (position #\/ path :from-end t)))
    (if slash (subseq path (1+ slash)) path)))

(defun quick-open-candidates (root files)
  "Return the candidates for the paths in FILES, a list, under ROOT: the
files opened last first, that are in FILES or not, and then the others in
their order."
  (let* ((recent (recent-files))
         (others (remove-if (lambda (path) (member path recent
                                                   :test #'string=))
                            files)))
    (append (mapcar (lambda (path)
                      (make-candidate :path path
                                      :text (display-path path root)
                                      :recent-p t))
                    recent)
            (mapcar (lambda (path)
                      (make-candidate :path path
                                      :text (display-path path root)))
                    others))))

(defun name-bonus (text places)
  "Return how much better a match is that is in the name of the file,
the last part of TEXT, than one that is in the directories, as PLACES
says."
  (let ((start (let ((slash (position #\/ text :from-end t)))
                 (if slash (1+ slash) 0))))
    (if (and places (>= (first places) start)) 0.5d0 0d0)))

(defun quick-open-matches (query candidates &optional (limit 100))
  "Return the CANDIDATES that QUERY matches, as a list, at most LIMIT of
them, each with its places set. With no query they are all of them in
their order, the files opened last being first. With one, the best match
is first, and one of the files opened last comes before a match that is as
good. A match in the name of a file counts for more than one in the
directories."
  (if (string= query "")
      (loop :for candidate :in candidates
            :for count :from 0 :below limit
            :collect candidate)
      (let ((found '()))
        (dolist (candidate candidates)
          (multiple-value-bind (score places)
              (fuzzy-match query (candidate-text candidate))
            (when score
              (setf (candidate-places candidate) places)
              (push (cons (+ score (name-bonus (candidate-text candidate)
                                               places)
                             (if (candidate-recent-p candidate) 0.25d0 0d0))
                          candidate)
                    found))))
        (mapcar #'cdr
                (let ((sorted (stable-sort (nreverse found) #'> :key #'car)))
                  (if (> (length sorted) limit)
                      (subseq sorted 0 limit)
                      sorted))))))

(defun new-file-path (root query)
  "Return the path of the new file that QUERY names, taken from ROOT
unless it starts with a slash or a ~, or NIL when it names none: it is
empty, ends in a slash, is a file or directory already, or is in a
directory that is not there."
  (let ((text (string-trim " " query)))
    (when (and (plusp (length text))
               (char/= (char text (1- (length text))) #\/))
      (let* ((path (resolve-path text root))
             (parent (parent-directory path)))
        (and parent
             (not (probe-file path))
             (uiop:directory-exists-p
              (uiop:ensure-directory-pathname parent))
             path)))))

(defun create-first-p (query candidates)
  "True when the row that makes the file QUERY names goes before the
matches: QUERY looks like a file name, with a dot that is neither at its
start nor at its end, and none of the CANDIDATES has exactly that name, or
is at exactly that place."
  (let* ((text (string-trim " " query))
         (dot (position #\. text :from-end t)))
    (and dot (plusp dot) (< dot (1- (length text)))
         (notany (lambda (candidate)
                   (let ((shown (candidate-text candidate)))
                     (or (string= shown text)
                         (string= (file-namestring-of shown) text))))
                 candidates)
         t)))

(defun existing-file-path (root query)
  "Return the path of the file that QUERY names, taken from ROOT unless it
starts with a slash or a ~, when there is such a file, else NIL."
  (let ((text (string-trim " " query)))
    (when (plusp (length text))
      (let ((path (resolve-path text root)))
        (and (probe-file path)
             (not (uiop:directory-exists-p
                   (uiop:ensure-directory-pathname path)))
             path)))))
