(defpackage :yogi/base/search
  (:use :cl)
  (:import-from :yogi/base/files
                #:entry-directory-p
                #:entry-link-p
                #:entry-name
                #:entry-path
                #:list-directory
                #:unreadable-directory)
  (:import-from :yogi/base/fuzzy
                #:fuzzy-match)
  (:export #:hit
           #:hit-path
           #:hit-name
           #:hit-directory-p
           #:hit-score
           #:hit-places
           #:search-files
           #:merge-hits)
  (:documentation "Search for files by name, with no GTK in sight.

SEARCH-FILES looks through a directory and everything under it, the
near directories before the far ones, and hands over the files whose
path from the directory matches the query as it goes, so a long search
shows its first finds at once. A match is made as the fuzzy matcher makes
it (see YOGI/BASE/FUZZY). Links to directories are not followed, so a
search cannot go round in a circle."))

(in-package :yogi/base/search)


;;; Code:

(defstruct (hit (:copier nil))
  "A file that a search found. PATH is its absolute name and NAME the
path of it from where the search began, which is what the query was
matched against. SCORE says how well it matched, and PLACES are the
places in NAME of the letters of the query."
  (path "" :type string :read-only t)
  (name "" :type string :read-only t)
  (directory-p nil :read-only t)
  (score 0d0 :type double-float :read-only t)
  (places '() :type list :read-only t))

(defun relative-name (root path)
  "Return PATH as it is from the directory ROOT, with no slash before
it."
  (let ((start (length (string-right-trim "/" root))))
    (string-left-trim "/" (subseq path (min start (length path))))))

(defun entry-hit (root query entry)
  "Return the hit that ENTRY makes for QUERY, or NIL when it does not
match. ROOT is where the search began."
  (let ((name (relative-name root (entry-path entry))))
    (multiple-value-bind (score places) (fuzzy-match query name)
      (when score
        (make-hit :path (entry-path entry)
                  :name name
                  :directory-p (entry-directory-p entry)
                  :score score
                  :places places)))))

(defun search-files (root query &key show-hidden cancelled-p on-batch
                                  (batch-size 200))
  "Look for the files under ROOT that QUERY matches, those near ROOT
first, and call ON-BATCH with a list of hits whenever BATCH-SIZE entries
have been looked at, and at the end, if there are some left over. Hidden
entries are left out unless SHOW-HIDDEN is true. CANCELLED-P is a
function, called now and then, that returns true to stop. An empty QUERY
finds nothing. Return the number of entries looked at."
  (let ((queue (list root))
        (tail nil)
        (found '())
        (looked 0)
        (since 0))
    (setf tail (last queue))
    (flet ((flush ()
             (when (and found on-batch)
               (funcall on-batch (nreverse found)))
             (setf found '()
                   since 0)))
      (when (plusp (length query))
        (loop :while (and queue
                          (not (and cancelled-p (funcall cancelled-p))))
              :do (let* ((directory (pop queue))
                         (entries (handler-case
                                      (list-directory
                                       directory :show-hidden show-hidden)
                                    (unreadable-directory () '()))))
                    (dolist (entry entries)
                      (incf looked)
                      (incf since)
                      (let ((hit (entry-hit root query entry)))
                        (when hit
                          (push hit found)))
                      (when (and (entry-directory-p entry)
                                 (not (entry-link-p entry)))
                        (let ((cell (list (entry-path entry))))
                          (if queue
                              (setf (cdr tail) cell
                                    tail cell)
                              (setf queue cell
                                    tail cell)))))
                    (when (>= since batch-size)
                      (flush))))
        (unless (and cancelled-p (funcall cancelled-p))
          (flush))))
    looked))

(defun merge-hits (hits more limit)
  "Return the best LIMIT of the lists of hits HITS and MORE together,
the best first. Those that match as well stay in the order they came."
  (let ((all (stable-sort (append hits more) #'> :key #'hit-score)))
    (if (> (length all) limit)
        (subseq all 0 limit)
        all)))
