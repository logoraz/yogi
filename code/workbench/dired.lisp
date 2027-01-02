(defpackage :yogi/workbench/dired
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :yogi/core/dired
                #:can-go-up-p
                #:directory-location
                #:arrive-entries
                #:directory-flags
                #:directory-marks
                #:directory-order
                #:format-mtime
                #:flag-entry
                #:flagged-entries
                #:go-up
                #:human-size
                #:invert-marks
                #:mark-entry
                #:marked-entries
                #:open-entry
                #:refresh
                #:toggle-mark
                #:unmark-all
                #:unmark-entry)
  (:import-from :yogi/core/process
                #:disable-doas
                #:doas-active-p
                #:enable-doas
                #:run-on-main
                #:start-job)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:*before-command-functions*
                #:*command-name*
                #:define-command
                #:run-key)
  (:import-from :yogi/core/buffer
                #:rename-buffer-paths)
  (:import-from :yogi/core/files
                #:base-name
                #:join-path
                #:entry
                #:entry-directory-p
                #:dot-entry-p
                #:entry-kind
                #:entry-mtime
                #:entry-name
                #:entry-path
                #:entry-size
                #:in-trash-p
                #:list-directory
                #:parent-directory
                #:path-segments
                #:perform
                #:*on-conflict*
                #:transfer-conflicts
                #:resolve-path
                #:trash-directory)
  (:import-from :yogi/workbench/pane
                #:act
                #:act-load
                #:act-open
                #:alert-pane
                #:*files-changed-functions*
                #:entry-at-point
                #:pane-entries
                #:move-point
                #:move-row
                #:pane-columns
                #:pane-list-location
                #:pane-mode
                #:pane-directory
                #:pane-listing-p
                #:pane-peer
                #:pane-prompt
                #:pane-typing-p
                #:refresh-status-line
                #:refresh-marks
                #:say-pane
                #:sidebar-list-focused-p
                #:show-status
                #:start-inline-edit
                #:sort-listing-by
                #:toggle-hidden-listing
                #:toggle-view-mode)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/workbench/prompt
                #:ask-choice
                #:ask-path
                #:ask-secret
                #:ask-yes-or-no)
  (:import-from :yogi/workbench/frame
                #:frame-active)
  (:export #:describe-entries
           #:toggle-mark-at
           #:anchor-entry
           #:mark-between
           #:set-anchor
           #:result-text
           #:ask-transfer
           #:ask-rename
           #:ask-trash
           #:ask-delete
           #:ask-empty-trash
           #:ask-make-directory
           #:ask-make-file
           #:commit-inline-edit
           #:toggle-doas
           #:dired-key
           #:end-runs-for-operation
           #:follow-mark-run
           #:start-mark-rectangle
           #:entry-icon-name
           #:entry-size-text
           #:entry-mtime-text
           #:thumbnail-size)
  (:documentation "What dired does with a directory in a pane: the commands on
marks and files, and how the entries of a listing look.

Keys for working on files, as Emacs dired has them:
m and u mark and unmark the file at the point and go down a line, U
takes every mark, flag and arrival off and t swaps marked and unmarked.
The files that C and R just brought to a pane are tinted green until
then. d flags the file
at the point for deletion, as Emacs does, and goes down a line, and x
puts the flagged files in the trash, or deletes them for good in the
trash, once yes is typed; u takes the flag off, as it takes a mark off.
D puts the marked files in the trash, C copies them and R moves them,
and X, or D in the trash, deletes them for good, once yes is typed.
Delete does what D does, and Shift and Delete what X does. n and p, as
Control+N and Control+P, move the point, g lists the directory again and
^ goes up.

The commands work on the marked files, or on the one at the point when
none is marked. They do nothing while the location is being typed or a
question is open. C and R start by asking for the directory of the other
pane, if there is one.

How the entries of a directory are described in a
list, whatever draws it: the icon of an entry, its size and the time it
was last changed. Define methods on ENTRY-ICON-NAME to change how entries
look."))

(in-package :yogi/workbench/dired)


;;; Code:

(defparameter *verbs*
  '((:copy "Copying" "Copied")
    (:move "Moving" "Moved")
    (:rename "Renaming" "Renamed")
    (:trash "Moving to the trash" "Moved to the trash")
    (:delete "Deleting" "Deleted")
    (:make-directory "Making a directory" "Made")
    (:make-file "Making a file" "Made"))
  "What each operation is called while it is going on and when it is
done.")

(defun targets (view)
  "Return the entries that a command in VIEW is for: the marked ones, or
else the one at the point, or none. The entries . and .. are none that a
command is for."
  (or (marked-entries (pane-directory view))
      (let ((entry (entry-at-point view)))
        (and entry (not (dot-entry-p entry)) (list entry)))))

(defun describe-entries (entries)
  "Return how to call ENTRIES in a message: the name of the one, or how
many there are."
  (if (rest entries)
      (format nil "~D items" (length entries))
      (format nil "~A" (entry-name (first entries)))))

(defun describe-clashes (paths)
  "Return how to call PATHS in a message: the name of the one, or how
many there are, followed by what they do."
  (if (rest paths)
      (format nil "~D items are" (length paths))
      (format nil "~A is" (base-name (first paths)))))

(defun result-text (verb done failed)
  "Return what to say when VERB, such as Copied, was done to the paths
DONE and could not be done to FAILED, a list of (PATH . REASON)."
  (format nil "~A ~D item~:P~@[; ~D failed, ~A~]"
          verb (length done)
          (and failed (length failed))
          (and failed
               (format nil "~A: ~A"
                       (car (first (last (path-segments
                                          (car (first failed))))))
                       (cdr (first failed))))))

(defun directory-p (path)
  "True when PATH names a directory."
  (and (uiop:directory-exists-p
        (sb-ext:parse-native-namestring (concatenate 'string path "/")))
       t))

(defun destination-hint (view)
  "Return the text to start the question for a destination with: the
directory of the other pane, or when there is none the one shown, with a
slash after it."
  (let* ((peer (pane-peer view))
         (location (directory-location
                    (pane-directory (or peer view)))))
    (if (string= location "/")
        location
        (concatenate 'string location "/"))))

(defun show-arrivals (view destination paths)
  "Show PATHS, which were just moved or copied to the directory
DESTINATION, as arrived in the panes of VIEW and its peer that show that
directory."
  (flet ((same-place-p (location)
           (string= (string-right-trim "/" location)
                    (string-right-trim "/" destination))))
    (dolist (pane (remove nil (list view (pane-peer view))))
      (let ((browser (pane-directory pane)))
        (when (same-place-p (directory-location browser))
          (arrive-entries browser paths))))))

(defun relist (view)
  "List the directory of VIEW again. A pane that shows the directory is
shown it again, as ACT does; one that shows something else, a file or the
page of the Scribe, is left showing it, so that what the user is in does
not change under them."
  (let ((browser (pane-directory view)))
    (if (pane-listing-p view)
        (act view (lambda () (refresh browser)))
        (ignore-errors (refresh browser)))))

(defun finish-operation (view operation done failed &optional destination)
  "Show the result of OPERATION, which is over, in VIEW: the directory
listed again, the marks off what was done, the open buffers of the files
that were renamed or moved to DESTINATION on their new path, and a line
about it."
  (case operation
    (:rename
     (dolist (old done)
       (rename-buffer-paths old destination)))
    (:move
     (dolist (old done)
       (rename-buffer-paths old (join-path destination (base-name old))))))
  (when (member operation '(:copy :move))
    (show-arrivals view destination
                   (mapcar (lambda (old)
                             (join-path destination (base-name old)))
                           done)))
  (let ((browser (pane-directory view))
        (peer (pane-peer view)))
    (setf (directory-marks browser)
          (set-difference (directory-marks browser) done :test #'string=)
          (directory-flags browser)
          (set-difference (directory-flags browser) done :test #'string=))
    (relist view)
    (when peer
      (relist peer))
    (dolist (function *files-changed-functions*)
      (funcall function view))
    (alert-pane view
                (result-text (third (assoc operation *verbs*)) done failed))))

(defun run-operation (view operation paths description destination
                      &optional (conflicts :overwrite))
  "Do OPERATION to PATHS in the background, so that the window stays
alive for a long copy, and show the result in VIEW when it is done.
DESCRIPTION says what it is done to, in the line shown meanwhile.
CONFLICTS, :OVERWRITE or :SKIP, is what a copy or move does with what is
in DESTINATION already."
  (alert-pane view (format nil "~A ~A..."
                           (second (assoc operation *verbs*))
                           description))
  (bt2:make-thread
   (lambda ()
     (multiple-value-bind (done failed)
         (let ((*on-conflict* conflicts))
           (perform operation paths destination))
       (run-on-main (lambda ()
                      (finish-operation view operation done failed
                                        destination)))))
   :name "yogi-operation"))

(defun start-operation (view operation entries destination)
  "Do OPERATION to ENTRIES in the background, so that the window stays
alive for a long copy, and show the result in VIEW when it is done. A
copy or move does what the setting :TRANSFER-CONFLICTS says with what is
in DESTINATION already, which for :ASK is to ask first."
  (let ((paths (mapcar #'entry-path entries))
        (policy (setting :transfer-conflicts)))
    (flet ((go-on (conflicts)
             (run-operation view operation paths
                            (describe-entries entries) destination
                            conflicts)))
      (let ((clashes (and (eq policy :ask)
                          (member operation '(:copy :move))
                          (transfer-conflicts paths destination))))
        (if clashes
            (ask-choice view
                        (format nil "~A already in ~A. Overwrite?"
                                (describe-clashes clashes) destination)
                        '("Overwrite" "Skip")
                        (lambda (text)
                          (go-on (if (string-equal
                                      (string-trim " " text) "overwrite")
                                     :overwrite
                                     :skip))))
            (go-on (if (eq policy :skip) :skip :overwrite)))))))

(defun same-location-p (a b)
  "True when the locations A and B name the same directory."
  (string= (string-right-trim "/" a) (string-right-trim "/" b)))

(defun transfer-target (view)
  "Return the directory of the other pane of VIEW when it is the plain
place to take entries to: there is another pane, it shows a directory
other than the one of VIEW. Return NIL when the place has to be asked."
  (let ((peer (pane-peer view)))
    (when peer
      (let ((here (directory-location (pane-directory view)))
            (there (directory-location (pane-directory peer))))
        (and (not (same-location-p here there))
             (directory-p there)
             there)))))

(defun ask-destination (view operation verb entries)
  "Ask where to take ENTRIES, entries of VIEW, with OPERATION, :COPY or
:MOVE, whatever the other pane shows. VERB, such as Copy, starts the
question."
  (let ((browser (pane-directory view)))
    (when entries
      (ask-path view
                (format nil "~A ~A to:" verb (describe-entries entries))
                (destination-hint view)
                (lambda (text)
                  (let ((destination (resolve-path
                                      (string-trim " " text)
                                      (directory-location browser))))
                    (if (directory-p destination)
                        (start-operation view operation entries
                                         destination)
                        (alert-pane view
                                    (format nil "Not a directory: ~A"
                                            destination)))))))))

(defun ask-transfer (view operation verb &optional (entries (targets view)))
  "Take ENTRIES, which are the target entries of VIEW unless given, with
OPERATION, :COPY or :MOVE, to the directory of the other pane when it shows
another directory than VIEW. Otherwise ask where to take them. VERB, such
as Copy, starts the question."
  (let ((target (transfer-target view)))
    (if (and target entries)
        (start-operation view operation entries target)
        (ask-destination view operation verb entries))))

(defun rename-to (view entry text)
  "Rename ENTRY, an entry of VIEW, to TEXT, a name or a path, in the
background. A name with no slash is in the same directory. Nothing is done
for an empty TEXT or the name it has."
  (let ((name (string-trim " " text)))
    (if (or (string= name "")
            (string= name (entry-name entry))
            (string= name (entry-path entry)))
        (say-pane view "Not renamed")
        (start-operation
         view :rename (list entry)
         (resolve-path name (directory-location (pane-directory view)))))))

(defun ask-rename (view &optional (entries (targets view)))
  "Rename the first of ENTRIES, which are the target entries of VIEW
unless given. The name is edited in its row when the window can do that,
else it is asked for at the bottom, in an entry that starts out with its
path. A name with no slash is in the same directory."
  (let ((entry (first entries)))
    (when entry
      (or (start-inline-edit view :rename entry)
          (ask-path view (format nil "Rename ~A to:" (entry-name entry))
                    (entry-path entry)
                    (lambda (text)
                      (rename-to view entry text)))))))

(defun ask-delete (view &optional (entries (targets view)))
  "Ask whether to delete ENTRIES, which are the target entries of VIEW
unless given, for good, and do it if the answer is yes. The answer is
chosen from the list under the minibuffer, or typed in full, since there
is no taking it back."
  (when entries
    (ask-choice view
                (format nil "Delete ~A for good?"
                        (describe-entries entries))
                '("Yes" "No")
                (lambda (text)
                  (if (string-equal (string-trim " " text) "yes")
                      (start-operation view :delete entries nil)
                      (say-pane view "Not deleted"))))))

(defun ask-trash (view &optional (entries (targets view)))
  "Put ENTRIES, which are the target entries of VIEW unless given, in the
trash, with no question, since they can be taken out again. In the trash
itself, ask to delete them instead."
  (cond ((null entries) nil)
        ((in-trash-p (directory-location (pane-directory view)))
         (ask-delete view entries))
        (t (start-operation view :trash entries nil))))

(defun ask-empty-trash (view)
  "Ask whether to delete everything in the trash for good, and do it if the
answer is yes, as ask-delete does. Say so when the trash has nothing in it."
  (let ((entries (ignore-errors
                  (list-directory (join-path (trash-directory) "files")
                                  :show-hidden t))))
    (if (null entries)
        (say-pane view "The trash is empty")
        (ask-choice view
                    (format nil "Empty the trash, deleting ~A for good?"
                            (describe-entries entries))
                    '("Yes" "No")
                    (lambda (text)
                      (if (string-equal (string-trim " " text) "yes")
                          (start-operation view :delete entries nil)
                          (say-pane view "The trash was not emptied")))))))

(defun make-named (view operation text)
  "Make what OPERATION, :MAKE-FILE or :MAKE-DIRECTORY, makes, named TEXT,
in the background. A name with no slash is in the directory of VIEW.
Nothing is made for an empty TEXT."
  (let ((name (string-trim " " text))
        (location (directory-location (pane-directory view))))
    (if (or (string= name "") (string= name location)
            (string= name (concatenate 'string location "/")))
        (say-pane view "Nothing made")
        (let ((path (resolve-path name location)))
          (run-operation view operation (list path)
                         (base-name path) nil)))))

(defun ask-make (view operation question)
  "Make what OPERATION, :MAKE-FILE or :MAKE-DIRECTORY, makes, in the
directory of VIEW. The name is typed in a new row of the listing when the
window can do that, else it is asked for at the bottom with QUESTION, in
an entry that starts out with the directory. A name with no slash is in
that directory."
  (let* ((location (directory-location (pane-directory view)))
         (hint (if (string= location "/")
                   location
                   (concatenate 'string location "/"))))
    (or (start-inline-edit view operation nil)
        (ask-path view question hint
                  (lambda (text)
                    (make-named view operation text))))))

(defun commit-inline-edit (view kind entry text)
  "Do what the name TEXT, typed in the listing of VIEW, asks for: KIND
:RENAME renames ENTRY, and :MAKE-FILE or :MAKE-DIRECTORY makes a new one."
  (if (eq kind :rename)
      (rename-to view entry text)
      (make-named view kind text)))

(defun ask-make-directory (view)
  "Ask for the name of a directory to make in the directory of VIEW, and
make it."
  (ask-make view :make-directory "Make directory:"))

(defun ask-make-file (view)
  "Ask for the name of an empty file to make in the directory of VIEW, and
make it."
  (ask-make view :make-file "Make file:"))

(defun mark-at-point (view function)
  "Call FUNCTION with the browser of VIEW and the entry at the point, then
go down a line."
  (let ((entry (entry-at-point view)))
    (when entry
      (funcall function (pane-directory view) entry)
      (move-point view 1)
      (refresh-marks view)
      (show-status view))))

(defun change-marks (view function)
  "Call FUNCTION with the browser of VIEW, which changes the marks, and
show what it did."
  (funcall function (pane-directory view))
  (refresh-marks view)
  (show-status view))

(defvar *anchors* (make-hash-table :test #'eq :weakness :key)
  "For each view, the path of the entry that a range of marks starts at.")

(defun set-anchor (view entry)
  "Make ENTRY the one that a range of marks in VIEW starts at."
  (setf (gethash view *anchors*) (and entry (entry-path entry))))

(defun anchor-entry (view)
  "Return the entry that a range of marks in VIEW starts at: the one set
last, if the listing still has it, else the one at the point."
  (let ((path (gethash view *anchors*)))
    (or (and path (find path (pane-entries view)
                        :key #'entry-path :test #'string=))
        (entry-at-point view))))

(defun toggle-mark-at (view entry)
  "Mark ENTRY in VIEW if it is not marked, else take its mark off, and
make it where a range of marks starts."
  (toggle-mark (pane-directory view) entry)
  (set-anchor view entry)
  (refresh-marks view)
  (show-status view))

(defun mark-between (view from to)
  "Mark the entries of VIEW from FROM to TO, both included, whichever of
them comes first, and keep the marks it has."
  (let* ((entries (pane-entries view))
         (start (position (entry-path from) entries
                          :key #'entry-path :test #'string=))
         (end (position (entry-path to) entries
                        :key #'entry-path :test #'string=)))
    (when (and start end)
      (loop :for place :from (min start end) :to (max start end)
            :do (mark-entry (pane-directory view) (aref entries place)))
      (refresh-marks view)
      (show-status view))))

(defun extend-marks (view delta)
  "Go DELTA lines on from the point, and mark the entries from where a
range of marks starts to there."
  (let ((anchor (anchor-entry view)))
    (when anchor
      (set-anchor view anchor)
      (move-point view delta)
      (let ((entry (entry-at-point view)))
        (when entry
          (mark-between view anchor entry))))))

(define-command :extend-marks-down (view)
  "Move the point down a line, and mark the entries from where a range
of marks starts to there."
  (extend-marks view 1))

(define-command :extend-marks-up (view)
  "Move the point up a line, and mark the entries from where a range of
marks starts to there."
  (extend-marks view -1))

(define-command :mark (view)
  "Mark the entry at the point, and go down a line."
  (mark-at-point view #'mark-entry))

(define-command :flag-delete (view)
  "Flag the entry at the point for deletion, and go down a line."
  (mark-at-point view #'flag-entry))

(define-command :execute-flags (view)
  "Put the entries that are flagged for deletion in the trash, or ask to
delete them for good in the trash."
  (let ((entries (flagged-entries (pane-directory view))))
    (if entries
        (ask-trash view entries)
        (say-pane view "Nothing is flagged for deletion"))))

(define-command :unmark (view)
  "Take the mark, or the flag, off the entry at the point, and go down a
line."
  (mark-at-point view #'unmark-entry))

(define-command :unmark-all (view)
  "Take every mark off."
  (change-marks view #'unmark-all))

(define-command :invert-marks (view)
  "Mark what is not marked, and unmark what is."
  (change-marks view #'invert-marks))

(defvar *runs* (make-hash-table :test #'eq :weakness :key)
  "For each view, the run of marks that follows the point, as a list of its
kind, :LINE or :RECTANGLE, the location it began in, the place it began at,
the marks there were before it began, and, for a line, the place the
point was at last.")

(defun mark-run (view)
  "Return the run of marks of VIEW, or NIL when it has none, or it began in
a directory other than the one that is shown."
  (let ((run (gethash view *runs*)))
    (cond ((null run) nil)
          ((equal (second run) (pane-list-location view)) run)
          (t (remhash view *runs*) nil))))

(defun end-mark-run (view)
  "Make the marks of VIEW stop following the point."
  (remhash view *runs*))

(defun entry-place (view)
  "Return the place in the list of VIEW of the entry at the point, or NIL."
  (let ((entry (entry-at-point view)))
    (and entry
         (position (entry-path entry) (pane-entries view)
                   :key #'entry-path :test #'string=))))

(defun rectangle-places (view from to)
  "Return the places in the list of VIEW of the cells in the rectangle
that has the places FROM and TO at two of its corners, for the columns
that VIEW has."
  (let* ((columns (pane-columns view))
         (count (length (pane-entries view)))
         (rows (sort (list (floor from columns) (floor to columns)) #'<))
         (across (sort (list (mod from columns) (mod to columns)) #'<)))
    (loop :for row :from (first rows) :to (second rows)
          :nconc (loop :for column :from (first across)
                         :to (second across)
                       :for place := (+ (* row columns) column)
                       :when (< place count)
                         :collect place))))

(defun follow-mark-run (view)
  "Mark what the point has come to, if VIEW has a run of marks: every
entry from where the point was last to the one it is on, for a run of a
line, so a jump to the first or last entry marks all that is between, or
the rectangle from where the run began to it, for a run of a rectangle,
with the marks there were before."
  (let ((run (mark-run view))
        (place (entry-place view))
        (browser (pane-directory view)))
    (when (and run place)
      (ecase (first run)
        (:line
         ;; Every entry between the last place and this one is marked,
         ;; so a jump to the first or last entry marks all that is
         ;; between, as a region does.
         (let ((from (or (fifth run) place)))
           (loop :for spot :from (min from place) :to (max from place)
                 :do (mark-entry browser (aref (pane-entries view) spot))))
         (setf (fifth run) place))
        (:rectangle
         (setf (directory-marks browser) (copy-list (fourth run)))
         (dolist (spot (rectangle-places view (third run) place))
           (mark-entry browser (aref (pane-entries view) spot)))))
      (refresh-marks view)
      (show-status view))))

(defun begin-mark-run (view kind)
  "Begin a run of marks of KIND, :LINE or :RECTANGLE, in VIEW at the entry
at the point, and mark it."
  (let ((place (entry-place view)))
    (when place
      (setf (gethash view *runs*)
            (list kind (pane-list-location view) place
                  (copy-list (directory-marks (pane-directory view)))
                  nil))
      (follow-mark-run view))))

(define-command :mark-run (view)
  "Mark the entry at the point, and every entry from there to where the
point moves, a jump to the first or last entry included. It goes on until
an operation is done, such as flagging, trashing, copying or moving, or
the marks are given up; pressed again, it begins again at the point."
  (begin-mark-run view :line)
  (say-pane view "Marking as the point moves"))

(defparameter *run-ending-commands*
  '(:mark :unmark :unmark-all :invert-marks :flag-delete :execute-flags
    :trash :delete :copy :move :copy-to :move-to :rename :make-directory
    :doas)
  "The commands that work on the marks, or change them, which end a run
of marks that follows the point.")

(defun end-runs-for-operation ()
  "End the runs of marks, when the command that is about to run is an
operation on the marks."
  (when (member *command-name* *run-ending-commands*)
    (clrhash *runs*)))

(pushnew 'end-runs-for-operation *before-command-functions*)

(defun start-mark-rectangle (view)
  "Begin a run of marks of a rectangle in VIEW, when it shows a grid, at
the entry at the point: the entries of the rectangle between there and
the point are marked as it moves, until the marks are given up."
  (cond ((not (eq (pane-mode view) :grid))
         (say-pane view "Rectangle marks need the grid"))
        (t (begin-mark-run view :rectangle)
           (say-pane view "Marking a rectangle"))))

(define-command :clear-marks (view)
  "End a run of marks, and take every mark off, as C-g does in Emacs; do
nothing, so the key goes on, when there is neither."
  (cond ((or (mark-run view) (directory-marks (pane-directory view)))
         (end-mark-run view)
         (change-marks view #'unmark-all))
        (t :pass)))

(define-command :next-line (view)
  "Move the point down a line, or in a grid down a row, in its column."
  (move-row view 1))

(define-command :previous-line (view)
  "Move the point up a line, or in a grid up a row, in its column."
  (move-row view -1))

(define-command :next-entry (view)
  "Move the point to the next entry, across a row in a grid."
  (move-point view 1))

(define-command :previous-entry (view)
  "Move the point to the entry before, across a row in a grid."
  (move-point view -1))

(define-command :first-entry (view)
  "Move the point to the first entry."
  (move-point view most-negative-fixnum))

(define-command :last-entry (view)
  "Move the point to the last entry."
  (move-point view most-positive-fixnum))

(define-command :empty-trash (frame)
  "Ask whether to delete everything in the trash for good, and do it if the
answer is yes."
  (ask-empty-trash (frame-active frame)))

(define-command :toggle-view-mode (view)
  "Show the entries as a list, or as a grid."
  (toggle-view-mode view))

(define-command :refresh (view)
  "List the directory again."
  (act-load view (directory-location (pane-directory view))
            (lambda () (refresh (pane-directory view)))))

(define-command :go-up (view)
  "Go to the directory above this one."
  (let ((browser (pane-directory view)))
    (if (can-go-up-p browser)
        (act-load view (parent-directory (directory-location browser))
                  (lambda () (go-up browser)))
        (act view (lambda () (go-up browser))))))

(define-command :open-entry (view)
  "Open the entry at the point: go into a directory, or open a file with
its program."
  (let ((entry (entry-at-point view)))
    (if entry
        (act-open view entry)
        :pass)))

(defun say-doas (view text &optional (kind :alert))
  "Say TEXT on the status line of VIEW, as an alert, or as an echo when
KIND is :ECHO, and have the status line show whether doas is on."
  (if (eq kind :echo)
      (say-pane view text)
      (alert-pane view text))
  (refresh-status-line view))

(defun toggle-doas (view)
  "Turn doas off when it is on. Otherwise ask for the password in VIEW,
check it in the background, as doas may take a while to refuse a wrong
one, and turn doas on, so that the file operations of dired are done as
root, until it is turned off."
  (cond ((doas-active-p)
         (disable-doas)
         (say-doas view "doas is off" :echo))
        (t
         (ask-secret
          view "doas password:"
          (lambda (password)
            (say-doas view "Checking the password...")
            (start-job (lambda (job)
                         (declare (ignore job))
                         (unwind-protect (enable-doas password)
                           (fill password #\nul)))
                       :name "doas"
                       :on-done
                       (lambda (problem)
                         (say-doas view (or problem "")))
                       :on-error
                       (lambda (condition)
                         (say-doas view (format nil "doas: ~A"
                                                condition)))))))))

(define-command :doas (view)
  "Do the file operations as root, after asking for the password, or go
back to doing them as the user when that is on."
  (toggle-doas view))

(define-command :toggle-hidden (view)
  "Show the hidden files of the directory, or hide them again."
  (toggle-hidden-listing view))

(define-command :sort-by-name (view)
  "List the directory by name, directories first."
  (sort-listing-by view :name))

(define-command :sort-by-name-reverse (view)
  "List the directory by name the other way round, directories first."
  (sort-listing-by view :name-reverse))

(define-command :toggle-name-order (view)
  "List the directory by name, or the other way round when it is by name
already."
  (sort-listing-by view (if (eq (directory-order (pane-directory view))
                                :name)
                            :name-reverse
                            :name)))

(define-command :sort-by-marks (view)
  "List the marked entries of the directory first."
  (sort-listing-by view :marked))

(define-command :sort-by-flags (view)
  "List the entries flagged for deletion first."
  (sort-listing-by view :flagged))

(define-command :sort-by-arrivals (view)
  "List the entries just moved or copied here first."
  (sort-listing-by view :arrived))

(define-command :trash (view)
  "Ask to put the marked entries, or the one at the point, in the trash."
  (ask-trash view))

(define-command :delete (view)
  "Ask to delete the marked entries, or the one at the point, for good."
  (ask-delete view))

(define-command :make-directory (view)
  "Ask for the name of a directory to make in the directory shown."
  (ask-make-directory view))

(define-command :copy (view)
  "Ask where to copy the marked entries, or the one at the point."
  (ask-transfer view :copy "Copy"))

(define-command :move (view)
  "Ask where to move the marked entries, or the one at the point."
  (ask-transfer view :move "Move"))

(define-command :copy-to (view)
  "Ask where to copy the marked entries, or the one at the point, even
when another pane shows a directory to take them to."
  (ask-destination view :copy "Copy" (targets view)))

(define-command :move-to (view)
  "Ask where to move the marked entries, or the one at the point, even
when another pane shows a directory to take them to."
  (ask-destination view :move "Move" (targets view)))

(define-command :rename (view)
  "Ask for a new name for the entry at the point, or the first marked."
  (ask-rename view))

(bind-key :dired "r" :rename)
(bind-key :dired "F2" :rename)
(bind-key :dired "Return" :open-entry)
(bind-key :dired "m" :mark)
(bind-key :dired "S-Down" :extend-marks-down)
(bind-key :dired "S-Up" :extend-marks-up)
(bind-key :dired "u" :unmark)
(bind-key :dired "d" :flag-delete)
(bind-key :dired "x" :execute-flags)
(bind-key :dired "U" :unmark-all)
(bind-key :dired "C-SPC" :mark-run)
(bind-key :dired "C-g" :clear-marks)
(bind-key :dired "t" :invert-marks)
(bind-key :dired "n" :next-line)
(bind-key :dired "C-n" :next-line)
(bind-key :dired "p" :previous-line)
(bind-key :dired "C-p" :previous-line)
(bind-key :dired "C-f" :next-entry)
(bind-key :dired "C-b" :previous-entry)
(bind-key :dired "M-<" :first-entry)
(bind-key :dired "M->" :last-entry)
(bind-key :dired "(" :toggle-view-mode)
(bind-key :dired "g" :refresh)
(bind-key :dired "^" :go-up)
(bind-key :dired "D" :trash)
(bind-key :dired "Delete" :trash)
(bind-key :dired "X" :delete)
(bind-key :dired "S-Delete" :delete)
(bind-key :dired "+" :make-directory)
(bind-key :dired "C" :copy)
(bind-key :dired "R" :move)
(bind-key :dired "l" :copy-to)
(bind-key :dired "j" :move-to)
(bind-key :dired "!" :doas)
(bind-key :dired "." :toggle-hidden)
(bind-key :dired "s s" :toggle-name-order)
(bind-key :dired "s n" :sort-by-name)
(bind-key :dired "s r" :sort-by-name-reverse)
(bind-key :dired "s m" :sort-by-marks)
(bind-key :dired "s d" :sort-by-flags)
(bind-key :dired "s a" :sort-by-arrivals)

(defun dired-key (view keyval state)
  "Do what the key with the key value KEYVAL does in VIEW, as the :DIRED
keymap has it, if it does anything. Return true if it did. Nothing is done
while the location is being typed or a question is open, or when the pane
shows no directory."
  (unless (or (pane-typing-p view)
              (pane-prompt view)
              (sidebar-list-focused-p view)
              (not (pane-listing-p view)))
    (run-key :dired keyval state view)))


;;; Listing

(define-setting :transfer-conflicts :overwrite
  :type '(member :overwrite :skip :ask)
  :kind :config
  :documentation "What a copy or move does with a file that is in the
place it goes to already: :OVERWRITE writes over it, and puts what is in
a directory into the one of that name, :SKIP leaves it and says so, and
:ASK asks first.")

(define-setting :list-icon-size 40
  :type '(integer 16 96)
  :documentation "The side, in pixels, that the icon of a row of the list
is shown at.")

(define-setting :grid-icon-size 96
  :type '(integer 48 256)
  :documentation "The side, in pixels, that the icon of a cell of the grid
is shown at.")

(defun thumbnail-size (icon-size)
  "Return the side of the thumbnails to make for icons of ICON-SIZE: twice
that, so they stay sharp on a screen of a higher density."
  (* 2 icon-size))

(defgeneric entry-icon-name (entry)
  (:documentation "Return the name, in the icon theme, of the icon that
stands for ENTRY. Define a method to give some entries another icon."))

(defmethod entry-icon-name ((entry entry))
  (ecase (entry-kind entry)
    (:directory "folder-symbolic")
    (:file "text-x-generic-symbolic")
    (:other "dialog-question-symbolic")))

(defun entry-size-text (entry)
  "Return the size of ENTRY as shown in the list. A directory has none."
  (if (entry-directory-p entry)
      ""
      (human-size (entry-size entry))))

(defun entry-mtime-text (entry)
  "Return the time ENTRY was last changed, as shown in the list."
  (format-mtime (entry-mtime entry)))
