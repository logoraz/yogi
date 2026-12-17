(defpackage :yogi/view/gtk/dired
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:label-text)
  (:import-from :yogi/core/dired
                #:directory-location
                #:directory-marks
                #:can-go-up-p
                #:go-up
                #:invert-marks
                #:mark-entry
                #:marked-entries
                #:open-entry
                #:refresh
                #:unmark-all
                #:unmark-entry)
  (:import-from :yogi/core/process
                #:disable-doas
                #:doas-active-p
                #:enable-doas)
  (:import-from :yogi/core/process
                #:start-job)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/core/files
                #:entry-name
                #:entry-path)
  (:import-from :yogi/core/files
                #:in-trash-p
                #:perform)
  (:import-from :yogi/core/files
                #:parent-directory
                #:path-segments
                #:resolve-path)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:act-load
                #:act-open
                #:browser-view-directory
                #:browser-view-listing-p
                #:shelf-list-focused-p
                #:browser-view-peer
                #:browser-view-prompt
                #:browser-view-status-label
                #:refresh-echo
                #:resolve-view
                #:show-status
                #:toggle-hidden-listing)
  (:import-from :yogi/view/gtk/listing
                #:entry-at-point
                #:move-point
                #:refresh-marks
                #:toggle-view-mode)
  (:import-from :yogi/view/gtk/location
                #:connect-keys
                #:typing-p)
  (:import-from :yogi/view/gtk/minibuffer
                #:ask-path
                #:ask-secret
                #:ask-yes-or-no)
  (:export #:describe-entries
           #:result-text
           #:ask-transfer
           #:ask-rename
           #:ask-trash
           #:ask-delete
           #:toggle-doas
           #:connect-dired-keys)
  (:documentation "Keys for working on files, as Emacs dired has them:
m and u mark and unmark the file at the point and go down a line, U
takes every mark off and t swaps marked and unmarked. D puts files in
the trash, C copies them and R moves them, and X, or D in the trash,
deletes them for good, once yes is typed. Delete does what D does, and
Shift and Delete what X does. n and p, as Control+N and
Control+P, move the point, g lists the directory again and ^ goes up.

The commands work on the marked files, or on the one at the point when
none is marked. They do nothing while the location is being typed or a
question is open. C and R start by asking for the directory of the other
pane, if there is one."))

(in-package :yogi/view/gtk/dired)


;;; Code:

(defparameter *verbs*
  '((:copy "Copying" "Copied")
    (:move "Moving" "Moved")
    (:rename "Renaming" "Renamed")
    (:trash "Moving to the trash" "Moved to the trash")
    (:delete "Deleting" "Deleted"))
  "What each operation is called while it is going on and when it is
done.")

(defun targets (view)
  "Return the entries that a command in VIEW is for: the marked ones, or
else the one at the point, or none."
  (or (marked-entries (browser-view-directory view))
      (let ((entry (entry-at-point view)))
        (and entry (list entry)))))

(defun describe-entries (entries)
  "Return how to call ENTRIES in a message: the name of the one, or how
many there are."
  (if (rest entries)
      (format nil "~D items" (length entries))
      (format nil "~A" (entry-name (first entries)))))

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
  (let* ((peer (browser-view-peer view))
         (location (directory-location
                    (browser-view-directory (or peer view)))))
    (if (string= location "/")
        location
        (concatenate 'string location "/"))))

(defun finish-operation (view operation done failed)
  "Show the result of OPERATION, which is over, in VIEW: the directory
listed again, the marks off what was done and a line about it."
  (let ((browser (browser-view-directory view))
        (peer (browser-view-peer view)))
    (setf (directory-marks browser)
          (set-difference (directory-marks browser) done :test #'string=))
    (act view (lambda () (refresh browser)))
    (when peer
      (act peer (lambda () (refresh (browser-view-directory peer)))))
    (setf (label-text (browser-view-status-label view))
          (result-text (third (assoc operation *verbs*)) done failed))))

(defun start-operation (view operation entries destination)
  "Do OPERATION to ENTRIES in the background, so that the window stays
alive for a long copy, and show the result in VIEW when it is done."
  (let ((paths (mapcar #'entry-path entries)))
    (setf (label-text (browser-view-status-label view))
          (format nil "~A ~A..." (second (assoc operation *verbs*))
                  (describe-entries entries)))
    (bt2:make-thread
     (lambda ()
       (multiple-value-bind (done failed)
           (perform operation paths destination)
         (glib:idle-add
          (lambda ()
            (finish-operation view operation done failed)
            nil))))
     :name "yogi-operation")))

(defun ask-transfer (view operation verb &optional (entries (targets view)))
  "Ask where to take ENTRIES, which are the target entries of VIEW unless
given, and OPERATION, :COPY or :MOVE, them there. VERB, such as Copy,
starts the question."
  (let ((browser (browser-view-directory view)))
    (when entries
      (ask-path view (format nil "~A ~A to:" verb (describe-entries entries))
                (destination-hint view)
                (lambda (text)
                  (let ((destination (resolve-path
                                      (string-trim " " text)
                                      (directory-location browser))))
                    (if (directory-p destination)
                        (start-operation view operation entries destination)
                        (setf (label-text (browser-view-status-label view))
                              (format nil "Not a directory: ~A"
                                      destination)))))))))

(defun ask-rename (view &optional (entries (targets view)))
  "Ask for a new name for the first of ENTRIES, which are the target
entries of VIEW unless given, in an entry that starts out with its path,
and rename it, in the background, to what is typed. A name with no
slash is in the same directory."
  (let ((entry (first entries)))
    (when entry
      (ask-path view (format nil "Rename ~A to:" (entry-name entry))
                (entry-path entry)
                (lambda (text)
                  (let ((name (string-trim " " text)))
                    (if (or (string= name "")
                            (string= name (entry-path entry)))
                        (setf (label-text (browser-view-status-label view))
                              "Not renamed")
                        (start-operation
                         view :rename (list entry)
                         (resolve-path name
                                       (directory-location
                                        (browser-view-directory view)))))))))))

(defun ask-delete (view &optional (entries (targets view)))
  "Ask whether to delete ENTRIES, which are the target entries of VIEW
unless given, for good, and do it if the answer is yes. The answer is
typed in full, since there is no taking it back."
  (when entries
    (ask-path view
              (format nil "Delete ~A? Type yes:"
                      (describe-entries entries))
              ""
              (lambda (text)
                (if (string-equal (string-trim " " text) "yes")
                    (start-operation view :delete entries nil)
                    (setf (label-text (browser-view-status-label view))
                          "Not deleted"))))))

(defun ask-trash (view &optional (entries (targets view)))
  "Ask whether to put ENTRIES, which are the target entries of VIEW
unless given, in the trash, and do it if the answer is y. In the trash
itself, ask to delete them instead."
  (cond ((null entries) nil)
        ((in-trash-p (directory-location (browser-view-directory view)))
         (ask-delete view entries))
        (t
         (ask-yes-or-no view
                        (format nil "Move ~A to the trash?"
                                (describe-entries entries))
                        (lambda ()
                          (start-operation view :trash entries nil))))))

(defun mark-at-point (view function)
  "Call FUNCTION with the browser of VIEW and the entry at the point, then
go down a line."
  (let ((entry (entry-at-point view)))
    (when entry
      (funcall function (browser-view-directory view) entry)
      (move-point view 1)
      (refresh-marks view)
      (show-status view))))

(defun change-marks (view function)
  "Call FUNCTION with the browser of VIEW, which changes the marks, and
show what it did."
  (funcall function (browser-view-directory view))
  (refresh-marks view)
  (show-status view))

(define-command :mark (view)
  "Mark the entry at the point, and go down a line."
  (mark-at-point view #'mark-entry))

(define-command :unmark (view)
  "Take the mark off the entry at the point, and go down a line."
  (mark-at-point view #'unmark-entry))

(define-command :unmark-all (view)
  "Take every mark off."
  (change-marks view #'unmark-all))

(define-command :invert-marks (view)
  "Mark what is not marked, and unmark what is."
  (change-marks view #'invert-marks))

(define-command :next-line (view)
  "Move the point down a line."
  (move-point view 1))

(define-command :previous-line (view)
  "Move the point up a line."
  (move-point view -1))

(define-command :toggle-view-mode (view)
  "Show the entries as a list, or as a grid."
  (toggle-view-mode view))

(define-command :refresh (view)
  "List the directory again."
  (act-load view (directory-location (browser-view-directory view))
            (lambda () (refresh (browser-view-directory view)))))

(define-command :go-up (view)
  "Go to the directory above this one."
  (let ((browser (browser-view-directory view)))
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

(defun say-doas (view text)
  "Say TEXT on the status line of VIEW, and have the echo area show
whether doas is on."
  (setf (label-text (browser-view-status-label view)) text)
  (refresh-echo view))

(defun toggle-doas (view)
  "Turn doas off when it is on. Otherwise ask for the password in VIEW,
check it in the background, as doas may take a while to refuse a wrong
one, and turn doas on, so that the file operations of dired are done as
root, until it is turned off."
  (cond ((doas-active-p)
         (disable-doas)
         (say-doas view "doas is off"))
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

(define-command :trash (view)
  "Ask to put the marked entries, or the one at the point, in the trash."
  (ask-trash view))

(define-command :delete (view)
  "Ask to delete the marked entries, or the one at the point, for good."
  (ask-delete view))

(define-command :copy (view)
  "Ask where to copy the marked entries, or the one at the point."
  (ask-transfer view :copy "Copy"))

(define-command :move (view)
  "Ask where to move the marked entries, or the one at the point."
  (ask-transfer view :move "Move"))

(define-command :rename (view)
  "Ask for a new name for the entry at the point, or the first marked."
  (ask-rename view))

(bind-key :dired "r" :rename)
(bind-key :dired "F2" :rename)
(bind-key :dired "Return" :open-entry)
(bind-key :dired "m" :mark)
(bind-key :dired "u" :unmark)
(bind-key :dired "U" :unmark-all)
(bind-key :dired "t" :invert-marks)
(bind-key :dired "n" :next-line)
(bind-key :dired "C-n" :next-line)
(bind-key :dired "p" :previous-line)
(bind-key :dired "C-p" :previous-line)
(bind-key :dired "(" :toggle-view-mode)
(bind-key :dired "g" :refresh)
(bind-key :dired "^" :go-up)
(bind-key :dired "D" :trash)
(bind-key :dired "Delete" :trash)
(bind-key :dired "X" :delete)
(bind-key :dired "S-Delete" :delete)
(bind-key :dired "C" :copy)
(bind-key :dired "R" :move)
(bind-key :dired "!" :doas)
(bind-key :dired "." :toggle-hidden)

(defun dired-key (view keyval state)
  "Do what the key with the key value KEYVAL does in VIEW, as the :DIRED
keymap has it, if it does anything. Return true if it did."
  (run-key :dired keyval state view))

(defun connect-dired-keys (source window)
  "Make the keys of this file work in WINDOW for the view that SOURCE
stands for, except while the location is being typed or a question is
open."
  (connect-keys window
                (lambda (keyval state)
                  (let ((view (resolve-view source)))
                    (unless (or (typing-p view)
                                (browser-view-prompt view)
                                (shelf-list-focused-p view)
                                (not (browser-view-listing-p view)))
                      (dired-key view keyval state))))))
