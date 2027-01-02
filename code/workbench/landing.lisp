;;; The landing of each view of the rail.

(defpackage :yogi/workbench/landing
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-name
                #:text-buffer-path
                #:the-scratch-buffer
                #:the-dired-buffer
                #:dired-splash
                #:the-buffers-buffer
                #:the-extensions-buffer
                #:the-search-buffer
                #:the-scribe-buffer
                #:the-yogit-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/basket
                #:notify-basket)
  (:import-from :yogi/core/rail
                #:find-rail-basket
                #:rail-entry-name)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/pane
                #:*entering-entry*
                #:act-load
                #:*rest-function*
                #:pane-back
                #:pane-frame
                #:pane-buffer
                #:pane-directory
                #:pane-listing-p)
  (:import-from :yogi/workbench/frame
                #:close-view
                #:frame-active
                #:frame-layout
                #:frame-layouts
                #:frame-memory
                #:frame-rail
                #:frame-views
                #:other-view
                #:rail-current
                #:rail-focus
                #:rail-show
                #:say
                #:split-frame
                #:swap-views)
  (:export #:enter-rail-view
           #:jump-to-rail
           #:rail-view-of
           #:show-rail-page
           #:show-start-page
           #:step-rail)
  (:documentation "What goes with each view of the rail: the landing
buffer that the active pane shows when the view is chosen, and the
buffers that the view owns, which is how the view that goes with a buffer
is found.

Choosing a view from outside it, with its button on the rail, with C-x v
and a letter or with C-Tab and C-S-Tab, enters it: the landing buffer is
shown in the active pane, if the pane shows a buffer that some view owns.
A file that is being edited, a terminal or any other buffer that no view
owns is never taken from the pane. The window split in two belongs to the
view it was split in: entering another view leaves one pane, and entering
the view again brings the second pane back as it was. What is done inside
a view, such as looking at the buffers of the Buffers view, enters
nothing. The other way,
a pane that shows a buffer that a view owns makes the sidebar show that
view, which is FOLLOW-PANE of the toolkit.

C-x v d, s, b, p, g and e jump to Dired, Search, Buffers, Scribe, Yogit
and Extensions, and C-Tab and C-S-Tab go to the next and the previous
one, round the rail."))

(in-package :yogi/workbench/landing)


;;; Code:

(defstruct (landing (:copier nil))
  "What a view of the rail shows and owns. VIEW is its name on the rail.
BUFFER is a function of the frame that returns the buffer that is its
landing, or NIL for none. OWNS is a function of a buffer that is true for
the buffers that belong to the view. ENTER is a function of the frame
that is called whenever the view is entered, to bring what it shows up to
date."
  (view "" :type string :read-only t)
  (buffer (constantly nil) :type function :read-only t)
  (owns (constantly nil) :type function :read-only t)
  (enter (constantly nil) :type function :read-only t))

(defun directory-landing (frame)
  "Return the directory that the active pane of FRAME browses."
  (pane-directory (frame-active frame)))

(defun scribe-landing (frame)
  "Return the Scribe buffer, or the scratch buffer when the setting
:SHOW-SCRIBE-PAGE is off."
  (declare (ignore frame))
  (if (setting :show-scribe-page)
      (the-scribe-buffer)
      (the-scratch-buffer)))

(defun buffers-landing (frame)
  "Return the page that Buffers lands on."
  (declare (ignore frame))
  (the-buffers-buffer))

(defun search-landing (frame)
  "Return the page that Search lands on."
  (declare (ignore frame))
  (the-search-buffer))

(defun yogit-landing (frame)
  "Return the page that Yogit lands on."
  (declare (ignore frame))
  (the-yogit-buffer))

(defun extensions-landing (frame)
  "Return the page that Extensions lands on."
  (declare (ignore frame))
  (the-extensions-buffer))

(defun refresh-yogit (frame)
  "Make the basket of Yogit of FRAME look again at the directory it
is in, as it is when the view is entered."
  (let ((basket (find-rail-basket (frame-rail frame) "yogit")))
    (when basket
      (notify-basket basket))))

(defparameter *landings*
  (list (make-landing
         :view "places" :buffer #'directory-landing
         :owns (lambda (buffer)
                 (or (eq (buffer-kind buffer) :directory)
                     (typep buffer 'dired-splash))))
        (make-landing
         :view "search" :buffer #'search-landing
         :owns (lambda (buffer)
                 (and (eq (buffer-kind buffer) :splash)
                      (string= (buffer-name buffer) "*search-page*"))))
        (make-landing
         :view "buffers" :buffer #'buffers-landing
         :owns (lambda (buffer)
                 (and (eq (buffer-kind buffer) :splash)
                      (string= (buffer-name buffer) "*buffers*"))))
        (make-landing
         :view "scribe" :buffer #'scribe-landing
         :owns (lambda (buffer)
                 (or (eq (buffer-kind buffer) :scribe)
                     (eq buffer (the-scratch-buffer)))))
        (make-landing
         :view "yogit" :buffer #'yogit-landing :enter #'refresh-yogit
         :owns (lambda (buffer)
                 (and (eq (buffer-kind buffer) :splash)
                      (string= (buffer-name buffer) "*yogit*"))))
        (make-landing
         :view "extensions" :buffer #'extensions-landing
         :owns (lambda (buffer)
                 (and (eq (buffer-kind buffer) :splash)
                      (string= (buffer-name buffer) "*extensions*")))))
  "The landings of the views of the rail, in the order of the rail.")

(defun rail-view-of (buffer)
  "Return the name of the view of the rail that owns BUFFER, or NIL when
none does."
  (let ((landing (find-if (lambda (landing)
                            (funcall (landing-owns landing) buffer))
                          *landings*)))
    (and landing (landing-view landing))))

(defun leave-layout (frame)
  "Close the pane of FRAME that is not the active one, if there is one,
and keep what it showed, and which side it was on, under the view that
the panes are laid out for, to bring it back. When the window is not
split, keep nothing."
  (let ((other (other-view frame))
        (layouts (frame-layouts frame)))
    (cond (other
           (setf (gethash (frame-layout frame) layouts)
                 (list (pane-buffer other)
                       (directory-location (pane-directory other))
                       (if (eq other (first (frame-views frame)))
                           :left
                           :right)))
           (close-view frame other))
          (t (remhash (frame-layout frame) layouts)))))

(defun restore-layout (frame name)
  "Split the window of FRAME again, if it was split when the view NAME was
left, and show in the new pane what the second pane showed: the directory
it browsed, or the buffer it showed when that is still open and is not a
directory. The new pane is on the side the second pane was on."
  (let ((saved (gethash name (frame-layouts frame))))
    (when (and saved (null (rest (frame-views frame))))
      (split-frame frame)
      (let ((peer (other-view frame)))
        (when peer
          (destructuring-bind (buffer location &optional side) saved
            (if (and (not (eq (buffer-kind buffer) :directory))
                     (member buffer *buffers*))
                (show-buffer peer buffer)
                (act-load peer location
                          (lambda ()
                            (navigate (pane-directory peer)
                                      location))))
            (when (eq side :left)
              (swap-views frame))))))))

(defun rail-page (frame name)
  "Return the buffer that is the page of the view NAME of the rail of
FRAME, which is what it shows of itself: the directory of the active pane
for Dired, the Scribe page for Scribe, and the landing buffer of the
others."
  (let ((landing (find name *landings* :key #'landing-view
                                       :test #'string=)))
    (cond ((string= name "places")
           (the-dired-buffer))
          ((string= name "scribe")
           (the-scribe-buffer))
          (landing
           (funcall (landing-buffer landing) frame)))))

(defun view-rest (view)
  "Return the page of the view of the rail that the pane VIEW is laid out
for, which it rests on when the file it showed is closed and nothing is
before it, or NIL for Dired, whose page is the directory of the pane."
  (let* ((frame (pane-frame view))
         (name (and frame (frame-layout frame))))
    (and name
         (string/= name "places")
         (rail-page frame name))))

(setf *rest-function* 'view-rest)

(defun remembered-file (frame name)
  "Return the file that the main area of FRAME showed when the view NAME
was left, if it is still open, or NIL."
  (let ((buffer (gethash name (frame-memory frame))))
    (and buffer (member buffer *buffers*) buffer)))

(defun remember-file (frame name buffer)
  "Keep BUFFER, which the main area of FRAME shows as the view NAME is
left, to be brought back when it is entered again, if it is a file. When
it is not, the view has nothing to bring back."
  (if (and (eq (buffer-kind buffer) :text) (text-buffer-path buffer))
      (setf (gethash name (frame-memory frame)) buffer)
      (remhash name (frame-memory frame))))

(defun enter-rail-view (frame name &key page)
  "Enter the view NAME of the rail of FRAME: show in the active pane what
the view showed when it was left, if that is a file that is still open,
and otherwise its landing buffer. What the view that is left showed is
kept for it, if it is a file, and a file that was opened in a view is in
the stack of that view. The panes are laid out for the view that is
entered then: a split window is one pane in another view, and splits again
when the view it was split in is entered. With PAGE, the page of the view
is shown whatever the view remembers."
  (let* ((landing (find name *landings* :key #'landing-view
                                        :test #'string=))
         (view (frame-active frame))
         (old (frame-layout frame))
         (current (pane-buffer view))
         (remembered (and landing (not page)
                          (remembered-file frame name)))
         (buffer (and landing
                      (cond (page (rail-page frame name))
                            (remembered)
                            (t (funcall (landing-buffer landing)
                                        frame))))))
    (when landing
      (funcall (landing-enter landing) frame))
    (when buffer
      (unless (string= name old)
        (remember-file frame old current))
      ;; The buffer is shown before the other pane is closed, since
      ;; closing it selects the active pane, and the sidebar follows
      ;; what that pane shows, which must not be the buffer left.
      (unless (eq buffer current)
        (let ((*entering-entry* name))
          (show-buffer view buffer)))
      ;; What belongs to another view is not where the file was opened
      ;; from, so closing the file must not go back to it: not a page, and
      ;; not the directories that Dired showed meanwhile.
      (when (and remembered (not (eq remembered current)))
        (setf (pane-back view)
              (remove-if (lambda (old)
                           (let ((owner (rail-view-of old)))
                             (and owner (string/= owner name))))
                         (pane-back view))))
      (unless (string= name old)
        (leave-layout frame)
        (setf (frame-layout frame) name))
      (restore-layout frame name))))

(defun jump-to-rail (frame name)
  "Show the view NAME of the rail of FRAME, in the sidebar, which is shown
if it was hidden, enter it, and give the focus to it."
  (cond ((not (rail-show frame name))
         (say frame "There is no sidebar"))
        (t
         (enter-rail-view frame name)
         (unless (rail-focus frame name)
           (say frame "Nothing to focus here")))))

(defun step-rail (frame step)
  "Go STEP views along the rail of FRAME from the one that the sidebar
shows, round to the other end, and jump to it. With no view shown, a step
forward goes to the first one and a step back to the last."
  (let* ((names (mapcar #'rail-entry-name (frame-rail frame)))
         (count (length names))
         (at (position (rail-current frame) names :test #'equal)))
    (when (plusp count)
      (jump-to-rail frame
                    (nth (mod (cond (at (+ at step))
                                    ((plusp step) 0)
                                    (t -1))
                              count)
                         names)))))

(define-command :jump-places (frame)
  "Jump to the Dired view of the rail."
  (jump-to-rail frame "places"))

(define-command :jump-search (frame)
  "Jump to the Search view of the rail."
  (jump-to-rail frame "search"))

(define-command :jump-buffers (frame)
  "Jump to the Buffers view of the rail."
  (jump-to-rail frame "buffers"))

(define-command :jump-scribe (frame)
  "Jump to the Scribe view of the rail."
  (jump-to-rail frame "scribe"))

(define-command :jump-yogit (frame)
  "Jump to the Yogit view of the rail."
  (jump-to-rail frame "yogit"))

(define-command :jump-extensions (frame)
  "Jump to the Extensions view of the rail."
  (jump-to-rail frame "extensions"))

(defun show-start-page (frame)
  "Show the page of Dired in the active pane of FRAME, when the pane shows
a directory, as it does when yogi starts, so that the first thing seen is
the page, until a directory is chosen to be worked in."
  (let ((view (frame-active frame)))
    (when (eq (buffer-kind (pane-buffer view)) :directory)
      (show-buffer view (the-dired-buffer)))))

(defun show-rail-page (frame name)
  "Show the page of the view NAME of the rail of FRAME, in its sidebar,
which is shown if it was hidden, and in the active pane."
  (cond ((not (rail-show frame name))
         (say frame "There is no sidebar"))
        (t
         (enter-rail-view frame name :page t))))

(define-command :show-view-page (frame)
  "Show the page of the view that the sidebar shows, in the active pane,
over the file that it shows, which stays open."
  (let ((name (rail-current frame)))
    (if name
        (show-rail-page frame name)
        (say frame "No view is shown"))))

(define-command :next-rail-view (frame)
  "Jump to the next view of the rail, from the last one to the first."
  (step-rail frame 1))

(define-command :previous-rail-view (frame)
  "Jump to the previous view of the rail, from the first one to the last."
  (step-rail frame -1))

(bind-key :frame "C-x v d" :jump-places)

(bind-key :frame "C-x v s" :jump-search)

(bind-key :frame "C-x v b" :jump-buffers)

(bind-key :frame "C-x v p" :jump-scribe)

(bind-key :frame "C-x v g" :jump-yogit)

(bind-key :frame "C-x v e" :jump-extensions)

(bind-key :frame "C-x v v" :show-view-page)

(bind-key :frame-base "C-Tab" :next-rail-view)

(bind-key :frame-base "C-S-Tab" :previous-rail-view)
