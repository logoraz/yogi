(defpackage :yogi/workbench/viewer
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-keymap
                #:run-command
                #:run-key)
  (:import-from :yogi/core/viewer
                #:define-viewer
                #:open-viewer-buffer
                #:retarget-viewer-buffer
                #:turn-viewer-buffer
                #:viewer-buffer-path
                #:viewer-file-p
                #:viewer-neighbor)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-path)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/pane
                #:*entry-open-functions*
                #:alert-pane
                #:pane-buffer
                #:pane-frame
                #:pane-prompt
                #:pane-typing-p
                #:refresh-status-line
                #:say-pane)
  (:export #:adjust-viewer
           #:reload-viewer
           #:viewer-keymaps
           #:viewer-key
           #:open-entry-as-viewer)
  (:documentation "The keys and the commands of a pane that shows a file as
it looks, an image for now.

The keys are those of the :VIEWER keymap, which work while a viewer buffer
is shown, after Emacs in its image mode: + and - zoom, 0 fits the file to
the pane, 1 shows it as big as it is, r and R turn it to the right and to
the left, n and p show the next file and the one before in the folder, and
q goes back. What draws the file answers ADJUST-VIEWER and RELOAD-VIEWER,
and keeps how far the file is zoomed and turned in its buffer.

A file that has a viewer is opened by one from a listing, as a text is
opened as text, unless the setting :OPEN-VIEWERS says not to."))

(in-package :yogi/workbench/viewer)

;;; Code:

(defgeneric adjust-viewer (view action)
  (:documentation "Change how the pane VIEW shows its file: ACTION is one of
:ZOOM-IN, :ZOOM-OUT, :FIT, which shows all of the file, and :ACTUAL, which
shows it as big as it is. The turns are kept in the buffer, and so
:TURN-RIGHT and :TURN-LEFT are done here, and then the file is drawn
again."))

(defgeneric reload-viewer (view)
  (:documentation "Draw the file of the viewer buffer that the pane VIEW
shows again, as the buffer has it: its file, its turns and its zoom."))

(define-keymap :viewer
  "Keys for a pane that shows a file as it looks, which do nothing while a
question is open. The context is the view of the pane.")

(defgeneric viewer-keymaps (buffer)
  (:documentation "Return the names of the keymaps that the keys of a pane
that shows the viewer buffer BUFFER are looked up in, the first to answer
being the one that is used.")
  (:method (buffer)
    (declare (ignore buffer))
    '(:viewer)))

(defun viewer-pane-p (view)
  "True when the pane VIEW shows a viewer buffer."
  (eq (buffer-kind (pane-buffer view)) :viewer))

(defun viewer-key (view keyval state)
  "Do what the key with the key value KEYVAL does in VIEW, as the :VIEWER
keymap has it, if it does anything. Return true if it did. Nothing is done
while the location is being typed or a question is open, or when the pane
shows no viewer."
  (when (and (viewer-pane-p view)
             (not (pane-typing-p view))
             (not (pane-prompt view)))
    (some (lambda (keymap) (run-key keymap keyval state view))
          (viewer-keymaps (pane-buffer view)))))

(defun turn-view (view quarters)
  "Turn the file of the pane VIEW by QUARTERS quarter turns, and draw it
again."
  (turn-viewer-buffer (pane-buffer view) quarters)
  (reload-viewer view))

(defun step-view (view step)
  "Show the file STEP places on in the folder in the pane VIEW, in the
place of the one it shows, or say that there is no other."
  (let* ((buffer (pane-buffer view))
         (next (viewer-neighbor (viewer-buffer-path buffer) step)))
    (cond (next
           (retarget-viewer-buffer buffer next)
           (reload-viewer view)
           (refresh-status-line view))
          (t (say-pane view "No other file of this kind in the folder")))))

(define-command :viewer-zoom-in (view)
  "Zoom in on the file that is shown."
  (adjust-viewer view :zoom-in))

(define-command :viewer-zoom-out (view)
  "Zoom out from the file that is shown."
  (adjust-viewer view :zoom-out))

(define-command :viewer-fit (view)
  "Show all of the file that is shown, as big as the pane lets it be."
  (adjust-viewer view :fit))

(define-command :viewer-actual (view)
  "Show the file that is shown as big as it is."
  (adjust-viewer view :actual))

(define-command :viewer-turn-right (view)
  "Turn the file that is shown a quarter turn to the right."
  (turn-view view 1))

(define-command :viewer-turn-left (view)
  "Turn the file that is shown a quarter turn to the left."
  (turn-view view -1))

(define-command :viewer-next (view)
  "Show the next file of this kind in the folder."
  (step-view view 1))

(define-command :viewer-previous (view)
  "Show the file of this kind before this one in the folder."
  (step-view view -1))

(define-command :viewer-quit (view)
  "Close the file that is shown, going back to where it was opened."
  (run-command :close-buffer (pane-frame view)))

(bind-key :viewer "+" :viewer-zoom-in)
(bind-key :viewer "=" :viewer-zoom-in)
(bind-key :viewer "-" :viewer-zoom-out)
(bind-key :viewer "0" :viewer-fit)
(bind-key :viewer "1" :viewer-actual)
(bind-key :viewer "r" :viewer-turn-right)
(bind-key :viewer "R" :viewer-turn-left)
(bind-key :viewer "n" :viewer-next)
(bind-key :viewer "p" :viewer-previous)
(bind-key :viewer "SPC" :viewer-next)
(bind-key :viewer "BackSpace" :viewer-previous)
(bind-key :viewer "q" :viewer-quit)

;;; Opening

(define-viewer :image
  :types '("png" "jpg" "jpeg" "gif" "bmp" "tif" "tiff" "webp" "ico"
           "svg"))

(defun open-entry-as-viewer (view entry)
  "Open ENTRY, a file, in the pane VIEW with the viewer that is for it,
and return true. Otherwise do nothing."
  (and (not (entry-directory-p entry))
       (viewer-file-p (entry-path entry))
       (let ((buffer (open-viewer-buffer (entry-path entry))))
         (handler-case (progn (show-buffer view buffer) t)
           (error (condition)
             (alert-pane view (princ-to-string condition))
             nil)))))

(pushnew 'open-entry-as-viewer *entry-open-functions*)
