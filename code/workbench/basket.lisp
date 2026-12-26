(defpackage :yogi/workbench/basket
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-current-key
                #:basket-field-delay
                #:basket-item
                #:basket-item-basket
                #:basket-item-open-p
                #:basket-refresh
                #:favorites
                #:directory-p
                #:item-action
                #:item-heading-p
                #:item-key
                #:item-name
                #:item-path
                #:notify-basket
                #:make-row
                #:row-depth
                #:row-item
                #:row-open-p
                #:shelf
                #:shelf-add
                #:shelf-member-p
                #:shelf-remove)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate
                #:open-entry)
  (:import-from :yogi/core/files
                #:hit-directory-p
                #:hit-name
                #:hit-path
                #:home-directory
                #:make-entry
                #:normalize-path
                #:parent-directory
                #:stat-entry
                #:trash-directory
                #:join-path)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command)
  (:import-from :yogi/workbench/window
                #:act
                #:act-load
                #:*action-basket*
                #:*files-changed-functions*
                #:frame-active
                #:frame-rail
                #:pane-baskets
                #:pane-directory
                #:pane-frame
                #:rail-show
                #:alert
                #:say
                #:show-home)
  (:import-from :yogi/workbench/dired
                #:ask-delete
                #:ask-empty-trash
                #:ask-trash)
  (:import-from :yogi/workbench/buffer
                #:buffer-closable-p
                #:close-text-buffer
                #:go-to-buffer
                #:open-text-file
                #:peek-buffer
                #:show-buffer)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:scratch-buffer
                #:text-buffer-modified-p
                #:the-scribe-buffer)
  (:import-from :yogi/core/rail
                #:buffer-group-buffers
                #:create-project-entry
                #:rename-project-entry
                #:find-rail-basket
                #:project-root
                #:set-project-root)
  (:import-from :yogi/workbench/echelon
                #:ask-path)
  (:export #:project-item-menu
           #:place-item-menu
           #:open-recent-place
           #:open-recent-project
           #:rename-entry
           #:page
           #:page-frame
           #:page-name
           #:page-basket
           #:page-rows
           #:page-keep
           #:page-token
           #:page-scheduled-p
           #:register-page
           #:find-page
           #:frame-pages
           #:selected-index
           #:selected-item
           #:toggle-item
           #:do-action
           #:activate-item
           #:heading-rows
           #:fill-page
           #:fill-scheduled
           #:later
           #:schedule-fill
           #:schedule-refresh
           #:perform-action
           #:select-match
           #:open-hit
           #:bookmarks
           #:toggle-bookmark
           #:scribe-of
           #:create-entry)
  (:documentation "The baskets of the sidebar as state, and the project they
show.

What the items of a basket do when they are chosen,
whatever shows them: go to a place, open a file, show a buffer, run a
command, go to a match of a search. A bookmark is put among the
bookmarks or taken off, with C-d.

Opening a directory or a project, closing it, and
making files and directories in it, whatever shows the project. C-x p d
opens a directory, C-x p p a project, C-x p c closes it and C-x p w shows
the Scribe page."))

(in-package :yogi/workbench/basket)


;;; Code:

(defclass page ()
  ((frame :initarg :frame :reader page-frame
          :documentation "The window the page is drawn in.")
   (name :initarg :name :reader page-name
         :documentation "What the rail calls the page.")
   (basket :initarg :basket :reader page-basket
           :documentation "What the page draws.")
   (rows :initform #() :accessor page-rows :type vector
         :documentation "A vector of (ROW . OWNER) pairs, OWNER being the
basket the row's item is of, which is that of its heading when it is under
one.")
   (keep :initform nil :accessor page-keep
         :documentation "The key of the item to choose again when the rows
are made again.")
   (token :initform 0 :accessor page-token
          :documentation "Counts the changes of an input, so that only the
last of a few starts a search.")
   (scheduled-p :initform nil :accessor page-scheduled-p
                :documentation "True while a new making of the rows waits."))
  (:documentation "One basket drawn in a window, as state. The toolkit
makes a subclass that adds what it draws it in."))

(defvar *pages* (make-hash-table :test #'eq :weakness :key)
  "The pages of each frame, as a list.")

(defun register-page (frame page)
  "Note PAGE as one of the pages of FRAME."
  (push page (gethash frame *pages*)))

(defgeneric selected-index (page)
  (:documentation "Return the index of the chosen row of PAGE, or NIL."))

(defgeneric fill-page (page)
  (:documentation "Make PAGE show its basket as it is now."))

(defgeneric later (page delay function)
  (:documentation "Call FUNCTION, with no arguments, once, after DELAY
milliseconds, or as soon as nothing else is to be done when DELAY is 0."))

(defgeneric select-match (view path line start end)
  (:documentation "Select the text from column START to column END of the
LINE, which counts from one, of the file at PATH, in the text that the
pane VIEW shows, and show it."))

(defun open-hit (view hit)
  "Open HIT in the pane VIEW: go into a directory, and open a file with
its program."
  (let* ((browser (pane-directory view))
         (path (hit-path hit))
         (entry (make-entry
                 :name (hit-name hit)
                 :path path
                 :kind (if (hit-directory-p hit) :directory :file))))
    (if (hit-directory-p hit)
        (progn
          (show-home view)
          (act-load view path (lambda () (open-entry browser entry))))
        (act view (lambda () (open-entry browser entry))))))

(defgeneric perform-action (kind frame &rest arguments)
  (:documentation "Do what an action of the kind KIND means, for the
window FRAME. An item says what it means by ITEM-ACTION, a list of its
kind and ARGUMENTS."))

(defun bookmarks (view)
  "Return the basket of VIEW that holds the bookmarks, if it has one."
  (find-if (lambda (basket) (typep basket 'shelf))
           (pane-baskets view)))

(defun toggle-bookmark (view)
  "Put the location of the browser of VIEW among the bookmarks, or take
it off if it is there. Say nothing when there is no basket for them."
  (let ((shelf (bookmarks view))
        (location (directory-location (pane-directory view))))
    (when shelf
      (act view (lambda ()
                  (if (shelf-member-p shelf location)
                      (shelf-remove shelf location)
                      (shelf-add shelf location)))))))

(defmethod perform-action ((kind (eql :visit)) frame &rest arguments)
  (let ((view (frame-active frame))
        (path (first arguments)))
    (act-load view path
              (lambda ()
                (navigate (pane-directory view) path)))))

(defmethod perform-action ((kind (eql :open)) frame &rest arguments)
  (open-text-file (frame-active frame) (first arguments)))

(defmethod perform-action ((kind (eql :buffer)) frame &rest arguments)
  (go-to-buffer frame (first arguments)))

(defmethod perform-action ((kind (eql :peek)) frame &rest arguments)
  (peek-buffer frame (first arguments)))

(defmethod perform-action ((kind (eql :command)) frame &rest arguments)
  (run-command (first arguments) frame))

(defmethod perform-action ((kind (eql :call)) frame &rest arguments)
  (funcall (first arguments) frame))

(defun close-group-buffers (frame group)
  "Close the buffers of GROUP, a section of the list of buffers, that can
be closed, in FRAME, and leave the texts that have unsaved changes, which
it says how many there are. Return how many were closed."
  (let ((closed 0)
        (kept 0))
    (dolist (buffer (copy-list (buffer-group-buffers group)))
      (when (buffer-closable-p buffer)
        (if (and (eq (buffer-kind buffer) :text)
                 (not (typep buffer 'scratch-buffer))
                 (text-buffer-modified-p buffer))
            (incf kept)
            (progn (close-text-buffer frame buffer)
                   (incf closed)))))
    (say frame (format nil "Closed ~D buffer~:P~:[~;, kept ~:*~D with ~
unsaved changes~]" closed (and (plusp kept) kept)))
    closed))

(defmethod perform-action ((kind (eql :close-buffers)) frame &rest arguments)
  (close-group-buffers frame (first arguments)))

(define-command :toggle-bookmark (view)
  "Put the current place among the bookmarks, or take it off."
  (toggle-bookmark view))

(bind-key :pane "C-d" :toggle-bookmark)

(defmethod perform-action ((kind (eql :name)) frame &rest arguments)
  (let ((view (frame-active frame))
        (hit (first arguments)))
    (unless (and (not (hit-directory-p hit))
                 (open-text-file view (hit-path hit)))
      (open-hit view hit))))

(defmethod perform-action ((kind (eql :match)) frame &rest arguments)
  (destructuring-bind (path line start end) arguments
    (let ((view (frame-active frame)))
      (when (open-text-file view path)
        (select-match view path line start end)))))


(defun frame-pages (frame)
  "Return the pages of FRAME, which are those of the rail."
  (gethash frame *pages*))

(defun find-page (frame name)
  "Return the page that the rail of FRAME calls NAME, or NIL."
  (find name (frame-pages frame) :key #'page-name :test #'string=))

(defun selected-item (page)
  "Return the item of the chosen row of PAGE, or NIL."
  (let ((index (selected-index page)))
    (and index
         (< -1 index (length (page-rows page)))
         (row-item (car (aref (page-rows page) index))))))

(defun toggle-item (page item)
  "Open ITEM of PAGE if it is shut, and shut it if it is open, and choose
it again when the rows are made again."
  (let ((basket (page-basket page)))
    (setf (page-keep page) (item-key item)
          (basket-item-open-p basket item)
          (not (basket-item-open-p basket item)))))

(defun do-action (page action &optional item)
  "Do ACTION, a list of its kind and arguments, for PAGE, as a click on a
row or on a button of it means: ITEM is the row that it is for, if there
is one. A :BASKET action goes to the basket, with the chosen item, and a
:TOGGLE opens or shuts ITEM."
  (let ((*action-basket* (page-basket page)))
    (do-action-in page action item)))

(defun do-action-in (page action item)
  "Do ACTION for PAGE and ITEM, as DO-ACTION says."
  (case (first action)
    (:basket (apply #'basket-act (page-basket page) (second action)
                    (or item (selected-item page)) (cddr action)))
    (:toggle (when item (toggle-item page item)))
    (:keep (let ((key (basket-current-key (page-basket page))))
             (when key
               (setf (page-keep page) key)
               (notify-basket (page-basket page)))))
    (t (apply #'perform-action (first action) (page-frame page)
              (rest action)))))

(defun activate-item (page item)
  "Do what ITEM of PAGE says is done when it is chosen."
  (do-action page (item-action item) item))

(defun heading-rows (rows)
  "Return ROWS as a list of (ROW . OWNER) pairs, OWNER being the basket
of the heading a row is under, or NIL, and without the headings that have
nothing under them. A row under a heading is not indented for it."
  (let ((pairs '())
        (owner nil))
    (loop :for (row . more) :on rows
          :do (let ((item (row-item row)))
                (cond ((item-heading-p item)
                       (setf owner (and (typep item 'basket-item)
                                        (basket-item-basket item)))
                       (when (and more
                                  (> (row-depth (first more))
                                     (row-depth row)))
                         (push (cons row nil) pairs)))
                      (owner
                       (push (cons (make-row :item item
                                             :depth (max 0 (1- (row-depth
                                                                row)))
                                             :open-p (row-open-p row))
                                   owner)
                             pairs))
                      (t (push (cons row nil) pairs)))))
    (nreverse pairs)))

(defun schedule-fill (page)
  "Make the rows of PAGE again soon, once for any number of changes that
come before it is done, unless they are made sooner, as FILL-SCHEDULED
does."
  (unless (page-scheduled-p page)
    (setf (page-scheduled-p page) t)
    (later page 0
           (lambda ()
             (when (page-scheduled-p page)
               (setf (page-scheduled-p page) nil)
               (fill-page page))))))

(defun fill-scheduled (page)
  "Make the rows of PAGE again now, if that was waited for, so that they
show what changed."
  (when (page-scheduled-p page)
    (setf (page-scheduled-p page) nil)
    (fill-page page)))

(defun schedule-refresh (page key)
  "Search again after the pause that the basket of PAGE wants after the
input KEY changed, unless another change comes before it ends."
  (let ((delay (basket-field-delay (page-basket page) key)))
    (when delay
      (let ((token (incf (page-token page))))
        (later page delay
              (lambda ()
                (when (= token (page-token page))
                  (basket-refresh (page-basket page)))))))))


;;; Project

(defun scribe-of (frame)
  "Return the Scribe basket of the window FRAME, or NIL."
  (find-rail-basket (frame-rail frame) "scribe"))

(defun project-item-menu (view item)
  "Return the items of the menu of the file or directory ITEM of the
project tree, as the context menu takes them, for the pane VIEW: to put
it, which is typed in its row, to put it in the trash, or to delete it for
good, which asks first."
  (let ((entry (stat-entry (parent-directory (item-path item))
                           (item-name item))))
    (when entry
      (let* ((frame (pane-frame view))
             (basket (and frame (scribe-of frame))))
        (append
         (when basket
           (list (cons "Rename..."
                       (lambda () (basket-act basket :rename item)))))
         (list (cons "Move to Trash"
                     (lambda () (ask-trash view (list entry))))
               (cons "Delete..."
                     (lambda () (ask-delete view (list entry))))))))))

(defun place-item-menu (view item)
  "Return the items of the menu of the place ITEM, such as one of the
favorites, as the context menu takes them, for the pane VIEW: to empty the
trash when ITEM is the trash, and nothing for any other place."
  (when (string= (string-right-trim "/" (item-path item))
                 (join-path (trash-directory) "files"))
    (list (cons "Empty Trash..."
                (lambda () (ask-empty-trash view))))))

(defun refresh-project (view)
  "Make the project tree of the window of VIEW list what is on disk
again, as files were made, copied, moved or removed."
  (let* ((frame (pane-frame view))
         (basket (and frame (scribe-of frame))))
    (when basket
      (basket-refresh basket))))

(pushnew 'refresh-project *files-changed-functions*)

(defun refresh-places (view)
  "Make the favorites of the window of VIEW work out their items again, as
files were put in the trash or taken out of it, so that the button of the
trash shows whether there is something in it."
  (dolist (basket (pane-baskets view))
    (when (typep basket 'favorites)
      (basket-refresh basket))))

(pushnew 'refresh-places *files-changed-functions*)

(defun create-entry (frame basket kind directory name)
  "Make the file or directory called NAME, as KIND says, in DIRECTORY of
the project BASKET. A new file is opened in the active pane of FRAME. Say
why when it cannot be done."
  (handler-case
      (let ((path (create-project-entry basket kind directory name)))
        (when (eq kind :file)
          (open-text-file (frame-active frame) path)))
    (error (condition)
      (alert frame (princ-to-string condition)))))

(defun rename-entry (frame basket path name)
  "Rename PATH, a file or directory of the project BASKET, to NAME, in the
directory it is in. Say why in FRAME when it cannot be done."
  (handler-case (rename-project-entry basket path name)
    (error (condition)
      (alert frame (princ-to-string condition)))))

(defun existing-directory (frame path)
  "Return PATH normalized when it names a directory, else say so in
FRAME and return NIL."
  (let ((path (normalize-path path)))
    (if (directory-p path)
        path
        (progn (alert frame (format nil "~A is not a directory" path))
               nil))))

(defun start-text (frame)
  "Return where to start when asking for a directory in FRAME: the
location of the active pane, with a slash after it."
  (let ((location (directory-location
                   (pane-directory (frame-active frame)))))
    (if (string= location "/")
        location
        (concatenate 'string location "/"))))

(define-command :open-directory (frame)
  "Ask for a directory, and show its files as the project, whatever
it holds."
  (ask-path (frame-active frame) "Open directory:" (start-text frame)
            (lambda (path)
              (let ((directory (existing-directory frame path)))
                (when directory
                  (set-project-root (scribe-of frame) directory))))))

(define-command :open-project (frame)
  "Ask for a path, and show the files of the project it is in, which is
found by the markers above it, or those of the directory when there are
none."
  (ask-path (frame-active frame) "Open project:" (start-text frame)
            (lambda (path)
              (let ((directory (existing-directory
                                frame
                                (if (directory-p path)
                                    path
                                    (parent-directory path)))))
                (when directory
                  (set-project-root (scribe-of frame)
                                    (or (project-root directory)
                                        directory)))))))

(define-command :close-project (frame)
  "Close the project, and show the Scribe page in the active pane."
  (set-project-root (scribe-of frame) nil)
  (show-buffer (frame-active frame) (the-scribe-buffer)))

(defun open-recent-place (frame path)
  "Show the directory PATH in the active pane of FRAME."
  (let ((view (frame-active frame)))
    (show-home view)
    (act-load view path
              (lambda () (navigate (pane-directory view) path)))))

(defun open-recent-project (frame path)
  "Open the directory PATH as the project, and show its tree, which is
the Scribe view of the sidebar."
  (when (existing-directory frame path)
    (set-project-root (scribe-of frame) path)
    (rail-show frame "scribe")))

(define-command :open-home (frame)
  "Show the home directory in the active pane."
  (open-recent-place frame (home-directory)))

(define-command :show-scribe-page (frame)
  "Show the Scribe page in the active pane."
  (show-buffer (frame-active frame) (the-scribe-buffer)))

(define-command :show-scribe (frame)
  "Show the tree of Scribe in the sidebar, which is shown if it was
hidden."
  (rail-show frame "scribe"))

(bind-key :frame "C-x p d" :open-directory)

(bind-key :frame "C-x p p" :open-project)

(bind-key :frame "C-x p c" :close-project)

(bind-key :frame "C-x p w" :show-scribe-page)
