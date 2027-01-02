(defpackage :yogi/workbench/basket
  (:use :cl)
  (:import-from :yogi/core/basket
                #:project-root
                #:subsection-item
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
                #:watch-basket
                #:project-name
                #:make-row
                #:row-depth
                #:row-item
                #:row-open-p
                #:bookmarks
                #:bookmarks-add
                #:bookmarks-member-p
                #:bookmarks-remove
                #:favorites
                #:favorites-add
                #:favorites-member-p
                #:favorites-remove)
  (:import-from :yogi/core/dired
                #:directory-location
                #:make-directory-buffer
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
  (:import-from :yogi/workbench/pane
                #:*entry-scope-function*
                #:act
                #:act-load
                #:*files-changed-functions*
                #:directory-buffers
                #:note-directory
                #:pane-baskets
                #:pane-buffer
                #:pane-directories
                #:pane-directory
                #:pane-frame
                #:show-home)
  (:import-from :yogi/workbench/preview
                #:preview-state)
  (:import-from :yogi/workbench/dired
                #:ask-delete
                #:ask-empty-trash
                #:ask-trash)
  (:import-from :yogi/workbench/buffer
                #:buffer-closable-p
                #:close-buffer-asking
                #:close-text-buffer
                #:go-to-buffer
                #:open-text-file
                #:peek-buffer
                #:show-buffer)
  (:import-from :yogi/core/buffer
                #:buffer-entries
                #:buffer-kind
                #:buffer-viewed
                #:buffer-size
                #:find-text-buffer
                #:make-text-buffer
                #:register-buffer
                #:unregister-buffer
                #:scratch-buffer
                #:text-buffer-path
                #:text-buffer-modified-p
                #:the-scribe-buffer)
  (:import-from :yogi/core/rail
                #:find-rail-basket)
  (:import-from :yogi/core/dired-basket
                #:place-section-item
                #:place-section-owner)

  (:import-from :yogi/core/context
                #:activate-context
                #:active-context
                #:add-context
                #:context-add-root
                #:context-item
                #:context-item-context
                #:context-kind
                #:context-scope
                #:contexts-default
                #:current-context
                #:default-context-p
                #:named-context
                #:context-name
                #:context-owns-p
                #:context-roots
                #:context-state
                #:contexts
                #:contexts-list
                #:delete-context
                #:find-context
                #:keep-context-state
                #:rename-context
                #:step-context)
  (:import-from :yogi/workbench/prompt
                #:ask-choice
                #:ask-path
                #:ask-text
                #:ask-yes-or-no)
  (:import-from :yogi/workbench/frame
                #:*action-basket*
                #:close-view
                #:split-frame
                #:select-view
                #:rail-show
                #:alert
                #:say
                #:frame-active
                #:frame-rail
                #:frame-layout
                #:frame-views)
  (:import-from :yogi/core/scribe-basket
                #:create-project-entry
                #:rename-project-entry
                #:set-project-root
                #:scribe-basket-root
                #:scribe-scope
                #:entry-files)
  (:import-from :yogi/core/projects
                #:pinned-projects
                #:pin-project
                #:step-pinned-project
                #:unpin-project)
  (:import-from :yogi/core/buffers-basket
                #:buffer-group-buffers
                #:listed-buffers)
  (:export #:project-item-menu
           #:place-item-menu
           #:context-item-menu
           #:switch-context
           #:contexts-of
           #:context-add-items
           #:keep-items
           #:save-active-context
           #:restore-active-context
           #:context-switcher-label
           #:entry-scope
           #:follow-project
           #:show-last-file
           #:context-switcher-items
           #:capture-state
           #:restore-state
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
           #:view-bookmarks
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

(defun view-bookmarks (view)
  "Return the basket of VIEW that holds the bookmarks, if it has one."
  (find-if (lambda (basket) (typep basket 'bookmarks))
           (pane-baskets view)))

(defun toggle-bookmark (view)
  "Put the location of the browser of VIEW among the bookmarks, or take
it off if it is there. Say nothing when there is no basket for them."
  (let ((bookmarks (view-bookmarks view))
        (location (directory-location (pane-directory view))))
    (when bookmarks
      (act view (lambda ()
                  (if (bookmarks-member-p bookmarks location)
                      (bookmarks-remove bookmarks location)
                      (bookmarks-add bookmarks location)))))))

(defmethod perform-action ((kind (eql :visit)) frame &rest arguments)
  (let ((view (frame-active frame))
        (path (first arguments)))
    (act-load view path
              (lambda ()
                (navigate (pane-directory view) path)))))

(defmethod perform-action ((kind (eql :open)) frame &rest arguments)
  (open-text-file (frame-active frame) (first arguments)))

(defmethod perform-action ((kind (eql :read)) frame &rest arguments)
  "Open the file as text, and show it as a page when it has one, which a
readme is for, and is not to be edited."
  (when (open-text-file (frame-active frame) (first arguments))
    (when (eq :ready (preview-state (pane-buffer (frame-active frame))))
      (run-command :preview-show frame))))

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
            (progn (close-buffer-asking frame buffer)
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
nothing under them. A row under a heading is not indented for it. Under
the heading of a PLACE-SECTION-ITEM the rows keep their depth, and are
for the basket of that heading, whatever they are."
  (let ((pairs '())
        (owner nil)
        (section nil))
    (loop :for (row . more) :on rows
          :do (let ((item (row-item row)))
                (cond ((item-heading-p item)
                       (setf owner (and (typep item 'basket-item)
                                        (basket-item-basket item))
                             section nil)
                       (when (and more
                                  (> (row-depth (first more))
                                     (row-depth row)))
                         (push (cons row nil) pairs)))
                      ((typep item 'place-section-item)
                       (setf section (place-section-owner item)
                             owner nil)
                       (push (cons row nil) pairs))
                      ((and (typep item 'subsection-item)
                            (zerop (row-depth row)))
                       (setf section nil
                             owner nil)
                       (push (cons row nil) pairs))
                      (section
                       (push (cons row section) pairs))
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
         (when (directory-p (item-path item))
           (context-add-items view (item-path item)))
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


;;; Pinned projects

(defmethod perform-action ((kind (eql :pinned-project)) frame &rest
                           arguments)
  (open-recent-project frame (first arguments)))

(define-command :pin-project (frame)
  "Pin the project that is open in Scribe, so that it is kept in Scribe
and in the list of buffers, and is there at the next start."
  (let ((root (scribe-basket-root (scribe-of frame))))
    (cond ((null root)
           (say frame "No project is open"))
          ((pin-project root)
           (say frame (format nil "Pinned ~A" (project-name root))))
          (t
           (say frame (format nil "~A is pinned already"
                              (project-name root)))))))

(define-command :unpin-project (frame)
  "Take the project that is open in Scribe off the pinned projects."
  (let ((root (scribe-basket-root (scribe-of frame))))
    (cond ((null root)
           (say frame "No project is open"))
          ((unpin-project root)
           (say frame (format nil "Removed ~A" (project-name root))))
          (t
           (say frame (format nil "~A is not pinned"
                              (project-name root)))))))

(defun step-pinned (frame step)
  "Open the pinned project STEP places on from the open one in the ring of
the pinned projects, which Scribe shows."
  (let ((root (step-pinned-project (scribe-basket-root (scribe-of frame))
                                   step)))
    (if root
        (open-recent-project frame root)
        (say frame "No pinned projects yet"))))

(define-command :pinned-next (frame)
  "Open the next pinned project in the ring."
  (step-pinned frame 1))

(define-command :pinned-previous (frame)
  "Open the previous pinned project in the ring."
  (step-pinned frame -1))

(defun pinned-choices ()
  "Return the pinned projects as (LABEL . PATH), each by its name, or by
its whole path when another has the same name."
  (let* ((roots (pinned-projects))
         (names (mapcar #'project-name roots)))
    (mapcar (lambda (root name)
              (cons (if (> (count name names :test #'string=) 1)
                        root
                        name)
                    root))
            roots names)))

(define-command :pinned-switch (frame)
  "Ask which pinned project to open."
  (let ((choices (pinned-choices)))
    (if choices
        (ask-choice (frame-active frame) "Open pinned project:"
                    (mapcar #'car choices)
                    (lambda (choice)
                      (let ((found (assoc choice choices :test #'string=)))
                        (when found
                          (open-recent-project frame (cdr found))))))
        (say frame "No pinned projects yet"))))

(bind-key :frame "C-x p a" :pin-project)

(bind-key :frame "C-x p r" :unpin-project)

(bind-key :frame "C-x p n" :pinned-next)

(bind-key :frame "C-x p b" :pinned-previous)

(bind-key :frame "C-x p s" :pinned-switch)


;;; Contexts

(defun contexts-of (frame)
  "Return the basket of contexts of the window FRAME, or NIL."
  (find-if (lambda (basket) (typep basket 'contexts))
           (pane-baskets (frame-active frame))))

(defun entry-scope (frame entry)
  "Return what the view ENTRY of the rail of FRAME is for now, as the
name that a file opened in it is noted under: the context that is there,
for the places, and the project that is open, for Scribe. NIL for the
other views."
  (cond ((string= entry "places")
         (let ((basket (contexts-of frame)))
           (and basket (context-scope (current-context basket)))))
        ((string= entry "scribe")
         (let ((scribe (scribe-of frame)))
           (and scribe (scribe-scope (scribe-basket-root scribe)))))))

(setf *entry-scope-function* 'entry-scope)

(defun show-last-file (frame)
  "Show in the active pane of FRAME the file of the context or project of
the view of the rail that is laid out, which was looked at last. When it
has none, Scribe shows its page, and the others leave the pane as it is."
  (let* ((entry (frame-layout frame))
         (scope (and entry (entry-scope frame entry)))
         (files (and scope (entry-files scope)))
         (last (first (sort (copy-list files) #'>
                            :key #'buffer-viewed))))
    (cond (last (show-buffer (frame-active frame) last))
          ((equal entry "scribe")
           (show-buffer (frame-active frame) (the-scribe-buffer))))))

(defun follow-project (frame)
  "Have FRAME show the file that was looked at last of a project when
Scribe is given another, so that a file of the one that was left is not
left in the pane."
  (let ((scribe (scribe-of frame)))
    (when scribe
      (let ((root (scribe-basket-root scribe)))
        (watch-basket scribe
                      (lambda ()
                        (let ((now (scribe-basket-root scribe)))
                          (unless (equal now root)
                            (setf root now)
                            (when now
                              (show-last-file frame))))))))))

(defun open-quietly (path)
  "Return the text buffer for the file at PATH, opened if there is none,
without showing it in a pane, or NIL when there is no such file, or it
cannot be read as text."
  (or (find-text-buffer path)
      (and (not (directory-p path))
           (probe-file (sb-ext:parse-native-namestring path))
           (ignore-errors
            (let ((new (make-text-buffer path)))
              (buffer-size new)
              (register-buffer new))))))

(defun visit-directory (view path)
  "Have the pane VIEW browse the directory PATH."
  (act-load view path
            (lambda ()
              (navigate (pane-directory view) path))))

(defun context-files (context)
  "Return the paths of the open text files that are in the directories of
CONTEXT, in the order they were opened. For the general Dired, which has
no directories, they are those that were opened while it was there."
  (loop :for buffer :in (listed-buffers)
        :for path := (and (eq (buffer-kind buffer) :text)
                          (text-buffer-path buffer))
        :when (and path
                   (if (default-context-p context)
                       (member (context-scope context)
                               (buffer-entries buffer) :test #'equal)
                       (context-owns-p context path)))
          :collect path))

(defun pane-state (view)
  "Return what the pane VIEW shows, as (:FILE PATH) for a text that is a
file, and else as (:DIRECTORY PATH) for the directory it browses."
  (let* ((buffer (pane-buffer view))
         (path (and (eq (buffer-kind buffer) :text)
                    (text-buffer-path buffer))))
    (if path
        (list :file path)
        (list :directory (directory-location (pane-directory view))))))

(defun dired-state (view)
  "Return what the pane VIEW keeps of its directory buffers: the places
they are at, in order, and which is the one it browses. Only the places
are kept, so the history of each goes when the context is left."
  (let ((all (directory-buffers view)))
    (list (mapcar #'directory-location all)
          (or (position (pane-directory view) all) 0))))

(defun capture-state (frame context)
  "Return what CONTEXT is in FRAME now, as a context keeps it: the files
it has open, what each pane shows, which pane has the keys, and the
directory buffers of each pane."
  (let ((views (frame-views frame)))
    (append (list :files (context-files context)
                  :panes (mapcar #'pane-state views))
            (and (some (lambda (view) (rest (directory-buffers view)))
                       views)
                 (list :dired (mapcar #'dired-state views)))
            (list :active (or (position (frame-active frame) views)
                              0)))))

(defun reset-directories (frame)
  "Let go of the directory buffers of the panes of FRAME but the one each
browses, which belong to the context that is left."
  (dolist (view (frame-views frame))
    (dolist (buffer (copy-list (directory-buffers view)))
      (unless (eq buffer (pane-directory view))
        (unregister-buffer buffer)))
    (setf (pane-directories view) '())))

(defun restore-directories (frame state)
  "Bring back the directory buffers of the panes of FRAME that STATE
keeps, each at its place, the one that is browsed being the one that is
there now. A place that is gone is left out."
  (loop :for view :in (frame-views frame)
        :for (places at) :in (getf state :dired)
        :when (rest places)
          :do (let ((made
                      (loop :for place :in places
                            :for index :from 0
                            :collect
                            (cond ((eql index at) (pane-directory view))
                                  ((directory-p place)
                                   (register-buffer
                                    (make-directory-buffer
                                     :location place)))))))
                (setf made (remove nil made))
                (dolist (buffer made)
                  (note-directory view buffer)))))

(defun restore-state (frame state)
  "Bring back in FRAME what STATE keeps: open the files, lay the panes out
as they were, show in each what it showed, and give the keys to the pane
that had them. Return how many of the files could not be opened, which
are left out."
  (let* ((panes (getf state :panes))
         (paths (remove-duplicates
                 (append (getf state :files)
                         (loop :for (kind path) :in panes
                               :when (eq kind :file) :collect path))
                 :test #'string= :from-end t))
         (missing (count-if-not #'open-quietly paths)))
    (when panes
      (let ((one (null (rest (frame-views frame)))))
        (cond ((and (rest panes) one)
               (split-frame frame))
              ((and (null (rest panes)) (not one))
               (close-view frame (second (frame-views frame))))))
      (loop :for view :in (frame-views frame)
            :for (kind path) :in panes
            :do (ecase kind
                  (:file (let ((buffer (open-quietly path)))
                           (when buffer (show-buffer view buffer))))
                  (:directory (visit-directory view path))))
      (restore-directories frame state)
      (let ((views (frame-views frame)))
        (select-view frame
                     (nth (min (getf state :active 0) (1- (length views)))
                          views))))
    missing))

(defun switch-context (frame context)
  "Make CONTEXT the active context of FRAME. What the context that is left
had open, and how the panes were, is kept with it, and what CONTEXT kept
is brought back; one that kept nothing shows its first directory. A
context of a project shows that project in Scribe."
  (let* ((basket (contexts-of frame))
         (old (and basket (current-context basket))))
    (cond
      ((null basket))
      ((eq old context)
       (say frame (format nil "Context: ~A" (context-name context))))
      (t
       (keep-context-state basket old (capture-state frame old))
       (activate-context basket context)
       (when (eq (context-kind context) :project)
         (let ((root (and (first (context-roots context))
                          (existing-directory
                           frame (first (context-roots context))))))
           (when root
             (set-project-root (scribe-of frame) root))))
       (reset-directories frame)
       (let ((state (context-state context))
             (missing 0))
         (cond (state
                (setf missing (restore-state frame state)))
               ((default-context-p context)
                (show-last-file frame))
               ((and old (context-roots context))
                (visit-directory (frame-active frame)
                                 (first (context-roots context)))))
         (say frame (format nil "Context: ~A~[~:;, ~:*~D not found~]"
                            (context-name context) missing)))))))

(defmethod perform-action ((kind (eql :switch-context)) frame &rest
                           arguments)
  (switch-context frame (first arguments)))

(defun current-directory (view)
  "Return the directory that the browser of the pane VIEW is in."
  (directory-location (pane-directory view)))

(defun add-to-context (frame basket context path)
  "Put the directory PATH in CONTEXT, of BASKET, and say so in FRAME."
  (say frame (if (context-add-root basket context path)
                 (format nil "Added ~A to ~A" path (context-name context))
                 (format nil "~A is already in ~A" path
                         (context-name context)))))

(defun ask-new-context (view function)
  "Ask in VIEW for the name of a context that is not made yet, make it in
the contexts of the window, and call FUNCTION with it. Say so when the name
is taken, or empty."
  (let* ((frame (pane-frame view))
         (basket (contexts-of frame)))
    (when basket
      (ask-text view "Context name:"
                (lambda (name)
                  (let ((name (string-trim " " name)))
                    (cond ((zerop (length name))
                           (say frame "A context needs a name"))
                          ((find-context basket name)
                           (alert frame
                                  (format nil "There is a context ~A"
                                          name)))
                          (t (funcall function
                                      (add-context basket name))))))))))

(define-command :context-new (frame)
  "Ask for a name, make a context of that name, and switch to it."
  (ask-new-context (frame-active frame)
                   (lambda (context) (switch-context frame context))))

(define-command :context-new-project (frame)
  "Make a context of the project that is open in Scribe, called as the
project is, and switch to it."
  (let* ((basket (contexts-of frame))
         (root (scribe-basket-root (scribe-of frame))))
    (cond ((null basket))
          ((null root)
           (say frame "No project is open"))
          (t (switch-context
              frame
              (or (find-context basket (project-name root))
                  (add-context basket (project-name root)
                               :kind :project :roots (list root))))))))

(define-command :context-add (frame)
  "Put the directory of the active pane in the active context. With none,
make one called Default."
  (let ((basket (contexts-of frame))
        (path (current-directory (frame-active frame))))
    (when basket
      (let ((context (or (active-context basket)
                         (let ((new (add-context basket "Default")))
                           (activate-context basket new)
                           new))))
        (add-to-context frame basket context path)))))

(defun ask-add-to-context (view path)
  "Ask in VIEW which context to put the directory PATH in, or for a new
one, and put it there."
  (let* ((frame (pane-frame view))
         (basket (contexts-of frame))
         (new "New Context..."))
    (when basket
      (ask-choice view "Add to context:"
                  (append (mapcar #'context-name (contexts-list basket))
                          (list new))
                  (lambda (choice)
                    (let ((context (find-context basket choice)))
                      (cond (context
                             (add-to-context frame basket context path))
                            ((string= choice new)
                             (ask-new-context
                              view
                              (lambda (made)
                                (add-to-context frame basket made
                                                path)))))))))))

(define-command :context-add-to (frame)
  "Ask which context to put the directory of the active pane in, or for a
new one."
  (let ((view (frame-active frame)))
    (ask-add-to-context view (current-directory view))))

(defun context-add-items (view path)
  "Return the items of a menu, as the context menu takes them, that put
the directory PATH in a context: in the active one, when there is one, and
in one that is asked for. Nothing when the window has no contexts."
  (let* ((frame (pane-frame view))
         (basket (and frame (contexts-of frame)))
         (active (and basket (active-context basket))))
    (when basket
      (append
       (when active
         (list (cons (format nil "Add to ~A" (context-name active))
                     (lambda ()
                       (add-to-context frame basket active path)))))
       (list (cons "Add to Context..."
                   (lambda () (ask-add-to-context view path))))))))

(defun view-favorites (view)
  "Return the basket of VIEW that holds the favorites, if it has one."
  (find-if (lambda (basket) (typep basket 'favorites))
           (pane-baskets view)))

(defun keep-items (view path)
  "Return the items of a menu, as the context menu takes them, that put
PATH among the bookmarks of VIEW, or take it off when it is there, and,
for a directory, the same for the favorites."
  (let ((bookmarks (view-bookmarks view))
        (favorites (and (directory-p path) (view-favorites view))))
    (append
     (when favorites
       (list (if (favorites-member-p favorites path)
                 (cons "Remove from Favorites"
                       (lambda ()
                         (act view (lambda ()
                                     (favorites-remove favorites path)))))
                 (cons "Add to Favorites"
                       (lambda ()
                         (act view (lambda ()
                                     (favorites-add favorites path))))))))
     (when bookmarks
       (list (if (bookmarks-member-p bookmarks path)
                 (cons "Remove from Bookmarks"
                       (lambda ()
                         (act view (lambda ()
                                     (bookmarks-remove bookmarks path)))))
                 (cons "Add to Bookmarks"
                       (lambda ()
                         (act view (lambda ()
                                     (bookmarks-add bookmarks path)))))))))))

(defun save-active-context (frame)
  "Keep what the active context of FRAME is now, the files it has open and
how the panes are, with the context and save it, so that the next run can
bring it back. Do nothing when no context is active."
  (let* ((basket (contexts-of frame))
         (context (and basket (current-context basket))))
    (when context
      (keep-context-state basket context (capture-state frame context)))))

(defun restore-active-context (frame)
  "Bring back in FRAME the context that was active when yogi was left:
what it had open and how the panes were, and its project in Scribe when it
is of one. Return how many files could not be opened, or NIL when no
context is active."
  (let* ((basket (contexts-of frame))
         (context (and basket (current-context basket))))
    (when context
      (when (eq (context-kind context) :project)
        (let ((root (and (first (context-roots context))
                         (existing-directory
                          frame (first (context-roots context))))))
          (when root
            (set-project-root (scribe-of frame) root))))
      (let ((state (context-state context)))
        (when state
          (restore-state frame state))))))

(defun context-switcher-label (frame)
  "Return the words for the button that switches contexts in the title bar
of FRAME: the name of the active context, else Contexts."
  (let* ((basket (contexts-of frame))
         (context (and basket (active-context basket))))
    (if context
        (context-name context)
        "Contexts")))

(defun context-switcher-items (frame)
  "Return the items of the menu of the button that switches contexts in the
title bar of FRAME, as the context menu takes them: each context, the
active one marked, to make one, and under a divider to pin the project that
is open in Scribe and to take it off."
  (let ((basket (contexts-of frame)))
    (when basket
      (let ((active (current-context basket)))
        (append
         (mapcar (lambda (context)
                   (cons (format nil "~:[   ~;✓  ~]~A"
                                 (eq context active) (context-name context))
                         (lambda () (switch-context frame context))))
                 (and (contexts-list basket)
                      (cons (contexts-default basket)
                            (contexts-list basket))))
         (when (contexts-list basket)
           (list (cons nil nil)))
         (list (cons "New Context..."
                     (lambda () (run-command :context-new frame)))
               (cons "New Project Context"
                     (lambda ()
                       (run-command :context-new-project frame))))
         (list (cons nil nil)
               (cons "Pin Project"
                     (lambda () (run-command :pin-project frame)))
               (cons "Remove Project"
                     (lambda () (run-command :unpin-project frame)))))))))

(define-command :context-switch (frame)
  "Ask which context to switch to."
  (let ((basket (contexts-of frame)))
    (cond ((null basket))
          ((null (contexts-list basket))
           (say frame "No contexts yet"))
          (t (ask-choice (frame-active frame) "Switch to context:"
                         (mapcar #'context-name
                                 (cons (contexts-default basket)
                                       (contexts-list basket)))
                         (lambda (choice)
                           (let ((context (named-context basket choice)))
                             (when context
                               (switch-context frame context)))))))))

(defun step-contexts (frame step)
  "Switch to the context STEP places on in the ring of the contexts."
  (let* ((basket (contexts-of frame))
         (context (and basket (step-context basket step))))
    (if context
        (switch-context frame context)
        (say frame "No contexts yet"))))

(define-command :context-next (frame)
  "Switch to the next context in the ring."
  (step-contexts frame 1))

(define-command :context-previous (frame)
  "Switch to the previous context in the ring."
  (step-contexts frame -1))

(defun context-item-menu (view item)
  "Return the items of the menu of the context ITEM, as the context menu
takes them, for the pane VIEW: to switch to it, rename it, put the
directory of the pane in it, or delete it, which asks first."
  (let* ((frame (pane-frame view))
         (basket (contexts-of frame))
         (context (context-item-context item)))
    (when basket
      (list (cons "Switch to Context"
                  (lambda () (switch-context frame context)))
            (cons "Add Current Directory"
                  (lambda ()
                    (add-to-context frame basket context
                                    (current-directory view))))
            (cons "Rename..."
                  (lambda ()
                    (ask-text view "New name:"
                              (lambda (name)
                                (let ((name (string-trim " " name)))
                                  (unless (and (plusp (length name))
                                               (rename-context
                                                basket context name))
                                    (alert frame "Could not rename")))))))
            (cons "Delete..."
                  (lambda ()
                    (ask-yes-or-no
                     view
                     (format nil "Delete context ~A?" (context-name context))
                     (lambda () (delete-context basket context)))))))))

(bind-key :frame "C-x c n" :context-next)

(bind-key :frame "C-x c p" :context-previous)

(bind-key :frame "C-x c s" :context-switch)

(bind-key :frame "C-x c c" :context-new)

(bind-key :frame "C-x c a" :context-add)

(bind-key :frame "C-x c A" :context-add-to)
