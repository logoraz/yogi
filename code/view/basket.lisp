(defpackage :yogi/view/basket
  (:use :cl)
  (:import-from :yogi/core/basket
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
                #:make-entry)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command)
  (:import-from :yogi/view/pane
                #:act
                #:act-load
                #:pane-baskets
                #:pane-directory
                #:show-home)
  (:import-from :yogi/view/frame
                #:frame-active)
  (:import-from :yogi/view/buffer
                #:go-to-buffer
                #:open-text-file
                #:peek-buffer)
  (:export #:perform-action
           #:select-match
           #:open-hit
           #:bookmarks
           #:toggle-bookmark)
  (:documentation "What the items of a basket do when they are chosen,
whatever shows them: go to a place, open a file, show a buffer, run a
command, go to a match of a search. A bookmark is put among the
bookmarks or taken off, with C-d."))

(in-package :yogi/view/basket)


;;; Code:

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
