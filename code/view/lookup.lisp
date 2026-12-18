(defpackage :yogi/view/lookup
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket-ejectable-p
                #:basket-items
                #:item-name
                #:item-path)
  (:import-from :yogi/core/history
                #:node-children
                #:node-parent)
  (:import-from :yogi/core/keymap
                #:command-context
                #:command-keymaps
                #:command-names
                #:command-count
                #:*recent-commands*)
  (:import-from :yogi/core/files
                #:home-directory)
  (:export #:*long-place*
           #:place-text
           #:history-lanes
           #:commands-text-p
           #:palette-query
           #:*modal-keymaps*
           #:palette-commands
           #:palette-order
           #:command-text
           #:first-sentence
           #:expand-query
           #:favorite-items
           #:favorite-text)
  (:documentation "What the popup under the address bar lists, whatever
draws it: the places of the history, in lanes, the favorites, and the
commands of the palette, with how they are written and ordered. A query
starting with > asks for the palette, and one starting with ~ is a place
under the home directory."))

(in-package :yogi/view/lookup)


;;; Code:

(defparameter *long-place* 40
  "The length from which a place in the history is written with ~ for the
home directory, as a place shorter than that is written in full.")

(defun place-text (path)
  "Return PATH as it is shown in the history: in full, but when it is
longer than *LONG-PLACE*, with the home directory written as ~."
  (let* ((home (home-directory))
         (end (length home)))
    (cond ((<= (length path) *long-place*) path)
          ((string= path home) "~")
          ((and (string/= home "/")
                (> (length path) end)
                (string= home path :end2 end)
                (char= (char path end) #\/))
           (concatenate 'string "~" (subseq path end)))
          (t path))))

(defun history-lanes (outline)
  "Return a hash table of the lane of each place in OUTLINE, the pairs of
depth and place of HISTORY-OUTLINE. The way the first visits went is one
lane, and each branch that was taken from a place instead of going on is
a lane to the right of it."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (item outline table)
      (let* ((node (cdr item))
             (parent (node-parent node)))
        (setf (gethash node table)
              (if parent
                  (+ (gethash parent table)
                     (if (eq node (first (node-children parent))) 0 1))
                  0))))))

(defun commands-text-p (text)
  "True when TEXT, what is typed in the address bar, asks for a command:
it starts with >."
  (and (plusp (length text))
       (char= (char text 0) #\>)))

(defun palette-query (text)
  "Return what is asked for in TEXT, which COMMANDS-TEXT-P holds for: what
follows the >, without the spaces around it."
  (string-trim " " (subseq text 1)))

(defparameter *modal-keymaps*
  '(:prompt :location-entry :basket :shelf-list :history :editor :lisp
    :auto-fill :search :search-list :search-panel :search-panel-list)
  "The keymaps of keys that only mean something while one thing is being
done, such as answering a question. Their commands are not for the
palette.")

(defun palette-commands ()
  "Return the names of the commands the palette lists, sorted: the ones
for a view or a frame, which a key of a part of the window, such as a
question being asked, is not the only way to."
  (remove-if-not
   (lambda (name)
     (and (member (command-context name) '(:view :frame))
          (notany (lambda (keymap) (member keymap *modal-keymaps*))
                  (command-keymaps name))))
   (command-names)))

(defun palette-order (names &optional (recent *recent-commands*)
                                       (count #'command-count))
  "Return NAMES with the ones that were run first, the one that COUNT,
a function, says was run most often first, and the one in RECENT, a list
with the last one first, that was run later first among equals. The
others follow in their order."
  (let ((used (remove-if-not (lambda (name) (member name names))
                             recent)))
    (append (stable-sort (copy-list used) #'> :key count)
            (remove-if (lambda (name) (member name used)) names))))

(defun command-text (name)
  "Return the name of the command NAME as the palette shows it: in small
letters, without the colon."
  (string-downcase (symbol-name name)))

(defun first-sentence (text)
  "Return the first sentence of TEXT, on one line."
  (let ((end (or (search ". " text) (position #\Newline text))))
    (substitute #\Space #\Newline
                (string-right-trim "." (subseq text 0 end)))))

(defun expand-query (query)
  "Return QUERY with a ~ at its start, for the home directory, written
out."
  (if (and (plusp (length query))
           (char= (char query 0) #\~)
           (or (= (length query) 1) (char= (char query 1) #\/)))
      (concatenate 'string (home-directory) (subseq query 1))
      query))

(defun favorite-items (baskets)
  "Return the items of BASKETS that the list of favorites shows: those of
the baskets that are not drives, in the order of the baskets."
  (loop :for basket :in baskets
        :unless (basket-ejectable-p basket)
          :append (basket-items basket)))

(defun favorite-text (item)
  "Return the text a query is matched against for the favorite ITEM: its
name and its path, so either finds it."
  (format nil "~A ~A" (item-name item) (item-path item)))
