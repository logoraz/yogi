(defpackage :yogi/workbench/search
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket-act)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-keymap)
  (:import-from :yogi/core/rail
                #:find-rail-basket)
  (:import-from :yogi/core/search-basket
                #:search-basket-file-count
                #:search-basket-matches
                #:search-files-found
                #:search-replace)
  (:import-from :yogi/workbench/pane
                #:focus-entries)
  (:import-from :yogi/workbench/prompt
                #:ask-yes-or-no)
  (:import-from :yogi/workbench/frame
                #:rail-focus
                #:rail-focus-hits
                #:rail-reveal
                #:rail-show
                #:say
                #:set-zone
                #:frame-active
                #:frame-rail)
  (:documentation "The commands of the Search view of the sidebar, whatever
shows it: M-s g to look for text in the project, M-s d to look in the
directory of the active pane, the keys of its line and its list, and the
replacement of all matches."))

(in-package :yogi/workbench/search)


;;; Code:

(define-keymap :search-panel
  "Keys in the lines of the Search view of the sidebar. The context is
the frame.")

(define-keymap :search-panel-list
  "Keys in the list of what the Search view found. The context is the
frame.")

(defun search-of (frame)
  "Return the search basket of the window FRAME, or NIL."
  (find-rail-basket (frame-rail frame) "search"))

(define-command :search-text (frame)
  "Show the Search view of the sidebar, to look for text in the files of
the project, and give the focus to the line to type in."
  (if (rail-show frame "search")
      (rail-focus frame "search")
      (say frame "There is no sidebar")))

(define-command :search-text-here (frame)
  "Search for text in the files of the directory of the active pane, and
not in those of the whole project."
  (cond ((not (rail-show frame "search"))
         (say frame "There is no sidebar"))
        (t
         (basket-act (search-of frame) :scope-here)
         (rail-reveal frame "search" :details)
         (rail-focus frame "search"))))

(define-command :search-panel-results (frame)
  "Go from the line to type in to the list of what was found."
  (if (rail-focus-hits frame "search")
      t
      :pass))

(define-command :search-panel-leave (frame)
  "Leave the Search view, and give the focus back to the active pane."
  (set-zone frame :pane)
  (focus-entries (frame-active frame)))

(define-command :search-panel-line (frame)
  "Go back from the list of what was found to the line to type in."
  (if (rail-focus frame "search")
      t
      :pass))

(define-command :search-replace-all (frame)
  "Ask whether to put the replacement in place of every match that was
found, and do it when the answer is yes."
  (let* ((basket (search-of frame))
         (files (and basket (reverse (search-files-found basket)))))
    (if (null files)
        (say frame "Nothing found to replace")
        (ask-yes-or-no
         (frame-active frame)
         (format nil "Replace ~:D match~:P in ~:D file~:P?"
                 (search-basket-matches basket)
                 (search-basket-file-count basket))
         (lambda () (search-replace basket files))))))
(bind-key :search-panel "Down" :search-panel-results)
(bind-key :search-panel "C-n" :search-panel-results)
(bind-key :search-panel "Escape" :search-panel-leave)
(bind-key :search-panel "C-g" :search-panel-leave)
(bind-key :search-panel "C-Tab" :next-rail-view)
(bind-key :search-panel "C-S-Tab" :previous-rail-view)
(bind-key :search-panel-list "C-s" :search-panel-line)
(bind-key :search-panel-list "Escape" :search-panel-leave)
(bind-key :search-panel-list "C-g" :search-panel-leave)
(bind-key :search-panel-list "C-Tab" :next-rail-view)
(bind-key :search-panel-list "C-S-Tab" :previous-rail-view)
(bind-key :frame "M-s g" :search-text)
(bind-key :frame "M-s d" :search-text-here)
