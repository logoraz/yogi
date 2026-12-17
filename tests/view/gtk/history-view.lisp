(defpackage :yogi/tests/view/gtk/history-view
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/files
                #:home-directory
                #:join-path)
  (:import-from :yogi/core/history
                #:history-outline
                #:make-history
                #:node-value
                #:step-back
                #:visit)
  (:import-from :yogi/core/basket
                #:basket
                #:basket-ejectable-p
                #:basket-items
                #:make-item)
  (:import-from :yogi/view/gtk/history-view
                #:*long-place*
                #:commands-text-p
                #:expand-query
                #:favorite-items
                #:favorite-text
                #:history-lanes
                #:match-markup
                #:palette-commands
                #:palette-order
                #:palette-query
                #:place-text)
  (:documentation "Tests for YOGI/VIEW/GTK/HISTORY-VIEW."))

(in-package :yogi/tests/view/gtk/history-view)

(in-suite view-suite)


;;; Code:

(test place-text
  "A short place is written in full, a long one with ~ for the home
directory, and nothing else is changed."
  (let ((home (home-directory))
        (*long-place* 0))
    (is (string= "~" (place-text home)))
    (is (string= "~/Work/yogi" (place-text (join-path home "Work/yogi"))))
    (is (string= "/etc" (place-text "/etc")))
    (is (string= "/" (place-text "/")))
    (is (string= (concatenate 'string home "x")
                 (place-text (concatenate 'string home "x")))))
  (let ((*long-place* 1000)
        (path (join-path (home-directory) "Work/yogi")))
    (is (string= path (place-text path)))))

(test history-lanes
  "Places visited one after the other share a lane, and a branch taken
after going back is set in."
  (let ((history (make-history "/a")))
    (visit history "/b")
    (visit history "/c")
    (step-back history)
    (visit history "/d")
    (let* ((outline (history-outline history))
           (lanes (history-lanes outline)))
      (is (equal '(("/a" . 0) ("/b" . 0) ("/c" . 0) ("/d" . 1))
                 (mapcar (lambda (item)
                           (cons (node-value (cdr item))
                                 (gethash (cdr item) lanes)))
                         outline))))))

(test match-markup
  "The letters at the places are underlined, and the markup is escaped."
  (is (string= "/<u>t</u>mp/<u>m</u>any"
               (match-markup "/tmp/many" '(1 5))))
  (is (string= "a&amp;<u>b</u>&lt;" (match-markup "a&b<" '(2)))))

(test expand-query
  "A ~ at the start of the query is the home directory."
  (let ((home (home-directory)))
    (is (string= home (expand-query "~")))
    (is (string= (concatenate 'string home "/Work") (expand-query "~/Work")))
    (is (string= "~x" (expand-query "~x")))
    (is (string= "a~" (expand-query "a~")))))

(test palette-text
  "Text that starts with > asks for a command, and what follows asks for
which."
  (is (commands-text-p ">"))
  (is (commands-text-p ">mark"))
  (is (not (commands-text-p "")))
  (is (not (commands-text-p "/tmp>")))
  (is (string= "" (palette-query ">")))
  (is (string= "split pane" (palette-query ">  split pane "))))

(test palette-lists-commands-for-views-and-frames
  "The palette has the commands of views and frames, and none that keys
mean only while something is being done, or that a list of its own
takes."
  (let ((names (palette-commands)))
    (is (member :split-pane names))
    (is (member :toggle-view-mode names))
    (is (not (member :complete-location names)))
    (is (not (member :cancel-prompt names)))
    (is (not (member :basket-next names)))
    (is (not (member :history-next names)))
    (is (equal names (sort (copy-list names) #'string<)))))

(test palette-order-puts-most-used-commands-first
  "Commands run most often come first, the later one first among equals,
and the others keep their order."
  (flet ((counts (&rest pairs)
           (lambda (name) (or (getf pairs name) 0))))
    (is (equal '(:a :c :b :d)
               (palette-order '(:a :b :c :d) '(:c :b :a)
                              (counts :a 3 :b 1 :c 1))))
    (is (equal '(:c :a :b :d)
               (palette-order '(:a :b :c :d) '(:c :a)
                              (counts :a 1 :c 1))))
    (is (equal '(:a :b) (palette-order '(:a :b) '(:x) (counts :x 9))))
    (is (equal '(:a :b) (palette-order '(:a :b) '() (counts))))))

(defclass fake-basket (basket)
  ((items :initarg :items :reader fake-items)
   (drive-p :initarg :drive-p :initform nil :reader fake-drive-p))
  (:documentation "A basket with fixed items, for tests."))

(defmethod basket-items ((basket fake-basket))
  (fake-items basket))

(defmethod basket-ejectable-p ((basket fake-basket))
  (fake-drive-p basket))

(test favorite-items-skip-drives
  "Favorites are the items of the baskets that are not drives."
  (let* ((home (make-item :name "Home" :path "/h" :icon "i"))
         (disk (make-item :name "Disk" :path "/d" :icon "i"))
         (baskets (list (make-instance 'fake-basket :items (list home))
                        (make-instance 'fake-basket :items (list disk)
                                                    :drive-p t))))
    (is (equal (list home) (favorite-items baskets)))))

(test favorite-text-has-name-and-path
  "A favorite is matched by its name and by its path."
  (is (string= "Home /h"
               (favorite-text (make-item :name "Home" :path "/h"
                                         :icon "i")))))
