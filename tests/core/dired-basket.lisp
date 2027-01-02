(defpackage :yogi-tests/core/dired-basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-actions
                #:basket-editing-p
                #:basket-item-open-p
                #:basket-items
                #:basket-room-role
                #:bookmarks
                #:drives
                #:favorites
                #:item-badge-active-p
                #:item-buttons
                #:item-count
                #:item-name
                #:subsection-item-members)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/buffer
                #:make-text-buffer
                #:buffer-display-name
                #:note-buffer-entry
                #:register-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/context
                #:activate-context
                #:add-context
                #:contexts
                #:contexts-default
                #:context-scope)
  (:import-from :yogi/core/dired-basket
                #:dired-basket
                #:quick-access
                #:quick-access-members
                #:route-action)
  (:documentation "Tests for YOGI/CORE/DIRED-BASKET."))

(in-package :yogi-tests/core/dired-basket)

;;; Code:

(in-suite core-suite)

(defun make-places ()
  "Return the baskets of the places, as the rail is given them."
  (list (make-instance 'drives)
        (make-instance 'favorites)
        (make-instance 'bookmarks)))

(defun section-names (basket)
  "Return the names of the subsections of BASKET, as they are drawn."
  (mapcar #'item-name (basket-items basket)))

(test quick-access-has-its-subsections-in-order
  "Whatever order the places come in, QUICK ACCESS has the favorites, the
bookmarks and the drives, in that order."
  (let ((basket (make-instance 'quick-access
                               :owners (quick-access-members
                                        (make-places)))))
    (is (equal '("Favorites" "Bookmarks" "Drives") (section-names basket)))
    (is (eq :main (basket-room-role basket)))))

(test the-buttons-of-a-subsection-reach-its-basket
  "An action of a basket is routed by the name of the basket, in a menu as
well, and reaches the basket when the basket it is in is asked to do it."
  (is (equal '(:basket :section "Favorites" :edit)
             (route-action "Favorites" '(:basket :edit))))
  (is (equal '(:command :context-new)
             (route-action "Contexts" '(:command :context-new))))
  (is (equal '(:menu (("Edit" (:basket :section "Favorites" :edit))
                      :separator))
             (route-action "Favorites"
                           '(:menu (("Edit" (:basket :edit))
                                    :separator)))))
  (let* ((places (make-places))
         (basket (make-instance 'quick-access
                                :owners (quick-access-members places)))
         (favorites (find-if (lambda (place) (typep place 'favorites))
                             places))
         (section (first (basket-items basket))))
    (is (every (lambda (button)
                 (let ((action (third button)))
                   (or (eq (first action) :menu)
                       (eq :section (second action)))))
               (item-buttons section)))
    (basket-act basket :section nil "Favorites" :edit)
    (is (basket-editing-p favorites))
    (basket-act basket :section nil "Favorites" :done)
    (is (not (basket-editing-p favorites)))))

(test quick-access-refreshes-and-has-a-menu
  "QUICK ACCESS offers a refresh, of all its subsections, and a menu, and
the subsections do not offer the refresh themselves."
  (let* ((places (make-places))
         (basket (make-instance 'quick-access
                                :owners (quick-access-members places)))
         (actions (basket-actions basket)))
    (is (find '(:basket :refresh) actions :key #'third :test #'equal))
    (is (find :menu actions :key (lambda (action) (first (third action)))))
    (dolist (section (basket-items basket))
      (is (notany (lambda (button)
                    (equal '(:basket :refresh) (third button)))
                  (item-buttons section))))
    (is (not (basket-act basket :refresh)))))

(test buffers-lists-the-directory-buffers
  "Buffers lists the directory buffers too, each by the last part of its
place."
  (let* ((contexts (make-instance 'contexts))
         (basket (make-instance 'dired-basket :owners (list contexts)
                                              :contexts contexts))
         (one (register-buffer (make-directory-buffer :location "/tmp")))
         (two (register-buffer (make-directory-buffer :location "/"))))
    (unwind-protect
         (is (equal (list (buffer-display-name one)
                          (buffer-display-name two))
                    (file-names basket)))
      (unregister-buffer one)
      (unregister-buffer two))))

(defmacro with-buffer ((buffer) &body body)
  "Run BODY with BUFFER the buffer of a file that is registered."
  `(let ((,buffer (register-buffer
                   (make-text-buffer "/tmp/yogi-test-locutus.txt"))))
     (unwind-protect (progn ,@body)
       (unregister-buffer ,buffer))))

(defun file-names (basket)
  "Return the names of the files under Buffers in BASKET."
  (let ((section (find "Buffers" (basket-items basket)
                       :key #'item-name :test #'string=)))
    (mapcar #'item-name (subsection-item-members section))))

(test file-buffers-are-those-opened-in-the-context
  "Buffers lists the files that were opened while the context that is
there was, the general Dired being one, and a file that was opened in two
is listed in both."
  (with-buffer (buffer)
    (let* ((contexts (make-instance 'contexts))
           (basket (make-instance 'dired-basket :owners (list contexts)
                                                :contexts contexts))
           (dired (contexts-default contexts))
           (one (add-context contexts "one"))
           (two (add-context contexts "two")))
      (is (null (file-names basket)))
      (is (not (item-badge-active-p (first (basket-items basket)))))
      (note-buffer-entry buffer "places")
      (note-buffer-entry buffer (context-scope dired))
      (is (= 1 (length (file-names basket))))
      (is (item-badge-active-p (first (basket-items basket))))
      (activate-context contexts one)
      (is (null (file-names basket)))
      (note-buffer-entry buffer (context-scope one))
      (is (= 1 (length (file-names basket))))
      (activate-context contexts two)
      (is (null (file-names basket)))
      (activate-context contexts dired)
      (is (= 1 (length (file-names basket)))))))

(test contexts-has-a-bubble-that-counts-the-contexts
  "The bubble of Contexts counts the contexts that are made, not the
general Dired, and is gray with none and blue when there are some."
  (let* ((contexts (make-instance 'contexts))
         (basket (make-instance 'dired-basket :owners (list contexts)
                                              :contexts contexts)))
    (flet ((section ()
             (find "Contexts" (basket-items basket)
                   :key #'item-name :test #'string=)))
      (is (= 0 (item-count (section))))
      (is (not (item-badge-active-p (section))))
      (is (null (subsection-item-members (section))))
      (add-context contexts "one")
      (is (= 1 (item-count (section))))
      (is (item-badge-active-p (section)))
      (is (equal '("Dired" "one")
                 (mapcar #'item-name
                         (subsection-item-members (section))))))))

(test file-buffers-stays-above-contexts-whatever-is-shut
  "Buffers comes first, then Contexts, shut or open."
  (let* ((contexts (make-instance 'contexts))
         (basket (make-instance 'dired-basket :owners (list contexts)
                                              :contexts contexts)))
    (is (equal '("Buffers" "Contexts") (section-names basket)))
    (setf (basket-item-open-p basket (first (basket-items basket))) nil)
    (is (equal '("Buffers" "Contexts") (section-names basket)))
    (setf (basket-item-open-p basket (second (basket-items basket))) nil)
    (is (equal '("Buffers" "Contexts") (section-names basket)))
    (setf (basket-item-open-p basket (first (basket-items basket))) t)
    (is (equal '("Buffers" "Contexts") (section-names basket)))))
