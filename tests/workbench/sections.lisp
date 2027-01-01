(defpackage :yogi-tests/workbench/sections
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/workbench/sections
                #:+least-height+
                #:make-claim
                #:order-sections
                #:plan-room
                #:remember-section-height
                #:resize-heights
                #:saved-section-height
                #:section-height-key)
  (:documentation "Tests for YOGI/WORKBENCH/SECTIONS."))

(in-package :yogi-tests/workbench/sections)


(in-suite workbench-suite)


;;; Code:

(test a-line-moves-the-sections-it-sets
  "The section over the line grows by what the other shrinks by, and
neither is left with less than the least."
  (is (equal '(150 250) (multiple-value-list (resize-heights 100 300 50))))
  (is (equal '(50 350) (multiple-value-list (resize-heights 100 300 -50))))
  (is (equal (list +least-height+ (- 400 +least-height+))
             (multiple-value-list (resize-heights 100 300 -500))))
  (is (equal (list (- 400 +least-height+) +least-height+)
             (multiple-value-list (resize-heights 100 300 500)))))

(defun claims (&rest specs)
  "Return claims from SPECS, each a list of open, drawn-open, fixed and
role."
  (mapcar (lambda (spec)
            (destructuring-bind (open drawn-open fixed &optional role) spec
              (make-claim :open open :drawn-open drawn-open :fixed fixed
                         :role role)))
          specs))

(test the-last-open-section-takes-the-room
  "Of the sections that are open and have no height of their own, the last
takes what is left, and the others are as high as their rows."
  (is (equal '(nil :grow nil)
             (plan-room (claims '(t t nil) '(t t nil) '(nil nil nil)))))
  (is (equal '(:grow nil nil)
             (plan-room (claims '(t t nil) '(nil nil nil) '(nil nil nil)))))
  (is (equal '(nil :grow)
             (plan-room (claims '(t t t) '(t t nil)))))
  (is (equal '(nil nil)
             (plan-room (claims '(t t t) '(t t t))))))

(test the-graph-is-a-third-high-under-an-open-section
  "The graph is a third of the page high when a section is open over it,
and the section over it takes the room; alone it takes the room."
  (is (equal '(:grow :third)
             (plan-room (claims '(t t nil) '(t t nil :graph)))))
  (is (equal '(nil :grow)
             (plan-room (claims '(nil nil nil) '(t t nil :graph)))))
  (is (equal '(:grow nil)
             (plan-room (claims '(t t nil) '(t t t :graph))))))

(test the-drives-take-the-room-when-no-section-under-them-is-open
  "The room goes to the drives, even shut, when the sections under them
are shut, so that they stay by the favorites."
  (is (equal '(nil :grow nil)
             (plan-room (claims '(t t nil) '(nil nil nil :drives)
                               '(nil nil nil)))))
  (is (equal '(nil :grow nil)
             (plan-room (claims '(t t nil) '(t t nil :drives)
                               '(nil nil nil)))))
  (is (equal '(nil nil :grow)
             (plan-room (claims '(t t nil) '(nil nil nil :drives)
                               '(t t nil))))))

(test the-main-section-takes-the-room-when-it-is-open
  "The main section takes the room whenever it is open, and when it is shut
and no other is open, so that the others are at the bottom; a shut one
leaves it to the last that is open."
  (is (equal '(:grow nil)
             (plan-room (claims '(t t nil :main) '(t t nil)))))
  (is (equal '(nil :grow)
             (plan-room (claims '(nil nil nil :main) '(t t nil)))))
  (is (equal '(:grow nil)
             (plan-room (claims '(nil nil nil :main) '(nil nil nil)))))
  (is (equal '(nil :grow)
             (plan-room (claims '(t t t :main) '(t t nil))))))

(test sections-are-drawn-in-the-order-of-how-they-are-open
  "The first stay on top, and then the open ones, then the shut ones, each
in the order of the baskets."
  (let ((open '(a b c d)))
    (is (equal '(a b c d)
               (order-sections '(c d b a) (lambda (x) (position x '(a b c d)))
                               2 (lambda (x) (member x open)))))
    (is (equal '(a b d c)
               (order-sections '(c d b a) (lambda (x) (position x '(a b c d)))
                               2 (lambda (x) (eq x 'd)))))
    (is (equal '(a)
               (order-sections '(a) (constantly 0) 2 (constantly nil))))))

(test the-height-the-user-gave-is-kept
  "A height is kept under the name of its page and section, and is given
back only when it is a whole number of pixels of at least the least."
  (let ((old (setting :section-heights))
        (key (section-height-key "yogit" "Changes")))
    (unwind-protect
         (progn
           (is (string= "yogit/changes" key))
           (setf (setting :section-heights) '())
           (is (null (saved-section-height key)))
           (remember-section-height key 200)
           (is (= 200 (saved-section-height key)))
           (remember-section-height key 300)
           (is (= 300 (saved-section-height key)))
           (is (= 1 (length (setting :section-heights))))
           (remember-section-height key 3)
           (is (null (saved-section-height key))))
      (setf (setting :section-heights) old))))
