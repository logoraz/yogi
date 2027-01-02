(defpackage :yogi/workbench/rows
  (:use :cl)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:export #:find-selectable
           #:row-space
           #:change-markup
           #:escape-markup)
  (:documentation "What the rows of a basket need that does not depend on
the toolkit that draws them: which row a key goes to, how much room to
leave under the last row of a section, and the markup of the line of a
file. The toolkit asks, and does what the answer says."))

(in-package :yogi/workbench/rows)


;;; Code:

(define-setting :basket-scroll-beyond-last-row t
  :type 'boolean
  :documentation "True to leave blank room under the last row of a section
of the sidebar that scrolls, as high as the section, so that the rows keep
their place when the section is made higher or lower, as the text of a
pane does. False to stop the scrolling at the last row, which scrolls the
rows when the section grows.")

(defun find-selectable (state start step &key skip-missing)
  "Return the index of the first row that can be chosen, looking from START
by STEP, which is 1 or -1, or NIL when there is none. STATE is a function
of an index that returns :NONE when there is no row there, and else true
when the row can be chosen. A missing row ends the look, unless
SKIP-MISSING is true, which passes over it, as when the rows are fewer than
they were and the look is upward from where the chosen one was; it is for
a STEP of -1 only, which ends at the first row."
  (loop :for index := start :then (+ index step)
        :while (>= index 0)
        :do (let ((chosen (funcall state index)))
              (cond ((eq chosen :none)
                     (unless skip-missing
                       (return nil)))
                    (chosen
                     (return index))))))

(defun row-space (page upper margin first scrolls)
  "Return the blank room, in pixels, to leave under the last row of a
section that is PAGE high and has content UPPER high, of which MARGIN is
that room already. FIRST is the height of the first row, or NIL when there
is none, and SCROLLS says whether the section scrolls. It is as high as the
section, less one row, and only when the rows are more than the section
shows and the setting :BASKET-SCROLL-BEYOND-LAST-ROW is true; else none."
  (if (and scrolls first
           (> (- upper margin) page)
           (setting :basket-scroll-beyond-last-row))
      (max 0 (round (- page first)))
      0))

(defun escape-markup (text)
  "Return TEXT with the characters that the markup of a label takes for
its own written so that they show."
  (with-output-to-string (out)
    (loop :for char :across text
          :do (case char
                (#\& (write-string "&amp;" out))
                (#\< (write-string "&lt;" out))
                (#\> (write-string "&gt;" out))
                (t (write-char char out))))))

(defun change-markup (name folder &optional struck)
  "Return the markup of the line of a change: NAME, then FOLDER in a
lighter, smaller type. They are one label, so that the folder is the first
to be cut short and the name the last, as in VS Code. When STRUCK is true,
as for a file that was deleted, the whole line is crossed out."
  (let ((markup (if (zerop (length folder))
                    (escape-markup name)
                    (format nil "~A <span alpha=\"55%\" ~
                                 size=\"smaller\">~A</span>"
                            (escape-markup name) (escape-markup folder)))))
    (if struck
        (format nil "<s>~A</s>" markup)
        markup)))
