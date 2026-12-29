(defpackage :yogi/core/terminal
  (:use :cl)
  (:export #:make-terminal
           #:terminal
           #:terminal-feed
           #:terminal-resize
           #:terminal-reset
           #:terminal-rows
           #:terminal-cols
           #:terminal-cursor-row
           #:terminal-cursor-col
           #:terminal-title
           #:terminal-version
           #:terminal-mode-p
           #:terminal-scrollback-count
           #:terminal-dropped
           #:terminal-take-low
           #:terminal-line-count
           #:terminal-line
           #:terminal-screen-lines
           #:terminal-text
           #:terminal-word-bounds
           #:terminal-clear-scrollback
           #:tline
           #:tline-chars
           #:tline-attrs
           #:tline-wrapped
           #:tline-text
           #:attr-flag-p
           #:attr-foreground
           #:attr-background
           #:char-width
           #:+bold+
           #:+dim+
           #:+italic+
           #:+underline+
           #:+blink+
           #:+inverse+
           #:+hidden+
           #:+strike+)
  (:documentation "The screen of a terminal, and what keeps it: a grid of
cells, the lines that have scrolled off its top, the cursor, and a reader
of the escape sequences that programs write to move the cursor, erase,
scroll and color text, as the VT100 and xterm do. It knows nothing of how
it is drawn, nor of where the text comes from: TERMINAL-FEED is given the
characters, as a string, that the program wrote, and the screen is what it
leaves.

A cell is a character and an attribute, which is a number made of flags
(bold, italic and so on) and a foreground and a background color, each of
which is the default, a number of the palette of 256, or a red, a green and
a blue. A line is a TLINE, of the characters and the attributes of its
cells, and whether it went on to the next line only because it was full,
which a copy of the text is told by, so that it is not cut in two. A wide
character takes two cells, the second of which holds the character with
code 0.

The lines are numbered from 0, the oldest line that scrolled off, up to
the last line of the screen, whatever the screen shows, so that the text
on the screen and the text that is behind it are read alike.

A reply that the program asked for, as the place of the cursor, is given to
the RESPONDER, a function of a string, which writes it back to the
program.

Lines that scrolled off keep the width they had when they did, and are not
made again when the screen is resized."))

(in-package :yogi/core/terminal)

;;; Code:

;;; Attributes

(defconstant +bold+ 1 "The flag of bold text.")
(defconstant +dim+ 2 "The flag of dim text.")
(defconstant +italic+ 4 "The flag of italic text.")
(defconstant +underline+ 8 "The flag of underlined text.")
(defconstant +blink+ 16 "The flag of blinking text.")
(defconstant +inverse+ 32 "The flag of text with the colors swapped.")
(defconstant +hidden+ 64 "The flag of text that is not shown.")
(defconstant +strike+ 128 "The flag of text that is struck through.")

(defun attr-flags (attr)
  "Return the flags of the attribute ATTR."
  (ldb (byte 8 0) attr))

(defun attr-flag-p (attr flag)
  "True when the attribute ATTR has FLAG, one of +BOLD+ and the others."
  (logtest flag attr))

(defun color-code-value (code)
  "Return what the color CODE is: NIL for the default, a number up to 255
for a color of the palette, or a list of a red, a green and a blue."
  (cond ((zerop code) nil)
        ((<= code 256) (1- code))
        (t (let ((rgb (- code 257)))
             (list (ldb (byte 8 16) rgb) (ldb (byte 8 8) rgb)
                   (ldb (byte 8 0) rgb))))))

(defun attr-foreground (attr)
  "Return the foreground color of ATTR: NIL for the default, a number up to
255 for a color of the palette, or a list of a red, a green and a blue."
  (color-code-value (ldb (byte 25 8) attr)))

(defun attr-background (attr)
  "Return the background color of ATTR, as ATTR-FOREGROUND does."
  (color-code-value (ldb (byte 25 33) attr)))

(defun with-foreground (attr code)
  "Return ATTR with the foreground color code CODE."
  (dpb code (byte 25 8) attr))

(defun with-background (attr code)
  "Return ATTR with the background color code CODE."
  (dpb code (byte 25 33) attr))

(defun palette-code (index)
  "Return the color code of the color INDEX of the palette."
  (1+ index))

(defun rgb-code (red green blue)
  "Return the color code of the color made of RED, GREEN and BLUE."
  (+ 257 (logior (ash (ldb (byte 8 0) red) 16)
                 (ash (ldb (byte 8 0) green) 8)
                 (ldb (byte 8 0) blue))))


;;; Width

(defun char-width (char)
  "Return how many cells CHAR takes: 0 for a mark that goes on the
character before it, 2 for a wide one, as of East Asia, and 1 for the rest."
  (let ((code (char-code char)))
    (cond ((or (<= #x300 code #x36F) (<= #x200B code #x200F)
               (<= #x20D0 code #x20FF) (<= #xFE00 code #xFE0F))
           0)
          ((or (<= #x1100 code #x115F) (<= #x2E80 code #xA4CF)
               (<= #xAC00 code #xD7A3) (<= #xF900 code #xFAFF)
               (<= #xFE30 code #xFE6F) (<= #xFF00 code #xFF60)
               (<= #xFFE0 code #xFFE6) (<= #x1F300 code #x1F64F)
               (<= #x1F900 code #x1F9FF) (<= #x20000 code #x3FFFD))
           2)
          (t 1))))


;;; Lines

(defstruct (tline (:constructor %make-tline (chars attrs)) (:copier nil))
  "A line of the screen: its CHARS, a string, its ATTRS, a vector of the
attribute of each, and WRAPPED, true when the text goes on in the line
after it because this one was full."
  chars attrs (wrapped nil))

(defun make-tline (cols attr)
  "Return a line of COLS blank cells that have the attribute ATTR."
  (%make-tline (make-string cols :initial-element #\Space)
               (make-array cols :element-type 'integer
                                :initial-element attr)))

(defun tline-width (line)
  "Return how many cells LINE has."
  (length (tline-chars line)))

(defun resize-tline (line cols)
  "Return LINE made COLS cells wide, cut or filled with blanks."
  (let ((new (make-tline cols 0))
        (keep (min cols (tline-width line))))
    (replace (tline-chars new) (tline-chars line) :end2 keep)
    (replace (tline-attrs new) (tline-attrs line) :end2 keep)
    (setf (tline-wrapped new) (tline-wrapped line))
    new))

(defun tline-text (line &key (start 0) end (trim t))
  "Return the text of LINE from the cell START up to END, without the
second cells of wide characters, and, with TRIM, without the blanks at the
end."
  (let* ((chars (tline-chars line))
         (end (min (or end (length chars)) (length chars)))
         (start (min start end))
         (text (remove (code-char 0) (subseq chars start end))))
    (if trim
        (string-right-trim " " text)
        text)))


;;; The terminal

(defconstant +default-scrollback+ 10000
  "How many lines that have scrolled off a terminal keep.")

(defstruct (terminal (:constructor %make-terminal) (:copier nil))
  "A terminal: its size, LINES, the screen, and SCROLLBACK, the lines that
left it, the oldest first; the cursor, the attribute that what is written
gets, the cursor and attribute that were SAVED, the first and last line of
the scrolling REGION, the TABS, the MODES that are on, a keyword each, and
whether the graphic character set is on; what the PARSER is reading, the
PARAMS it has so far and the PARAM it is reading, the PRIVATE character
and the INTERMEDIATES, and the STRING-BUFFER of a string that is read; and
what is told outside, the RESPONDER, the title function and the bell
function, the TITLE, the number of lines that DROPPED off the oldest end of
the lines that are kept, the LOW end of the lines that are kept since they
were last looked at, and the VERSION, which grows with each change."
  (rows 24)
  (cols 80)
  (lines (vector))
  (scrollback (make-array 0 :adjustable t :fill-pointer 0))
  (scrollback-limit +default-scrollback+)
  (cursor-row 0)
  (cursor-col 0)
  (wrap-pending nil)
  (attr 0)
  (saved nil)
  (top 0)
  (bottom 0)
  (tabs nil)
  (modes '(:autowrap :cursor-visible))
  (graphics nil)
  (parser :ground)
  (params '())
  (param nil)
  (private nil)
  (intermediates "")
  (string-buffer (make-array 0 :element-type 'character :adjustable t
                                :fill-pointer 0))
  (responder nil)
  (title-function nil)
  (bell-function nil)
  (title "")
  (dropped 0)
  (low nil)
  (version 0))

(defun default-tabs (cols)
  "Return the tab stops of a line of COLS cells, one in 8."
  (let ((tabs (make-array cols :initial-element nil)))
    (loop :for column :from 8 :below cols :by 8
          :do (setf (aref tabs column) t))
    tabs))

(defun make-terminal (rows cols &key (scrollback +default-scrollback+)
                                  responder title-function bell-function)
  "Return a terminal of ROWS lines of COLS cells. It keeps SCROLLBACK lines
that scrolled off. RESPONDER is a function of a string that sends a reply
to the program, TITLE-FUNCTION one of the terminal and a new title, and
BELL-FUNCTION one with no arguments that is called for the bell."
  (let ((terminal (%make-terminal :rows rows :cols cols
                                  :scrollback-limit scrollback
                                  :responder responder
                                  :title-function title-function
                                  :bell-function bell-function)))
    (reset-screen terminal)
    terminal))

(defun reset-screen (terminal)
  "Clear the screen of TERMINAL and put everything about it as it is at the
start; the lines that scrolled off are kept."
  (let ((rows (terminal-rows terminal))
        (cols (terminal-cols terminal)))
    (setf (terminal-lines terminal)
          (coerce (loop :repeat rows :collect (make-tline cols 0))
                  'simple-vector)
          (terminal-cursor-row terminal) 0
          (terminal-cursor-col terminal) 0
          (terminal-wrap-pending terminal) nil
          (terminal-attr terminal) 0
          (terminal-saved terminal) nil
          (terminal-top terminal) 0
          (terminal-bottom terminal) (1- rows)
          (terminal-tabs terminal) (default-tabs cols)
          (terminal-modes terminal) (list :autowrap :cursor-visible)
          (terminal-graphics terminal) nil
          (terminal-parser terminal) :ground)
    (incf (terminal-version terminal))))

(defun terminal-reset (terminal)
  "Put TERMINAL as it is at the start, with an empty screen."
  (reset-screen terminal)
  (setf (terminal-title terminal) ""))

(defun terminal-mode-p (terminal mode)
  "True when MODE is on in TERMINAL. The modes are :AUTOWRAP, :CURSOR-VISIBLE,
:INSERT, :ORIGIN, :NEWLINE, :APPLICATION-CURSOR and :BRACKETED-PASTE."
  (and (member mode (terminal-modes terminal)) t))

(defun set-mode (terminal mode on)
  "Turn MODE on in TERMINAL, or off."
  (setf (terminal-modes terminal)
        (if on
            (adjoin mode (terminal-modes terminal))
            (remove mode (terminal-modes terminal)))))

(defun reply (terminal text)
  "Send TEXT to the program, as a reply."
  (let ((responder (terminal-responder terminal)))
    (when responder
      (funcall responder text))))


;;; Reading the lines

(defun terminal-scrollback-count (terminal)
  "Return how many lines have scrolled off TERMINAL and are kept."
  (length (terminal-scrollback terminal)))

(defun terminal-line-count (terminal)
  "Return how many lines there are in TERMINAL, those that scrolled off and
those of the screen."
  (+ (terminal-scrollback-count terminal) (terminal-rows terminal)))

(defun terminal-line (terminal index)
  "Return the line INDEX of TERMINAL, where 0 is the oldest of those that
scrolled off, or NIL when there is no such line."
  (let ((back (terminal-scrollback-count terminal)))
    (cond ((minusp index) nil)
          ((< index back) (aref (terminal-scrollback terminal) index))
          ((< (- index back) (terminal-rows terminal))
           (aref (terminal-lines terminal) (- index back))))))

(defun terminal-screen-lines (terminal)
  "Return the text of the lines of the screen of TERMINAL, as a list of
strings without the blanks at their ends."
  (map 'list #'tline-text (terminal-lines terminal)))

(defun note-low (terminal)
  "Remember that the lines that are kept of TERMINAL ended at a place that
lies before where they ended, if that is lower than what was noted."
  (let ((end (+ (terminal-dropped terminal)
                (length (terminal-scrollback terminal))))
        (low (terminal-low terminal)))
    (setf (terminal-low terminal) (if low (min low end) end))))

(defun terminal-take-low (terminal)
  "Return the lowest place, counted from the first line that ever
scrolled off, that the end of the lines that are kept of TERMINAL has been
at since this was last called, or NIL when it has only grown. Lines that
come back to the screen, as when it gets longer, are then no longer what a
view of them has, and the lines of it up to this place are the ones that
can be kept."
  (prog1 (terminal-low terminal)
    (setf (terminal-low terminal) nil)))

(defun terminal-clear-scrollback (terminal)
  "Forget the lines that scrolled off TERMINAL, and count them as dropped."
  (incf (terminal-dropped terminal) (length (terminal-scrollback terminal)))
  (setf (fill-pointer (terminal-scrollback terminal)) 0)
  (note-low terminal)
  (incf (terminal-version terminal)))

(defun terminal-text (terminal from-line from-col to-line to-col)
  "Return the text from the cell FROM-COL of the line FROM-LINE up to the
cell TO-COL of the line TO-LINE, which is not in it, in either order. The
lines are parted by a newline, except those that went on because they were
full, and the blanks at the end of a line are left out when the text goes
to its end."
  (when (or (> from-line to-line)
            (and (= from-line to-line) (> from-col to-col)))
    (rotatef from-line to-line)
    (rotatef from-col to-col))
  (with-output-to-string (out)
    (loop :for index :from from-line :to to-line
          :for line := (terminal-line terminal index)
          :while line
          :do (let* ((width (tline-width line))
                     (start (if (= index from-line) from-col 0))
                     (end (if (= index to-line) to-col width))
                     (whole (>= end width)))
                (write-string (tline-text line :start start :end end
                                               :trim whole)
                              out)
                (when (and (< index to-line)
                           (not (and whole (tline-wrapped line))))
                  (terminate-line out))))))

(defun terminate-line (out)
  "Write the end of a line to OUT."
  (write-char #\Newline out))

(defun word-char-p (char)
  "True when CHAR is of a word, for the purpose of selecting one."
  (or (alphanumericp char) (find char "_-./~:@%+=#")))

(defun terminal-word-bounds (terminal line column)
  "Return the first cell and the one after the last of the word of the
line LINE of TERMINAL that has the cell COLUMN, or NIL when it is on a
blank."
  (let ((line (terminal-line terminal line)))
    (when (and line (< -1 column (tline-width line)))
      (let ((chars (tline-chars line)))
        (when (word-char-p (char chars column))
          (values (let ((start column))
                    (loop :while (and (> start 0)
                                      (word-char-p (char chars (1- start))))
                          :do (decf start))
                    start)
                  (let ((end (1+ column)))
                    (loop :while (and (< end (length chars))
                                      (word-char-p (char chars end)))
                          :do (incf end))
                    end)))))))


;;; Changing the lines

(defun blank-attr (terminal)
  "Return the attribute of what is erased: the background color that is
being written in, and nothing else."
  (with-background 0 (ldb (byte 25 33) (terminal-attr terminal))))

(defun erase-cells (terminal line from to)
  "Blank the cells of LINE from FROM up to TO, in the background color that
is current."
  (let ((chars (tline-chars line))
        (attrs (tline-attrs line))
        (to (min to (tline-width line)))
        (attr (blank-attr terminal)))
    (loop :for i :from from :below to
          :do (setf (char chars i) #\Space
                    (aref attrs i) attr))
    (setf (tline-wrapped line) nil)))

(defun keep-line (terminal line)
  "Put LINE, which scrolled off the top, in the lines that are kept."
  (let* ((back (terminal-scrollback terminal))
         (limit (terminal-scrollback-limit terminal))
         (slack (max 100 (floor limit 10))))
    (when (plusp limit)
      (vector-push-extend line back)
      (when (> (length back) (+ limit slack))
        (let ((drop (- (length back) limit)))
          (incf (terminal-dropped terminal) drop)
          (replace back back :start2 drop)
          (setf (fill-pointer back) limit))))))

(defun scroll-up (terminal count top bottom keep)
  "Move the lines TOP to BOTTOM of the screen of TERMINAL up COUNT lines,
with blank ones coming in at the bottom. With KEEP, the lines that leave the
top of the screen are kept."
  (let* ((lines (terminal-lines terminal))
         (count (min count (1+ (- bottom top)))))
    (when (plusp count)
      (loop :for i :from top :below (+ top count)
            :do (when keep
                  (keep-line terminal (aref lines i))))
      (replace lines lines :start1 top :start2 (+ top count)
                           :end2 (1+ bottom))
      (loop :for i :from (1+ (- bottom count)) :to bottom
            :do (setf (aref lines i)
                      (make-tline (terminal-cols terminal)
                                  (blank-attr terminal)))))))

(defun scroll-down (terminal count top bottom)
  "Move the lines TOP to BOTTOM of the screen of TERMINAL down COUNT lines,
with blank ones coming in at the top."
  (let* ((lines (terminal-lines terminal))
         (count (min count (1+ (- bottom top)))))
    (when (plusp count)
      (replace lines lines :start1 (+ top count) :start2 top
                           :end2 (1+ (- bottom count)))
      (loop :for i :from top :below (+ top count)
            :do (setf (aref lines i)
                      (make-tline (terminal-cols terminal)
                                  (blank-attr terminal)))))))

(defun full-screen-p (terminal)
  "True when the scrolling region of TERMINAL is the whole screen."
  (and (zerop (terminal-top terminal))
       (= (terminal-bottom terminal) (1- (terminal-rows terminal)))))

(defun index-down (terminal)
  "Move the cursor of TERMINAL down a line, and scroll the region up when it
is at the bottom of it."
  (let ((row (terminal-cursor-row terminal)))
    (cond ((= row (terminal-bottom terminal))
           (scroll-up terminal 1 (terminal-top terminal)
                      (terminal-bottom terminal)
                      (full-screen-p terminal)))
          ((< row (1- (terminal-rows terminal)))
           (setf (terminal-cursor-row terminal) (1+ row))))))

(defun index-up (terminal)
  "Move the cursor of TERMINAL up a line, and scroll the region down when
it is at the top of it."
  (let ((row (terminal-cursor-row terminal)))
    (cond ((= row (terminal-top terminal))
           (scroll-down terminal 1 (terminal-top terminal)
                        (terminal-bottom terminal)))
          ((plusp row)
           (setf (terminal-cursor-row terminal) (1- row))))))

(defun current-line (terminal)
  "Return the line the cursor of TERMINAL is on."
  (aref (terminal-lines terminal) (terminal-cursor-row terminal)))

(defun wrap-line (terminal)
  "Go on to the start of the next line, because the line is full."
  (setf (tline-wrapped (current-line terminal)) t
        (terminal-cursor-col terminal) 0
        (terminal-wrap-pending terminal) nil)
  (index-down terminal))

(defun shift-right (terminal line from count)
  "Move the cells of LINE from FROM on right COUNT cells, and blank those
that are left."
  (let* ((chars (tline-chars line))
         (attrs (tline-attrs line))
         (width (tline-width line))
         (count (min count (- width from))))
    (when (plusp count)
      (replace chars chars :start1 (+ from count) :start2 from
                           :end2 (- width count))
      (replace attrs attrs :start1 (+ from count) :start2 from
                           :end2 (- width count))
      (erase-cells terminal line from (+ from count)))))

(defun shift-left (terminal line from count)
  "Move the cells of LINE after FROM and COUNT more left, and blank the
cells that are left at the end."
  (let* ((chars (tline-chars line))
         (attrs (tline-attrs line))
         (width (tline-width line))
         (count (min count (- width from))))
    (when (plusp count)
      (replace chars chars :start1 from :start2 (+ from count))
      (replace attrs attrs :start1 from :start2 (+ from count))
      (erase-cells terminal line (- width count) width))))

(defparameter *graphics*
  (let ((table (make-hash-table)))
    (loop :for (from to) :in '((#\` #\◆) (#\a #\▒) (#\f #\°) (#\g #\±)
                               (#\j #\┘) (#\k #\┐) (#\l #\┌) (#\m #\└)
                               (#\n #\┼) (#\o #\⎺) (#\p #\⎻) (#\q #\─)
                               (#\r #\⎼) (#\s #\⎽) (#\t #\├) (#\u #\┤)
                               (#\v #\┴) (#\w #\┬) (#\x #\│) (#\y #\≤)
                               (#\z #\≥) (#\{ #\π) (#\| #\≠) (#\} #\£)
                               (#\~ #\·))
          :do (setf (gethash from table) to))
    table)
  "The characters that the set of line drawing characters of the VT100 has
in the place of others.")

(defun put-char (terminal char)
  "Write CHAR at the cursor of TERMINAL, with the current attribute, and
move the cursor on."
  (let* ((char (if (terminal-graphics terminal)
                   (gethash char *graphics* char)
                   char))
         (cols (terminal-cols terminal))
         (width (min (char-width char) cols))
         (wrap (terminal-mode-p terminal :autowrap)))
    (when (plusp width)
      (when (and (terminal-wrap-pending terminal) wrap)
        (wrap-line terminal))
      (when (and (= width 2) wrap
                 (>= (1+ (terminal-cursor-col terminal)) cols))
        (erase-cells terminal (current-line terminal)
                     (terminal-cursor-col terminal) cols)
        (wrap-line terminal))
      (let* ((line (current-line terminal))
             (column (min (terminal-cursor-col terminal)
                          (- cols width))))
        (when (terminal-mode-p terminal :insert)
          (shift-right terminal line column width))
        (setf (char (tline-chars line) column) char
              (aref (tline-attrs line) column) (terminal-attr terminal))
        (when (= width 2)
          (setf (char (tline-chars line) (1+ column)) (code-char 0)
                (aref (tline-attrs line) (1+ column))
                (terminal-attr terminal)))
        (let ((next (+ column width)))
          (if (>= next cols)
              (setf (terminal-cursor-col terminal) (1- cols)
                    (terminal-wrap-pending terminal) t)
              (setf (terminal-cursor-col terminal) next
                    (terminal-wrap-pending terminal) nil)))))))


;;; The cursor

(defun move-cursor (terminal row column)
  "Put the cursor of TERMINAL at ROW and COLUMN, of the screen, kept on it."
  (setf (terminal-cursor-row terminal)
        (max 0 (min row (1- (terminal-rows terminal))))
        (terminal-cursor-col terminal)
        (max 0 (min column (1- (terminal-cols terminal))))
        (terminal-wrap-pending terminal) nil))

(defun move-relative (terminal rows columns)
  "Move the cursor of TERMINAL ROWS down and COLUMNS right, not out of the
scrolling region when it is in it."
  (let* ((row (terminal-cursor-row terminal))
         (in-region (<= (terminal-top terminal) row
                        (terminal-bottom terminal)))
         (new (+ row rows)))
    (move-cursor terminal
                 (if in-region
                     (max (terminal-top terminal)
                          (min new (terminal-bottom terminal)))
                     new)
                 (+ (terminal-cursor-col terminal) columns))))

(defun carriage-return (terminal)
  "Move the cursor of TERMINAL to the start of its line."
  (setf (terminal-cursor-col terminal) 0
        (terminal-wrap-pending terminal) nil))

(defun next-tab (terminal column)
  "Return the tab stop after COLUMN, or the last cell."
  (let ((tabs (terminal-tabs terminal)))
    (or (loop :for i :from (1+ column) :below (length tabs)
              :when (aref tabs i) :return i)
        (1- (terminal-cols terminal)))))

(defun previous-tab (terminal column)
  "Return the tab stop before COLUMN, or the first cell."
  (let ((tabs (terminal-tabs terminal)))
    (or (loop :for i :from (1- column) :downto 1
              :when (aref tabs i) :return i)
        0)))

(defun save-cursor (terminal)
  "Keep the place of the cursor of TERMINAL, the attribute and the set of
characters."
  (setf (terminal-saved terminal)
        (list (terminal-cursor-row terminal) (terminal-cursor-col terminal)
              (terminal-attr terminal) (terminal-graphics terminal))))

(defun restore-cursor (terminal)
  "Put back what SAVE-CURSOR kept, or the start of the screen."
  (destructuring-bind (&optional (row 0) (column 0) (attr 0) graphics)
      (terminal-saved terminal)
    (move-cursor terminal row column)
    (setf (terminal-attr terminal) attr
          (terminal-graphics terminal) graphics)))


;;; Erasing

(defun erase-display (terminal how)
  "Erase part of the screen of TERMINAL as ED does: HOW 0 from the cursor on,
1 up to it, 2 all of it, and 3 the lines that scrolled off as well."
  (let ((lines (terminal-lines terminal))
        (row (terminal-cursor-row terminal))
        (column (terminal-cursor-col terminal))
        (cols (terminal-cols terminal)))
    (ecase how
      (0 (erase-cells terminal (aref lines row) column cols)
       (loop :for i :from (1+ row) :below (terminal-rows terminal)
             :do (erase-cells terminal (aref lines i) 0 cols)))
      (1 (loop :for i :from 0 :below row
               :do (erase-cells terminal (aref lines i) 0 cols))
       (erase-cells terminal (aref lines row) 0 (1+ column)))
      ((2 3) (loop :for line :across lines
                   :do (erase-cells terminal line 0 cols))
       (when (= how 3)
         (terminal-clear-scrollback terminal))))))

(defun erase-line (terminal how)
  "Erase part of the line of the cursor of TERMINAL as EL does: HOW 0 from
the cursor on, 1 up to it, 2 all of it."
  (let ((line (current-line terminal))
        (column (terminal-cursor-col terminal)))
    (ecase how
      (0 (erase-cells terminal line column (terminal-cols terminal)))
      (1 (erase-cells terminal line 0 (1+ column)))
      (2 (erase-cells terminal line 0 (terminal-cols terminal))))))


;;; Colors

(defun extended-color (params)
  "Read the rest of a color set by 38 or 48 from PARAMS, which follow it.
Return the color code, or NIL, and what is left of PARAMS."
  (let ((kind (first params)))
    (cond ((eql kind 5)
           (values (and (second params)
                        (palette-code (min 255 (max 0 (second params)))))
                   (cddr params)))
          ((eql kind 2)
           (let ((rest (rest params)))
             ;; The form with colons has an empty space for a color space.
             (when (and (null (first rest)) (>= (length rest) 4))
               (pop rest))
             (values (and (>= (length rest) 3)
                          (rgb-code (or (first rest) 0) (or (second rest) 0)
                                    (or (third rest) 0)))
                     (nthcdr 3 rest))))
          (t (values nil (rest params))))))

(defparameter *sgr-flags*
  `((1 . ,+bold+) (2 . ,+dim+) (3 . ,+italic+) (4 . ,+underline+)
    (5 . ,+blink+) (6 . ,+blink+) (7 . ,+inverse+) (8 . ,+hidden+)
    (9 . ,+strike+) (21 . ,+underline+))
  "The codes of SGR that turn a flag on, and the flags.")

(defparameter *sgr-flags-off*
  `((22 . ,(logior +bold+ +dim+)) (23 . ,+italic+) (24 . ,+underline+)
    (25 . ,+blink+) (27 . ,+inverse+) (28 . ,+hidden+) (29 . ,+strike+))
  "The codes of SGR that turn a flag off, and the flags.")

(defun apply-sgr (terminal params)
  "Change the attribute of TERMINAL as the parameters PARAMS of SGR say."
  (let ((params (or params '(0)))
        (attr (terminal-attr terminal)))
    (loop :while params
          :do (let ((code (or (pop params) 0)))
                (cond
                  ((zerop code) (setf attr 0))
                  ((assoc code *sgr-flags*)
                   (setf attr (logior attr (cdr (assoc code *sgr-flags*)))))
                  ((assoc code *sgr-flags-off*)
                   (setf attr (logandc2 attr
                                        (cdr (assoc code
                                                    *sgr-flags-off*)))))
                  ((<= 30 code 37)
                   (setf attr (with-foreground attr
                                (palette-code (- code 30)))))
                  ((<= 90 code 97)
                   (setf attr (with-foreground attr
                                (palette-code (+ 8 (- code 90))))))
                  ((<= 40 code 47)
                   (setf attr (with-background attr
                                (palette-code (- code 40)))))
                  ((<= 100 code 107)
                   (setf attr (with-background attr
                                (palette-code (+ 8 (- code 100))))))
                  ((= code 39) (setf attr (with-foreground attr 0)))
                  ((= code 49) (setf attr (with-background attr 0)))
                  ((or (= code 38) (= code 48))
                   (multiple-value-bind (color rest) (extended-color params)
                     (setf params rest)
                     (when color
                       (setf attr (if (= code 38)
                                      (with-foreground attr color)
                                      (with-background attr color)))))))))
    (setf (terminal-attr terminal) attr)))


;;; Sequences

(defun arg (params index default)
  "Return the parameter INDEX of PARAMS, or DEFAULT when it is not there or
is empty."
  (or (nth index params) default))

(defun count-arg (params)
  "Return the first parameter of PARAMS as a count, which is 1 when it is
missing or 0."
  (max 1 (arg params 0 1)))

(defparameter *modes*
  '((4 nil :insert) (20 nil :newline) (1 t :application-cursor)
    (6 t :origin) (7 t :autowrap) (25 t :cursor-visible)
    (2004 t :bracketed-paste))
  "The modes that are set with SM and RM, each as its number, whether it
is of those that begin with a question mark, and its name.")

(defun apply-modes (terminal params private on)
  "Turn on, or off, the modes that PARAMS number, those with a question
mark if PRIVATE is true."
  (dolist (param params)
    (let ((entry (find-if (lambda (entry)
                            (and (eql (first entry) param)
                                 (eq (and (second entry) t)
                                     (and private t))))
                          *modes*)))
      (when entry
        (set-mode terminal (third entry) on)
        (when (eq (third entry) :origin)
          (move-cursor terminal (if on (terminal-top terminal) 0) 0))))))

(defun set-region (terminal params)
  "Set the lines that scroll, as DECSTBM says, and move the cursor to the
start; leave it as it is when the lines are not a region."
  (let ((top (1- (arg params 0 1)))
        (bottom (1- (arg params 1 (terminal-rows terminal)))))
    (when (and (>= top 0)
               (< top bottom)
               (< bottom (terminal-rows terminal)))
      (setf (terminal-top terminal) top
            (terminal-bottom terminal) bottom)
      (move-cursor terminal (if (terminal-mode-p terminal :origin) top 0)
                   0))))

(defun report-status (terminal params private)
  "Answer the question of DSR that PARAMS ask."
  (declare (ignore private))
  (case (arg params 0 0)
    (5 (reply terminal (format nil "~C[0n" #\Escape)))
    (6 (let ((row (terminal-cursor-row terminal)))
         (when (terminal-mode-p terminal :origin)
           (decf row (terminal-top terminal)))
         (reply terminal (format nil "~C[~D;~DR" #\Escape (1+ row)
                                 (1+ (terminal-cursor-col terminal))))))))

(defun dispatch-csi (terminal final params)
  "Do what the control sequence that ends with FINAL, with PARAMS, asks
for."
  (let ((private (terminal-private terminal))
        (row (terminal-cursor-row terminal))
        (column (terminal-cursor-col terminal)))
    (cond
      ((string= (terminal-intermediates terminal) "")
       (case final
         (#\A (move-relative terminal (- (count-arg params)) 0))
         ((#\B #\e) (move-relative terminal (count-arg params) 0))
         ((#\C #\a) (move-relative terminal 0 (count-arg params)))
         (#\D (move-relative terminal 0 (- (count-arg params))))
         (#\E (move-relative terminal (count-arg params) (- column)))
         (#\F (move-relative terminal (- (count-arg params)) (- column)))
         (#\G (move-cursor terminal row (1- (count-arg params))))
         (#\` (move-cursor terminal row (1- (count-arg params))))
         ((#\H #\f)
          (let ((origin (terminal-mode-p terminal :origin))
                (target (1- (max 1 (arg params 0 1)))))
            (move-cursor terminal
                         (if origin
                             (min (+ target (terminal-top terminal))
                                  (terminal-bottom terminal))
                             target)
                         (1- (max 1 (arg params 1 1))))))
         (#\d (move-cursor terminal (1- (count-arg params)) column))
         (#\I (move-cursor terminal row
                           (loop :repeat (count-arg params)
                                 :for c := (next-tab terminal column)
                                   :then (next-tab terminal c)
                                 :finally (return c))))
         (#\Z (move-cursor terminal row
                           (loop :repeat (count-arg params)
                                 :for c := (previous-tab terminal column)
                                   :then (previous-tab terminal c)
                                 :finally (return c))))
         (#\J (erase-display terminal (min 3 (arg params 0 0))))
         (#\K (erase-line terminal (min 2 (arg params 0 0))))
         (#\L (when (<= (terminal-top terminal) row (terminal-bottom
                                                    terminal))
                (scroll-down terminal (count-arg params) row
                             (terminal-bottom terminal))
                (carriage-return terminal)))
         (#\M (when (<= (terminal-top terminal) row (terminal-bottom
                                                    terminal))
                (scroll-up terminal (count-arg params) row
                           (terminal-bottom terminal) nil)
                (carriage-return terminal)))
         (#\@ (shift-right terminal (current-line terminal) column
                           (count-arg params))
          (setf (terminal-wrap-pending terminal) nil))
         (#\P (shift-left terminal (current-line terminal) column
                          (count-arg params))
          (setf (terminal-wrap-pending terminal) nil))
         (#\X (erase-cells terminal (current-line terminal) column
                           (+ column (count-arg params))))
         (#\S (scroll-up terminal (count-arg params) (terminal-top terminal)
                         (terminal-bottom terminal) (full-screen-p terminal)))
         (#\T (scroll-down terminal (count-arg params)
                           (terminal-top terminal)
                           (terminal-bottom terminal)))
         (#\g (case (arg params 0 0)
                (0 (setf (aref (terminal-tabs terminal) column) nil))
                (3 (fill (terminal-tabs terminal) nil))))
         (#\m (unless private (apply-sgr terminal params)))
         (#\r (unless private (set-region terminal params)))
         (#\s (unless private (save-cursor terminal)))
         (#\u (unless private (restore-cursor terminal)))
         (#\n (report-status terminal params private))
         (#\c (when (null private)
                (reply terminal (format nil "~C[?62;c" #\Escape))))
         (#\h (apply-modes terminal params (eql private #\?) t))
         (#\l (apply-modes terminal params (eql private #\?) nil)))))))

(defun finish-string (terminal)
  "Act on the string that was read, a command of the operating system: a
new title, for the numbers 0, 1 and 2."
  (let* ((text (coerce (terminal-string-buffer terminal) 'string))
         (semicolon (position #\; text))
         (number (and semicolon
                      (ignore-errors
                       (parse-integer text :end semicolon)))))
    (when (member number '(0 1 2))
      (let ((title (subseq text (1+ semicolon))))
        (setf (terminal-title terminal) title)
        (let ((function (terminal-title-function terminal)))
          (when function
            (funcall function terminal title)))))))

(defun dispatch-escape (terminal char)
  "Do what the sequence of ESC and the character CHAR asks for."
  (let ((intermediates (terminal-intermediates terminal)))
    (cond
      ((string= intermediates "")
       (case char
         (#\7 (save-cursor terminal))
         (#\8 (restore-cursor terminal))
         (#\D (index-down terminal))
         (#\E (carriage-return terminal) (index-down terminal))
         (#\M (index-up terminal))
         (#\H (setf (aref (terminal-tabs terminal)
                          (terminal-cursor-col terminal))
                    t))
         (#\c (reset-screen terminal))))
      ((string= intermediates "(")
       (setf (terminal-graphics terminal) (char= char #\0)))
      ((string= intermediates "#")
       (when (char= char #\8)
         (loop :for line :across (terminal-lines terminal)
               :do (fill (tline-chars line) #\E)
                   (setf (tline-wrapped line) nil)))))))

(defun execute-control (terminal char)
  "Do what the control character CHAR asks for."
  (case (char-code char)
    (7 (let ((function (terminal-bell-function terminal)))
         (when function
           (funcall function))))
    (8 (move-cursor terminal (terminal-cursor-row terminal)
                    (1- (terminal-cursor-col terminal))))
    (9 (move-cursor terminal (terminal-cursor-row terminal)
                    (next-tab terminal (terminal-cursor-col terminal))))
    ((10 11 12)
     (when (terminal-mode-p terminal :newline)
       (carriage-return terminal))
     (setf (terminal-wrap-pending terminal) nil)
     (index-down terminal))
    (13 (carriage-return terminal))
    (14 (setf (terminal-graphics terminal) t))
    (15 (setf (terminal-graphics terminal) nil))))

(defun begin-escape (terminal)
  "Start reading an escape sequence."
  (setf (terminal-parser terminal) :escape
        (terminal-params terminal) '()
        (terminal-param terminal) nil
        (terminal-private terminal) nil
        (terminal-intermediates terminal) ""))

(defun read-csi (terminal char)
  "Read CHAR, in the middle of a control sequence."
  (let ((code (char-code char)))
    (cond
      ((digit-char-p char)
       (setf (terminal-param terminal)
             (min 1000000 (+ (* 10 (or (terminal-param terminal) 0))
                             (digit-char-p char)))))
      ((or (char= char #\;) (char= char #\:))
       (push (terminal-param terminal) (terminal-params terminal))
       (setf (terminal-param terminal) nil))
      ((and (<= #x3C code #x3F) (null (terminal-params terminal))
            (null (terminal-param terminal)))
       (setf (terminal-private terminal) char))
      ((<= #x20 code #x2F)
       (setf (terminal-intermediates terminal)
             (concatenate 'string (terminal-intermediates terminal)
                          (string char))))
      ((<= #x40 code #x7E)
       (let ((params (reverse (if (or (terminal-param terminal)
                                      (terminal-params terminal))
                                  (cons (terminal-param terminal)
                                        (terminal-params terminal))
                                  '()))))
         (setf (terminal-parser terminal) :ground)
         (dispatch-csi terminal char params)))
      ((< code 32)
       (execute-control terminal char))
      (t (setf (terminal-parser terminal) :ground)))))

(defun read-escape (terminal char)
  "Read CHAR, which follows ESC."
  (let ((code (char-code char)))
    (cond
      ((char= char #\[)
       (setf (terminal-parser terminal) :csi))
      ((char= char #\])
       (setf (terminal-parser terminal) :string
             (fill-pointer (terminal-string-buffer terminal)) 0
             (terminal-private terminal) :osc))
      ((find char "PX^_")
       (setf (terminal-parser terminal) :string
             (fill-pointer (terminal-string-buffer terminal)) 0
             (terminal-private terminal) :ignore))
      ((<= #x20 code #x2F)
       (setf (terminal-intermediates terminal)
             (concatenate 'string (terminal-intermediates terminal)
                          (string char))))
      ((<= #x30 code #x7E)
       (setf (terminal-parser terminal) :ground)
       (dispatch-escape terminal char))
      ((< code 32)
       (execute-control terminal char)))))

(defun read-string (terminal char)
  "Read CHAR, in the middle of a string that ends with the bell or ESC and
a backslash."
  (let ((code (char-code char)))
    (cond ((= code 7)
           (setf (terminal-parser terminal) :ground)
           (when (eq (terminal-private terminal) :osc)
             (finish-string terminal)))
          ((= code #x1B)
           (setf (terminal-parser terminal) :string-escape))
          ((member code '(#x18 #x1A))
           (setf (terminal-parser terminal) :ground))
          ((>= code 32)
           (when (< (length (terminal-string-buffer terminal)) 4096)
             (vector-push-extend char (terminal-string-buffer terminal)))))))

(defun feed-char (terminal char)
  "Read the character CHAR that the program wrote."
  (let ((code (char-code char)))
    (case (terminal-parser terminal)
      (:ground
       (cond ((>= code 32)
              (unless (= code 127)
                (put-char terminal char)))
             ((= code #x1B) (begin-escape terminal))
             (t (execute-control terminal char))))
      (:string-escape
       (setf (terminal-parser terminal) :ground)
       (when (eq (terminal-private terminal) :osc)
         (finish-string terminal))
       (unless (char= char #\\)
         (feed-char terminal char)))
      (t
       (cond ((member code '(#x18 #x1A))
              (setf (terminal-parser terminal) :ground))
             ((and (= code #x1B) (not (eq (terminal-parser terminal)
                                          :string)))
              (begin-escape terminal))
             (t
              (ecase (terminal-parser terminal)
                (:escape (read-escape terminal char))
                (:csi (read-csi terminal char))
                (:string (read-string terminal char)))))))))

(defun terminal-feed (terminal string)
  "Give TERMINAL STRING, what the program wrote, and have the screen show
it."
  (loop :for char :across string
        :do (feed-char terminal char))
  (incf (terminal-version terminal))
  terminal)


;;; Size

(defun terminal-resize (terminal rows cols)
  "Make TERMINAL ROWS lines of COLS cells. The lines of the screen are cut,
or filled with blanks, and not made again for the new width. When it gets
shorter, the lines at the top that the cursor would be below leave into the
lines that are kept; when it gets longer, those come back."
  (let ((rows (max 1 rows))
        (cols (max 1 cols))
        (lines (coerce (terminal-lines terminal) 'list)))
    (setf lines (mapcar (lambda (line) (resize-tline line cols)) lines))
    (loop :while (and (> (length lines) rows)
                      (>= (terminal-cursor-row terminal) rows))
          :do (keep-line terminal (pop lines))
              (decf (terminal-cursor-row terminal)))
    (when (> (length lines) rows)
      (setf lines (subseq lines 0 rows)))
    (let ((back (terminal-scrollback terminal)))
      (loop :while (and (< (length lines) rows) (plusp (length back)))
            :do (push (resize-tline (vector-pop back) cols) lines)
                (note-low terminal)
                (incf (terminal-cursor-row terminal))))
    (loop :while (< (length lines) rows)
          :do (setf lines (append lines (list (make-tline cols 0)))))
    (setf (terminal-lines terminal) (coerce lines 'simple-vector)
          (terminal-rows terminal) rows
          (terminal-cols terminal) cols
          (terminal-top terminal) 0
          (terminal-bottom terminal) (1- rows)
          (terminal-tabs terminal) (default-tabs cols)
          (terminal-saved terminal) nil)
    (move-cursor terminal (terminal-cursor-row terminal)
                 (terminal-cursor-col terminal))
    (incf (terminal-version terminal))
    terminal))
