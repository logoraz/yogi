(defpackage :yogi-tests/core/terminal
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/terminal
                #:+bold+
                #:+inverse+
                #:+underline+
                #:attr-background
                #:attr-flag-p
                #:attr-foreground
                #:char-width
                #:make-terminal
                #:terminal-clear-scrollback
                #:terminal-cursor-col
                #:terminal-dropped
                #:terminal-cursor-row
                #:terminal-feed
                #:terminal-line
                #:terminal-line-count
                #:terminal-mode-p
                #:terminal-resize
                #:terminal-screen-lines
                #:terminal-scrollback-count
                #:terminal-take-low
                #:terminal-text
                #:terminal-title
                #:terminal-version
                #:terminal-word-bounds
                #:tline-attrs
                #:tline-text)
  (:documentation "Tests for YOGI/CORE/TERMINAL."))

(in-package :yogi-tests/core/terminal)

;;; Code:

(in-suite core-suite)

(defparameter *crlf* (coerce (list #\Return #\Newline) 'string)
  "A carriage return and a line feed, which end a line.")

(defun esc (&rest parts)
  "Return the text of PARTS, each a string, with the escape character
before the first."
  (format nil "~C~{~A~}" #\Escape parts))

(defun feed (terminal &rest strings)
  "Give TERMINAL STRINGS, one after the other, and return it."
  (dolist (string strings terminal)
    (terminal-feed terminal string)))

(defun fed (rows cols &rest strings)
  "Return a terminal of ROWS and COLS that was fed STRINGS."
  (apply #'feed (make-terminal rows cols) strings))

(defun screen (terminal)
  "Return the lines of the screen of TERMINAL."
  (terminal-screen-lines terminal))

(defun cursor (terminal)
  "Return the row and the column of the cursor of TERMINAL."
  (list (terminal-cursor-row terminal) (terminal-cursor-col terminal)))

(test text-is-written
  "Text is written from the top, and the cursor ends after it."
  (let ((terminal (fed 3 10 "hello")))
    (is (equal '("hello" "" "") (screen terminal)))
    (is (equal '(0 5) (cursor terminal)))))

(test lines-end-and-return
  "A line feed goes down a line, and a carriage return to the start."
  (is (equal '("ab" "cd" "") (screen (fed 3 10 "ab" *crlf* "cd"))))
  (is (equal '("ab" "  cd" "")
             (screen (fed 3 10 "ab" (string #\Newline) "cd")))))

(test text-wraps
  "Text that goes past the last cell goes on in the next line, and the
line is said to be one with it."
  (let ((terminal (fed 3 5 "abcdefgh")))
    (is (equal '("abcde" "fgh" "") (screen terminal)))
    (is (equal '(1 3) (cursor terminal)))
    (is (string= "abcdefgh" (terminal-text terminal 0 0 1 5)))))

(test wrap-waits
  "The cursor stays on the last cell of a full line until the next
character, so that a line that fills the screen does not scroll it."
  (let ((terminal (fed 2 3 "abc")))
    (is (equal '(0 2) (cursor terminal)))
    (is (equal '("abc" "") (screen terminal)))
    (feed terminal "d")
    (is (equal '("abc" "d") (screen terminal)))))

(test no-wrap-mode
  "With autowrap off, what goes past the end overwrites the last cell."
  (let ((terminal (fed 2 3 (esc "[?7l") "abcde")))
    (is (equal '("abe" "") (screen terminal)))
    (is (not (terminal-mode-p terminal :autowrap)))))

(test scrolling-keeps-lines
  "A line that scrolls off the top is kept, and read by its number."
  (let ((terminal (fed 2 4 "a" *crlf* "b" *crlf*
                       "c")))
    (is (equal '("b" "c") (screen terminal)))
    (is (= 1 (terminal-scrollback-count terminal)))
    (is (= 3 (terminal-line-count terminal)))
    (is (string= "a" (tline-text (terminal-line terminal 0))))
    (is (null (terminal-line terminal 3)))
    (is (null (terminal-line terminal -1)))))

(test scrollback-has-a-limit
  "Only as many lines as asked for are kept."
  (let ((terminal (make-terminal 2 4 :scrollback 5)))
    (dotimes (i 300)
      (feed terminal (format nil "~D~C~C" i #\Return #\Newline)))
    (is (<= 5 (terminal-scrollback-count terminal) 105))
    (is (string= "299" (tline-text (terminal-line terminal
                                      (- (terminal-line-count terminal)
                                         2)))))
    (terminal-clear-scrollback terminal)
    (is (zerop (terminal-scrollback-count terminal)))))

(test erasing-the-scrollback-counts-it-as-dropped
  "ED 3 forgets the lines that scrolled off, and says how many."
  (let ((terminal (make-terminal 2 4)))
    (dotimes (i 5)
      (feed terminal (format nil "~D~C~C" i #\Return #\Newline)))
    (let ((kept (terminal-scrollback-count terminal))
          (before (terminal-dropped terminal)))
      (is (plusp kept))
      (feed terminal (format nil "~C[3J" #\Escape))
      (is (zerop (terminal-scrollback-count terminal)))
      (is (= (+ before kept) (terminal-dropped terminal))))))

(test cursor-moves
  "The sequences that move the cursor do, and it stays on the screen."
  (let ((terminal (fed 5 10 (esc "[3;4H"))))
    (is (equal '(2 3) (cursor terminal)))
    (feed terminal (esc "[2A"))
    (is (equal '(0 3) (cursor terminal)))
    (feed terminal (esc "[9A"))
    (is (equal '(0 3) (cursor terminal)))
    (feed terminal (esc "[2B" (esc "[3C")))
    (is (equal '(2 6) (cursor terminal)))
    (feed terminal (esc "[99D"))
    (is (equal '(2 0) (cursor terminal)))
    (feed terminal (esc "[5G"))
    (is (equal '(2 4) (cursor terminal)))
    (feed terminal (esc "[4d"))
    (is (equal '(3 4) (cursor terminal)))
    (feed terminal (esc "[H"))
    (is (equal '(0 0) (cursor terminal)))
    (feed terminal (esc "[99;99f"))
    (is (equal '(4 9) (cursor terminal)))))

(test cursor-is-saved
  "The cursor and what is written with it are put back."
  (let ((terminal (fed 4 10 (esc "[2;3H") (esc "[1m") (esc "7")
                       (esc "[4;1H") (esc "[0m") (esc "8") "X")))
    (is (equal '("" "  X" "" "") (screen terminal)))
    (is (attr-flag-p (aref (tline-attrs (terminal-line terminal 1)) 2)
                     +bold+))))

(test erasing-the-display
  "ED erases from the cursor, up to it, or all."
  (let ((terminal (fed 3 5 "aaaaa" "bbbbb" "ccccc" (esc "[2;3H") (esc "[J"))))
    (is (equal '("aaaaa" "bb" "") (screen terminal))))
  (let ((terminal (fed 3 5 "aaaaa" "bbbbb" "ccccc" (esc "[2;3H") (esc "[1J"))))
    (is (equal '("" "   bb" "ccccc") (screen terminal))))
  (let ((terminal (fed 3 5 "aaaaa" "bbbbb" "ccccc" (esc "[2J"))))
    (is (equal '("" "" "") (screen terminal)))))

(test erasing-the-line
  "EL erases from the cursor, up to it, or all of the line."
  (is (equal '("ab") (screen (fed 1 5 "abcde" (esc "[1;3H") (esc "[K")))))
  (is (equal '("   de") (screen (fed 1 5 "abcde" (esc "[1;3H")
                                     (esc "[1K")))))
  (is (equal '("") (screen (fed 1 5 "abcde" (esc "[2K"))))))

(test erasing-uses-the-background
  "What is erased has the background color that is set."
  (let* ((terminal (fed 1 5 "abc" (esc "[44m" (esc "[1m") (esc "[2K"))))
         (attr (aref (tline-attrs (terminal-line terminal 0)) 1)))
    (is (eql 4 (attr-background attr)))
    (is (not (attr-flag-p attr +bold+)))))

(test characters-are-inserted-and-deleted
  "ICH, DCH and ECH move the rest of the line or blank cells."
  (is (equal '("a  bc") (screen (fed 1 5 "abc" (esc "[1;2H") (esc "[2@")))))
  (is (equal '("acde") (screen (fed 1 5 "abcde" (esc "[1;2H")
                                    (esc "[P")))))
  (is (equal '("a  de") (screen (fed 1 5 "abcde" (esc "[1;2H")
                                     (esc "[2X"))))))

(test lines-are-inserted-and-deleted
  "IL and DL work on the lines from the cursor down."
  (is (equal '("a" "" "b") (screen (fed 3 3 "a" *crlf* "b"
                                        (esc "[2;1H") (esc "[L")))))
  (is (equal '("c" "" "") (screen (fed 3 3 "a" *crlf* "b"
                                       *crlf* "c"
                                       (esc "[1;1H") (esc "[2M"))))))

(test scrolling-region
  "Lines outside the scrolling region stay, and what scrolls off its top
is not kept."
  (let ((terminal (fed 4 3 "a" *crlf* "b" *crlf*
                       "c" *crlf* "d" (esc "[2;3r"))))
    (is (equal '(0 0) (cursor terminal)))
    (feed terminal (esc "[3;1H") *crlf*)
    (is (equal '("a" "c" "" "d") (screen terminal)))
    (is (zerop (terminal-scrollback-count terminal)))))

(test scrolling-by-sequence
  "SU and SD scroll the region."
  (is (equal '("b" "c" "") (screen (fed 3 3 "a" *crlf* "b"
                                        *crlf* "c"
                                        (esc "[S")))))
  (is (equal '("" "a" "b") (screen (fed 3 3 "a" *crlf* "b"
                                        *crlf* "c"
                                        (esc "[T"))))))

(test reverse-index
  "ESC M moves up, and scrolls down at the top."
  (is (equal '("" "a") (screen (fed 2 3 "a" (esc "M")))))
  (is (equal '(0 1) (cursor (fed 2 3 *crlf* "a" (esc "M"))))))

(test colors
  "SGR gives text its flags and colors, of the palette of 16, of 256 and
of three numbers."
  (let* ((terminal (fed 1 10 (esc "[1;4;31mA") (esc "[0m") "B"
                        (esc "[38;5;200;48;2;1;2;3mC")
                        (esc "[7;92mD") (esc "[27;39mE")))
         (attrs (tline-attrs (terminal-line terminal 0))))
    (is (attr-flag-p (aref attrs 0) +bold+))
    (is (attr-flag-p (aref attrs 0) +underline+))
    (is (eql 1 (attr-foreground (aref attrs 0))))
    (is (zerop (aref attrs 1)))
    (is (eql 200 (attr-foreground (aref attrs 2))))
    (is (equal '(1 2 3) (attr-background (aref attrs 2))))
    (is (attr-flag-p (aref attrs 3) +inverse+))
    (is (eql 10 (attr-foreground (aref attrs 3))))
    (is (not (attr-flag-p (aref attrs 4) +inverse+)))
    (is (null (attr-foreground (aref attrs 4))))
    (is (equal '(1 2 3) (attr-background (aref attrs 4))))))

(test colors-with-colons
  "The form of the colors that has colons is read as well."
  (let* ((terminal (fed 1 3 (esc "[38:2::10:20:30mA") (esc "[48:5:7mB")))
         (attrs (tline-attrs (terminal-line terminal 0))))
    (is (equal '(10 20 30) (attr-foreground (aref attrs 0))))
    (is (eql 7 (attr-background (aref attrs 1))))))

(test sequences-in-pieces
  "A sequence that comes in two pieces is read as one."
  (let ((terminal (make-terminal 2 10)))
    (feed terminal (format nil "ab~C[" #\Escape))
    (feed terminal "2;")
    (feed terminal "3Hx")
    (is (equal '("ab" "  x") (screen terminal)))))

(test unknown-sequences-are-skipped
  "A sequence that is not known, or a string, is read and does nothing."
  (let ((terminal (fed 1 10 "a" (esc "[?9999z") (esc "]777;x;y")
                       (string (code-char 7)) "b" (esc "Pdata" (esc "\\"))
                       "c" (esc "=") "d")))
    (is (equal '("abcd") (screen terminal)))))

(test sequences-are-cancelled
  "CAN gives up a sequence."
  (is (equal '("x") (screen (fed 1 5 (esc "[3" (string (code-char 24))
                                       "x"))))))

(test title
  "A title is set by OSC with the bell or ST to end it, and is told."
  (let* ((told '())
         (terminal (make-terminal 1 5 :title-function
                                  (lambda (terminal title)
                                    (declare (ignore terminal))
                                    (push title told)))))
    (feed terminal (esc "]0;one" (string (code-char 7))))
    (is (string= "one" (terminal-title terminal)))
    (feed terminal (esc "]2;two" (esc "\\")))
    (is (string= "two" (terminal-title terminal)))
    (is (equal '("two" "one") told))
    (is (equal '("") (screen terminal)))))

(test replies
  "The cursor position and the device are answered."
  (let* ((replies '())
         (terminal (make-terminal 5 10 :responder
                                  (lambda (text) (push text replies)))))
    (feed terminal (esc "[3;4H") (esc "[6n") (esc "[5n"))
    (feed terminal (esc "[c"))
    (is (equal (list (esc "[?62;c") (esc "[0n") (esc "[3;4R"))
               replies))))

(test tabs
  "A tab goes to the next stop, which is every 8 cells, and stops are set
and cleared."
  (let ((terminal (fed 1 20 (string #\Tab) "a" (string #\Tab) "b")))
    (is (equal '("        a       b") (screen terminal))))
  (let ((terminal (fed 1 20 (esc "[1;4H") (esc "H") (esc "[1;1H")
                       (string #\Tab) "x")))
    (is (equal '("   x") (screen terminal))))
  (is (equal '(0 16) (cursor (fed 1 20 (esc "[2I")))))
  (is (equal '(0 8) (cursor (fed 1 20 (esc "[1;12H") (esc "[Z"))))))

(test modes
  "Modes are turned on and off by number."
  (let ((terminal (fed 1 5 (esc "[?25l") (esc "[?2004h") (esc "[4h"))))
    (is (not (terminal-mode-p terminal :cursor-visible)))
    (is (terminal-mode-p terminal :bracketed-paste))
    (is (terminal-mode-p terminal :insert))
    (feed terminal (esc "[?25h") (esc "[?2004l") (esc "[4l"))
    (is (terminal-mode-p terminal :cursor-visible))
    (is (not (terminal-mode-p terminal :bracketed-paste)))
    (is (not (terminal-mode-p terminal :insert)))))

(test insert-mode
  "In insert mode what is written pushes the rest of the line right."
  (is (equal '("Xabc") (screen (fed 1 5 "abc" (esc "[1;1H") (esc "[4h")
                                    "X")))))

(test line-drawing
  "The set of line drawing characters is on and off."
  (is (equal (list (coerce '(#\┌ #\─ #\┐ #\q) 'string))
             (screen (fed 1 5 (esc "(0") "lqk" (esc "(B") "q")))))

(test a-wide-character-on-a-screen-one-cell-wide-is-taken
  "A wide character on a screen that is one cell wide is written in the
one cell, and does not end in an error."
  (let ((terminal (fed 2 1 (string (code-char #x4E2D)))))
    (is (equal (list (string (code-char #x4E2D)) "") (screen terminal)))))

(test wide-characters
  "A wide character takes two cells, and the text has it once."
  (let ((terminal (fed 1 6 "a" (string (code-char #x4E2D)) "b")))
    (is (equal '(0 4) (cursor terminal)))
    (is (equal (list (coerce (list #\a (code-char #x4E2D) #\b) 'string))
               (screen terminal)))
    (is (= 2 (char-width (code-char #x4E2D))))
    (is (= 0 (char-width (code-char #x301))))
    (is (= 1 (char-width #\a))))
  (let ((terminal (fed 2 3 "ab" (string (code-char #x4E2D)))))
    (is (equal (list "ab" (string (code-char #x4E2D))) (screen terminal)))
    (is (equal '(1 2) (cursor terminal)))))

(test text-is-copied
  "Text from a range is the text of its cells, in either order, lines
parted by newlines, and the blanks at the end of lines are left out."
  (let ((terminal (fed 3 8 "one" *crlf* "two" (esc "[1;1H"))))
    (is (string= "one
two" (terminal-text terminal 0 0 1 8)))
    (is (string= "ne
tw" (terminal-text terminal 1 2 0 1)))
    (is (string= "ne" (terminal-text terminal 0 1 0 3)))
    (is (string= "" (terminal-text terminal 0 2 0 2)))))

(test words
  "A word is found around a cell, and a blank has none."
  (let ((terminal (fed 1 20 "cd /usr/bin x")))
    (is (equal '(3 11) (multiple-value-list
                        (terminal-word-bounds terminal 0 5))))
    (is (equal '(0 2) (multiple-value-list
                       (terminal-word-bounds terminal 0 0))))
    (is (null (terminal-word-bounds terminal 0 2)))
    (is (null (terminal-word-bounds terminal 0 99)))
    (is (null (terminal-word-bounds terminal 5 0)))))

(test resize-keeps-what-it-can
  "A terminal made shorter pushes lines into those kept, one made longer
takes them back, and one made narrower cuts the lines."
  (let ((terminal (fed 4 6 "a" *crlf* "b" *crlf*
                       "c" *crlf* "d")))
    (terminal-resize terminal 2 6)
    (is (equal '("c" "d") (screen terminal)))
    (is (= 2 (terminal-scrollback-count terminal)))
    (is (equal '(1 1) (cursor terminal)))
    (terminal-resize terminal 4 6)
    (is (equal '("a" "b" "c" "d") (screen terminal)))
    (is (zerop (terminal-scrollback-count terminal)))
    (is (equal '(3 1) (cursor terminal)))
    (terminal-resize terminal 4 2)
    (is (equal '("a" "b" "c" "d") (screen terminal)))
    (is (equal '(3 1) (cursor terminal)))
    (terminal-resize terminal 3 9)
    (is (= 9 (length (tline-attrs (terminal-line terminal 1)))))))

(test resize-from-above
  "A terminal made shorter with the cursor at the top loses lines at the
bottom."
  (let ((terminal (fed 4 3 "a" *crlf* "b" (esc "[H"))))
    (terminal-resize terminal 2 3)
    (is (equal '("a" "b") (screen terminal)))
    (is (zerop (terminal-scrollback-count terminal)))))

(test version-grows
  "The version changes with what is fed and with the size."
  (let* ((terminal (make-terminal 2 2))
         (version (terminal-version terminal)))
    (feed terminal "a")
    (is (> (terminal-version terminal) version))
    (setf version (terminal-version terminal))
    (terminal-resize terminal 3 3)
    (is (> (terminal-version terminal) version))))

(test reset-and-save
  "ESC c clears the screen, and ESC 7 and 8 keep and put back the cursor."
  (is (equal '("") (screen (fed 1 5 "abc" (esc "c")))))
  (is (equal '(0 2) (cursor (fed 2 5 (esc "[1;3H") (esc "7") (esc "[2;5H")
                                 (esc "8"))))))

(test low-tells-where-the-kept-lines-went-back-to
  "The lowest end of the kept lines is told once, and is NIL while they only
grow, so a view knows which of the lines it has are still those of the
terminal: lines that come back to the screen are not."
  (let ((terminal (make-terminal 3 5)))
    (feed terminal (format nil "a~%b~%c~%d~%e~%f"))
    (terminal-take-low terminal)
    (is (= 3 (terminal-scrollback-count terminal)))
    (feed terminal (format nil "~%g"))
    (is (null (terminal-take-low terminal)))
    (terminal-resize terminal 6 5)
    (is (= 1 (terminal-take-low terminal)))
    (is (null (terminal-take-low terminal)))
    (terminal-clear-scrollback terminal)
    (is (= (terminal-dropped terminal) (terminal-take-low terminal)))))
