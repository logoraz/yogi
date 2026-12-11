(defpackage :yogi/base/paths
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:export #:hidden-name-p
           #:home-directory
           #:normalize-path
           #:parent-directory
           #:join-path
           #:resolve-path
           #:path-segments
           #:config-directory
           #:data-directory
           #:state-directory
           #:cache-directory)
  (:documentation "Paths as text, with no disk access to speak of.

Paths are native name strings, absolute and without a trailing slash.
They are never turned into Lisp pathnames, so a name such as a*b or
x[1] is as good as any other."))

(in-package :yogi/base/paths)


;;; Code:

(defun hidden-name-p (name)
  "True when NAME starts with a dot."
  (and (plusp (length name)) (char= (char name 0) #\.)))


;;; Paths

(defun split-path (path)
  "Return the parts of PATH between slashes as a list of strings, leaving
out the empty ones."
  (loop :with start := 0
        :for slash := (position #\/ path :start start)
        :for part := (subseq path start slash)
        :unless (string= part "")
          :collect part
        :while slash
        :do (setf start (1+ slash))))

(defun raw-home ()
  "Return the HOME variable, or / when it is not set."
  (let ((home (psx:getenv "HOME")))
    (if (and home (plusp (length home))) home "/")))

(defun absolute-text (path)
  "Return PATH written from the root, still with any . and .. in it.
A leading ~ stands for the home directory, and a path that does not
start with a slash is taken from the current directory."
  (cond ((and (plusp (length path)) (char= (char path 0) #\/))
         path)
        ((string= path "~")
         (raw-home))
        ((and (> (length path) 1) (string= path "~/" :end1 2))
         (concatenate 'string (raw-home) "/" (subseq path 2)))
        (t
         (concatenate 'string (psx:getcwd) "/" path))))

(defun normalize-path (path)
  "Return PATH as an absolute name with no trailing slash and with no .
or .. parts. The text is resolved as written; no link is followed."
  (let ((parts '()))
    (dolist (part (split-path (absolute-text path)))
      (cond ((string= part "."))
            ((string= part "..") (pop parts))
            (t (push part parts))))
    (if parts
        (format nil "/~{~A~^/~}" (reverse parts))
        "/")))

(defun home-directory ()
  "Return the home directory of the user."
  (normalize-path (raw-home)))

(defun parent-directory (path)
  "Return the directory that holds PATH. The root is its own parent."
  (normalize-path (concatenate 'string path "/..")))

(defun join-path (directory name)
  "Return the name of NAME inside DIRECTORY."
  (if (string= directory "/")
      (concatenate 'string "/" name)
      (concatenate 'string directory "/" name)))

(defun resolve-path (text base)
  "Return the absolute, normalized name that the location TEXT stands
for. A TEXT that starts with a slash or a ~ is taken from there, any
other from the directory BASE."
  (if (and (plusp (length text)) (find (char text 0) "/~"))
      (normalize-path text)
      (normalize-path (join-path base text))))

(defun path-segments (path)
  "Return the way to PATH from the root as a list of (NAME . PATH) pairs,
the root first. For /a/b that is (/ . /), (a . /a) and (b . /a/b)."
  (let ((current "/"))
    (cons (cons "/" "/")
          (loop :for part :in (split-path (normalize-path path))
                :do (setf current (join-path current part))
                :collect (cons part current)))))


;;; Where yogi Keeps Its Files

(defun xdg-directory (variable fallback)
  "Return the directory of yogi under the one that the environment
variable VARIABLE names, or under FALLBACK in the home directory when
the variable is not set."
  (let ((base (psx:getenv variable)))
    (format nil "~A/yogi"
            (if (and base (plusp (length base)))
                (string-right-trim "/" base)
                (join-path (home-directory) fallback)))))

(defun config-directory ()
  "Return the directory for settings that are written by hand, which is
under $XDG_CONFIG_HOME, or under ~/.config when that is not set."
  (xdg-directory "XDG_CONFIG_HOME" ".config"))

(defun data-directory ()
  "Return the directory for what yogi saves and cannot make again, which
is under $XDG_DATA_HOME, or under ~/.local/share when that is not set."
  (xdg-directory "XDG_DATA_HOME" ".local/share"))

(defun state-directory ()
  "Return the directory for what yogi remembers about how it was left,
such as the layout of its window, which is under $XDG_STATE_HOME, or
under ~/.local/state when that is not set."
  (xdg-directory "XDG_STATE_HOME" ".local/state"))

(defun cache-directory ()
  "Return the directory for what yogi can make again, which is under
$XDG_CACHE_HOME, or under ~/.cache when that is not set."
  (xdg-directory "XDG_CACHE_HOME" ".cache"))
