(defsystem "yogi"
  :description "A configurable GTK4 File Manager in Common Lisp."
  :author "Erik P Almaraz"
  :license "MIT"
  :version (:read-file-form "data/version.sexp" :at (0 1))
  :class :package-inferred-system
  :pathname "code"
  :depends-on ("sb-posix" 
               "sb-md5" 
               "sb-bsd-sockets" 
               "bordeaux-threads"
               "com.inuoe.jzon" 
               "cl-gtk4" 
               "cl-gdk4" 
               "cl-gtk4.adw"
               ;; Self-registering independent modules
               "yogi/library/pdf-writer"
               "yogi/workbench/nord-graphite-theme"
               "yogi/workbench/yogit"
               "yogi/workbench/lisp-mode"
               "yogi/workbench/markdown-mode"
               "yogi/workbench/html-mode"
               "yogi/extensions/thumbnailer/extension"
               "yogi/workbench/extensions"
               "yogi/workbench/search"
               "yogi/ui/gtk/search-panel"
               "yogi/ui/gtk/about"
               "yogi/ui/gtk/mrepl"
               "yogi/ui/gtk/terminal"
               "yogi/ui/gtk/pdf-viewer"
               "yogi/ui/gtk/coloring"
               "yogi/ui/gtk/rect"
               "yogi/yogi")
  :in-order-to ((test-op (test-op "yogi-tests")))
  :build-operation "program-op"
  :build-pathname "out/yogi"
  :entry-point "yogi:main"
  :long-description
  "Yogi is a file manager and text editor written in Common Lisp, drawn
with GTK4 and libadwaita. It lists directories in one pane or two, with
Dired keys, a branching history, and thumbnails of images, PDFs and
videos. It edits text with Emacs keys, colors and evaluates Lisp, and
searches and replaces in files and projects. Keys, themes and settings
are set in a Lisp config file.")

;;; Register System Packages

(register-system-packages "cl-gtk4"             '(:gtk))
(register-system-packages "bordeaux-threads"    '(:bordeaux-threads-2))
(register-system-packages "yogi/agent/agent"    '(:yogi-agent))
(register-system-packages "yogi/workbench/user" '(:yogi-user))
(register-system-packages "yogi/yogi"           '(:yogi))
