(defsystem "yogi"
  :description "A configurable GTK4 File Manager in Common Lisp."
  :author "Erik P Almaraz"
  :license "MIT"
  :version (:read-file-form "data/version.sexp" :at (0 1))
  :depends-on ("com.inuoe.jzon"
               "yogi/core"
               "yogi/ui/gtk")
  :components
  ((:module "interface"
    :pathname "code"
    :components ((:file "yogi"))))
  :in-order-to ((test-op (test-op "yogi/tests")))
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

;;; Subsystems

(defsystem "yogi/core"
  :description "What yogi does, with no UI and no GTK."
  :author "Erik P Almaraz"
  :license "MIT"
  :depends-on ("sb-posix"
               "sb-md5"
               "sb-bsd-sockets"
               "bordeaux-threads"
               "yogi/library")
  :components
  ((:module "core"
    :pathname "code/core"
    :components ((:file "about")
                 (:file "completion")
                 (:file "undo")
                 (:file "keymap"  :depends-on ("undo"))
                 (:file "process")
                 (:file "files"   :depends-on ("completion" "process"))
                 (:file "basket"  :depends-on ("files" "custom"))
                 (:file "custom"  :depends-on ("files" "undo"))
                 (:file "context" :depends-on ("basket" "files"))
                 (:file "layout"  :depends-on ("files"))
                 (:file "history" :depends-on ("files"))
                 (:file "rect")
                 (:file "decoration")
                 (:file "lisp"       :depends-on ("rect"))
                 (:file "lisp-lexer" :depends-on ("lisp"))
                 (:file "fill"       :depends-on ("lisp"))
                 (:file "regex"      :depends-on ("files"))
                 (:file "text"       :depends-on ("files"))
                 (:file "buffer"     :depends-on ("process" "files" "history"
                                                  "decoration" "text"))
                 (:file "dired"   :depends-on ("files" "history" "buffer"))
                 (:file "logfile" :depends-on ("buffer" "files" "layout"))
                 (:file "mrepl"   :depends-on ("files" "lisp"))
                 (:file "agent"   :pathname "../agent/agent")
                 (:file "mrepl-remote" :depends-on ("mrepl" "agent"))
                 (:file "terminal")
                 (:file "terminal-keys")
                 (:file "pty")
                 (:file "terminal-session" :depends-on ("pty" "terminal"))
                 (:file "extension"    :depends-on ("buffer" "files" "layout"
                                                    "undo"))
                 (:file "markdown-lexer")
                 (:file "markdown-html")
                 (:file "table")
                 (:file "highlight"  :depends-on ("lisp-lexer" "markdown-lexer"
                                                  "text" "buffer" "undo"))
                 (:file "kill"       :depends-on ("text" "buffer"))
                 (:file "find"       :depends-on ("regex" "text" "buffer"))
                 (:file "quick-open" :depends-on ("completion" "custom"
                                                  "files"))
                 (:file "mode"       :depends-on ("custom" "keymap" "buffer"
                                                  "undo"))
                 (:file "viewer"     :depends-on ("buffer" "custom" "files"))
                 (:file "pdf-viewer" :depends-on ("viewer"))
                 (:file "search-basket" :depends-on ("basket" "regex" "buffer"
                                                     "custom" "files"
                                                     "process"))
                 (:file "yogit"   :depends-on ("basket" "custom" "files"))
                 (:file "commits" :depends-on ("basket" "files" "yogit"))
                 (:file "diff"    :depends-on ("buffer" "files" "yogit"
                                               "highlight" "mode"))
                 (:file "rail"    :depends-on ("basket" "buffer" "context"
                                               "custom" "dired" "files" 
                                               "search-basket" "extension"
                                               "yogit"))))))

(defsystem "yogi/workbench"
  :description "What a window needs, whatever draws it."
  :author "Erik P Almaraz"
  :license "MIT"
  :depends-on ("yogi/core")
  :components
  ((:module "workbench"
    :pathname "code/workbench"
    :components ((:file "window")
                 (:file "editor"  :depends-on ("window"))
                 (:file "faces")
                 (:file "nord-graphite-theme" :depends-on ("faces"))
                 (:file "echelon" :depends-on ("window" "editor" "faces"))
                 (:file "dock")
                 (:file "fonts"   :depends-on ("window" "echelon"))
                 (:file "instances")
                 (:file "terminal")
                 (:file "buffer"  :depends-on ("window" "echelon" "dock"))
                 (:file "basket"  :depends-on ("window" "echelon" "buffer"
                                              "dired"))
                 (:file "landing" :depends-on ("window" "buffer"))
                 (:file "yogit"   :depends-on ("window" "echelon"))
                 (:file "diff"    :depends-on ("window" "buffer" "editor"))
                 (:file "dired"         :depends-on ("window" "echelon"))
                 (:file "quick-open"    :depends-on ("window" "basket" 
                                                     "buffer"))
                 (:file "find"          :depends-on ("window" "editor"))
                 (:file "lisp-mode"     :depends-on ("window" "editor" 
                                                     "faces"))
                 (:file "preview"       :depends-on ("window" "buffer"))
                 (:file "markdown-mode" :depends-on ("window" "editor"
                                                     "preview"))
                 (:file "viewer"     :depends-on ("window" "buffer"))
                 (:file "pdf-viewer" :depends-on ("viewer" "echelon"
                                                  "window"))
                 (:file "extensions" :depends-on ("window" "echelon"))
                 (:file "location"   :depends-on ("window" "echelon"))
                 (:file "menu"       :depends-on ("window" "dired" "dired"))
                 (:file "rect"       :depends-on ("window" "editor" "echelon"))
                 (:file "search"     :depends-on ("window" "echelon"))
                 (:file "startup"    :depends-on ("window" "faces" "fonts"))))))

(defsystem "yogi/ui/gtk"
  :description "The GTK4 and libadwaita window."
  :author "Erik P Almaraz"
  :license "MIT"
  :depends-on ("yogi/workbench"
               "bordeaux-threads"
               "cl-gtk4"
               "cl-gdk4"
               "cl-gtk4.adw")
  :components
  ((:module "gtk"
    :pathname "code/ui/gtk"
    :components ((:file "browser-view")
                 (:file "location"  :depends-on ("browser-view"))
                 (:file "frame"     :depends-on ("browser-view" "location"))
                 (:file "about"     :depends-on ("frame"))
                 (:file "echelon"   :depends-on ("browser-view" "location"))
                 (:file "dock"      :depends-on ("frame"))
                 (:file "instances" :depends-on ("frame" "dock"))
                 (:file "mrepl"     :depends-on ("location" "dock" 
                                                 "instances"))
                 (:file "terminal"  :depends-on ("location" "dock" "buffer"
                                                 "instances"))
                 (:file "preview"   :depends-on ("browser-view"))
                 (:file "viewer"    :depends-on ("browser-view" "location"))
                 (:file "pdf-viewer" :depends-on ("viewer" "browser-view"))
                 (:file "diff"      :depends-on ("browser-view"))
                 (:file "dired"     :depends-on ("browser-view" "location"
                                                 "echelon"))
                 (:file "faces")
                 (:file "search-view" :depends-on ("browser-view" "location"))
                 (:file "buffer"      :depends-on ("browser-view" "location"
                                                   "frame" "echelon" "dired"
                                                   "faces" "search-view"
                                                   "preview" "viewer" "diff"))
                 (:file "menu"      :depends-on ("browser-view" "dired"))
                 (:file "watcher")
                 (:file "basket"    :depends-on ("browser-view" "location"
                                                 "frame" "echelon" "faces"
                                                 "buffer" "menu" "watcher"))
                 (:file "coloring"  :depends-on ("buffer"))
                 (:file "editor"    :depends-on ("browser-view" "location"
                                                 "frame" "buffer"))
                 (:file "history-view" :depends-on ("browser-view"
                                                    "location" "dired"))
                 (:file "rect" :depends-on ("buffer"))
                 (:file "find" :depends-on ("browser-view" "location"
                                            "basket" "buffer"))
                 (:file "search-panel" :depends-on ("browser-view"
                                                    "location" "frame"
                                                    "echelon" "faces"
                                                    "search-view" "buffer"
                                                    "basket"))
                 (:file "window" :depends-on ("browser-view" "location"
                                              "frame" "echelon" "dired"
                                              "faces" "buffer" "menu"
                                              "basket" "editor"
                                              "history-view"
                                              "find"
                                              "search-panel"
                                              "viewer" "pdf-viewer"
                                              "dock" "mrepl" "terminal"))))))

(defsystem "yogi/library"
  :description "Drawing, fonts and documents, written from scratch."
  :author "Erik P Almaraz"
  :license "MIT"
  :components
  ((:module "library"
    :pathname "code/library"
    :components ((:file "matrix")
                 (:file "path"    :depends-on ("matrix"))
                 (:file "canvas"  :depends-on ("matrix" "path"))
                 (:file "stroker" :depends-on ("path"))
                 (:file "raster"  :depends-on ("matrix" "path" "canvas"
                                               "stroker"))
                 (:file "inflate")
                 (:file "pdf-object" :depends-on ("inflate"))
                 (:file "pdf-filter" :depends-on ("inflate"))
                 (:file "pdf-crypt"  :depends-on ("inflate" "digest" "cipher"))
                 (:file "pdf-file"   :depends-on ("inflate" "pdf-object"
                                                  "pdf-filter" "pdf-crypt"))
                 (:file "pdf-page"   :depends-on ("inflate" "pdf-object"
                                                  "pdf-file"))
                 (:file "pdf-function" :depends-on ("pdf-object" "pdf-file"))
                 (:file "pdf-color"    :depends-on ("pdf-object" "pdf-file"
                                                    "pdf-function"))
                 (:file "pdf-shading"  :depends-on ("canvas" "matrix" "pdf-object"
                                                    "pdf-file" "pdf-color"
                                                    "pdf-function"))
                 (:file "pdf-image"    :depends-on ("canvas" "pdf-object"
                                                    "pdf-file" "pdf-color"
                                                    "jpeg" "ccitt" "jbig2" "jpx"))
                 (:file "pdf-text"     :depends-on ("matrix" "canvas"
                                                    "pdf-content"))
                 (:file "pdf-writer"   :depends-on ("inflate" "matrix" "path"
                                                    "canvas"))
                 (:file "truetype"     :depends-on ("inflate" "path"))
                 (:file "cff"          :depends-on ("inflate" "path"
                                                    "truetype"))
                 (:file "type1"        :depends-on ("inflate" "path" "truetype"
                                                    "cff"))
                 (:file "jpeg"         :depends-on ("inflate"))
                 (:file "ccitt"        :depends-on ("inflate"))
                 (:file "mq"           :depends-on ("inflate"))
                 (:file "jbig2"        :depends-on ("inflate" "ccitt" "mq"))
                 (:file "jpx"          :depends-on ("inflate" "mq"))
                 (:file "digest"       :depends-on ("inflate"))
                 (:file "cipher"       :depends-on ("inflate"))
                 (:file "glyphlist")
                 (:file "pdf-encoding" :depends-on ("cff"))
                 (:file "pdf-font"     :depends-on ("inflate" "path" "truetype"
                                                    "cff" "type1" "glyphlist"
                                                    "pdf-encoding"
                                                    "pdf-object" "pdf-file"))
                 (:file "pdf-content"  :depends-on ("matrix" "path" "canvas"
                                                    "stroker" "raster" 
                                                    "pdf-function" "pdf-object" 
                                                    "pdf-file" "pdf-page" 
                                                    "pdf-color" "pdf-image" 
                                                    "pdf-font" 
                                                    "pdf-shading"))))))

(defsystem "yogi/tests"
  :description "Unit Tests."
  :depends-on ("yogi" "yogi/library" "fiveam")
  :components
  ((:module "tests"
    :components
    ((:file "suite")
     (:module "harness"
      :depends-on ("suite")
      :components ((:file "tree")
                   (:file "env")
                   (:file "pane")))
     (:module "core"
      :depends-on ("suite" "harness")
      :components ((:file "about")
                   (:file "basket")
                   (:file "context")
                   (:file "buffer")
                   (:file "completion")
                   (:file "custom")
                   (:file "decoration")
                   (:file "dired")
                   (:file "fill")
                   (:file "extension")
                   (:file "files")
                   (:file "find")
                   (:file "highlight")
                   (:file "history")
                   (:file "keymap")
                   (:file "kill")
                   (:file "layout")
                   (:file "lisp")
                   (:file "lisp-lexer")
                   (:file "logfile")
                   (:file "markdown-lexer")
                   (:file "markdown-html")
                   (:file "table")
                   (:file "mode")
                   (:file "process")
                   (:file "rail")
                   (:file "yogit")
                   (:file "commits")
                   (:file "diff")
                   (:file "rect")
                   (:file "quick-open")
                   (:file "regex")
                   (:file "search-basket")
                   (:file "text")
                   (:file "undo")
                   (:file "mrepl")
                   (:file "mrepl-remote")
                   (:file "preview-buffer")
                   (:file "viewer")
                   (:file "pdf-viewer")
                   (:file "terminal")
                   (:file "terminal-keys")
                   (:file "terminal-session")))
     (:module "library"
      :depends-on ("suite")
      :components ((:file "matrix")
                   (:file "path")
                   (:file "canvas")
                   (:file "inflate")
                   (:file "pdf-object")
                   (:file "pdf-filter")
                   (:file "pdf-file")
                   (:file "pdf-content" :depends-on ("pdf-file"))
                   (:file "truetype")
                   (:file "cff" :depends-on ("inflate" "truetype"))
                   (:file "type1" :depends-on ("truetype"))
                   (:file "digest" :depends-on ("inflate"))
                   (:file "cipher" :depends-on ("inflate"))
                   (:file "pdf-crypt" :depends-on ("inflate" "pdf-file"
                                                   "pdf-content"))
                   (:file "jpeg" :depends-on ("inflate"))
                   (:file "ccitt" :depends-on ("inflate"))
                   (:file "pdf-image" :depends-on ("pdf-content"))
                   (:file "stroker")
                   (:file "raster" :depends-on ("canvas"))
                   (:file "jbig2" :depends-on ("inflate"))
                   (:file "jpx" :depends-on ("inflate"))
                   (:file "pdf-writer" :depends-on ("pdf-content"))
                   (:file "pdf-text"   :depends-on ("pdf-content"))
                   (:file "pdf-dingbats")
                   (:file "pdf-shading" :depends-on ("pdf-content"))
                   (:file "pdf-font" :depends-on ("pdf-content"))))
     (:module "workbench"
      :depends-on ("suite" "harness")
      :components ((:file "basket")
                   (:file "contexts")
                   (:file "landing")
                   (:file "buffer")
                   (:file "dired")
                   (:file "dock")
                   (:file "instances")
                   (:file "terminal")
                   (:file "echelon")
                   (:file "editor")
                   (:file "extensions")
                   (:file "faces")
                   (:file "find")
                   (:file "location")
                   (:file "lisp-mode")
                   (:file "markdown-mode")
                   (:file "menu")
                   (:file "preview")
                   (:file "viewer")
                   (:file "pdf-viewer")
                   (:file "quick-open")
                   (:file "startup")))
     (:module "ui"
      :depends-on ("suite" "harness" "workbench")
      :components ((:module "gtk"
                    :components ((:file "basket")
                                 (:file "coloring")
                                 (:file "faces")
                                 (:file "history-view")
                                 (:file "preview")
                                 (:file "search-panel")
                                 (:file "shelf")
                                 (:file "slicing")
                                 (:file "text-sync")))))
     (:file "yogi" :depends-on ("suite" "harness")))))
  :perform (test-op (o c)
                    (unwind-protect
                         (symbol-call :fiveam :run!
                                      (find-symbol "SUITE"
                                              :yogi/tests/suite)))))
