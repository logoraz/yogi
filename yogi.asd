(defsystem "yogi"
  :description "A configurable GTK4 File Manager in Common Lisp."
  :author "Erik P Almaraz"
  :license "MIT"
  :version (:read-file-form "data/version.sexp" :at (0 1))
  :depends-on ("com.inuoe.jzon"
               "yogi/core"
               "yogi/view/gtk")
  :components
  ((:module "interface"
    :pathname "code"
    :components ((:file "yogi"))))
  :in-order-to ((test-op (test-op "yogi/tests")))
  :build-operation "program-op"
  :build-pathname "out/yogi"
  :entry-point "yogi:main"
  :long-description "TBD...")

;;; Subsystems

(defsystem "yogi/core"
  :description "What yogi does, with no UI and no GTK."
  :author "Erik P Almaraz"
  :license "MIT"
  :depends-on ("sb-posix"
               "sb-md5"
               "bordeaux-threads")
  :components
  ((:module "core"
    :pathname "code/core"
    :components ((:file "about")
                 (:file "completion")
                 (:file "keymap")
                 (:file "process")
                 (:file "files"   :depends-on ("completion" "process"))
                 (:file "basket"  :depends-on ("files"))
                 (:file "custom"  :depends-on ("files"))
                 (:file "history" :depends-on ("files"))
                 (:file "rect")
                 (:file "decoration")
                 (:file "lisp"    :depends-on ("rect"))
                 (:file "lisp-lexer" :depends-on ("lisp"))
                 (:file "fill"    :depends-on ("lisp"))
                 (:file "regex"   :depends-on ("files"))
                 (:file "text"    :depends-on ("files"))
                 (:file "buffer"  :depends-on ("process" "files" "history"
                                               "decoration" "text"))
                 (:file "dired"   :depends-on ("files" "history" "buffer"))
                 (:file "markdown-lexer")
                 (:file "highlight" :depends-on ("lisp-lexer" "markdown-lexer"
                                                 "text" "buffer"))
                 (:file "kill"    :depends-on ("text" "buffer"))
                 (:file "mode"    :depends-on ("custom" "keymap" "buffer"))
                 (:file "search-basket" :depends-on ("basket" "regex" "buffer"
                                                     "custom" "files"
                                                     "process"))
                 (:file "rail"    :depends-on ("basket" "buffer" "custom"
                                               "files" "search-basket"))))))

(defsystem "yogi/view"
  :description "What a window needs, whatever draws it."
  :author "Erik P Almaraz"
  :license "MIT"
  :depends-on ("yogi/core")
  :components
  ((:module "view"
    :pathname "code/view"
    :components ((:file "palette")
                 (:file "theme"   :depends-on ("palette"))
                 (:file "pane")
                 (:file "minibuffer" :depends-on ("pane"))
                 (:file "icons")
                 (:file "listing")
                 (:file "lookup")
                 (:file "config"  :depends-on ("theme" "pane" "frame"))
                 (:file "frame"   :depends-on ("pane"))
                 (:file "echelon" :depends-on ("pane" "editor" "icons"))
                 (:file "dired"   :depends-on ("pane" "minibuffer"))
                 (:file "menu"    :depends-on ("pane" "frame" "dired"))
                 (:file "slice")
                 (:file "location" :depends-on ("pane" "minibuffer"))
                 (:file "basket"  :depends-on ("pane" "frame" "buffer"))
                 (:file "project" :depends-on ("pane" "frame" "buffer"
                                               "minibuffer"))
                 (:file "search"  :depends-on ("pane" "frame" "minibuffer"))
                 (:file "coloring")
                 (:file "lisp-mode" :depends-on ("pane" "frame" "editor"
                                                 "coloring"))
                 (:file "lisp-edit-view" :depends-on ("editor" "lisp-mode"))
                 (:file "rectangle" :depends-on ("pane" "frame" "editor"
                                                 "minibuffer"))
                 (:file "buffer"  :depends-on ("pane" "frame" "minibuffer"))
                 (:file "editor"  :depends-on ("pane" "frame"))))))

(defsystem "yogi/view/gtk"
  :description "The GTK4 and libadwaita window."
  :author "Erik P Almaraz"
  :license "MIT"
  :depends-on ("yogi/view"
               "bordeaux-threads"
               "cl-gtk4"
               "cl-gdk4"
               "cl-gtk4.adw")
  :components
  ((:module "gtk"
    :pathname "code/view/gtk"
    :components ((:file "browser-view")
                 (:file "icons")
                 (:file "listing"        :depends-on ("browser-view"))
                 (:file "echelon"        :depends-on ("browser-view"))
                 (:file "location"       :depends-on ("browser-view"))
                 (:file "frame"          :depends-on ("browser-view"
                                                      "location"))
                 (:file "about"          :depends-on ("frame"))
                 (:file "history-view"   :depends-on ("browser-view" "listing"
                                                      "location"))
                 (:file "minibuffer"     :depends-on ("browser-view"
                                                      "location"))
                 (:file "dired"          :depends-on ("browser-view" "listing"
                                                      "location" "minibuffer"))
                 (:file "context-menu"   :depends-on ("browser-view" "listing"
                                                      "dired"))
                 (:file "rail"           :depends-on ("context-menu"))
                 (:file "search-view"    :depends-on ("browser-view"
                                                      "location"))
                 (:file "settings-menu"  :depends-on ("context-menu"))
                 (:file "menu-bar"       :depends-on ("context-menu"))
                 (:file "style")
                 (:file "welcome-view"   :depends-on ("browser-view"))
                 (:file "buffer-view"    :depends-on ("browser-view" "listing"
                                                      "location" "frame"
                                                      "minibuffer"
                                                      "search-view" "style"
                                                      "welcome-view"))
                 (:file "basket-view"    :depends-on ("browser-view" "icons"
                                                      "location" "frame"
                                                      "buffer-view"))
                 (:file "editor"         :depends-on ("browser-view"
                                                      "location" "frame"
                                                      "buffer-view"))
                 (:file "coloring"       :depends-on ("buffer-view"))
                 (:file "project-view"   :depends-on ("browser-view" "icons"
                                                      "location" "frame"
                                                      "minibuffer"
                                                      "buffer-view"
                                                      "basket-view"))
                 (:file "rectangle-view" :depends-on ("buffer-view"))
                 (:file "search-panel"   :depends-on ("browser-view" "icons"
                                                      "location" "frame"
                                                      "minibuffer"
                                                      "search-view"
                                                      "buffer-view"
                                                      "basket-view"))
                 (:file "window"         :depends-on ("browser-view" "icons"
                                                      "listing" "echelon"
                                                      "location" "basket-view"
                                                      "frame" "history-view"
                                                      "minibuffer" "dired"
                                                      "rail" "settings-menu"
                                                      "style"
                                                      "buffer-view" "editor"
                                                      "project-view"
                                                      "search-panel"))))))

(defsystem "yogi/tests"
  :description "Unit Tests."
  :depends-on ("yogi" "fiveam")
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
                   (:file "buffer")
                   (:file "completion")
                   (:file "custom")
                   (:file "decoration")
                   (:file "dired")
                   (:file "fill")
                   (:file "files")
                   (:file "highlight")
                   (:file "history")
                   (:file "keymap")
                   (:file "kill")
                   (:file "lisp")
                   (:file "lisp-lexer")
                   (:file "markdown-lexer")
                   (:file "mode")
                   (:file "process")
                   (:file "rail")
                   (:file "rect")
                   (:file "regex")
                   (:file "search-basket")
                   (:file "text")))
     (:module "view"
      :depends-on ("suite" "harness")
      :components ((:file "config")
                   (:file "dired")
                   (:file "echelon")
                   (:file "editor")
                   (:file "icons")
                   (:file "listing")
                   (:file "lisp-mode")
                   (:file "lookup")
                   (:file "menu")
                   (:file "menu-bar")
                   (:file "minibuffer")
                   (:file "palette")
                   (:file "slice")
                   (:file "theme")
                   (:module "gtk"
                    :components ((:file "coloring")
                     (:file "history-view")
                     (:file "rail")
                     (:file "search-panel")
                     (:file "shelf")
                     (:file "slicing")
                     (:file "style")
                     (:file "text-sync")))))
     (:file "yogi" :depends-on ("suite" "harness")))))
  :perform (test-op (o c)
                    (unwind-protect
                         (symbol-call :fiveam :run!
                                      (find-symbol "SUITE"
                                              :yogi/tests/suite)))))
