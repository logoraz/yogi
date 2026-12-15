(defsystem "yogi"
  :description "A configurable GTK4 File Manager in Common Lisp."
  :author "Erik P Almaraz"
  :license "MIT"
  :version (:read-file-form "data/version.sexp" :at (0 1))
  :depends-on ("sb-posix"
               "sb-md5"
               "bordeaux-threads"
               "com.inuoe.jzon"
               "cl-gtk4"
               "cl-gdk4"
               "cl-gtk4.adw")
  :components
  ((:module "base"
    :pathname "code/base"
    :components ((:file "paths")
                 (:file "about")
                 (:file "format")
                 (:file "files"      :depends-on ("paths"))
                 (:file "history"    :depends-on ("paths"))
                 (:file "basket"     :depends-on ("paths" "operations"))
                 (:file "doas")
                 (:file "operations" :depends-on ("paths" "doas"))
                 (:file "browser"    :depends-on ("paths" "files" "history"))
                 (:file "thumbnails" :depends-on ("paths" "files"))
                 (:file "settings"   :depends-on ("paths"))
                 (:file "keymap")
                 (:file "lisp")
                 (:file "rectangle")
                 (:file "lisp-edit")
                 (:file "fuzzy")
                 (:file "jobs")
                 (:file "regex")
                 (:file "search"     :depends-on ("files" "fuzzy"))
                 (:file "project"    :depends-on ("paths" "files"))
                 (:file "buffer"     :depends-on ("browser" "jobs"
                                                  "search"))
                 (:file "grep"       :depends-on ("files" "regex"
                                                  "buffer"))))
   (:module "view"
    :pathname "code/view"
    :depends-on ("base")
    :components ((:file "palette")
                 (:file "icons")
                 (:file "theme"         :depends-on ("palette"))
                 (:file "style"         :depends-on ("theme"))
                 (:file "browser-view")
                 (:file "listing"       :depends-on ("browser-view"))
                 (:file "echo"          :depends-on ("listing"))
                 (:file "history-view"  :depends-on ("browser-view"
                                                     "listing"
                                                     "location"))
                 (:file "location"      :depends-on ("browser-view" "palette"))
                 (:file "basket-view"   :depends-on ("browser-view"
                                                     "location"))
                 (:file "minibuffer"    :depends-on ("browser-view"
                                                     "location"))
                 (:file "dired"         :depends-on ("listing" "minibuffer"))
                 (:file "frame"         :depends-on ("location" "minibuffer"))
                 (:file "search-view"   :depends-on ("browser-view"
                                                     "location"))
                 (:file "welcome-view"  :depends-on ("browser-view"))
                 (:file "about"         :depends-on ("frame"))
                 (:file "buffer-view"   :depends-on ("listing" "frame"
                                                     "minibuffer" "style"
                                                     "search-view"
                                                     "welcome-view"))
                 (:file "shelf-view"    :depends-on ("frame"))
                 (:file "editor"        :depends-on ("buffer-view"))
                 (:file "lisp-mode"     :depends-on ("buffer-view" "config"))
                 (:file "rectangle-view" :depends-on ("editor"
                                                      "minibuffer"))
                 (:file "lisp-edit-view" :depends-on ("editor"
                                                      "lisp-mode"))
                 (:file "project-view"  :depends-on ("buffer-view" "icons" "location"))
                 (:file "search-panel"  :depends-on ("buffer-view"
                                                     "project-view"
                                                     "search-view"
                                                     "icons"))
                 (:file "config"        :depends-on ("frame" "style"
                                                     "buffer-view"))
                 (:file "context-menu"  :depends-on ("dired"))
                 (:file "settings-menu" :depends-on ("context-menu"))
                 (:file "rail"          :depends-on ("context-menu"))
                 (:file "window"        :depends-on ("style" "icons"
                                                     "history-view"
                                                     "basket-view"
                                                     "dired" "frame"
                                                     "context-menu"
                                                     "settings-menu"
                                                     "buffer-view"
                                                     "project-view"
                                                     "search-panel"
                                                     "editor"
                                                     "shelf-view"
                                                     "lisp-mode"
                                                     "rectangle-view"
                                                     "lisp-edit-view"
                                                     "config"
                                                     "rail"
                                                     "about"
                                                     "echo"))))
   (:module "interface"
    :pathname "code"
    :depends-on ("base" "view")
    :components ((:file "yogi"))))
  :in-order-to ((test-op (test-op "yogi/tests")))
  :build-operation "program-op"
  :build-pathname "out/yogi"
  :entry-point "yogi:main"
  :long-description "TBD...")


;;; Subsystems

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
                   (:file "env")))
     (:module "base"
      :depends-on ("suite" "harness")
      :components ((:file "paths")
                   (:file "format")
                   (:file "files"      :depends-on ("paths"))
                   (:file "history"    :depends-on ("paths"))
                   (:file "basket"     :depends-on ("paths"))
                   (:file "doas")
                   (:file "operations" :depends-on ("paths"))
                   (:file "browser"    :depends-on ("paths" "files" 
                                                    "history"))
                   (:file "thumbnails" :depends-on ("paths" "files"))
                   (:file "settings"   :depends-on ("paths"))
                   (:file "about")
                   (:file "keymap")
                   (:file "lisp")
                   (:file "rectangle")
                   (:file "lisp-edit")
                   (:file "fuzzy")
                   (:file "jobs")
                   (:file "regex")
                   (:file "search"     :depends-on ("paths" "files"))
                   (:file "project"    :depends-on ("paths" "files"))
                   (:file "buffer"     :depends-on ("paths" "browser"
                                                    "jobs" "search"))
                   (:file "grep"       :depends-on ("paths" "files"
                                                    "regex"))))
     (:module "view"
      :depends-on ("suite" "harness")
      :components ((:file "palette")
                   (:file "icons")
                   (:file "editor")
                   (:file "groups")
                   (:file "rail")
                   (:file "theme")
                   (:file "style")
                   (:file "config")
                   (:file "listing")
                   (:file "echo")
                   (:file "history-view")
                   (:file "dired")
                   (:file "context-menu")
                   (:file "location")
                   (:file "search-panel")))
     (:file "yogi" :depends-on ("suite" "harness")))))
  :perform (test-op (o c)
                    (unwind-protect
                         (symbol-call :fiveam :run!
                                      (find-symbol "SUITE"
                                              :yogi/tests/suite)))))
