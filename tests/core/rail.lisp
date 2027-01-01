(defpackage :yogi-tests/core/rail
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:*root-markers*
                #:basket-actions
                #:basket-badge
                #:basket-act
                #:basket-collapsible-p
                #:basket-footers
                #:basket-item-open-p
                #:basket-items
                #:basket-note
                #:basket-open-p
                #:basket-pending
                #:basket-refresh
                #:basket-rows
                #:basket-set-open
                #:basket-shape
                #:basket-title
                #:basket-toggled
                #:basket-members
                #:basket-pinned-count
                #:item-action
                #:item-buttons
                #:item-active-p
                #:item-children
                #:item-open-p
                #:item-operation
                #:item-count
                #:subsection-item
                #:item-detail
                #:item-name
                #:item-path
                #:item-peek
                #:notify-basket
                #:row-item
                #:watch-basket)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-name
                #:make-scratch-buffer
                #:make-scribe-buffer
                #:make-text-buffer
                #:note-buffer-entry
                #:register-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/extension
                #:*extensions*
                #:*overrides*
                #:define-extension
                #:extension-author
                #:extension-origin
                #:extension-status
                #:find-extension
                #:start-extension
                #:stop-extension)
  (:import-from :yogi/core/dired-basket
                #:dired-basket
                #:quick-access)
  (:import-from :yogi/core/context
                #:activate-context
                #:add-context
                #:contexts)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/rail
                #:find-rail-basket
                #:rail-entry-basket
                #:rail-entry-name
                #:make-rail-entries)
  (:import-from :yogi/core/yogit
                #:yogit-basket)
  (:import-from :yogi/core/extensions-basket
                #:extensions-basket
                #:extension-item-extension)
  (:import-from :yogi/core/scribe-basket
                #:entry-files
                #:entry-files-basket
                #:create-project-entry
                #:scribe-basket
                #:scribe-watched-directories
                #:file-folder
                #:rename-project-entry
                #:recent-projects
                #:set-project-root
                #:scribe-basket-root
                #:scribe-basket-show-hidden-p
                #:toggle-scribe-hidden
                #:scribe-basket-start)
  (:import-from :yogi/core/projects
                #:pinned-projects
                #:project-pinned-p
                #:watch-pins
                #:pin-project
                #:project-pin-item
                #:step-pinned-project
                #:unpin-project)
  (:import-from :yogi/core/buffers-basket
                #:buffer-group-buffers
                #:buffers-basket
                #:buffer-origin
                #:buffer-item-buffer)
  (:documentation "Tests for YOGI/CORE/RAIL."))

(in-package :yogi-tests/core/rail)

(in-suite core-suite)


;;; Code:

(defparameter *tree*
  '(("app" . ((".git" . ("HEAD"))
              ("src" . ("main.lisp" "util.lisp"))
              "README"
              "app.asd"))
    ("plain" . ("note.txt")))
  "A project and a directory that is none.")

(defmacro with-project ((basket) &body body)
  "Run BODY with BASKET a project basket with no root, and leave the
settings that keep the root and the recent projects as they were."
  `(let ((old (setting :project-root))
         (recent (setting :recent-projects))
         (restore (setting :restore-project)))
     (setf (setting :project-root) nil
           (setting :recent-projects) '()
           (setting :restore-project) t)
     (unwind-protect (let ((,basket (make-instance 'scribe-basket)))
                       ,@body)
       (setf (setting :project-root) old
             (setting :recent-projects) recent
             (setting :restore-project) restore))))

(defun names (basket)
  "Return the names of the items of BASKET."
  (mapcar #'item-name (basket-items basket)))

(test project-without-root
  "With no root a project has no items, and the ways to begin are a
section under it that is open."
  (with-project (basket)
    (is (null (scribe-basket-root basket)))
    (is (equal "SCRIBE" (basket-title basket)))
    (is (null (basket-items basket)))
    (is (null (basket-actions basket)))
    (let ((start (first (basket-footers basket))))
      (is (eq start (scribe-basket-start basket)))
      (is (basket-collapsible-p start))
      (is (basket-open-p start))
      (let ((subsection (find "Start" (basket-items start)
                              :key #'item-name :test #'string=)))
        (is (equal '("Scribe Buffer" "Scratch Buffer" "Open File"
                     "Open Directory" "Open Project")
                   (mapcar #'item-name (item-children subsection))))
        (is (equal (list :command :show-scribe-page)
                   (item-action (first (item-children subsection)))))))))

(test project-with-root
  "A project lists the files under its root, as a tree, titled by the
name of the root in capitals, and has buttons for the tree."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (is (eq :tree (basket-shape basket)))
      (is (equal "APP" (basket-title basket)))
      (is (equal '("src" "app.asd" "README") (names basket)))
      (is (= 4 (length (basket-actions basket))))
      (is (not (basket-open-p (scribe-basket-start basket)))))))

(test project-toggles-dotfiles
  "The tree lists the files that start with a dot, but not .git, and
toggling leaves them out and lists them again, telling those who watch
it."
  (with-temp-tree (root '(("app" . ((".git" . ("HEAD")) ".editorconfig"
                                    "README"))))
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (let ((told 0))
        (watch-basket basket (lambda () (incf told)))
        (is (scribe-basket-show-hidden-p basket))
        (is (equal '(".editorconfig" "README") (names basket)))
        (toggle-scribe-hidden basket)
        (is (not (scribe-basket-show-hidden-p basket)))
        (is (equal '("README") (names basket)))
        (is (= 1 told))
        (toggle-scribe-hidden basket)
        (is (equal '(".editorconfig" "README") (names basket)))))))

(test project-keeps-its-root
  "The root is kept in a setting, and a new project basket starts from
it."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (is (equal (tree-path root "app") (setting :project-root)))
      (let ((again (make-instance 'scribe-basket)))
        (is (equal (tree-path root "app") (scribe-basket-root again))))
      (set-project-root basket nil)
      (is (null (setting :project-root))))))

(test project-is-not-restored-when-turned-off
  "With the setting :RESTORE-PROJECT turned off, a new project basket has
no root, though the last one is kept."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (setf (setting :restore-project) nil)
      (is (null (scribe-basket-root (make-instance 'scribe-basket))))
      (is (equal (tree-path root "app") (setting :project-root))))))

(test recent-projects-are-kept
  "A project that is opened goes first among the recent ones, once, and
one that is gone is left out."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (let ((app (tree-path root "app"))
            (lib (tree-path root "app/src")))
        (set-project-root basket app)
        (set-project-root basket lib)
        (set-project-root basket app)
        (is (equal (list app lib) (recent-projects)))
        (is (equal (list app) (recent-projects 1)))
        (setf (setting :recent-projects)
              (list "/no/such/place" lib))
        (is (equal (list lib) (recent-projects)))))))

(test project-section-toggle
  "Shutting or opening the section of the ways to begin is kept while a
project is open, and not when there is none."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (let ((start (scribe-basket-start basket))
            (old (setting :basket-section-open)))
        (basket-toggled start nil)
        (is (eq old (setting :basket-section-open)))
        (set-project-root basket (tree-path root "app"))
        (basket-toggled start t)
        (is (setting :basket-section-open))
        (is (basket-open-p start))
        (basket-toggled start old)))))

(test project-toggles-directories
  "A directory opens and shuts as an item, and the rows follow."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (let ((src (first (basket-items basket))))
        (is (equal (list :toggle) (item-action src)))
        (setf (basket-item-open-p basket src) t)
        (is (equal '("src" "main.lisp" "util.lisp" "app.asd" "README")
                   (mapcar (lambda (row) (item-name (row-item row)))
                           (basket-rows basket))))
        (basket-act basket :collapse)
        (is (= 3 (length (basket-rows basket))))))))

(test project-new-entry
  "Asking for a new file waits for its name in the directory of the
chosen row, which is opened, and making it clears the wait."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (let ((src (first (basket-items basket)))
            (calls 0))
        (watch-basket basket (lambda () (incf calls)))
        (basket-act basket :new-file src)
        (is (equal (list :file (tree-path root "app" "src"))
                   (basket-pending basket)))
        (is (basket-item-open-p basket src))
        (is (plusp calls))
        (let ((path (create-project-entry
                     basket :file (tree-path root "app" "src") "new.lisp")))
          (is (equal (tree-path root "app" "src" "new.lisp") path))
          (is (probe-file path))
          (is (null (basket-pending basket))))
        (basket-act basket :new-folder nil)
        (is (equal (list :directory (tree-path root "app"))
                   (basket-pending basket)))
        (basket-act basket :give-up)
        (is (null (basket-pending basket)))))))

(test project-new-entry-exists
  "A name that is taken is an error, and nothing is made."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (signals error
        (create-project-entry basket :file (tree-path root "app")
                              "README")))))

(test project-new-directory-nested
  "A new directory may have directories above it that are missing."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (create-project-entry basket :directory (tree-path root "app")
                            "docs/notes")
      (is (probe-file (format nil "~A/" (tree-path root "app" "docs"
                                                   "notes")))))))

(test project-rename-entry
  "Asking to rename waits for the name of the chosen row, and giving it
renames the file, in its directory, and clears the wait. A name that is
taken is an error, and nothing is renamed."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (let* ((readme (tree-path root "app" "README"))
             (item (find readme (basket-items basket)
                         :key #'item-path :test #'string=)))
        (basket-act basket :rename item)
        (is (equal (list :rename readme) (basket-pending basket)))
        (signals error (rename-project-entry basket readme "app.asd"))
        (is (probe-file readme))
        (is (equal (tree-path root "app" "NOTES")
                   (rename-project-entry basket readme "NOTES")))
        (is (null (basket-pending basket)))
        (is (probe-file (tree-path root "app" "NOTES")))
        (is (not (probe-file readme)))))))

(defun all-items (basket)
  "Return the items of every group of the buffers BASKET, and what is
under the projects and the contexts."
  (labels ((walk (items)
             (loop :for item :in items
                   :collect item
                   :append (walk (item-children item)))))
    (loop :for group :in (basket-members basket)
          :append (walk (basket-items group)))))

(test buffers-basket-lists-buffers
  "The buffers basket has an item for each buffer that is open, which
shows it, and looks at it when it is passed over, and follows them."
  (let ((basket (make-instance 'buffers-basket))
        (calls 0)
        (buffer nil))
    (watch-basket basket (lambda () (incf calls)))
    (unwind-protect
         (progn
           (setf buffer (register-buffer
                    (make-text-buffer "/tmp/yogi-test-locutus.txt")))
           (is (plusp calls))
           (let ((item (find (yogi/core/buffer:buffer-name buffer)
                             (all-items basket)
                             :key #'item-name :test #'string=)))
             (is (not (null item)))
             (is (eq buffer (buffer-item-buffer item)))
             (is (equal (list :buffer buffer) (item-action item)))
             (is (equal (list :peek buffer) (item-peek item)))
             (is (stringp (item-detail item)))))
      (when buffer
        (unregister-buffer buffer)))
    (is (not (find buffer (all-items basket)
                   :key #'buffer-item-buffer)))))

(defun project-keys (basket)
  "Return the roots of the projects that the buffers BASKET shows."
  (mapcar #'item-path (basket-items (second (basket-members basket)))))

(defun project-section (basket root)
  "Return the subsection of the project ROOT in the buffers BASKET."
  (find root (basket-items (second (basket-members basket)))
        :key #'item-path :test #'equal))

(test buffers-basket-groups-by-project
  "The buffers of the files of a project are a subsection of the projects,
those of other files and texts are general, and what is shown follows the
buffers."
  (with-temp-tree (root *tree*)
    (let* ((*root-markers* '(".git"))
           (basket (make-instance 'buffers-basket))
           (changed 0)
           (opened '()))
      (watch-basket basket (lambda () (incf changed)))
      (flet ((open-file (&rest names)
               (let ((buffer (register-buffer
                              (make-text-buffer
                               (apply #'tree-path root names)))))
                 (push buffer opened)
                 buffer)))
        (unwind-protect
             (let ((app (tree-path root "app"))
                   (general (first (basket-members basket))))
               (is (null (project-keys basket)))
               (let ((main (open-file "app" "src" "main.lisp"))
                     (note (open-file "plain" "note.txt")))
                 (is (equal (list app) (project-keys basket)))
                 (is (plusp changed))
                 (is (equal (list main)
                            (buffer-group-buffers
                             (project-section basket app))))
                 (is (member note (buffer-group-buffers general)))
                 (is (not (member main (buffer-group-buffers general))))
                 (is (equal '("General" "Projects" "Contexts")
                            (mapcar #'basket-title
                                    (basket-members basket))))
                 (is (equal "app"
                            (item-name (project-section basket app))))
                 (open-file "app" "README")
                 (is (= 2 (length (buffer-group-buffers
                                   (project-section basket app)))))
                 (unregister-buffer main)
                 (setf opened (remove main opened))
                 (is (= 1 (length (buffer-group-buffers
                                   (project-section basket app)))))
                 (dolist (buffer opened)
                   (unregister-buffer buffer))
                 (setf opened '())
                 (is (null (project-keys basket)))))
          (dolist (buffer opened)
            (unregister-buffer buffer)))))))

(test buffers-basket-puts-the-open-project-first
  "The project that is open is the first subsection, and a file under it
belongs to it though no marker is found, and is the one that is marked."
  (with-temp-tree (root *tree*)
    (let* ((*root-markers* '(".git"))
           (current nil)
           (basket (make-instance 'buffers-basket
                                  :root-function (lambda () current)))
           (opened '()))
      (flet ((open-file (&rest names)
               (let ((buffer (register-buffer
                              (make-text-buffer
                               (apply #'tree-path root names)))))
                 (push buffer opened)
                 buffer)))
        (unwind-protect
             (progn
               (open-file "app" "README")
               (open-file "plain" "note.txt")
               (is (notany #'item-active-p
                           (basket-items (second (basket-members basket)))))
               (setf current (tree-path root "plain"))
               (basket-refresh basket)
               (is (equal (list (tree-path root "plain")
                                (tree-path root "app"))
                          (project-keys basket)))
               (is (equal '(t nil)
                          (mapcar #'item-active-p
                                  (basket-items
                                   (second (basket-members basket)))))))
          (dolist (buffer opened)
            (unregister-buffer buffer)))))))

(defun context-section (basket name)
  "Return the subsection of the context NAME in the buffers BASKET."
  (find name (basket-items (third (basket-members basket)))
        :key #'item-path :test #'equal))

(test buffers-basket-groups-by-context
  "A context is a subsection with the files and the directories under its
roots, whether or not they are in a project, and the active one is marked
and open. A buffer may be in a project and a context, and is general when
it is in no project."
  (with-temp-tree (root *tree*)
    (let* ((*root-markers* '(".git"))
           (contexts (make-instance 'contexts))
           (basket (make-instance 'buffers-basket :contexts contexts))
           (opened '()))
      (flet ((open-buffer (buffer)
               (push (register-buffer buffer) opened)
               buffer))
        (unwind-protect
             (let* ((one (add-context contexts "one" :roots
                                      (list (tree-path root "app"))))
                    (two (add-context contexts "two" :roots
                                      (list (tree-path root "plain"))))
                    (main (open-buffer
                           (make-text-buffer
                            (tree-path root "app" "src" "main.lisp"))))
                    (note (open-buffer
                           (make-text-buffer
                            (tree-path root "plain" "note.txt"))))
                    (folder (open-buffer
                             (make-directory-buffer
                              :location (tree-path root "app" "src")))))
               (declare (ignore two))
               (is (equal '("one" "two")
                          (mapcar #'item-path
                                  (basket-items
                                   (third (basket-members basket))))))
               (let ((held (buffer-group-buffers
                            (context-section basket "one"))))
                 (is (= 2 (length held)))
                 (is (member main held))
                 (is (member folder held)))
               (is (equal (list note)
                          (buffer-group-buffers
                           (context-section basket "two"))))
               (is (member main (buffer-group-buffers
                                 (project-section
                                  basket (tree-path root "app")))))
               (is (member folder (buffer-group-buffers
                                   (project-section
                                    basket (tree-path root "app")))))
               (is (member note (buffer-group-buffers
                                 (first (basket-members basket)))))
               (is (notany #'item-active-p
                           (basket-items (third (basket-members basket)))))
               (activate-context contexts one)
               (is (equal '(t nil)
                          (mapcar #'item-active-p
                                  (basket-items
                                   (third (basket-members basket))))))
               (is (item-open-p (context-section basket "one")))
               (is (not (item-open-p (context-section basket "two"))))
               (is (eq t (nth-value 1 (basket-badge
                                       (first (basket-members basket)))))))
          (dolist (buffer opened)
            (unregister-buffer buffer)))))))

(test the-general-count-is-blue-only-for-buffers-the-user-opened
  "The scribe and the scratch are there from the start, so the count of the
general buffers is blue only when a file or another text is open too."
  (with-temp-tree (root '())
    (let* ((*buffers* '())
           (*root-markers* '(".git"))
           (basket (make-instance 'buffers-basket))
           (general (first (basket-members basket)))
           (note (make-text-buffer (tree-path root "note.txt"))))
      (register-buffer (make-scribe-buffer))
      (register-buffer (make-scratch-buffer))
      (is (equal '(2 nil) (multiple-value-list (basket-badge general))))
      (register-buffer note)
      (is (equal '(3 t) (multiple-value-list (basket-badge general))))
      (unregister-buffer note))))

(defmacro with-extensions ((basket) &body body)
  "Run BODY with BASKET an extensions basket, over no extensions, and
with the choices of the user kept in a directory of their own."
  `(with-temp-tree (root '())
     (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
       (let ((*extensions* '())
             (*overrides* '())
             (,basket (make-instance 'extensions-basket)))
         ,@body))))

(defun section-names (basket index)
  "Return the names of the extensions in the section INDEX of BASKET."
  (mapcar #'item-path
          (basket-items (nth index (basket-members basket)))))

(test extensions-basket-has-two-sections
  "The extensions are in two sections, the ones that are on and the
others, which keep their titles when empty, with a count that is blue for
the ones that are on, and Disabled starts shut."
  (with-extensions (basket)
    (is (equal '("Extensions" "Disabled")
               (mapcar #'basket-title (basket-members basket))))
    (is (null (section-names basket 0)))
    (is (null (section-names basket 1)))
    (is (equal '(nil nil)
               (mapcar #'basket-note (basket-members basket))))
    (is (equal '((0 t) (0 nil))
               (mapcar (lambda (section)
                         (multiple-value-list (basket-badge section)))
                       (basket-members basket))))
    (is (equal '(t nil)
               (mapcar #'basket-open-p (basket-members basket))))
    (define-extension :rail-on :title "On" :version "1.0")
    (define-extension :rail-off :title "Off")
    (is (equal '((0 t) (2 nil))
               (mapcar (lambda (section)
                         (multiple-value-list (basket-badge section)))
                       (basket-members basket))))
    (start-extension :rail-on)
    (is (equal '((1 t) (1 nil))
               (mapcar (lambda (section)
                         (multiple-value-list (basket-badge section)))
                       (basket-members basket))))
    (is (equal '("rail-on") (section-names basket 0)))
    (is (equal '("rail-off") (section-names basket 1)))
    (is (string= "On" (item-name (first (basket-items
                                         (first (basket-members
                                                 basket)))))))))

(test extension-items-say-what-they-are
  "The line under an extension says its version and why it is off."
  (with-extensions (basket)
    (define-extension :rail-a :version "2.1")
    (define-extension :rail-b)
    (define-extension :rail-c :enable (lambda () (error "it broke")))
    (start-extension :rail-a)
    (start-extension :rail-c)
    (let ((on (first (basket-items (first (basket-members basket)))))
          (others (basket-items (second (basket-members basket)))))
      (is (string= "2.1, Comes with yogi" (item-detail on)))
      (is (string= "Not switched on yet" (item-detail (first others))))
      (is (search "it broke" (item-detail (second others)))))))

(test extension-buttons
  "An extension that is on can be switched off, and one that is not can
be switched on; only one that does not come with yogi can be removed."
  (with-extensions (basket)
    (define-extension :rail-core)
    (define-extension :rail-user)
    (setf (extension-origin (find-extension :rail-user)) :path)
    (start-extension :rail-core)
    (start-extension :rail-user)
    (flet ((buttons (index)
             (mapcar (lambda (button) (third button))
                     (item-buttons
                      (first (basket-items
                              (nth index (basket-members basket))))))))
      (is (equal '((:basket :disable)) (buttons 0)))
      (stop-extension :rail-core)
      (is (equal '((:basket :enable)) (buttons 1)))
      (setf (extension-origin (find-extension :rail-core)) :path)
      (is (equal '((:basket :enable) (:basket :uninstall)) (buttons 1))))))

(test extensions-move-between-sections
  "Switching one off from the basket moves it to the other section and
tells those who watch the basket."
  (with-extensions (basket)
    (define-extension :rail-move)
    (start-extension :rail-move)
    (let ((told 0))
      (dolist (section (basket-members basket))
        (watch-basket section (lambda () (incf told))))
      (basket-act basket :disable
                  (first (basket-items (first (basket-members basket)))))
      (is (equal '("rail-move") (section-names basket 1)))
      (is (null (section-names basket 0)))
      (is (< 0 told))
      (basket-act basket :enable
                  (first (basket-items (second (basket-members basket)))))
      (is (equal '("rail-move") (section-names basket 0)))
      (is (eq (find-extension :rail-move)
              (extension-item-extension
               (first (basket-items (first (basket-members basket))))))))))

(test a-section-does-what-its-buttons-say
  "The window sends the action of a button to the basket of the page,
which is the section that the extension is in, so a section switches an
extension off and on as its parent does."
  (with-extensions (basket)
    (define-extension :rail-sect :author "locutus")
    (start-extension :rail-sect)
    (let ((on (first (basket-members basket)))
          (off (second (basket-members basket))))
      (basket-act on :disable (first (basket-items on)))
      (is (eq :disabled (extension-status (find-extension :rail-sect))))
      (basket-act off :enable (first (basket-items off)))
      (is (eq :enabled (extension-status (find-extension :rail-sect))))
      (is (string= "locutus"
                   (extension-author (find-extension :rail-sect)))))))

(test rail-entries
  "The rail has the places, a search, the buffers, Scribe, Yogit and the
extensions, in that order, each with a basket."
  (let ((entries (make-rail-entries '() :directory-function
                                    (lambda () "/"))))
    (is (equal '("places" "search" "buffers" "scribe" "yogit"
                 "extensions")
               (mapcar #'rail-entry-name entries)))
    (is (typep (find-rail-basket entries "scribe") 'scribe-basket))
    (is (typep (find-rail-basket entries "yogit") 'yogit-basket))
    (is (null (find-rail-basket entries "nothing")))))

(test the-basket-section-lists-the-files-that-were-opened
  "The Basket section has a File Buffers subsection over the files that
are open, in the order they were opened, which it tells the basket of
when they change, and none when there are none. A subsection that is
shut goes under the one that is open."
  (let* ((*buffers* '())
         (scribe (make-instance 'scribe-basket))
         (start (scribe-basket-start scribe))
         (calls 0)
         (one nil)
         (two nil))
    (watch-basket start (lambda () (incf calls)))
    (is (equal '("Start") (mapcar #'item-name (basket-items start))))
    (unwind-protect
         (progn
           (setf one (register-buffer
                      (make-text-buffer "/tmp/yogi-test-locutus.txt")))
           (setf two (register-buffer
                      (make-text-buffer "/tmp/yogi-test-borg.txt")))
           (is (equal '("Start") (mapcar #'item-name (basket-items start))))
           (note-buffer-entry one "scribe")
           (note-buffer-entry two "scribe")
           (is (= 2 calls))
           (let ((heading (first (basket-items start))))
             (is (typep heading 'subsection-item))
             (is (equal "File Buffers" (item-name heading)))
             (is (= 2 (item-count heading)))
             (is (notany #'item-peek (item-children heading)))
             (is (equal (list one two)
                        (mapcar #'buffer-item-buffer
                                (item-children heading)))))
           (setf (basket-item-open-p start (first (basket-items start)))
                 nil)
           (is (equal '("Start" "File Buffers")
                      (mapcar #'item-name (basket-items start)))))
      (when one (unregister-buffer one))
      (when two (unregister-buffer two)))))

(test a-view-has-the-files-it-showed-as-a-stack
  "The files of a view are those that it showed, in the order they were
opened, and a file that two views showed is one buffer in the stack of
each, which is shown by the view that showed it first. Closing it takes it
from both."
  (let* ((*buffers* '())
         (basket (make-instance 'entry-files-basket :entry "places"))
         (one (register-buffer (make-text-buffer "/tmp/yogi-test-one.txt")))
         (two (register-buffer (make-text-buffer "/tmp/yogi-test-two.txt")))
         (calls 0))
    (watch-basket basket (lambda () (incf calls)))
    (is (null (entry-files "places")))
    (is (null (basket-note basket)))
    (is (equal '(0 nil) (multiple-value-list (basket-badge basket))))
    (note-buffer-entry one "places")
    (note-buffer-entry two "scribe")
    (note-buffer-entry one "scribe")
    (note-buffer-entry one "scribe")
    (is (= 1 calls))
    (is (equal (list one) (entry-files "places")))
    (is (equal '(1 t) (multiple-value-list (basket-badge basket))))
    (is (equal (list one two) (entry-files "scribe")))
    (is (equal "Dired" (buffer-origin one)))
    (is (equal "Scribe" (buffer-origin two)))
    (is (equal (list one)
               (mapcar #'buffer-item-buffer (basket-items basket))))
    (unregister-buffer one)
    (is (null (entry-files "places")))
    (is (equal (list two) (entry-files "scribe")))
    (is (= 2 calls))))

(test a-file-is-shown-by-its-folder-under-the-root
  "The folder of an open file is relative to the root, empty at the root,
and a whole folder, with the home directory as ~, when not under it."
  (is (equal "code/core" (file-folder "/work/yogi/code/core/a.lisp"
                                       "/work/yogi/")))
  (is (equal "" (file-folder "/work/yogi/a.lisp" "/work/yogi")))
  (is (equal "/work/yogi2" (file-folder "/work/yogi2/a.lisp" "/work/yogi")))
  (is (equal "/etc" (file-folder "/etc/a.conf" nil)))
  (is (equal "~/notes"
             (file-folder (concatenate 'string
                                       (string-right-trim
                                        "/" (namestring
                                             (user-homedir-pathname)))
                                       "/notes/a.txt")
                          nil))))

(test a-shut-subsection-goes-down-and-the-last-one-shut-goes-last
  "A subsection that is shut goes under those that are open, and of two
that are shut, the one that was shut last is the lower."
  (let* ((*buffers* '())
         (scribe (make-instance 'scribe-basket))
         (start (scribe-basket-start scribe))
         (file (register-buffer (make-text-buffer "/tmp/yogi-test-a.txt"))))
    (note-buffer-entry file "scribe")
    (unwind-protect
         (flet ((names () (mapcar #'item-name (basket-items start)))
                (shut (name open)
                  (setf (basket-item-open-p
                         start (find name (basket-items start)
                                     :key #'item-name :test #'string=))
                        open)))
           (is (equal '("File Buffers" "Start") (names)))
           (shut "File Buffers" nil)
           (is (equal '("Start" "File Buffers") (names)))
           (shut "Start" nil)
           (is (equal '("File Buffers" "Start") (names)))
           (shut "File Buffers" t)
           (is (equal '("File Buffers" "Start") (names)))
           (shut "Start" t)
           (is (equal '("File Buffers" "Start") (names))))
      (unregister-buffer file))))

(test project-watches-its-root-and-what-is-open
  "The directories the tree shows are its root and those that are open, so
that a change in any of them is shown at once and no other is watched."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (is (null (scribe-watched-directories basket)))
      (set-project-root basket (tree-path root "app"))
      (is (equal (list (tree-path root "app"))
                 (scribe-watched-directories basket)))
      (basket-set-open basket (tree-path root "app/src") t)
      (basket-set-open basket (tree-path root "app/README") t)
      (is (equal (list (tree-path root "app") (tree-path root "app/src"))
                 (scribe-watched-directories basket)))
      (basket-set-open basket (tree-path root "app/src") nil)
      (is (equal (list (tree-path root "app"))
                 (scribe-watched-directories basket))))))

(test dired-is-quick-access-and-basket
  "Dired has two sections, QUICK ACCESS and then BASKET, of which only the
first stays on top when they are shut."
  (let* ((contexts (make-instance 'contexts))
         (entries (make-rail-entries (list contexts)))
         (dired (rail-entry-basket (first entries)))
         (members (basket-members dired)))
    (is (= 2 (length members)))
    (is (typep (first members) 'quick-access))
    (is (typep (second members) 'dired-basket))
    (is (equal '("QUICK ACCESS" "BASKET") (mapcar #'basket-title members)))
    (is (= 1 (basket-pinned-count dired)))))


(defmacro with-pins (&body body)
  "Run BODY with no project pinned, and leave the pinned projects as they
were."
  `(let ((old (setting :pinned-projects)))
     (setf (setting :pinned-projects) '())
     (unwind-protect (progn ,@body)
       (setf (setting :pinned-projects) old))))

(test projects-are-pinned-and-taken-off
  "A project is pinned once, after those that are, and taken off, which
those who watch the pins are told. A directory that is gone is not listed."
  (with-temp-tree (root *tree*)
    (with-pins
      (let ((app (tree-path root "app"))
            (plain (tree-path root "plain"))
            (calls 0))
        (watch-pins (lambda () (incf calls)))
        (is (null (pinned-projects)))
        (is (pin-project app))
        (is (pin-project plain))
        (is (null (pin-project app)))
        (is (= 2 calls))
        (is (equal (list app plain) (pinned-projects)))
        (is (project-pinned-p app))
        (is (unpin-project app))
        (is (null (unpin-project app)))
        (is (= 3 calls))
        (is (not (project-pinned-p app)))
        (is (equal (list plain) (pinned-projects)))
        (setf (setting :pinned-projects)
              (list plain (tree-path root "gone")))
        (is (equal (list plain) (pinned-projects)))))))

(test pinned-projects-form-a-ring
  "The next pinned project is the one after the open one, wrapping round,
the first when the open one is not pinned, and none when none is."
  (with-temp-tree (root *tree*)
    (with-pins
      (let ((app (tree-path root "app"))
            (plain (tree-path root "plain")))
        (is (null (step-pinned-project app 1)))
        (pin-project app)
        (pin-project plain)
        (is (equal plain (step-pinned-project app 1)))
        (is (equal app (step-pinned-project plain 1)))
        (is (equal app (step-pinned-project plain -1)))
        (is (equal plain (step-pinned-project app -1)))
        (is (equal app (step-pinned-project nil 1)))
        (is (equal plain (step-pinned-project nil -1)))))))

(test scribe-lists-the-pinned-projects-below-the-files
  "The Basket section of Scribe has a Projects subsection, below File
Buffers, of the names of the pinned projects, with the open one marked and
a button that takes each off, which it is told of when they change, and
that is not there when none is pinned."
  (with-temp-tree (root *tree*)
    (with-pins
      (with-project (basket)
        (let* ((start (scribe-basket-start basket))
               (app (tree-path root "app"))
               (plain (tree-path root "plain"))
               (calls 0))
          (watch-basket start (lambda () (incf calls)))
          (is (equal '("Start") (mapcar #'item-name (basket-items start))))
          (pin-project app)
          (pin-project plain)
          (is (= 2 calls))
          (let ((heading (first (basket-items start))))
            (is (equal "Projects" (item-name heading)))
            (is (= 2 (item-count heading)))
            (is (equal '("app" "plain")
                       (mapcar #'item-name (item-children heading))))
            (is (every (lambda (item) (typep item 'project-pin-item))
                       (item-children heading)))
            (is (equal (list :pinned-project app)
                       (item-action (first (item-children heading)))))
            (is (notany #'item-peek (item-children heading)))
            (is (notany #'item-active-p (item-children heading))))
          (set-project-root basket app)
          (is (equal '(t nil)
                     (mapcar #'item-active-p
                             (item-children (first (basket-items start))))))
          (let ((item (first (item-children (first (basket-items start))))))
            (is (equal '(:basket :unpin) (item-operation item :discard)))
            (is (null (item-operation item :stage)))
            (is (equal '(:basket :unpin)
                       (third (first (item-buttons item)))))
            (basket-act start :unpin item))
          (is (equal (list plain) (pinned-projects)))
          (is (= 1 (item-count (first (basket-items start)))))
          (unpin-project plain)
          (is (equal '("Start") (mapcar #'item-name
                                        (basket-items start)))))))))

(test buffers-list-the-pinned-projects-with-or-without-buffers
  "A pinned project has a subsection in the list of buffers with none
open, the open one first and then the pinned ones in the order they were
pinned, and the section of the projects counts them, drawn blue always. A
file under a pinned directory belongs to it though no marker is found."
  (with-temp-tree (root *tree*)
    (with-pins
      (let* ((*buffers* '())
             (*root-markers* '(".git"))
             (basket (make-instance 'buffers-basket))
             (projects (second (basket-members basket)))
             (app (tree-path root "app"))
             (plain (tree-path root "plain"))
             (note nil))
        (is (equal '(0 t) (multiple-value-list (basket-badge projects))))
        (pin-project plain)
        (pin-project app)
        (unwind-protect
             (progn
               (is (equal (list plain app) (project-keys basket)))
               (is (equal '(2 t)
                          (multiple-value-list (basket-badge projects))))
               (is (null (buffer-group-buffers
                          (project-section basket plain))))
               (setf note (register-buffer
                           (make-text-buffer
                            (tree-path root "plain" "note.txt"))))
               (is (equal (list plain app) (project-keys basket)))
               (is (equal (list note)
                          (buffer-group-buffers
                           (project-section basket plain))))
               (is (null (member note
                                 (buffer-group-buffers
                                  (first (basket-members basket)))))))
          (when note (unregister-buffer note)))
        (let ((section (project-section basket plain)))
          (is (equal (list :pinned-project plain)
                     (item-operation section :current)))
          (is (equal '(:basket :unpin) (item-operation section :discard)))
          (basket-act projects :unpin section))
        (is (equal (list app) (project-keys basket)))
        (is (null (item-operation (project-section basket app) :stage)))
        (unpin-project app)
        (is (null (project-keys basket)))
        (is (equal '(0 t) (multiple-value-list (basket-badge projects))))))))
