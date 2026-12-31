(defpackage :yogi/core/extensions-basket
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket
                #:basket-badge
                #:basket-act
                #:basket-items
                #:basket-members
                #:basket-open-p
                #:basket-raising-p
                #:basket-shares-room-p
                #:item
                #:item-action
                #:item-buttons
                #:item-detail
                #:nested-basket
                #:notify-basket)
  (:import-from :yogi/core/extension
                #:disable-extension
                #:enable-extension
                #:extension-core-p
                #:extension-name
                #:extension-names
                #:extension-problem
                #:extension-readme-file
                #:extension-status
                #:extension-title
                #:extension-version
                #:find-extension
                #:install-extension
                #:uninstall-extension
                #:watch-extensions)
  (:export #:extension-item-extension
           #:extension-item
           #:extension-section
           #:extensions-basket)
  (:documentation "The extensions as a basket: each extension as an item, in
sections."))

(in-package :yogi/core/extensions-basket)


;;; Code:

;;; Extensions

(defclass extension-item (item)
  ((extension :initarg :extension :reader extension-item-extension))
  (:documentation "An extension, in a list of them: its title, a line
under it that says what it is or why it is not on, and the buttons that
switch it on or off, fetch it or remove it."))

(defun make-extension-item (extension)
  "Return the item that stands for EXTENSION."
  (make-instance 'extension-item
                 :extension extension
                 :name (or (extension-title extension)
                           (string-capitalize
                            (string-downcase
                             (symbol-name (extension-name extension)))))
                 :path (string-downcase
                        (symbol-name (extension-name extension)))
                 :icon "yogi-extensions-symbolic"))

(defmethod item-action ((item extension-item))
  "Show the readme of the extension, as a page, for it shows what the
extension is and does, or select it when it has none."
  (let ((file (ignore-errors
               (extension-readme-file (extension-item-extension item)))))
    (if file
        (list :read file)
        (list :basket :select))))

(defmethod item-detail ((item extension-item))
  (let* ((extension (extension-item-extension item))
         (version (extension-version extension))
         (text (case (extension-status extension)
                 (:enabled (if (extension-core-p extension)
                               "Comes with yogi"
                               "Installed"))
                 (:disabled "Disabled")
                 (:available "Not switched on yet")
                 (:missing "Not installed")
                 (:failed (or (extension-problem extension) "Failed")))))
    (format nil "~@[~A, ~]~A" version text)))

(defmethod item-buttons ((item extension-item))
  (let* ((extension (extension-item-extension item))
         (status (extension-status extension)))
    (append
     (case status
       (:enabled
        (list (list "media-playback-pause-symbolic" "Disable"
                    (list :basket :disable))))
       (:missing
        (list (list "folder-download-symbolic" "Install"
                    (list :basket :install))))
       (t
        (list (list "media-playback-start-symbolic" "Enable"
                    (list :basket :enable)))))
     (unless (extension-core-p extension)
       (list (list "user-trash-symbolic" "Uninstall"
                   (list :basket :uninstall)))))))

(defclass extension-section (basket)
  ((enabled :initarg :enabled :reader extension-section-enabled-p))
  (:documentation "The extensions that are on, or all of the others, as
one section of the extensions basket."))

(defmethod basket-items ((section extension-section))
  (loop :for name :in (extension-names)
        :for extension := (find-extension name)
        :when (eq (and (eq (extension-status extension) :enabled) t)
                  (and (extension-section-enabled-p section) t))
          :collect (make-extension-item extension)))

(defclass extensions-basket (nested-basket)
  ()
  (:default-initargs
   :title "Extensions"
   :members (list (make-instance 'extension-section :title "Extensions"
                                                    :enabled t)
                  (make-instance 'extension-section :title "Disabled"
                                                    :enabled nil)))
  (:documentation "The extensions of yogi, in two sections: the ones that
are on, and the others, with a button on each to switch it on or off, and
to fetch or remove it unless it comes with yogi. With no extension at
all there is one section, which says so."))

(defmethod basket-shares-room-p ((basket extensions-basket))
  t)

(defmethod basket-raising-p ((basket extensions-basket))
  t)

(defmethod initialize-instance :after ((basket extensions-basket) &key)
  (watch-extensions (lambda ()
                      (dolist (section (basket-members basket))
                        (notify-basket section))
                      (notify-basket basket))))

(defmethod basket-badge ((section extension-section))
  "The number of extensions in the section, which is of the active kind,
and so is drawn blue, for the ones that are on, and gray for the others."
  (values (length (basket-items section))
          (and (extension-section-enabled-p section) t)))

(defmethod basket-open-p ((section extension-section))
  "The extensions that are on are shown; the others are shut until the
user opens them."
  (extension-section-enabled-p section))

(defun act-on-extension (key item)
  "Do what the action KEY, one of :ENABLE, :DISABLE, :INSTALL and
:UNINSTALL, says to the extension that ITEM stands for."
  (when (typep item 'extension-item)
    (let ((name (extension-name (extension-item-extension item))))
      (case key
        (:enable (enable-extension name))
        (:disable (disable-extension name))
        (:install (install-extension name))
        (:uninstall (uninstall-extension name))))))

(defmethod basket-act ((basket extensions-basket) key &rest arguments)
  (act-on-extension key (first arguments)))

(defmethod basket-act ((section extension-section) key &rest arguments)
  (act-on-extension key (first arguments)))
