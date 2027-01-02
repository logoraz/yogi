(defpackage :yogi/core/basket
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/files
                #:config-directory
                #:data-directory
                #:home-directory
                #:join-path
                #:normalize-path
                #:parent-directory
                #:trash-directory
                #:entry-directory-p
                #:entry-name
                #:entry-path
                #:list-directory
                #:unreadable-directory)
  (:export #:item
           #:make-item
           #:trash-item
           #:item-name
           #:item-path
           #:item-icon
           #:item-action
           #:item-peek
           #:item-detail
           #:item-count
           #:item-badges
           #:item-tooltip
           #:item-card
           #:basket-current-key
           #:item-buttons
           #:item-operation
           #:item-branch-p
           #:item-children
           #:item-key
           #:item-open-p
           #:item-heading-p
           #:item-active-p
           #:item-badge-active-p
           #:file-item
           #:make-file-item
           #:item-directory-p
           #:command-item
           #:subsection-item
           #:subsection-item-members
           #:make-subsection
           #:make-command-item
           #:basket-item
           #:basket-item-basket
           #:make-basket-item
           #:basket
           #:basket-title
           #:basket-items
           #:basket-shape
           #:basket-fields
           #:basket-actions
           #:basket-editing-p
           #:basket-movable-p
           #:basket-status
           #:basket-status-spans
           #:basket-badge
           #:basket-note
           #:basket-note-heading-p
           #:basket-busy-p
           #:basket-splash
           #:basket-footers
           #:basket-collapsible-p
           #:basket-open-p
           #:basket-editable-p
           #:basket-ejectable-p
           #:basket-refresh
           #:basket-toggled
           #:basket-act
           #:basket-field-value
           #:basket-field-delay
           #:basket-field-enabled-p
           #:composer
           #:make-composer
           #:composer-key
           #:composer-placeholder
           #:composer-main
           #:composer-groups
           #:composer-enabled
           #:basket-composer
           #:basket-item-open-p
           #:basket-set-open
           #:basket-opened
           #:basket-rows
           #:basket-close-all
           #:basket-pending
           #:watch-basket
           #:notify-basket
           #:field
           #:make-field
           #:field-key
           #:field-kind
           #:field-label
           #:field-tooltip
           #:field-placeholder
           #:field-group
           #:field-within
           #:field-enabled-by
           #:field-buttons
           #:row
           #:make-row
           #:row-item
           #:row-depth
           #:row-open-p
           #:nested-basket
           #:places-basket
           #:basket-shares-room-p
           #:basket-raising-p
           #:basket-pinned-count
           #:basket-room-role
           #:basket-members
           #:derived-basket
           #:make-derived-basket
           #:filter-basket
           #:union-basket
           #:map-basket
           #:favorites
           #:bookmarks
           #:drives
           #:bookmarks-file
           #:bookmarks-add
           #:bookmarks-remove
           #:basket-remove
           #:favorites-add
           #:favorites-remove
           #:favorites-member-p
           #:bookmarks-member-p
           #:bookmarks-file-name
           #:save-bookmarks
           #:load-bookmarks
           #:default-baskets
           #:parse-user-dirs
           #:parse-mountinfo
           #:*root-markers*
           #:directory-p
           #:project-root
           #:project-name
           #:path-under-p
           #:base-name)
  (:documentation "What the sidebar lists: places to go to, the files of
a project, what a search found, the open buffers, and whatever a user
adds. None of it knows of a toolkit.

A basket is a titled collection of items. An item is an object with a
name, an icon and an action; it may have children, which give a tree, and
a basket may be an item of another, which nests them. A basket that works
what it holds out of other baskets is a derived one: a filter, a union or
a map. How a basket looks is the business of a UI, which draws it by its
shape: a :LIST of rows, a :TREE of rows with children, or :FIELDS, inputs
over rows. Define a class and a method of BASKET-ITEMS to add a sort of
basket, and a class and a method of ITEM-ACTION to add a sort of item.

An action is a list that says what to do with an item: (:VISIT PATH) goes
to a directory, (:OPEN PATH) edits a file, (:TOGGLE) opens or shuts the
children, (:COMMAND NAME) runs a command, and (:CALL FUNCTION) calls
FUNCTION with the window. Others are for the UI to take, such as the one
that goes to a match in a file.

FAVORITES lists the home directory and the folders of the desktop, and
DRIVES what is mounted where a desktop puts drives. Both are asked
again each time, so they are never out of date. A BOOKMARKS holds what the
user put there. It is saved in the data directory at each change.

What a project is, as far as the editor goes: the directory that holds a
marker of one, a .git directory or an ASDF system file, say, found by
looking at the directory of a file and then at those above it."))

(in-package :yogi/core/basket)

;;; Items

(defclass item ()
  ((name :initarg :name :initform "" :reader item-name
         :documentation "The name to show.")
   (path :initarg :path :initform "/" :reader item-path
         :documentation "The directory or file it stands for.")
   (icon :initarg :icon :initform "folder-symbolic" :reader item-icon
         :documentation "The name of an icon in the icon theme."))
  (:documentation "One thing in a basket: a place, a file, a buffer, a
match. A place is the plain sort."))

(defun make-item (&key (name "") (path "/") (icon "folder-symbolic"))
  "Return the place called NAME, a directory at PATH, shown with ICON."
  (make-instance 'item :name name :path path :icon icon))

(defclass trash-item (item) ()
  (:documentation "The trash, among the favorites: a place that has a
button to empty it."))

(defgeneric item-action (item)
  (:documentation "Return what to do when ITEM is chosen, as a list, the
kind first. See the documentation of the package.")
  (:method ((item item))
    (list :visit (item-path item))))

(defgeneric item-peek (item)
  (:documentation "Return what to do when ITEM is passed over, to look at
it, in the form of an action, or NIL for nothing.")
  (:method ((item item))
    nil))

(defgeneric item-detail (item)
  (:documentation "Return a second line of text to show under the name of
ITEM, or NIL for none.")
  (:method ((item item))
    nil))

(defgeneric item-count (item)
  (:documentation "Return a number to show beside ITEM, or NIL for none.")
  (:method ((item item))
    nil))

(defgeneric item-badges (item)
  (:documentation "Return the badges to show after the name of ITEM, as a
list of (KIND LABEL), KIND being :HEAD, :BRANCH, :REMOTE or :TAG, or NIL
for none.")
  (:method ((item item))
    '()))

(defgeneric item-tooltip (item)
  (:documentation "Return the lines of the popup to show when the pointer
rests on ITEM, as a list of strings, or NIL for the plain one. It may ask
git or the disk, as it is called once the pointer has rested.")
  (:method ((item item))
    nil))

(defgeneric item-card (item)
  (:documentation "Return what a card that opens when the pointer rests on
ITEM says, as a plist, or NIL for an item that has none, and so has its
tooltip. A commit has :AUTHOR, :AGO, :DATE, :SUBJECT, :STATS, a list of
the parts of the line that sums up its changes, and :SHORT. It may ask git
or the disk, as it is called once the pointer has rested.")
  (:method ((item item))
    nil))

(defgeneric item-buttons (item)
  (:documentation "Return the buttons of ITEM, as a list of (ICON TOOLTIP
ACTION GROUP). GROUP is NIL for a button that is always shown, or the
group of a field of the basket that has to be revealed first.")
  (:method ((item item))
    '()))

(defgeneric item-operation (item operation)
  (:documentation "Return the action that does OPERATION, a keyword such
as :STAGE, to ITEM, as a list in the form of ITEM-ACTION, or NIL when
ITEM has no such operation. The keys of the sidebar run it.")
  (:method ((item item) operation)
    (declare (ignore operation))
    nil))

(defgeneric item-branch-p (item)
  (:documentation "True when ITEM may have children, which are asked for
when it is opened, and not before.")
  (:method ((item item))
    nil))

(defgeneric item-children (item)
  (:documentation "Return the children of ITEM, as a list of items.")
  (:method ((item item))
    '()))

(defgeneric item-key (item)
  (:documentation "Return what tells ITEM from the others of its basket
when they are made again, which is how a basket keeps what is open.")
  (:method ((item item))
    (item-path item)))

(defgeneric item-open-p (item)
  (:documentation "True when ITEM starts open, with its children shown,
until the user shuts it.")
  (:method ((item item))
    nil))

(defgeneric item-active-p (item)
  (:documentation "True when ITEM stands for what is in use now, such as
the context that is switched to, which a UI marks.")
  (:method ((item item))
    nil))

(defgeneric item-badge-active-p (item)
  (:documentation "True when the count of ITEM is to be marked as one that
matters, as a UI draws it blue, without ITEM being the one in use.")
  (:method ((item item))
    nil))

(defgeneric item-heading-p (item)
  (:documentation "True when ITEM is a heading over its children: it is
not chosen, and what is under it is always shown.")
  (:method ((item item))
    nil))

(defclass file-item (item)
  ((directory-p :initarg :directory-p :initform nil
                :reader item-directory-p)
   (show-hidden :initarg :show-hidden :initform nil
                :reader file-item-show-hidden)
   (omit :initarg :omit :initform '() :reader file-item-omit
         :documentation "The names of the entries that are left out of
the children, at every depth, whether hidden ones are shown or not."))
  (:documentation "A file or a directory. A directory has the entries in
it as children, which are read when it is opened."))

(defun make-file-item (path &key name directory-p show-hidden omit)
  "Return the file item for PATH, called NAME, or by the last part of
PATH. DIRECTORY-P says it is a directory. OMIT is a list of the names of
entries that are never among the children."
  (make-instance 'file-item :path path
                            :name (or name (base-name path))
                            :directory-p directory-p
                            :show-hidden show-hidden
                            :omit omit))

(defmethod item-action ((item file-item))
  (if (item-directory-p item)
      (list :toggle)
      (list :open (item-path item))))

(defmethod item-branch-p ((item file-item))
  (item-directory-p item))

(defmethod item-children ((item file-item))
  (when (item-directory-p item)
    (handler-case
        (mapcar (lambda (entry)
                  (make-file-item (entry-path entry)
                                  :name (entry-name entry)
                                  :directory-p (entry-directory-p entry)
                                  :show-hidden (file-item-show-hidden item)
                                  :omit (file-item-omit item)))
                (remove-if (lambda (entry)
                             (member (entry-name entry) (file-item-omit item)
                                     :test #'string=))
                           (list-directory
                            (item-path item)
                            :show-hidden (file-item-show-hidden item))))
      (unreadable-directory () '()))))

(defclass subsection-item (item)
  ((members :initarg :members :initform '()
            :reader subsection-item-members)
   (badge-active :initarg :badge-active :initform nil
                 :reader subsection-badge-active-p
                 :documentation "True when the count of the subsection is
marked, as that of what is kept up to date as it changes."))
  (:documentation "A subsection of a basket: a heading, with an arrow, the
number of what is under it, and the items under it, which a click on it
shuts or opens."))

(defun make-subsection (name members &key badge-active)
  "Return the subsection called NAME over the items MEMBERS. With
BADGE-ACTIVE its count is marked."
  (make-instance 'subsection-item :name name :path name :members members
                                  :badge-active badge-active))

(defmethod item-badge-active-p ((item subsection-item))
  (subsection-badge-active-p item))

(defmethod item-action ((item subsection-item))
  (list :toggle))

(defmethod item-count ((item subsection-item))
  (length (subsection-item-members item)))

(defmethod item-branch-p ((item subsection-item))
  t)

(defmethod item-open-p ((item subsection-item))
  t)

(defmethod item-children ((item subsection-item))
  (subsection-item-members item))

(defclass command-item (item)
  ((command :initarg :command :reader command-item-command))
  (:documentation "A way to begin: choosing it runs a command."))

(defun make-command-item (name command)
  "Return the item called NAME that runs COMMAND, a keyword."
  (make-instance 'command-item :name name :command command
                               :path name :icon "yogi-file-symbolic"))

(defmethod item-action ((item command-item))
  (list :command (command-item-command item)))


;;; Baskets

(defclass basket ()
  ((title :initarg :title :initform "" :reader %basket-title)
   (watchers :initform '() :accessor basket-watchers)
   (opened :initform (make-hash-table :test #'equal)
           :accessor basket-opened
           :documentation "What the user opened or shut, by the key of an
item.")
   (editing :initform nil :accessor basket-editing-p
            :documentation "True while the user moves the items about."))
  (:documentation "A titled collection of items."))

(defgeneric basket-movable-p (basket)
  (:documentation "True when the user may move the items of BASKET about.
Most baskets say no.")
  (:method ((basket basket))
    nil))

(defgeneric basket-title (basket)
  (:documentation "Return the heading to show over the items of BASKET.")
  (:method ((basket basket))
    (%basket-title basket)))

(defgeneric basket-items (basket)
  (:documentation "Return the items of BASKET, as a list, in the order to
show them. A basket that works its items out does it each time."))

(defgeneric basket-shape (basket)
  (:documentation "Return how a UI is to draw BASKET: :LIST, :TREE or
:FIELDS, which is a tree under the inputs that BASKET-FIELDS has.")
  (:method ((basket basket))
    :list))

(defgeneric basket-fields (basket)
  (:documentation "Return the inputs of BASKET, as a list of FIELDs.")
  (:method ((basket basket))
    '()))

(defgeneric basket-actions (basket)
  (:documentation "Return the buttons for the header of BASKET, as a
list of (ICON TOOLTIP ACTION).")
  (:method ((basket basket))
    '()))

(defgeneric basket-status (basket)
  (:documentation "Return a line to say under the inputs of BASKET, such
as what a search found, or NIL.")
  (:method ((basket basket))
    nil))

(defgeneric basket-status-spans (basket)
  (:documentation "Return the parts of the line that BASKET-STATUS gives
that a UI colors, as a list of (START END ROLE), the ROLE being :MATCHES
or :FILES.")
  (:method ((basket basket))
    '()))

(defgeneric basket-badge (basket)
  (:documentation "Return, for a section that wears a round count in its
header, how many there are, and as the second value whether the section
is the one that counts, which is drawn in the color of the accent and not
grey. NIL, for no count, is what a basket has by default.")
  (:method ((basket basket))
    nil))

(defgeneric basket-busy-p (basket)
  (:documentation "True while BASKET has work going on that takes time, as
a push does, which its section shows as a line that moves.")
  (:method ((basket basket))
    nil))

(defgeneric basket-note (basket)
  (:documentation "Return what to say when BASKET has no items, such as
No favorites added, or NIL for nothing, which leaves the basket out. A
section of a nested basket that has no items shows it, in capitals, in
place of its title, as the explorer of VS Code does.")
  (:method ((basket basket))
    nil))

(defgeneric basket-note-heading-p (basket)
  (:documentation "True when the note of BASKET, when it has no items, is
shown in place of its title, which is so unless the basket says it is not.")
  (:method ((basket basket))
    t))

(defgeneric basket-splash (basket)
  (:documentation "Return what BASKET says in place of all that it shows,
or NIL when it has nothing of the sort: a list of a text, which may be
all there is, the label of a button and the action of the button. A UI
shows the text with the button under it, and leaves the rest of the
basket out. It is what the source control view of VS Code says to a
directory that has no repository.")
  (:method ((basket basket))
    nil))

(defgeneric basket-footers (basket)
  (:documentation "Return the baskets that go under BASKET, as sections of
their own.")
  (:method ((basket basket))
    '()))

(defgeneric basket-collapsible-p (basket)
  (:documentation "True when the user may shut BASKET, as a section.")
  (:method ((basket basket))
    nil))

(defgeneric basket-open-p (basket)
  (:documentation "True when BASKET, as a collapsible section, starts
open.")
  (:method ((basket basket))
    t))

(defgeneric basket-editable-p (basket)
  (:documentation "True when the user may add items to BASKET and remove
them. Most baskets list what is there, and say no.")
  (:method ((basket basket))
    nil))

(defgeneric basket-ejectable-p (basket)
  (:documentation "True when the places in BASKET are drives that the
user may unmount. Most baskets say no.")
  (:method ((basket basket))
    nil))

(defgeneric basket-shares-room-p (basket)
  (:documentation "True when the members of BASKET, a nested basket, share
the room of the page: the last that is open and has no height of its own
takes what is left, and the shut ones are at the bottom.")
  (:method ((basket basket))
    nil))

(defgeneric basket-raising-p (basket)
  (:documentation "True when the members of BASKET, a nested basket, are
put in order by how they are drawn: those that are open rise and those
that are shut drop, after the first BASKET-PINNED-COUNT.")
  (:method ((basket basket))
    nil))

(defgeneric basket-pinned-count (basket)
  (:documentation "How many members of BASKET, a raising nested basket,
stay on top, shut or not.")
  (:method ((basket basket))
    2))

(defgeneric basket-room-role (basket)
  (:documentation "Say what BASKET, a member of a nested basket that
shares room, is for the sharing of it: :GRAPH for a section that is a
third of the page high while another section is open over it, :DRIVES for
the one that takes the room when no section under it is open, :MAIN for
the one that takes the room whenever it is open, or NIL.")
  (:method ((basket basket))
    nil))

(defgeneric basket-toggled (basket open)
  (:documentation "Called when the user opens BASKET, as a collapsible
section, or shuts it, which OPEN says. The default does nothing.")
  (:method ((basket basket) open)
    (declare (ignore open))
    nil))

(defgeneric basket-refresh (basket)
  (:documentation "Make BASKET work its items out again, and tell those
that watch it. The default only tells them.")
  (:method ((basket basket))
    (notify-basket basket)))

(defgeneric basket-current-key (basket)
  (:documentation "Return the key of the item of BASKET that stands for
where the user is now, as the commit at HEAD, or NIL for none.")
  (:method ((basket basket))
    nil))

(defgeneric basket-act (basket key &rest arguments)
  (:documentation "Do what the action KEY of BASKET means, as an action of
the form (:BASKET KEY . ARGUMENTS) says. The default does nothing.")
  (:method ((basket basket) key &rest arguments)
    (declare (ignore key arguments))
    nil))

(defgeneric basket-pending (basket)
  (:documentation "Return what BASKET waits for the user to finish, as a
UI shows it in the rows, or NIL. A project waits for the name of a file.")
  (:method ((basket basket))
    nil))

(defun watch-basket (basket function)
  "Have FUNCTION, with no arguments, called whenever BASKET changes.
Return BASKET."
  (push function (basket-watchers basket))
  basket)

(defun notify-basket (basket)
  "Tell those who watch BASKET that it changed."
  (dolist (watcher (reverse (basket-watchers basket)))
    (funcall watcher)))


;;; Inputs

(defstruct (field (:copier nil))
  "An input of a basket. KEY names it, and KIND is :TEXT for a line to type
in, :TOGGLE for a button that is on or off, or :REVEAL for a button that
shows the fields of the group GROUP, and :ARROW for one that shows the
group over the first text field. LABEL is the caption of a text field, or
the text of a button, with TOOLTIP, and PLACEHOLDER what an empty line
says. A field in GROUP is hidden until the button of its group is
pressed. A toggle WITHIN a text field is drawn inside it. A field that is
ENABLED-BY the key of a toggle is dim while that is off. BUTTONS, for a
text field, are (ICON TOOLTIP ACTION) beside it."
  (key nil :read-only t)
  (kind :text :read-only t)
  (label nil :read-only t)
  (tooltip nil :read-only t)
  (placeholder nil :read-only t)
  (group nil :read-only t)
  (within nil :read-only t)
  (enabled-by nil :read-only t)
  (buttons '() :read-only t))

(defgeneric basket-field-value (basket key)
  (:documentation "Return the value of the input KEY of BASKET: a string
for a line, true or false for a toggle."))

(defgeneric (setf basket-field-value) (value basket key)
  (:documentation "Set the input KEY of BASKET to VALUE."))

(defgeneric basket-field-delay (basket key)
  (:documentation "Return the milliseconds to wait after the input KEY
changed before BASKET-REFRESH is called, or NIL for not at all.")
  (:method ((basket basket) key)
    (declare (ignore key))
    nil))

(defstruct (composer (:copier nil))
  "A box to write a message in, with a button under it, as the source
control view of VS Code has to commit. KEY names the input that holds the
message, as for a FIELD, and PLACEHOLDER is what it says while empty.
MAIN is the (LABEL ACTION) that the button does, and is its label. GROUPS
are lists of (LABEL ACTION), which are the menu beside the button, with a
separator between the groups. ENABLED is false when the button has nothing
to do, and is then drawn dimmed and does not act."
  (key nil :read-only t)
  (placeholder "" :read-only t)
  (main nil :read-only t)
  (groups '() :read-only t)
  (enabled t :read-only t))

(defgeneric basket-composer (basket)
  (:documentation "Return the COMPOSER that goes over the items of BASKET,
or NIL for none.")
  (:method ((basket basket))
    nil))

(defun basket-field-enabled-p (basket field)
  "True when FIELD of BASKET is on to use: it has no toggle that it needs,
or the toggle is on."
  (let ((key (field-enabled-by field)))
    (or (null key)
        (and (basket-field-value basket key) t))))


;;; What is open

(defun basket-item-open-p (basket item)
  "True when ITEM of BASKET is open: as the user left it, or as the item
starts when the user has not touched it."
  (multiple-value-bind (state found)
      (gethash (item-key item) (basket-opened basket))
    (if found
        (eq state :open)
        (and (item-open-p item) t))))

(defun (setf basket-item-open-p) (open basket item)
  "Open ITEM of BASKET, or shut it, and tell those who watch BASKET."
  (setf (gethash (item-key item) (basket-opened basket))
        (if open :open :shut))
  (notify-basket basket)
  open)

(defun basket-set-open (basket key open)
  "Open the item of BASKET whose key is KEY, or shut it when OPEN is
false, and tell those who watch BASKET."
  (setf (gethash key (basket-opened basket)) (if open :open :shut))
  (notify-basket basket))

(defun basket-close-all (basket)
  "Shut every item of BASKET that is open, and tell those who watch it."
  (clrhash (basket-opened basket))
  (labels ((shut (items)
             (dolist (item items)
               (when (item-branch-p item)
                 (setf (gethash (item-key item) (basket-opened basket))
                       :shut)))))
    (shut (basket-items basket)))
  (notify-basket basket))

(defstruct (row (:copier nil))
  "A line of a tree: the ITEM, how deep it is, DEPTH, with the top at 0,
and whether it is OPEN-P, which is NIL for an item with no children."
  (item nil :read-only t)
  (depth 0 :type (integer 0) :read-only t)
  (open-p nil :read-only t))

(defun basket-rows (basket &optional (items (basket-items basket)))
  "Return the rows of BASKET, in the order they are drawn: what is in an
item that is open comes right after it, one level deeper. The children of
an item are asked for only when it is open."
  (let ((rows '()))
    (labels ((walk (items depth)
               (dolist (item items)
                 (let ((open (and (item-branch-p item)
                                  (basket-item-open-p basket item))))
                   (push (make-row :item item :depth depth :open-p open)
                         rows)
                   (when open
                     (walk (item-children item) (1+ depth)))))))
      (walk items 0))
    (nreverse rows)))


;;; Nested and derived baskets

(defclass basket-item (item)
  ((basket :initarg :basket :reader basket-item-basket))
  (:documentation "A basket that is an item of another. It is a heading
over what the basket holds."))

(defun make-basket-item (basket)
  "Return the item that stands for BASKET in another basket."
  (make-instance 'basket-item :basket basket :name (basket-title basket)
                              :path (basket-title basket)))

(defmethod item-heading-p ((item basket-item))
  t)

(defmethod item-branch-p ((item basket-item))
  t)

(defmethod item-open-p ((item basket-item))
  t)

(defmethod item-children ((item basket-item))
  (basket-items (basket-item-basket item)))

(defmethod item-action ((item basket-item))
  (list :toggle))

(defclass nested-basket (basket)
  ((members :initarg :members :initform '() :accessor basket-members
            :documentation "The baskets it is made of, in order."))
  (:documentation "Baskets under one title, drawn one under another, each
with its own. It tells those who watch it when a member changes."))

(defclass places-basket (nested-basket) ()
  (:documentation "The sections of the view of the places: the first two,
the favorites and the drives, stay on top, shut or not. Of the others the
open ones come first, in their order, and the shut ones go to the bottom,
in theirs, so that a section that is opened raises, and one that is shut
drops."))

(defmethod basket-raising-p ((basket places-basket))
  t)

(defmethod basket-shares-room-p ((basket places-basket))
  t)

(defmethod basket-pinned-count ((basket places-basket))
  "Only the first section stays on top, shut or not: QUICK ACCESS."
  1)

(defmethod initialize-instance :after ((basket nested-basket) &key)
  (dolist (member (basket-members basket))
    (watch-basket member (lambda () (notify-basket basket)))))

(defmethod basket-items ((basket nested-basket))
  (mapcar #'make-basket-item (basket-members basket)))

(defclass derived-basket (basket)
  ((sources :initarg :sources :initform '() :reader basket-sources
            :documentation "The baskets it is worked out from.")
   (function :initarg :function :reader derived-function
             :documentation "A function of the lists of items of the
sources, one list for each, which returns the items."))
  (:documentation "A basket that is worked out of others each time it is
asked, and that tells those who watch it when one of them changes."))

(defmethod initialize-instance :after ((basket derived-basket) &key)
  (dolist (source (basket-sources basket))
    (watch-basket source (lambda () (notify-basket basket)))))

(defmethod basket-items ((basket derived-basket))
  (funcall (derived-function basket)
           (mapcar #'basket-items (basket-sources basket))))

(defun make-derived-basket (title sources function)
  "Return a basket called TITLE whose items are what FUNCTION returns when
it is called with the lists of items of SOURCES, a list of baskets."
  (make-instance 'derived-basket :title title :sources sources
                                 :function function))

(defun filter-basket (title source predicate)
  "Return a basket called TITLE of the items of SOURCE that PREDICATE, a
function of an item, is true of."
  (make-derived-basket title (list source)
                       (lambda (lists)
                         (remove-if-not predicate (first lists)))))

(defun union-basket (title &rest sources)
  "Return a basket called TITLE of the items of all of SOURCES, one after
the other, with a place once, as told by its path."
  (make-derived-basket title sources
                       (lambda (lists)
                         (remove-duplicates (apply #'append lists)
                                            :key #'item-path
                                            :test #'string=
                                            :from-end t))))

(defun map-basket (title source function)
  "Return a basket called TITLE of what FUNCTION, a function of an item,
returns for each item of SOURCE."
  (make-derived-basket title (list source)
                       (lambda (lists)
                         (mapcar function (first lists)))))


(defun directory-exists-p (path)
  "True when PATH names a directory, or a link to one."
  (let ((stat (ignore-errors (psx:stat path))))
    (and stat (psx:s-isdir (psx:stat-mode stat)))))

(defun base-name (path)
  "Return the last part of PATH, or / for the root."
  (let ((slash (position #\/ path :from-end t)))
    (if (and slash (< (1+ slash) (length path)))
        (subseq path (1+ slash))
        path)))

(defun read-text (file)
  "Return the text of FILE, or NIL when it cannot be read."
  (ignore-errors
   (with-open-file (in (sb-ext:parse-native-namestring file)
                       :external-format :utf-8)
     (with-output-to-string (out)
       (loop :for line := (read-line in nil)
             :while line
             :do (write-line line out))))))



;;; Favorites

(defclass favorites (basket) ()
  (:default-initargs :title "Favorites")
  (:documentation "The home directory, the folders of the desktop and the
trash, once there is one."))

(defparameter *user-folders*
  '(("XDG_DESKTOP_DIR" "Desktop" "user-desktop-symbolic")
    ("XDG_DOCUMENTS_DIR" "Documents" "folder-documents-symbolic")
    ("XDG_DOWNLOAD_DIR" "Downloads" "folder-download-symbolic")
    ("XDG_MUSIC_DIR" "Music" "folder-music-symbolic")
    ("XDG_PICTURES_DIR" "Pictures" "folder-pictures-symbolic")
    ("XDG_VIDEOS_DIR" "Videos" "folder-videos-symbolic"))
  "The folders of the desktop that are listed, as the name the desktop
gives each in user-dirs.dirs, the name it has unless set otherwise, and
its icon.")

(defun parse-user-dirs (text home)
  "Return what TEXT, the content of a user-dirs.dirs file, sets, as a list
of (NAME . PATH) pairs. A $HOME at the start of a value stands for HOME."
  (let ((pairs '()))
    (with-input-from-string (in text)
      (loop :for line := (read-line in nil)
            :while line
            :do (let* ((line (string-trim '(#\space #\tab) line))
                       (equals (position #\= line)))
                  (when (and equals (char/= (char line 0) #\#))
                    (let ((value (string-trim "\"" (subseq line (1+ equals))))
                          (prefix "$HOME"))
                      (push (cons (subseq line 0 equals)
                                  (if (eql 0 (search prefix value))
                                      (concatenate 'string home
                                                   (subseq value
                                                           (length prefix)))
                                      value))
                            pairs))))))
    (nreverse pairs)))

(defun user-dirs ()
  "Return the folders of the desktop that the user has set, as (NAME .
PATH) pairs, or NIL when there is no user-dirs.dirs file."
  (let ((text (read-text (join-path (parent-directory (config-directory))
                                    "user-dirs.dirs"))))
    (and text (parse-user-dirs text (home-directory)))))

(defmethod item-buttons ((item trash-item))
  (let ((empty-p (null (ignore-errors
                        (list-directory (item-path item)
                                        :show-hidden t)))))
    (list (list (if empty-p
                    "user-trash-symbolic"
                    "user-trash-full-symbolic")
                "Empty Trash"
                (list :command :empty-trash)))))

(define-setting :favorites-order '()
  :type 'list
  :documentation "The paths of the favorites in the order the user put
them in, which the places not in it follow.")

(define-setting :favorites-added '()
  :type 'list
  :documentation "The paths of the directories the user put among the
favorites, besides the places that are there by default.")

(define-setting :favorites-hidden '()
  :type 'list
  :documentation "The paths of the places that are among the favorites by
default, which the user took off.")

(define-setting :drives-order '()
  :type 'list
  :documentation "The paths of the drives in the order the user put them
in, which the drives not in it follow.")

(defparameter *places-actions*
  '(("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
    ("yogi-more-symbolic" "More Actions..."
     (:menu (("Edit Order" (:basket :edit))
             ("Done Editing" (:basket :done))
             ("Reset Layout" (:basket :reset))))))
  "The buttons in the header of a basket of places: to list them again,
and a menu to move them about, or put them back in their order.")

(defparameter *bookmarks-actions*
  '(("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
    ("yogi-more-symbolic" "More Actions..."
     (:menu (("Edit Order" (:basket :edit))
             ("Done Editing" (:basket :done))))))
  "The buttons in the header of the bookmarks and the drives, which have no
order to go back to: to list them again, and a menu to move them about.")

(defgeneric basket-remove (basket path)
  (:documentation "Take the place at PATH out of BASKET, a basket that the
user may remove items from, as BASKET-EDITABLE-P says. Most baskets have
nothing to take out.")
  (:method ((basket basket) path)
    (declare (ignore path))
    nil))

(defun apply-order (items order)
  "Return ITEMS, a list, with those whose path is in ORDER, a list of paths,
first and in that order, and the others after them as they were."
  (flet ((place (item)
           (position (item-path item) order :test #'string=)))
    (append (stable-sort (remove-if-not #'place (copy-list items)) #'<
                         :key #'place)
            (remove-if #'place items))))

(defun move-in-list (items item delta)
  "Return the list ITEMS with ITEM moved DELTA places, as far as the list
goes."
  (let* ((from (position item items))
         (to (and from (max 0 (min (1- (length items)) (+ from delta))))))
    (if (and from (/= from to))
        (let ((rest (remove item items)))
          (append (subseq rest 0 to) (list item) (nthcdr to rest)))
        items)))

(defun places-act (basket key arguments move reset)
  "Do the action KEY of BASKET, a basket of places, whose ARGUMENTS start
with the item it is for. :REFRESH lists the places again, :EDIT and :DONE
start and end moving the items about, :MOVE-UP and :MOVE-DOWN move the item
by calling MOVE with BASKET, the item and which way, and :RESET calls RESET
with BASKET, which puts them back in order."
  (case key
    (:refresh (basket-refresh basket))
    (:edit (setf (basket-editing-p basket) t)
     (notify-basket basket))
    (:done (setf (basket-editing-p basket) nil)
     (notify-basket basket))
    (:move-up (when (first arguments)
                (funcall move basket (first arguments) -1)
                (notify-basket basket)))
    (:move-down (when (first arguments)
                  (funcall move basket (first arguments) 1)
                  (notify-basket basket)))
    (:reset (when reset
              (funcall reset basket)
              (notify-basket basket)))))

(defun move-place (setting basket item delta)
  "Remember, as the order of SETTING, the items of BASKET with ITEM moved
DELTA places."
  (let* ((items (basket-items basket))
         (paths (mapcar #'item-path items))
         (path (item-path item)))
    (when (member path paths :test #'string=)
      (setf (setting setting)
            (move-in-list paths (find path paths :test #'string=) delta)))))

(defmethod basket-movable-p ((basket favorites))
  t)

(defmethod basket-actions ((basket favorites))
  *places-actions*)

(defmethod basket-act ((basket favorites) key &rest arguments)
  (places-act basket key arguments
              (lambda (basket item delta)
                (move-place :favorites-order basket item delta))
              (lambda (basket)
                (declare (ignore basket))
                (setf (setting :favorites-order) '()
                      (setting :favorites-added) '()
                      (setting :favorites-hidden) '()))))

(defmethod basket-note ((basket favorites))
  "No favorites added")

(defun favorite-default-items ()
  "Return the items of the places that are among the favorites by default:
the home directory, the folders of the user that exist, and the trash, in
that order."
  (let* ((home (home-directory))
         (set (user-dirs))
         (items (list (make-item :name "Home" :path home
                                 :icon "user-home-symbolic"))))
    (loop :for (key name icon) :in *user-folders*
          :for set-path := (cdr (assoc key set :test #'string=))
          :for path := (normalize-path (or set-path (join-path home name)))
          :when (and (string/= path home) (directory-exists-p path))
            :do (push (make-item :name (base-name path) :path path :icon icon)
                      items))
    (let ((trash (join-path (trash-directory) "files")))
      (when (directory-exists-p trash)
        (push (make-instance 'trash-item :name "Trash" :path trash
                                         :icon "user-trash-symbolic")
              items)))
    (nreverse items)))

(defun path-in-p (path paths)
  "True when PATH is one of PATHS, whichever way each is written."
  (let ((path (normalize-path path)))
    (and (member path paths :key #'normalize-path :test #'string=) t)))

(defun favorites-added-items ()
  "Return the items of the directories the user added to the favorites,
that still exist."
  (loop :for path :in (setting :favorites-added)
        :when (directory-exists-p path)
          :collect (make-item :name (base-name path) :path path)))

(defmethod basket-items ((basket favorites))
  (let* ((hidden (setting :favorites-hidden))
         (shown (remove-if (lambda (item)
                             (path-in-p (item-path item) hidden))
                           (favorite-default-items)))
         (added (remove-if (lambda (item)
                             (find (normalize-path (item-path item)) shown
                                   :key (lambda (shown)
                                          (normalize-path
                                           (item-path shown)))
                                   :test #'string=))
                           (favorites-added-items))))
    (apply-order (append shown added) (setting :favorites-order))))

(defun favorites-member-p (favorites path)
  "True when the directory PATH is among the favorites."
  (and (find (normalize-path path) (basket-items favorites)
             :key (lambda (item) (normalize-path (item-path item)))
             :test #'string=)
       t))

(defun favorites-add (favorites path)
  "Put the directory PATH among FAVORITES: a place that is there by
default comes back when it was taken off, and any other is added at the
end. Do nothing when PATH is not a directory, or is there. Return
FAVORITES."
  (let ((path (normalize-path path)))
    (cond ((not (directory-exists-p path)))
          ((favorites-member-p favorites path))
          ((find path (favorite-default-items)
                 :key (lambda (item) (normalize-path (item-path item)))
                 :test #'string=)
           (setf (setting :favorites-hidden)
                 (remove path (setting :favorites-hidden)
                         :key #'normalize-path :test #'string=)))
          (t
           (setf (setting :favorites-added)
                 (append (setting :favorites-added) (list path)))))
    (notify-basket favorites))
  favorites)

(defun favorites-remove (favorites path)
  "Take the directory PATH off FAVORITES: a place that is there by default
is hidden, and one the user added is forgotten. Return FAVORITES."
  (let ((path (normalize-path path)))
    (cond ((not (favorites-member-p favorites path)))
          ((path-in-p path (mapcar #'item-path (favorite-default-items)))
           (setf (setting :favorites-hidden)
                 (append (setting :favorites-hidden) (list path))))
          (t
           (setf (setting :favorites-added)
                 (remove path (setting :favorites-added)
                         :key #'normalize-path :test #'string=))))
    (notify-basket favorites))
  favorites)

(defmethod basket-badge ((basket favorites))
  "The count of the favorites, in the accent color only while the user has
added a directory of their own: the default places do not change."
  (values (length (basket-items basket))
          (and (some (lambda (item)
                       (path-in-p (item-path item)
                                  (setting :favorites-added)))
                     (basket-items basket))
               t)))

(defmethod basket-editable-p ((basket favorites))
  t)

(defmethod basket-remove ((basket favorites) path)
  (favorites-remove basket path))

;;; Drives

(defclass drives (basket)
  ((source :initarg :source :reader drives-source
           :documentation "The file that lists what is mounted."))
  (:default-initargs :title "Drives"
                     :source "/proc/self/mountinfo")
  (:documentation "What is mounted where a desktop puts drives."))

(defparameter *drive-places* '("/run/media/" "/media/" "/mnt/")
  "The directories that drives are mounted under, which is where udiskie
and the desktops put them.")

(defun unescape-mount (text)
  "Return TEXT with the octal escapes the kernel writes, such as \\040 for
a space, turned back into characters."
  (with-output-to-string (out)
    (loop :with i := 0
          :while (< i (length text))
          :do (let ((c (char text i)))
                (if (and (char= c #\\)
                         (<= (+ i 4) (length text))
                         (every (lambda (d) (digit-char-p d 8))
                                (subseq text (1+ i) (+ i 4))))
                    (progn (write-char
                            (code-char (parse-integer text :start (1+ i)
                                                           :end (+ i 4)
                                                           :radix 8))
                            out)
                           (incf i 4))
                    (progn (write-char c out)
                           (incf i)))))))

(defun parse-mountinfo (text)
  "Return the places that TEXT, in the form of /proc/self/mountinfo, says
are mounted and are under a place for drives, in the order listed."
  (let ((places '()))
    (with-input-from-string (in text)
      (loop :for line := (read-line in nil)
            :while line
            :do (let* ((fields (loop :with start := 0
                                     :for end := (position #\space line
                                                           :start start)
                                     :collect (subseq line start end)
                                     :while end
                                     :do (setf start (1+ end))))
                       (place (and (> (length fields) 4)
                                   (unescape-mount (nth 4 fields)))))
                  (when (and place
                             (some (lambda (prefix)
                                     (and (> (length place) (length prefix))
                                          (string= prefix place
                                                   :end2 (length prefix))))
                                   *drive-places*))
                    (pushnew place places :test #'string=)))))
    (nreverse places)))

(defmethod basket-room-role ((basket drives))
  :drives)

(defmethod basket-ejectable-p ((basket drives))
  t)

(defmethod basket-movable-p ((basket drives))
  t)

(defmethod basket-actions ((basket drives))
  *bookmarks-actions*)

(defmethod basket-act ((basket drives) key &rest arguments)
  (places-act basket key arguments
              (lambda (basket item delta)
                (move-place :drives-order basket item delta))
              (lambda (basket)
                (declare (ignore basket))
                nil)))

(defmethod basket-note ((basket drives))
  "Drives")

(defmethod basket-items ((basket drives))
  (apply-order
   (mapcar (lambda (place)
             (make-item :name (base-name place) :path place
                        :icon "drive-removable-media-symbolic"))
           (parse-mountinfo (or (read-text (drives-source basket)) "")))
   (setting :drives-order)))


;;; Bookmarks

(defclass bookmarks (basket)
  ((file :initarg :file :initform nil :reader bookmarks-file
         :documentation "Where the items are saved, or NIL to keep them
in memory only.")
   (items :initform '() :accessor bookmarks-items))
  (:default-initargs :title "Bookmarks")
  (:documentation "The places the user keeps. The items are saved each
time one is added or removed."))

(defmethod basket-items ((basket bookmarks))
  (copy-list (bookmarks-items basket)))

(defmethod basket-note ((basket bookmarks))
  "Bookmarks")

(defmethod basket-editable-p ((basket bookmarks))
  t)

(defmethod basket-movable-p ((basket bookmarks))
  t)

(defmethod basket-actions ((basket bookmarks))
  *bookmarks-actions*)

(defmethod basket-act ((basket bookmarks) key &rest arguments)
  (places-act basket key arguments
              (lambda (bookmarks item delta)
                (setf (bookmarks-items bookmarks)
                      (move-in-list (bookmarks-items bookmarks)
                                    (find (item-path item)
                                          (bookmarks-items bookmarks)
                                          :key #'item-path :test #'string=)
                                    delta))
                (save-bookmarks bookmarks))
              nil))

(defun bookmarks-file-name ()
  "Return the name of the file that holds the bookmarks."
  (concatenate 'string (data-directory) "/bookmarks.sexp"))

(defun bookmarks-member-p (bookmarks path)
  "True when PATH, a directory or a file, is on BOOKMARKS."
  (let ((path (normalize-path path)))
    (and (find path (bookmarks-items bookmarks)
               :key #'item-path :test #'string=)
         t)))

(defun save-bookmarks (bookmarks)
  "Write the items of BOOKMARKS to its file, making the directory if need be.
The old file stays whole until the new one is complete. Nothing is done
for a bookmarks basket with no file. Return BOOKMARKS."
  (let ((file (bookmarks-file bookmarks)))
    (when file
      (let ((part (concatenate 'string file ".part")))
        (ensure-directories-exist (sb-ext:parse-native-namestring file))
        (with-open-file (out (sb-ext:parse-native-namestring part)
                             :direction :output :if-exists :supersede
                             :external-format :utf-8)
          (with-standard-io-syntax
            (setf *print-readably* nil)
            (format out "(:yogi-bookmarks~% :version 1~% :items~% (")
            (loop :for first := t :then nil
                  :for item :in (bookmarks-items bookmarks)
                  :do (unless first
                        (format out "~%  "))
                      (format out "(:name ~S :path ~S)"
                              (item-name item) (item-path item)))
            (format out "))~%")))
        (psx:rename part file))))
  bookmarks)

(defclass bookmark-file-item (item) ()
  (:documentation "A bookmark of a file, which is opened when it is
chosen."))

(defmethod item-action ((item bookmark-file-item))
  (list :open (item-path item)))

(defun plain-file-p (path)
  "True when PATH names something that exists and is not a directory."
  (and (not (directory-exists-p path))
       (probe-file (sb-ext:parse-native-namestring path))
       t))

(defun make-bookmarks-item (name path)
  "Return the item for a bookmark of PATH called NAME: a directory, or a
file, which is opened when it is chosen."
  (if (plain-file-p path)
      (make-instance 'bookmark-file-item :name name :path path
                                         :icon "text-x-generic-symbolic")
      (make-item :name name :path path :icon "folder-symbolic")))

(defun bookmarks-add (bookmarks path &optional name)
  "Put PATH, a directory or a file, on BOOKMARKS, unless it is there, and
save the bookmarks. The item is called NAME, or by the last part of PATH.
Return the item."
  (let ((path (normalize-path path)))
    (or (find path (bookmarks-items bookmarks)
              :key #'item-path :test #'string=)
        (let ((item (make-bookmarks-item (or name (base-name path)) path)))
          (setf (bookmarks-items bookmarks)
                (append (bookmarks-items bookmarks) (list item)))
          (save-bookmarks bookmarks)
          item))))

(defun bookmarks-remove (bookmarks path)
  "Take the directory PATH off BOOKMARKS, if it is there, and save them.
Return BOOKMARKS."
  (let ((path (normalize-path path)))
    (when (bookmarks-member-p bookmarks path)
      (setf (bookmarks-items bookmarks)
            (remove path (bookmarks-items bookmarks)
                    :key #'item-path :test #'string=))
      (save-bookmarks bookmarks)))
  bookmarks)

(defmethod basket-remove ((basket bookmarks) path)
  (bookmarks-remove basket path))

(defun read-bookmarks-items (data)
  "Return the items that DATA, as read from a file, describes. Signal an
error if it describes none."
  (unless (and (consp data)
               (member (first data) '(:yogi-bookmarks :yogi-shelf))
               (eql (getf (rest data) :version) 1))
    (error "Not a bookmarks file."))
  (mapcar (lambda (plist)
            (let ((name (getf plist :name))
                  (path (getf plist :path)))
              (check-type name string)
              (check-type path string)
              (make-bookmarks-item name path)))
          (getf (rest data) :items)))

(defun read-bookmarks-file (file)
  "Return the items that FILE holds, or NIL when FILE is missing or does
not hold bookmarks."
  (ignore-errors
   (with-open-file (in (sb-ext:parse-native-namestring file)
                       :external-format :utf-8
                       :if-does-not-exist nil)
     (when in
       (read-bookmarks-items
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (read in))))))))

(defun load-bookmarks (file)
  "Return a bookmarks basket that keeps its items in FILE and holds what
FILE holds. A file that is missing, or holds no bookmarks, gives a basket
with no items, so a bad file never keeps yogi from starting. When FILE
is missing, the items come from shelf.sexp beside it, where they were
kept before the basket was called bookmarks."
  (let ((bookmarks (make-instance 'bookmarks :file file)))
    (setf (bookmarks-items bookmarks)
          (or (read-bookmarks-file file)
              (read-bookmarks-file
               (sb-ext:native-namestring
                (merge-pathnames
                 "shelf.sexp" (sb-ext:parse-native-namestring file))))
              '()))
    bookmarks))

(defun default-baskets ()
  "Return the baskets a window starts with, in the order to show them."
  (list (make-instance 'favorites)
        (make-instance 'drives)
        (load-bookmarks (bookmarks-file-name))))

;;; Project

(defparameter *root-markers*
  '(".git" ".hg" "*.asd" "guix.scm" "Cargo.toml" "package.json"
    "pyproject.toml" "Makefile")
  "What marks a directory as the root of a project: names of files in
it, a name with a * standing for any run of characters. The first marker
that is found for a directory, going up, makes it the root.")

(defun marker-found-p (directory marker)
  "True when DIRECTORY holds something called MARKER, which may be a
pattern with a * in it."
  (if (find #\* marker)
      (let ((suffix (subseq marker (1+ (position #\* marker)))))
        (handler-case
            (some (lambda (entry)
                    (let ((name (entry-name entry)))
                      (and (>= (length name) (length suffix))
                           (string= suffix name
                                    :start2 (- (length name)
                                               (length suffix))))))
                  (list-directory directory :show-hidden t))
          (unreadable-directory () nil)))
      (and (probe-file (sb-ext:parse-native-namestring
                        (join-path directory marker)))
           t)))

(defun directory-p (path)
  "True when PATH names a directory, or a link to one."
  (let ((stat (ignore-errors (psx:stat path))))
    (and stat (psx:s-isdir (psx:stat-mode stat)) t)))

(defun project-root (path)
  "Return the root of the project that PATH, a file or a directory, is
in: the nearest directory, PATH included when it is one, that holds one
of the *ROOT-MARKERS*. Return NIL when there is none."
  (loop :for directory := (let ((path (normalize-path path)))
                            (if (directory-p path)
                                path
                                (parent-directory path)))
          :then (parent-directory directory)
        :while (and directory (string/= directory "/"))
        :when (some (lambda (marker) (marker-found-p directory marker))
                    *root-markers*)
          :return directory))

(defun project-name (root)
  "Return the name to show for the project at ROOT: its last part."
  (let* ((trimmed (string-right-trim "/" root))
         (slash (position #\/ trimmed :from-end t)))
    (cond ((zerop (length trimmed)) "/")
          (slash (subseq trimmed (1+ slash)))
          (t trimmed))))

(defun path-under-p (path root)
  "True when PATH is ROOT or is somewhere inside it."
  (let ((root (string-right-trim "/" root)))
    (or (string= path root)
        (and (> (length path) (length root))
             (string= root path :end2 (length root))
             (char= #\/ (char path (length root)))))))


