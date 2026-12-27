(defpackage :yogi-user
  (:use :cl)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-key
                #:unbind-key)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/extension
                #:use-extension)
  (:import-from :yogi/core/mrepl
                #:gui)
  (:import-from :yogi/core/undo
                #:add-hook)
  (:import-from :yogi/core/mode
                #:add-mode-hook
                #:buffer-setting
                #:define-mode
                #:mode-setting
                #:set-buffer-mode)
  (:import-from :yogi/workbench/faces
                #:define-theme
                #:use-theme)
  (:import-from :yogi/workbench/fonts
                #:set-font)
  (:documentation "What happens at the start of yogi: the config file of the
user is read, and the lists of places and commands that the address bar offers
are made.

The package the config file of the user is read in, so
that it can use what yogi offers to be configured with, and what the user
defines there stays apart from yogi.

DEFINE-KEY binds keys, DEFINE-COMMAND makes a command that the keys and
the palette can run, SETTING reads or, with SETF, changes a setting,
DEFINE-THEME and USE-THEME choose the colors, and SET-FONT the family
and the size of a font, as (set-font :monospace \"JetBrains Mono\" 12).
USE-EXTENSION uses an extension, and ADD-HOOK puts a function on a list
of hooks. MODE-SETTING sets a setting for the texts of a mode, as
(setf (mode-setting :text :word-wrap) t), BUFFER-SETTING for one text,
DEFINE-MODE makes a mode, ADD-MODE-HOOK adds a function to call after
each change of the texts of one, and SET-BUFFER-MODE chooses the mode of a
text. GUI runs its body on the thread of the window, for what is
evaluated in the MREPL."))
