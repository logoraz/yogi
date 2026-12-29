# Extensions

An extension is a piece of yogi that can be switched on and off, and is
a system of its own. The ones that come with yogi live in `code/extensions/`,
one directory each, and are core extensions: they can be switched off,
never removed. Extensions written by others, that are not part of yogi,
live in `contrib/` at the top of the repository.

## Where things go

The config directory is the user's. Yogi reads it and never writes to it.

| What                            | Where                                  |
| ------------------------------- | -------------------------------------- |
| `config.lisp`, written by hand  | `~/.config/yogi/`                      |
| Extensions fetched from a repo  | `~/.local/share/yogi/extensions/`      |
| What was switched on or off     | `~/.local/state/yogi/extensions.sexp`  |
| Logs                            | `~/.local/state/yogi/logs/yogi.log`    |
| What can be made again          | `~/.cache/yogi/`                       |

Each place honors its `XDG_*_HOME` variable. The directories are made
when yogi starts, except the config directory.

## Core extensions

The core extensions are on without being asked for. Yogi loads their code
before it reads the config and switches them on after it, so the config
can switch one off, or configure it, with `use-extension` as for any
other:

```lisp
(use-extension :thumbnailer :enabled nil)
```

What the user switches on or off from the window is kept, and goes
before the config.

## Using one

In `config.lisp`:

```lisp
(use-extension :terminal)
(use-extension :notes :repo "https://example.org/notes.git" :ref "v1.0")
(use-extension :mine :path "~/src/mine/" :enabled nil
                     :config (setf (setting :mine-width) 80))
```

| Option     | Means                                                      |
| ---------- | ---------------------------------------------------------- |
| `:enabled` | `nil` to load it and leave it off                          |
| `:repo`    | where to fetch it from, by `install-extension`             |
| `:ref`     | the tag or commit to keep it at                            |
| `:path`    | a directory that holds it; it is never deleted by yogi     |
| `:system`  | its ASDF system, `yogi-NAME` unless it is a core extension |
| `:config`  | forms to run once it is on                                 |

Yogi does not use the network at startup. An extension with a `:repo`
that is not there is `missing` until `install-extension` fetches it.

What the user switches on or off from the window is kept in the state
file and goes before `:enabled`.

## Writing one

An extension needs only a file, `extension.lisp`, in its directory. Yogi
finds it by its name, as Guile finds a module: when the directory has no
`yogi-NAME.asd`, yogi makes a package inferred system for it, rooted in
the directory, and loads `yogi-NAME/extension`. The package of
`extension.lisp` is named `yogi-NAME/extension`, and another file,
`lib/util.lisp`, is `yogi-NAME/lib/util`, which `extension.lisp` can
`:import-from`. An `.asd` of its own, when the extension has one, is used
as it is. The system file that yogi makes is written to the cache.


An extension's picture is `data/icon.svg` or `data/icon.png` in its
directory; for a core extension, that is `code/extensions/NAME/data/`. With
neither, the general symbol is shown; `:icon` also takes the path of a
file. Its readme is the `README.md` in the same directory.

The system, named `yogi-NAME` (core: `yogi/extensions/NAME/extension`),
says what it is:

```lisp
(define-extension :notes
  :title "Notes"
  :version "0.1.0"
  :requires (:markdown)
  :enable (lambda ()
            (define-command :open-notes (frame) "Open the notes." ...)
            (bind-key :frame "C-c n" :open-notes)
            (add-hook *saved-functions* #'note-saved)))
```

Whatever `:enable` defines or binds is taken back when the extension is
switched off, for commands, keys, keymaps, modes, mode hooks, lexers,
token kinds, settings, and functions put on a hook with `add-hook`.
`:disable` is only for what that cannot undo.

## The sidebar

The Extensions view of the sidebar has two sections.

| Section      | Holds                                                    |
| ------------ | -------------------------------------------------------- |
| `Extensions` | the ones that are on                                     |
| `Disabled`   | the others: off, not yet on, `missing` and `failed` ones |

Each row has buttons.

| Button  | On                                  | Does                      |
| ------- | ----------------------------------- | ------------------------- |
| pause   | an extension that is on             | switches it off           |
| play    | one that is off or `failed`         | switches it on            |
| install | one that is `missing`               | fetches it                |
| trash   | one that does not come with yogi    | removes it                |

The line under the name says the version and why an extension is not on.
The sections change when an extension does, whether the change came from
the buttons, a command or the config.

## Commands

| Command                | Does                                         |
| ---------------------- | -------------------------------------------- |
| `list-extensions`      | writes them, with their status, in messages  |
| `enable-extension`     | switches one on, and keeps it on             |
| `disable-extension`    | switches one off, and keeps it off           |
| `install-extension`    | fetches one that is `missing`                |
| `uninstall-extension`  | removes one; core ones are only disabled     |

## Status

| Status      | Means                                                 |
| ----------- | ----------------------------------------------------- |
| `available` | it said what it is, and has not been switched on yet  |
| `enabled`   | it is on                                              |
| `disabled`  | it is off                                             |
| `missing`   | it is to be fetched, and has not been                 |
| `failed`    | it could not be loaded or switched on; see messages   |
