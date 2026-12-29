# The MREPL

A REPL in the dock, in the MREPL tab. It evaluates in the image that yogi
runs in, on a thread of its own, so the window is never held up.

## Using it

| What                  | How                                          |
| --------------------- | -------------------------------------------- |
| Send the input        | `Return`, when it is whole forms             |
| New line, indented    | `Return`, when a list or string is open      |
| Complete              | `Tab`; again to list the names               |
| Earlier lines         | `M-p`; `M-n` goes back                       |
| Stop an evaluation    | `C-c C-c`                                    |
| Start of the input    | `C-a`                                        |
| Copy the selection    | `M-w`, onto the kill ring and the clipboard  |
| Yank                  | `C-y`, the newest kill, or the clipboard     |
| Undo, redo            | `C-/`, `C-?`; for the input                  |

## Editing Lisp

The input is edited as Lisp is in the editor, with the same keys: the
paredit keys that keep parentheses balanced (`(`, `)`, `"`, `BackSpace`,
`C-d`, slurp, barf, wrap, raise and the motions over forms), `C-k` and
`C-M-k` to kill, `C-e`, `C-f` and `C-b` to move. The keys are those that
the `:lisp` keymap gives, so a change there shows here. The colors are
those of the editor, and the parenthesis next to the cursor and the one
that goes with it are marked.

What is above the prompt cannot be changed. `M-p` and `M-n` stop at the
lines that begin with what was typed. The history keeps 500 lines, in
`mrepl-history.sexp` in the state directory.

## The debugger

An error stops the evaluation and lists its restarts and first frames.
The prompt becomes `DEBUG n>`.

| Type   | Does                                  |
| ------ | ------------------------------------- |
| number | takes that restart                    |
| `q`    | gives up the evaluation               |
| `bt`   | lists all the frames                  |

## The thread of the window

Forms run on a worker thread. The toolkit may only be used on the thread
of the window, so wrap such code in `gui`, which runs its body there and
waits for what it gives:

```lisp
(gui (yogi/core/buffer:log-message (yogi/core/buffer:the-messages-buffer)
                                   "hello"))
```

An error in the body comes back as `gui-error`, with the frames it was in.
`gui` is available in the config file too.

## Backends

The engine, `yogi/core/mrepl`, is toolkit free. A backend evaluates the
forms and tells a listener what comes of them. A backend is a class with
`backend-eval`, `backend-interrupt`, `backend-choose-restart` and
`backend-complete`. There are two.

| Backend          | Evaluates in                        |
| ---------------- | ----------------------------------- |
| `local-backend`  | the image yogi runs in              |
| `remote-backend` | another SBCL, through its agent     |

## Another Lisp

`code/agent/agent.lisp` stands alone and needs only SBCL. Loaded in a
Lisp, `(yogi-agent:serve)` listens on the loopback address and prints
`YOGI-AGENT` and the port. A client has to give the token first; it is
`YOGI_AGENT_TOKEN`, or made up and printed after the port.

| Function                      | Does                                  |
| ----------------------------- | ------------------------------------- |
| `spawn-backend`               | starts an SBCL, loads the agent       |
| `spawn-agent`                 | the same, for any number of sessions  |
| `kill-agent`                  | ends a Lisp that was started          |
| `connect-backend host port token` | connects to one that is running   |
| `close-backend`               | ends the session, and a spawned Lisp  |

### In the dock

The menu of the arrow beside **+** in the MREPL tab lists the groups: "yogi
(inferior)", which is this image, and each Lisp that is connected. Choosing
one marks it, and **+** then adds a REPL to it. The same menu has:

| Entry          | Does                                                   |
| -------------- | ------------------------------------------------------ |
| New SBCL       | starts an SBCL in the directory of the active pane     |
| Connect...     | asks for a name, host, port and token, and connects    |

A Lisp has a group of its own in the list, which is shut or opened by a
click on its heading, and each REPL of it is a session of its own, in the
one Lisp. The group is gone, and a Lisp that yogi started is ended, when
the last REPL of it is closed. To connect to one you started, such as
Nyxt, load `code/agent/agent.lisp` in it, run `(yogi-agent:serve)`, and
give the port and the token that it prints.

A spawned Lisp loads its own init files. Output, values, errors and the
debugger come back as the same events as for the local backend, and the
prompt shows the package of the other Lisp. The agent has no `gui`.

The wire is printed data, keywords, strings, integers, NIL, T and lists,
framed by 8 hexadecimal digits of length. It is described in the
documentation string of the package `yogi-agent`.
