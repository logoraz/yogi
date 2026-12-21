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
forms and tells a listener what comes of them. The one there is,
`local-backend`, is this image. A backend for a Lisp that is elsewhere,
over slynk, is a class with the same generic functions, and is not there
yet.
