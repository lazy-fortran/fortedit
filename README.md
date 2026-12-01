# fortedit

A source editor written in Fortran on [FortUI](https://github.com/lazy-fortran/fortui).
It opens a file or a project folder and is driven from the keyboard. The same
program edits in a window on the desktop and inside a terminal. The core knows
text, files and commands. Language support, previews and AI agents come as
extensions through [forthost](https://github.com/lazy-fortran/forthost).

The first version edits Markdown and plain text with highlighting.
[DESIGN.md](DESIGN.md) describes the editor and [PLAN.md](PLAN.md) the
delivery order.

## Use

```sh
fed notes.md README.md     # tabs in the window, or in this terminal over ssh
fed -t notes.md            # always in this terminal
fed -g notes.md            # always in the window
```

In a terminal on the desktop, `fed` opens the files as tabs of the running
window, or starts one. In an ssh session, also inside tmux attached over ssh,
and without a display, it edits in the terminal. "Open with" on the desktop
opens the window. Closing the window keeps unsaved changes for the next start.

| Keys (Cmd for Ctrl on macOS) | |
|---|---|
| Ctrl+S, Ctrl+Shift+S | save, save as |
| Ctrl+O, Ctrl+N, Ctrl+W | open (Tab completes paths), new tab, close tab |
| Ctrl+PageDown, Ctrl+PageUp, Alt+1..9 | next, previous, n-th tab |
| Ctrl+F, Ctrl+G | find (Enter next, Shift+Enter previous), go to line |
| Ctrl+Z, Ctrl+Y | undo, redo |
| Ctrl+X, Ctrl+C, Ctrl+V | cut, copy, paste (the whole line without a selection) |
| Ctrl+A, Ctrl+L, Ctrl+D | select all, line, word |
| Ctrl+Shift+K | delete line |
| Ctrl+= , Ctrl+-, Ctrl+0 | text size in the window |
| Ctrl+Q | quit |

## Build and install

```sh
make            # needs gfortran and fpm
make test
make install    # ~/.local/bin/fed, desktop entry or ~/Applications/fortedit.app
```

At run time the window needs X11 (libxcb, opened at run time) and draws with
Vulkan or on the CPU, or the native macOS window. The terminal needs nothing.

fortedit is MIT licensed ([LICENSE](LICENSE)).
