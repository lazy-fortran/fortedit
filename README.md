# fortedit

A source editor written in Fortran on [FortUI](https://github.com/lazy-fortran/fortui).
It opens files and is driven from the keyboard. A folder argument becomes the
starting directory of Ctrl+O. The same program edits in a window on the desktop
and inside a terminal. Language support, previews and AI agents will come as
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
| Ctrl+PageDown, Ctrl+PageUp, Ctrl+Tab, Ctrl+Shift+Tab | next, previous tab (Ctrl also on macOS) |
| Alt+1..9 (Cmd+1..9 on macOS) | n-th tab |
| Ctrl+F, Ctrl+G | find (Enter next, Shift+Enter previous), go to line |
| Ctrl+Z, Ctrl+Y or Ctrl+Shift+Z | undo, redo |
| Ctrl+X, Ctrl+C, Ctrl+V | cut, copy, paste (the whole line without a selection) |
| Ctrl+A, Ctrl+L, Ctrl+D | select all, line, word |
| Ctrl+Shift+K | delete line |
| Tab, Esc | accept or dismiss the suggestion |
| Ctrl+Space (also on macOS) | ask for a suggestion |
| Ctrl+=, Ctrl+-, Ctrl+0 | text size in the window |
| Ctrl+Q | quit; in the terminal with unsaved changes, press again to discard them |

## Suggestions

While you type at the end of a line, `fed` shows in grey how it may go on. Tab
inserts it, and typing the same letters keeps it. The suggestions come from a
model on a [llama.cpp](https://github.com/ggml-org/llama.cpp) server that
offers `/infill`, for example

```sh
llama-server -m Qwen3-Coder-30B-A3B-Instruct-UD-Q4_K_XL.gguf -c 32768 -b 8192 --port 8080
```

`-b 8192` matters: the server uses at most three quarters of it for the text
before the cursor. If that is less than `fed` sends (up to 16 kB), the server
reads all of it again at every key.

`FED_COMPLETION` is the address of the server, by default
`http://127.0.0.1:8080/infill`, or `off`. The text around the cursor goes to
that server. The browser version has no suggestions.

## Build and install

```sh
make            # needs gfortran and fpm
make test
make install    # ~/.local/bin/fed, desktop entry or ~/Applications/fortedit.app
```

On Linux the window needs X11 or XWayland (libxcb, loaded at run time) and
draws with Vulkan, or on the CPU without it. On macOS it uses a native window.
The terminal needs nothing.

## Browser

[edit.sloppy.at](https://edit.sloppy.at/) runs the same editor in a browser,
also on phones and tablets: tap the text for the keyboard, drag to scroll,
and use the Save, Undo, Redo and Find buttons on the status line. Files live in
the browser's local storage.

```sh
FORTUI_PATH=../fortui web/build.sh   # needs lfortran with its wasm runtime and emcc
deploy/deploy.sh                     # publishes build/web
```

fortedit is MIT licensed ([LICENSE](LICENSE)).
