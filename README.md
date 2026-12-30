# fortedit

A source editor written in Fortran on [FortUI](https://github.com/lazy-fortran/fortui).
It opens files and is driven from the keyboard. A folder argument becomes the
starting directory of Ctrl+O. The same program edits in a window on the desktop
and inside a terminal. Language support, previews and AI agents will come as
extensions through [forthost](https://github.com/lazy-fortran/forthost).

It highlights Markdown and Fortran (free and fixed form).
[DESIGN.md](DESIGN.md) describes the editor and [PLAN.md](PLAN.md) the
delivery order.

## Use

```sh
fed notes.md README.md     # tabs in the window, or in this terminal over ssh
fed -t notes.md            # always in this terminal
fed -g notes.md            # always in the window
```

`fed` edits in the terminal it runs in. When an editor window is open on the
desktop, the files become tabs of it instead, except in an ssh session, also
inside tmux attached over ssh. `fed -g` and "Open with" on the desktop start
the window. Closing the window keeps unsaved changes for the next start.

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
| Ctrl+R (in the window also Alt+Shift+F, Ctrl+Shift+I) | format the Fortran file, or the selected lines |
| Tab, Ctrl+Right (Option+Right on macOS), Esc | accept a line or a word of the suggestion, dismiss it |
| Ctrl+Space (also on macOS) | ask for a suggestion |
| Ctrl+E | suggestions by themselves on or off |
| Ctrl+=, Ctrl+-, Ctrl+0 | text size in the window |
| Ctrl+Q | quit; in the terminal with unsaved changes, press again to discard them |

## Formatting

Free-form Fortran is formatted while you type, by
[fortfmt](https://github.com/lazy-fortran/fortfmt), with the indentation of the
file (4 in a new one) and at most 88 characters in a line.

- The first character of a statement puts its line in its column, whatever
  blanks you typed before it.
- Enter formats the statement before the cursor and indents the new line. A
  statement that cannot end there, such as `call f(a,`, gets its `&`.
- A line that gets too long is broken with `&`, a comment at a blank.
- `end`, `else`, `case` and `contains` move to their place as soon as they are
  typed.
- Suggestions are formatted the same way before they appear.
- Other lines change only with Ctrl+R. Saving formats nothing.

## Suggestions

While you type at the end of a line, `fed` shows in grey how it goes on. Tab
takes it, and typing the same letters keeps it.

- A suggestion is the rest of the line, or of the statement with `&`. On a new
  line at the beginning or the end of a block it is up to eight lines of that
  block, and each Tab takes one.
- It appears 200 ms after the last key, and only if the model gives it a chance
  of at least one in twenty. Of a less likely one only the words at its
  beginning that are nearly certain appear. The status line then changes from
  `AI on` to `AI on Ctrl+Space`, and these keys show all of it.
- In LaTeX, Markdown and plain text, a thought goes on to the end of its sentence
  or phrase, also when another wording is as likely. Formulas go on in whole
  pieces, never within a group. Invented numbers and keys of `\cite` and `\ref`
  stay out.
- In Fortran the model also sees the types, constants and procedure headers the
  file uses from other modules of the project and of its fpm dependencies.
- A Tab within 250 ms after a suggestion appeared on an empty line indents. In
  Fortran it puts the cursor into the column of the next statement.

| Setting | |
|---|---|
| `FED_COMPLETION` | address of the server, by default `http://127.0.0.1:8080/infill`, or `off` |
| `FED_COMPLETION_AUTO=off` | suggestions only on Ctrl+Space, until Ctrl+E |
| `FED_COMPLETION_DELAY` | milliseconds without a key before one appears |

Without a server at the default address the editor shows and asks nothing. It
looks again at a key after ten seconds and on Ctrl+Space.

The suggestions come from a model on a
[llama.cpp](https://github.com/ggml-org/llama.cpp) server,
for example

```sh
llama-server -m Qwen2.5-Coder-14B.Q4_K_M.gguf -c 16384 -b 8192 --port 8080
```

`fed` asks the server which model it has loaded. Models whose marks llama.cpp
knows, such as Qwen2.5-Coder, DeepSeek-Coder and Granite, are asked by
`/infill`, Seed-Coder, Mellum and Codestral with a prompt of their own form.

`-b 8192` matters: the server uses at most three quarters of it for the text
before the cursor. If that is less than `fed` sends (up to 8 kB), the server
reads all of it again at every key.

The text around the cursor goes to that server. The browser version has no
suggestions.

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
