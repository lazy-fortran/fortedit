# fortedit delivery plan

[DESIGN.md](DESIGN.md) describes the editor. Each milestone below lands with
headless tests and a check on the desktop and in a terminal, and the browser
joins once the cell grid exists there.

## First version (0.1.0)

- [x] `fed` command: terminal or window as DESIGN.md's launching table says,
      files handed to the running window as tabs, the window detached from the
      terminal.
- [x] Lines of UTF-8 with undo and redo, files saved byte for byte (LF, CRLF,
      final newline) through a temporary file.
- [x] Code view on `canvas_cells` with line numbers, wrapping at the window
      width, cursor, selection, mouse, wheel.
- [x] Markdown highlighting by a line lexer in Fortran, with states for fenced
      code, front matter, math blocks and HTML comments.
- [x] Tabs, find, go to line, open with path completion, save as, unsaved
      buffers kept when the window closes, Markdown list continuation.
- [x] Desktop entry on Linux and an application on macOS for Open With.
- [x] Browser build at edit.sloppy.at with files in local storage, the phone
      keyboard through FortUI, touch scrolling and buttons on the status line.

Evidence: `fo test` (buffer edits against a string reference, round trips,
Markdown classes, launch decisions, editing commands), interactive runs in tmux
and on an X server, and the browser build in Chromium and WebKit with iPhone
and iPad emulation.

## M0: buffer and code view

- [ ] Rope with snapshots, line index and UTF-8 positions.
- [ ] Code view on `canvas_cells`: scrolling, cursor, selection, line numbers.
- [ ] Insert, delete, undo and redo, open and save one file.
- [ ] Files larger than memory mapped and loaded by chunk.

Acceptance: a generated file of one million lines scrolls at the display's
refresh rate, a 1 GB file opens and edits without blocking the keyboard,
and random edit sequences give the same text as a plain array reference
after every step.

## M1: workbench

- [ ] Tabs, splits, file tree, command palette, fuzzy file search. Commands,
      key maps and the palette use FortUI's command registry (FortUI U2),
      not a registry of fortedit's own.
- [ ] Multiple cursors, find and replace, parallel project search, with
      UTF-8 search and case folding from fortstd.
- [ ] TOML settings and key maps. Launching, hand-over of files to the
      running window, desktop entry, macOS application and session restore
      move to FortUI's application shell (FortUI U4), and
      `fortedit_launch` and `fortedit_sys` keep only what is editor-specific.

Acceptance: the startup, latency, memory and project search targets of
DESIGN.md pass as timed tests, and fortedit edits its own source for a week without loss of text.

## M2: syntax and language servers

Depends on child processes in FortUI
([fortui#182](https://github.com/lazy-fortran/fortui/issues/182)).

- [ ] tree-sitter loaded at run time, incremental highlighting and folding.
- [ ] LSP client: diagnostics, completion, hover, definition, references,
      rename, code actions, formatting.
- [ ] Language extensions from
      [forthost-extensions](https://github.com/lazy-fortran/forthost-extensions)
      E1, loaded through forthost H2.

Acceptance: for each language a test project shows highlighting, a diagnostic
and go-to-definition against the real server.

## M3: extensions and preview

Depends on forthost H2.

- [ ] forthost's extension host in fortedit.
- [ ] Preview extension for Markdown, Typst and LaTeX with scroll sync. The
      extension sends page runs with source anchors, and fortedit shows them
      read-only in FortUI's `page_view` (FortUI U5). Editing in the page is
      fortoffice's WYSIWYM kind.
- [ ] Modal editing extension.

Acceptance: an extension that crashes leaves the editor and its buffers intact,
and the preview follows the cursor in both directions.

## M4: AI agents

Depends on forthost H1 and H3.

- [ ] forthost's ACP client and agent panel.
- [ ] forthost's MCP server with buffers, selections, diagnostics and symbols.
- [ ] Diff review per hunk, applied as one undo step, agents in worktrees.
- [ ] Inline edit and next-edit prediction against a configured endpoint.

Acceptance: an external agent changes several files, and every change reaches
the files only through the review.

## M5: shared core and terminal panel

- [ ] Terminal panel with FortUI's `terminal` widget.
- [ ] FortShell code cells on the fortedit library.

## M6: every platform

Depends on the cell grid in the browser
([fortui#180](https://github.com/lazy-fortran/fortui/issues/180)), input
method composition
([fortui#181](https://github.com/lazy-fortran/fortui/issues/181)), and desktop
windows on Wayland, macOS and Windows in FortUI's window layer (fortwin) and
GPU layer (fortgfx).

- [ ] Browser build.
- [ ] Wayland, macOS and Windows desktop builds.

Acceptance: the same source builds and passes the M0 to M3 tests on Linux,
macOS and Windows, and the M0 and M1 tests in the browser.
