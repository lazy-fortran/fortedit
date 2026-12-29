# fortedit design

fortedit is a source editor for opening a file or a project folder. It aims at
the speed of Sublime Text, the breadth of VS Code through extensions, and the
reach of Vim, because one Fortran program runs in a desktop window, in a
terminal over ssh and in the browser. It is built on
[FortUI](https://github.com/lazy-fortran/fortui) and shares its editor core with
[FortShell](https://github.com/lazy-fortran/fortshell), a notebook shell on FortUI. Extensions, proposals and
AI agents come from the shared library
[forthost](https://github.com/lazy-fortran/forthost).

## Targets

| Quantity | Target |
|---|---|
| Cold start to first drawn frame | under 100 ms |
| Key press to changed pixels | within one frame at the display's refresh rate |
| Memory with one small file open | under 50 MB |
| File of 1 GB | opens, scrolls and edits without blocking the keyboard |
| Search in a project of 100 000 files | parallel, first hits within 200 ms |

Each target becomes a timed test once its milestone in [PLAN.md](PLAN.md)
lands.

## Principles

1. **Keyboard first.** Every action is a command with a stable id such as
   `edit.duplicate_line`. Key bindings, menus, the command palette and
   extensions all invoke commands by id. Multiple cursors are part of the core.
   Modal editing in the style of Vim or Helix is an extension.
2. **A file or a folder, nothing more.** No project file, no account, no
   telemetry. The session, including unsaved buffers, is restored at start.
3. **Small core.** The core contains the text buffer, the code view, files,
   commands, key maps and a language server client. Every language, theme
   beyond the defaults and preview is an extension in
   [forthost-extensions](https://github.com/lazy-fortran/forthost-extensions),
   loaded by forthost's extension host.
4. **One program on every host.** FortUI's desktop, terminal and browser
   backends realise the same editor. The terminal is a full host, not a fallback.
   The browser cannot start child processes, so it edits and highlights but has
   no language servers or process extensions.
5. **AI agents are guests.** fortedit runs no model service of its own. An agent
   connects through an open protocol, and its edits are proposals that the user
   accepts or rejects before they reach a file.

## Components

```
fortedit (library and application)
  buffer     rope of UTF-8 chunks, line index, immutable snapshots
  edit       cursors, selections, transactions, undo tree
  view       code view on a FortUI cell grid: gutter, folding, minimap
  commands   key maps, palette, fuzzy matching on FortUI's command registry
  syntax     incremental parsing and highlighting
  lsp        language server client
  workbench  file tree, tabs, splits, panels, terminal panel
  fed        command: terminal or window, on FortUI's application shell

forthost (shared with FortShell)
  kind interface, proposals, extension host, ACP client, MCP server

forthost-extensions (one directory per extension)
  fortran  python  julia  c-cpp  rust  go  tex  markdown  typst ...
  preview  modal  agents  themes
```

### Buffer

A rope is a balanced tree whose leaves hold chunks of UTF-8 text of a few
kilobytes. Each node stores a summary of its subtree: bytes, code points, line
breaks and the width of its longest line. Position lookups and edits then cost
$O(\log n)$ for $n$ bytes. Nodes are never changed in place, so a new version of
the text shares all untouched nodes with the previous one. Highlighting,
language servers, search and agents read such a snapshot on worker threads while
the user keeps typing. Files larger than memory are mapped and loaded by chunk.

### Code view

The code view draws a FortUI cell grid (`canvas_cells`) of monospace character
cells, which already renders on the GPU and in terminals. Only visible rows are
built. Selections, cursors, diagnostics and search hits are colours and
attributes of cells. Proportional fonts and ligatures are not in the first
version. They come later through FortUI's text runs (FortUI U3).

### Launching

`fed FILE...` decides where to edit:

| Situation | Result |
|---|---|
| Terminal on the desktop | Tabs in the running window, or a new window detached from the terminal |
| ssh session, also inside tmux attached over ssh | Edits in the terminal |
| No display | Edits in the terminal |
| No terminal ("Open with" on the desktop) | The window |
| `-g`/`--gui` or `-t`/`--tty` | As requested |

A tmux server started on the desktop keeps the desktop's `DISPLAY` in its
panes, so `fed` asks tmux whether the client attached last came over ssh
(`SSH_CONNECTION` in the session environment) or without a display. The window
listens on a named pipe per user and display, through which a later `fed` hands
over its files.

### Commands and keys

The default key map follows the conventions shared by Sublime Text and VS Code,
with Cmd for Ctrl on macOS. Planned for M1: Ctrl+P opens files, Ctrl+Shift+P
runs commands, Ctrl+D adds the next match to the selection, and key maps are
TOML files that bind key chords to command ids, later files overriding earlier
ones in this order: defaults, extensions, user, project. The first version
binds its keys in code (README.md).

### Syntax

Highlighting, folding and indentation come from tree-sitter grammars and
queries. tree-sitter parses incrementally after each edit, and grammars exist
for every language the extensions cover. The tree-sitter runtime and the
compiled grammars are C libraries loaded at run time with `dlopen`, so a
build without them still starts. Files without a grammar are shown without colours.

### Language servers

The core speaks the Language Server Protocol (LSP), JSON-RPC over the standard
input and output of a child process, with one process per server and project.
It shows diagnostics, completion, hover, go-to-definition, references, rename,
code actions and formatting. A language extension names its server and its
start command.

### Extensions

| Kind | Contents | Mechanism |
|---|---|---|
| Declarative | Grammars, queries, themes, snippets, key maps, language server and formatter commands | TOML and data files, no code |
| Process | Previews, linters, agents, project tools | Child process speaking JSON-RPC over standard input and output, in any language. A crash ends the extension, not the editor. |
| Built in | Code on the typing path, such as modal editing | Fortran module kept in `forthost-extensions` and compiled into the application. No stable binary interface is promised. |

forthost's extension host runs them. A process extension declares commands and
key bindings, receives buffer snapshots and changes as LSP does, proposes edits
and fills panels with text, images or FortUI canvas content.

### Preview

The preview extension renders the current Markdown, Typst or LaTeX buffer into
pages and keeps the page and the source scrolled to the same place through a map
from source lines to page positions. It calls a typesetting engine such as
`typst` as a child process.

### AI agents

| Feature | Mechanism |
|---|---|
| External agents (Claude Code, Codex, Gemini CLI and others) | forthost's client of the Agent Client Protocol (ACP), JSON-RPC between editor and agent process |
| Editor context for agents | forthost's MCP server (Model Context Protocol) exposing open buffers, selections, diagnostics and symbols |
| Agent edits | A multi-file diff, accepted or rejected per hunk and applied as one undo step. Agents may work in a separate git worktree. |
| Agent overview | A panel listing running agents with their plans, diffs and test runs |
| Suggestions at the cursor | Built in (`fortedit_complete`, with the modules a Fortran file uses from `fortedit_context`), because they belong to the typing path: HTTP to a model endpoint the user configures, local by default |
| Inline edit and next-edit prediction | Extension using the same endpoint |

None of these needs more from the core than snapshots, proposals and diff
review, which serve human edits as well.

### Sharing with FortShell

FortUI owns generic text editing such as input method composition and the cell
grid. forthost owns extensions, proposals and agents. The fortedit library owns
the buffer, syntax, language client and code view. FortShell, a notebook shell on FortUI, uses that library for
its code cells. Both use FortUI's `terminal` widget for terminal panels.

## Platform dependencies

| Need | Owner | State |
|---|---|---|
| Cell grid in the browser, bold and italic faces on pixel hosts | FortUI | open, [fortui#180](https://github.com/lazy-fortran/fortui/issues/180) |
| Input method composition in text fields and focused canvases | FortUI | open, [fortui#181](https://github.com/lazy-fortran/fortui/issues/181) |
| Child processes with pipes for servers, extensions and agents | FortUI | open, [fortui#182](https://github.com/lazy-fortran/fortui/issues/182) |
| Desktop windows on Wayland, macOS and Windows | FortUI's window layer (fortwin) and GPU layer (fortgfx) | open (Linux X11 works) |
| Terminal panel | FortUI `terminal` widget | works on Linux, macOS and Windows |

## Out of scope

Accounts, cloud sync, telemetry, a bundled model service, a project file
format, and an extension marketplace in the core.
