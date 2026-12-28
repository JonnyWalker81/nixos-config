# rex-picker

One key opens a list of every pane on every machine Rex is connected to. Type to
narrow it, then press Return to go there.

| Type | Finds |
| --- | --- |
| `12` | Pane number 12 |
| `prod migr` | Panes with those words in the title, session, tab, machine, program or folder |
| `connection refused` | Panes with those words in their text, with the matching line shown |
| `nvnix` | Panes whose title fits loosely |

Results come in that order. A pane keeps its number until it closes.

| Key | Does |
| --- | --- |
| Up, Down, Ctrl-P, Ctrl-N, Ctrl-K, Ctrl-J | Move by one row |
| Page Up, Page Down | Move by ten rows |
| Shift-Up, Shift-Down | Scroll the preview |
| Ctrl-W, Ctrl-U | Delete a word, or everything typed |
| Escape | Go back to the pane you came from |

## Install

`default.nix` builds the program and `share/rex-picker/rexpicker.lua`. Put the Lua
file next to Rex's `init.lua` and add:

```lua
require("rexpicker").setup{ bin = "/absolute/path/to/rex-picker", key = "alt+g" }
```

Then run `rex config reload`. The Rex app needs Remote Control turned on.

## How it works

- `rex-picker open` puts the picker in a floating layer. If the focused session is
  on another machine, the layer opens over a session on this one.
- The list opens from a cache and updates while you use it. A machine that does not
  answer is left out, and the line under the prompt names it.
- The newest 512 KiB of each terminal's text is searched. It is cached in
  `$TMPDIR/rex-picker-UID`, which only your account can read. The cache stays there
  after the picker closes, so it can hold secrets that were on a screen.
- `rex-picker list QUERY` prints the matches instead, which also shows why a machine
  is missing.

## Work on it

With Go, `rex` and `jq` on the PATH, `make test` runs everything. `test/run.sh`
presses keys in a real picker on isolated Rex servers, and never touches the Rex you
are using. After a change to `go.mod`, set `vendorHash` in `default.nix` to the hash
that the failed build prints.
