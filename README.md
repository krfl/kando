# Kando

A keyboard-first Kanban board that runs right in your terminal.

![A screenshot of Kando](screenshot.png)

## Why Kando?

Your board is plain text. Cards are Markdown files with TOML frontmatter, columns are directories, and the whole thing lives in a `.kando/` folder you can commit alongside your code. No server, no browser, no account. Just files you can grep, diff, and pipe to whatever you want. On top of that, Kando gives you vim-style navigation, real kanban mechanics (WIP limits, cycle-time metrics, staleness policies), and a scriptable CLI.

## Requirements

- A terminal with UTF-8 support
- Optional: install a [Nerd Font](https://www.nerdfonts.com/) and run with `--nerd-font` for fancier glyphs
- Git (optional, for team sync feature)
- SSH agent running (optional, for git sync over SSH)

## Getting Started

```sh
# Install from crates.io
cargo install kando-tui

# Or install from source
cargo install --path .

# Create a new board in your project folder
kando init

# Open the board
kando
```

The help panel opens automatically on first launch. Press `?` to reopen it at any time. It has two pages: a keybinding reference and a concepts overview. You can also have Kando handle syncing your board to git. See the section on [Team Collaboration](#team-collaboration) for more details.

## The Board

Your board consists of **columns** (like Backlog, In Progress, Done) that contain **cards** (individual tasks). Each card is stored as a plain Markdown file on your computer, so you can always view or edit them outside of Kando if needed.

### What You Can Do With Cards

| Feature | Description |
|---------|-------------|
| **Title & Description** | Every card has a title and a body for notes (Markdown supported) |
| **Tags** | Categorize cards with tags like `bug`, `feature`, `urgent` |
| **Assignees** | Assign cards to team members by name |
| **Priority** | Set priority level (low, normal, high, urgent). Cards auto-sort by priority |
| **Due Dates** | Set a due date on a card. Overdue cards get a visual warning |
| **Blockers** | Mark a card as blocked with an optional reason explaining what's preventing progress |
| **Age Tracking** | See how long a card has been sitting around |

### Navigating the Board

You don't need a mouse.

- `h` / `l` - Move between columns
- `j` / `k` - Move between cards
- `H` / `L` - Move the selected card left or right
- `Enter` - Open card details
- `Tab` / `Shift+Tab` - Cycle through cards across all columns
- `/` - Fuzzy search (supports `!neg` and `@user`)
- `n` / `N` - Jump to next / previous search match
- `f` - Open filter menu
- `s` - Sort current column
- `z` - Compact view: fold every card to one row
- `m` - Show board metrics
- `r` - Reload board from disk
- `u` - Undo last delete
- `.` - Repeat last action
- `|` - Pipe selected card to an external command
- `?` - Show keybinding reference
- `q` - Quit
- `Esc` - Clear any active filters

### Compact View

Press `z` to fold every card to a single row. Useful when a column has grown
long enough that you care more about which cards are there than what is on them.

![Kando in compact view](screenshot_compact.png)

### Minor Modes

Kando uses "minor modes" (inspired by the Helix text editor) to keep commands discoverable without memorizing dozens of keybindings:

**Press `Space` to see available card actions:**
- `n` - Create a new card (shows template picker when templates exist)
- `d` - Delete the selected card
- `e` - Edit card in your text editor ($EDITOR)
- `t` - Edit tags
- `a` - Edit assignees
- `p` - Change priority
- `m` - Move card to a specific column
- `b` - Block (prompts for optional reason) / unblock
- `x` - Archive card
- `u` - Undo last delete

**Press `g` to jump quickly:**
- `1`-`9` - Jump to column 1-9
- `g` - Jump to first card in column
- `e` - Jump to last card in column
- `b` - Jump to Backlog
- `d` - Jump to Done

**Press `c` to manage columns:**
- `h` - Toggle focused column hidden
- `s` - Show or hide hidden columns
- `r` - Rename focused column
- `a` - Add a new column
- `d` - Delete focused column
- `w` - Set WIP limit
- `m` - Enter column move sub-mode
  - `h`/`l` to shift
  - `g`/`e` for first/last
  - `1`-`9` for position

**Press `t` to manage templates:**
- `n` - Create a new template (opens in $EDITOR)
- `e` - Edit an existing template
- `d` - Delete a template
- `r` - Rename a template
- `a` - Create a new card from a template

### Repeat Last Action

Press `.` to repeat the last mutation. The status bar shows what `.` will do (e.g. `. priority: urgent`).

**Supported actions:**

| Action | Hint | Behavior |
|--------|------|----------|
| Move card left/right | `move ->` / `move <-` | Moves selected card one column |
| Move to column | `move -> Done` | Moves selected card to the stored column |
| Set priority | `priority: high` | Applies stored priority to selected card |
| Set tags | `tags: bug, ui` | Overwrites tags on selected card |
| Set assignees | `assignees: alice` | Overwrites assignees on selected card |
| Set due date | `due: 2026-03-15` | Sets or clears due date on selected card |
| Toggle blocked | `block` / `unblock` | Sets or clears blocked status (with reason) |
| Archive | `archive` | Moves selected card to archive column |
| Delete card | `delete` | Opens confirmation prompt before deleting |
| Pipe command | `pipe: echo hi` | Re-runs stored command on selected card |
| Sort column | `sort: priority` | Re-sorts focused column by stored key |
| Remove column | `remove col` | Opens confirmation prompt before removing |
| Move column | `col ->` / `col <-` | Shifts focused column one position |
| Hide/show column | `hide col` / `show col` | Toggles column visibility |
| Set WIP limit | `wip: 3` / `wip: none` | Sets or clears WIP limit on focused column |

The hint is color-coded by risk: destructive actions (delete, remove column) appear in bold yellow, all others use the default foreground color. Destructive actions always require confirmation. Pressing `.` opens the prompt, and you have to hit `y` to go through with it.

### Searching and Filtering

**Press `/` to search (fuzzy, supports !neg and @user)**
- `n` - Jump to next
- `N` - Jump to previous

**Press `f` to filter the board**
- `t` - Filter by tag
- `a` - Filter by assignee
- `s` - Filter by staleness
- `d` - Filter by overdue
- `Esc` - Clear filters

Filters can be combined. For example, you can filter to show only cards tagged `bug` assigned to `alice`.

### Card Details

Press `Enter` on a card to see its full content in a detail pane. From there:
- `j`/`k` - Scroll through long card content
- `Tab`/`Shift+Tab` - Browse other cards without leaving the detail view
- `e` - Edit in your external editor
- `|` - Pipe card to an external command
- `Esc` or `q` - Close detail view

## Piping
Kando can pipe any card's raw file to a shell command, so the board composes with the rest of your terminal: clipboard utilities, APIs, AI agents, issue trackers, your own scripts. Piping is read-only, so the card is never modified.

### Environment variables
Every pipe command also receives the following environment variables so
scripts can access structured card metadata without parsing frontmatter:

| Variable | Description | Example value |
|---|---|---|
| `KANDO_CARD_ID` | Card identifier | `42` |
| `KANDO_CARD_TITLE` | Card title | `Add login page` |
| `KANDO_CARD_TAGS` | Comma-separated tags | `frontend,auth` |
| `KANDO_CARD_ASSIGNEES` | Comma-separated assignees | `alice` |
| `KANDO_CARD_PRIORITY` | Priority level (`low`, `normal`, `high`, `urgent`) | `high` |
| `KANDO_CARD_COLUMN` | Display name of the card's column | `In Progress` |
| `KANDO_CARD_DUE` | Due date (`YYYY-MM-DD`) | `2026-04-01` |
| `KANDO_CARD_BLOCKED` | Blocker reason | `waiting on API review` |

Tags, assignees, column, due, and blocked values are empty strings when unset.

## Team Collaboration

Kando can sync your board with a git repository, so a team can share one board:

```sh
# Start a shared board on the branch "kando", or join the one that is there
kando init --git kando

# Manually sync with remote
kando sync

# Check sync status
kando sync-status
```

If you already have a local board in `.kando/`, the same `kando init --git` shares it with its cards. It refuses when the branch already holds a board, so it never replaces somebody else's. For now a machine keeps one shared board for each git remote.

How it works:
- A shared board is not kept in your working tree. Kando keeps it in a "shadow clone" of your git repo in a hidden directory, on a branch of its own, and puts a small `.kando.toml` file in your project that says which branch. Commit that file so others can join. Set `KANDO_CACHE_DIR` to an absolute path to keep the clone somewhere else.
- Kando stops waiting for a remote that does not answer. See [When the remote does not answer](#when-the-remote-does-not-answer).
- **TUI:** Changes are committed and pushed automatically as you work. No manual sync needed.
- **CLI:** A command that changes the board pulls first and pushes afterwards. `kando sync` does both on its own.
- When offline, changes are saved locally and synced when you're back online
- Each team member can work on the same board, and changes merge automatically
- Two people who each add a card before syncing get the same id. The card that reaches the remote first keeps it, and a number that has synced never changes. The other one gets the next free id when it syncs, and Kando tells you the new id. A command that names the old id in that same sync stops without changing anything, so it cannot land on the other person's card. Ids you wrote down elsewhere, in a card's text or a script, still point at the old number.

### Boards that synced the Kando 1.x way

Kando 1.x could also sync a board that stayed in `.kando/` in the working tree, with `sync_branch` set in its `config.toml`. That setup is no longer synced. Such a board still opens and works on your machine, and Kando tells you to run:

```sh
kando migrate
```

This syncs the board one last time the old way, so nothing from either side is lost, and then moves it to the setup described above. If that last sync runs into a conflict, nothing is moved. A copy of the folder as it was is left in `.kando-before-migrate/`. Delete it once you have seen that nothing is missing.

### A board in a shared folder

A local board in a folder that several people open over the network, on a NAS for example, can work, but it is not something Kando is tested on. Sharing through git is the tested way.

Whether it works depends on file locks. Kando locks the board for each change, so that two people changing it at the same moment take turns. Some network folders cannot lock files. Kando still works there and tells you so. You get a warning on the command line, a note in the status bar when the board opens and a line in `kando doctor`. When two changes happen at the same moment, one of them can then be lost. Some network folders say they lock files but only do so on your own machine, and Kando cannot tell.

A folder that a service like Dropbox or iCloud copies between machines is a different thing. Every machine has its own copy there, nothing is locked between them, and two changes at once end up as conflict copies. Do not share a board that way.

### When the remote does not answer

A connection can die without telling anyone, for example while a laptop sleeps. Kando does not wait forever for a remote that says nothing. How long it waits depends on who is waiting:

| Who is waiting | By default | With `KANDO_NETWORK_TIMEOUT=20` |
|---|---|---|
| You, for a command such as `kando sync` that you ran at a terminal | 30 seconds | 60 seconds |
| The TUI when it starts or pulls, or a command with no terminal (cron, CI) | 10 seconds | 20 seconds |
| You, for the push after a change in the TUI | 3 seconds | 6 seconds |

`KANDO_NETWORK_TIMEOUT` is the middle number, in seconds. The other two are always three times and three tenths of it, so to give the push in the TUI 9 seconds you set it to 30. Set it to `0` and Kando waits as long as it takes, everywhere. Anything that is not a number from 0 to 86400, like `30s`, stops Kando with an error.

A pull or a push has to finish within that time, because git says nothing until it is done. So a remote that is slow but alive can run into the limit too. If Kando keeps giving up on a remote that works, raise the number. The first clone of a board can take as long as it needs. Kando only gives up on it when nothing has arrived for that long.

At a terminal the wait is longer because git or ssh may be asking you for a passphrase. Kando cannot see that prompt, so the time you take to type counts as waiting. A change in the TUI gets less because the screen stands still until the push is done.

Nothing is lost when Kando gives up. Your changes are saved and committed on your machine. The TUI leaves the remote alone for a minute and then tries again by itself. From the command line they go out with the next change or with `kando sync`. The number in a "gave up" message is the wait from your row in the table, not the value of the variable.

## Board Policies

Kando can enforce a few rules about pace and capacity. All thresholds are configurable, and setting one to `0` turns it off.

### WIP Limits

Set a maximum number of cards per column. When a column is at capacity, Kando warns you before letting more cards in.

```sh
kando config wip in-progress 3
```

### Staleness Warnings

Cards that go untouched for a configurable number of days get a visual indicator.

```sh
kando config stale-days 14
```

### Auto-Close

Kando can move cards that nobody has touched for a long time to a target column, typically Archive. This is off on a new board, so a card stays where you put it. Turn it on by setting a number of days. Setting it to `0` turns it off again.

```sh
kando config auto-close-days 60
kando config auto-close-target archive
```

### Auto-Archive

Completed cards can be automatically archived after a set number of days so the Done column doesn't grow forever.

```sh
kando config archive-after-days 7
```

## Command Line Interface

You can manage cards from the command line too, which is what you want for scripts and automation.

If your board uses git sync, each command pulls before it runs and pushes what it changed. Run `kando sync` if a push did not get through.

```sh
# Add a card
kando add "Fix login bug" -t bug,auth -p high -a alice

# Add a card to a specific column
kando add "Review PR" -c in-progress

# Add a card from a template
kando add "Login crash" --template bug

# List all cards (filter with --column, --tag)
kando list

# Show a card's raw file
kando show 3

# Move a card
kando move 3 done

# Edit a card's metadata
kando edit 3 --priority high --tag-add backend --assignee-add alice

# Delete a card (soft-delete, recoverable from trash)
kando delete 3

# Pull and push now
kando sync
```

### Column management
```sh
kando col list
kando col add "Code Review"
kando col rename "in-progress" "Doing"
kando col move "Doing" 2
kando col hide backlog
```

### Templates
Templates save retyping the same fields for cards you create often, like bugs, features, or chores. They are stored as `.md` files with TOML frontmatter in `.kando/templates/` and can set priority, tags, assignees, blocked status, due date offset, and body content.

```sh
kando template list              # list all templates
kando template add "Bug Report"  # create and open in $EDITOR
kando template edit bug-report   # edit an existing template
kando template remove bug-report # delete a template
```

When creating a card with `--template`, the template's fields are applied first. Explicit CLI flags (`--priority`, `--due`) override the template values, while `--tags` and `--assignee` are merged with the template's values.

### Archive and trash
```sh
kando archive list
kando archive search "login"
kando archive restore 7 in-progress
kando trash                  # list trashed cards
kando trash restore 5
kando trash purge            # permanently delete trash
```

### Metrics and activity
```sh
kando metrics                # cycle time, throughput, WIP, per-stage time
kando metrics --weeks 8
kando log                    # human-readable activity feed
kando log -f                 # live-tail new activity (like tail -f)
kando log --stream           # raw JSONL stream (for scripts)
kando tags                   # list all tags with counts
```

### Configuration
```sh
kando config show
kando config wip in-progress 3
kando config stale-days 14
kando config auto-close-days 60
kando config auto-close-target archive
kando config archive-after-days 7
kando config trash-purge-days 30
kando config nerd-font on
```

### Diagnostics

If something feels off, `kando doctor` takes a look at your board and tells you what's wrong. It checks that your `.kando/` directory exists and is readable, that `config.toml` parses correctly, that every column has a matching directory on disk and that all your cards loaded without errors. It also checks whether the board can be locked. If you have git sync enabled, it goes further: verifying you're in a git repo, that a remote is configured and reachable, that your SSH agent has keys loaded (for SSH remotes), and that the shadow clone is in place. Each check gets a pass/fail with a suggested fix when something is broken.

```sh
kando doctor
```

`kando doctor` exits non-zero when a check fails, so you can run it from CI or a git hook.

### Hooks

Kando can run your own scripts whenever something happens on the board. Place executable scripts in `.kando/hooks/` named `post-<event>`, and Kando will fire them automatically after each action.

**Supported events:** `create`, `move`, `delete`, `archive`, `restore`, `auto-close`, `edit`, `priority`, `tags`, `assignees`, `blocker`, `due`, `col-add`, `col-remove`, `col-rename`, `col-move`

**Managing hooks:**

```sh
kando hooks add post-create      # create a hook and open in $EDITOR
kando hooks edit post-create     # edit an existing hook in $EDITOR
kando hooks remove post-create   # delete a hook
kando hooks list                 # list all hooks and their status
```

**Example: announce new cards with `say` on macOS**

```sh
kando hooks add post-create
```

Then in the editor that opens, write:

```sh
#!/bin/sh
say "New card: $KANDO_CARD_TITLE"
```

Now every time a card is created (TUI or CLI), your Mac reads the title aloud.

**Environment variables passed to hooks:**

| Variable | Description |
|----------|-------------|
| `KANDO_EVENT` | The event name (e.g. `create`, `move`) |
| `KANDO_CARD_ID` | Card identifier |
| `KANDO_CARD_TITLE` | Card title |
| `KANDO_CARD_DUE` | Due date (`YYYY-MM-DD`, empty if unset) |
| `KANDO_CARD_BLOCKED` | Blocker reason (empty if unset) |
| `KANDO_BOARD_DIR` | Absolute path to the project root |
| `KANDO_FROM`, `KANDO_TO`, etc. | Extra context depending on the event |

Hooks run in background threads so they never block the TUI. The first line of stdout (or stderr) is shown as a notification in the status bar. Results are logged to `.kando/hooks.log`.

### JSON Output

All commands produce human-readable output by default. For scripting and automation, pass the global `--json` flag to get structured JSON instead:

```sh
kando --json list
kando --json tags
kando --json col list
kando --json show 001
kando --json metrics
kando --json config show
kando --json doctor
kando --json log
kando --json add "New card" -t bug
kando --json move 001 done
kando --json template list
```

Mutation commands return result objects (e.g. `{"id", "title", "column"}`). Read commands return arrays or objects. `--json` is ignored by commands that don't produce data output (`init`, `sync`).

### CSV Output

`kando list` and `kando metrics` can print CSV for a spreadsheet. Fields that contain commas or quotes are escaped the way RFC 4180 says. `--csv` cannot be combined with `--json`, so pick one.

```sh
kando list --csv
kando metrics --csv
```

From there you can pipe it into other tools or save it to a file:

```sh
kando list --csv | cut -d, -f1,5    # just IDs and titles
kando metrics --csv > report.csv     # export to spreadsheet
```

`kando list` covers every column, the archive too. Its last CSV column is `completed`. It holds the day a card was finished, counted in UTC. It is empty for a card that is not done. `kando list --column archive --csv` gives you the archived cards alone.

The other commands print JSON with `--json` when a script needs their output.

### Dates and times

Kando stores every time in UTC, so a board reads the same on every machine. `--json` and `--csv` print those UTC times as they are.

What you read on screen is in the time zone of your machine. That goes for the board, the card details and the plain output of commands like `kando trash` and `kando archive list`. "Today" is your day too: a card is overdue once its due date has passed where you are. With `--json` or `--csv`, `kando list --overdue` goes by the UTC day instead, so a script gets the same cards on every machine.

## Card format

All board data lives in a `.kando/` directory in your project/branch.

A local board also has a `.lock` file there, which git ignores. It makes two Kando commands on the same machine take turns, so that neither loses the other's changes.

Each card is a regular Markdown file with TOML frontmatter:

```markdown
---
id = "1"
title = "Fix login bug"
tags = ["bug", "auth"]
assignees = ["alice"]
priority = "high"
created = "2024-01-15T10:30:00Z"
updated = "2024-01-16T14:22:00Z"
blocked = "waiting on API review"
---

## Notes

This is the card body. Use regular Markdown here.

- Step 1: Reproduce the issue
- Step 2: Fix it
- Step 3: Write tests
```
