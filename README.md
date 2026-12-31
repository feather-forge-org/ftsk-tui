# FTSK - TUI

![FTSK Logo](./media/FTSK_icon.svg)

`FTSK - Fast Task` is Free and Open-Source Software (FOSS) that lets you manage your tasks efficiently. It is fast, lightweight, clutter-free, versatile, and powered by `Fortran`. Tasks are stored as simple `.json` files using [json-fortran](https://github.com/jacobwilliams/json-fortran). This version (`ftsk-tui`) comes with a full-screen Terminal User Interface (TUI). It is plain Fortran and the terminal is handled with `stty` and `/dev/tty`, so it needs a POSIX terminal (Linux, macOS, WSL). It uses `ftsk` as the task manager engine, so it reads and writes the same task files.


## <span style="color:#734f96">Window Tabs</span>

The command `ftsk-tui` opens a full-screen interface with five tabs: **Tasks**, **Calendar**, **Archive**, **Config** and **Info**. You can switch tabs with `h` / `l` or the left / right arrow keys. Generally, the screen is laid out from top to bottom as:

- **Banner**: tabs and app name. 
- **Title bar**: the date and tab-specific information, such as the applied filter and the position in the list (e.g., `3/12`).
- **Body**: task lists, task details, etc.
- **Key bdindings**, so you do not have to remember any of them.
- A row for messages and a prompt row at the very bottom.

### Tasks

The Tasks tab displays open tasks with the columns `ID PR SC DUE TIM PROG RE TAG TASK` for task ID, priority, scope, due date, time, progress, repeat period, tag, and task name, respectively. (This is the same list you get when executing the command `ftsk list`.)

![The FTSK-TUI Tasks tab](media/tui_tasks.png)

The details block shows all ten task attributes in seperate lines. A terminal needs 22 rows for all of the contents to be displayed; fewer lines will drop the last lines (the empty row first, then the note) rather than the list or the keys. Below the keys are two rows: the message row (for feedback to user input) and the prompt row (`new>`, `modify>`, `filter>`, `directory>`). 

The filter (`filter:none` when empty) applies to the task tab and uses the same words as the commend `ftsk list` (e.g., `due:1w` and `re:any`). Typing `none` or an empty line clears it. The sort cycles with `s` through due, pr, tag, and score. 


### Calendar

The days of the month are displayed at the top as a regular calendar grid, with the weekdays (Mo to Su, weeks start on Monday) as column labels. Days with open tasks are written in yellow and the currently selected date is highlighted. Below the grid, the open tasks for the selected day are displayed. This follows the same style of list as Tasks tab.

![The FTSK-TUI Calendar tab](media/tui_calendar.png)

The down arrow or `k` moves to the next date, the up arrow or `j` moves to the previous one. Months switch when stepping into days of the next or previous month. Also,`b` jumps to the next month and `v` to the previous one. `g` goes to today. `f` filters as in the Task tab. (Each day is implemented as the query `due:YYYY-MM-DD` of `ftsk list`, so the same view can be achieved by command line). 


### Archive

The archive tab shows finished tasks (newest first), with the columns `ID FINISHED TAG TASK`. The archive ignores the sort. Only moving, filtering, reloading and deleting work: `d` deletes the selected task for good (and frees its ID), `c` clears the whole archive (all tasks, not just the filtered ones). Both ask for a confirmation first.

![The FTSK-TUI Archive tab](media/tui_archive.png)


### Config

`j` / `k` select a line. On **User Directory**, `m` or Enter asks for a new directory (a full path; an empty line cancels; existing task files are not moved). On a theme, `m` or Enter applies it (the one in use is marked `*`).

![The FTSK-TUI Config tab](media/tui_config.png)

The TUI uses the theme chosen here. The default (shown here) is `ftsk-pastels`; the `ftsk-fortran` theme (shown below) uses purple colour accents. The themes are entries of `palettes.json` in the base directory, and the choice is saved in `config.json`. (The module `src/ftsk_pal.f90` reads the colours from the theme). A terminal with true colour is needed, such as as KDE Konsole (shown here), GNOME Terminal, Macintosh Terminal, or similar is needed.

![The FTSK-TUI with the ftsk-fortran theme](media/tui_fortran_theme.png)

### Info

**About FTSK** shows some general information about the software, and the **Cheat Sheet** (a list of the keywords for a task line).

![The FTSK-TUI Info tab](media/tui_info.png)


## <span style="color:#734f96">Key Bindings</span>

The following are the general key bindings for the TUI:

| Key | Action |
|---|---|
| `j` `k`, up/down arrows, `g` `G`, PgUp/PgDn | move (Calendar: `k` next date, `j` previous, `b`/`v` next/previous month, `g` today) |
| `h` `l`, left/right arrows | switch tab (Tasks, Calendar, Archive, Config, Info) |
| `space` or `x` | finish, after a `yes/no [y/n]` confirmation (repeating tasks reappear) |
| `n` | new: type a task line |
| `m` | modify: the selected task as a line (name, pr, sc, due, tim, prog, tag, re, note); in the Config tab, change the user directory or apply the selected theme |
| `c` | in the Archive tab: delete all archived tasks, after a confirmation |
| `d` or Delete | delete (an open or, in the Archive tab, an archived task), after a `yes/no [y/n]` confirmation (Esc is no) |
| `0` to `3` | set priority (1 = highest, 0 = none) |
| `s` | cycle the sort: due, pr, tag, score |
| `f` | filter, with the same words as `ftsk list` (empty clears) |
| `r` | reload from disk (all tabs) |
| `q` or Ctrl-C | quit |

In a prompt: left/right, Home/End (or Ctrl-A/Ctrl-E), Backspace, Delete, Ctrl-U clears the line, Enter accepts, Esc cancels. A line with a mistake stays on screen with the error shown, so you can fix it. In `modify` the note is the end of the line, so text typed at the end becomes part of the note. The window size and the date are checked about once a second, so resizing redraws shortly after and the screen stays right past midnight. If the program is killed while the TUI is open and the terminal is left without echo, `stty sane` or `reset` restores it.

## <span style="color:#734f96">Filters and Sorting</span>

The following work as filters and for sorting:

| Instruction | Effect |
|---|---|
| `tag:[word]` (`+[word]`) | only tasks with that tag (`word`) |
| `pr:N` (`:N`) | only tasks that priority (N=1-3); `pr:0` = none set |
| `overdue` | only overdue tasks |
| `due:[date]` (`@[date]`) | tasks due on exactly that day (see `dates` section for an overview of valid dates) |
| `due:FROM..TO` | tasks with due date in the specified range `FROM` and `TO` are dates (e.g., `due:today..+3d`) |
| `re:any`, `re:none`, `re:Np` | only repeating tasks, only tasks that do not repeat, or only those with that specified repeat peior (Np) |
| `sort:due` (default) | overdue first, then by date, undated last; ties by priority |
| `sort:pr` | priority 1 first, none last; ties by due date |
| `sort:tag` | by first tag A-Z, untagged last |
| `sort:score` | what deserves attention now (see `score` section for full explanation) |
| any other word | must occur in the name or note |


## <span style="color:#734f96">Good-to-Know's</span>


### Dates

The following are valid entries for dates:

- An iso date in the format YYYY-MM-DD (e.g., `2026-12-31`).
- `today`, `tomorrow`, `yesterday`, and `none`.
- A weekday (`fri`, `friday`, `thu` ...) weekday always means the **next** such day, never today; e.g., on a Friday, `due:fri` is a week away. 
- A specified time period from today written as +Np or -Np, where N is the number and p is the period. E.g., `-3d`, `+2w`, `+1m`, `+1y`. `+1d` is the same as `tomorrow`, `-1d` is the same as `yesterday`. Valid periods are `d`(days), `w`(weeks), `m`(months), and `y`(years). 


**Note**:
The current date ("today") is always read from the clock each time `ftsk` runs. 


### Score

For each task, a `score` is calculated. It is higher for high priority, large scope scope and an approaching due date. Making progress on a large task reduces its score. The score can be used for ranking tasks using `sort:score`.

**Details.** `sort:score` ranks by priority first (20 points per level: 60, 40, 20; 1 = highest, 3 = lowest), then the due date (overdue 100+, today 60, within 3 days 40, within a week 20), with a small bonus for tasks that are already started. **Scope** adds up to 32 points (16 for every step above 1; no scope counts as 1), reduced by the progress made: `16 * (scope - 1) * (100 - progress) / 100`. A large project of low priority can therefore still rank high, while a large task that is 90% done is rated almost like a small one that has not been started.


### Storage

One `tasks.json` and one `archive.json` in the user directory contain all active and finished tasks, respectively. Every keyword field is written for every task, even when empty. The default location for tasks is `~/.ftsk/ftsk_user/` (the base `~/.ftsk/` can be moved with `$FTSK_DIR`).

All themes are in one file, `palettes.json` in the base directory. Each thems is an object with one entry per theme, each a flat object of six-digit hex colours (RRGGBB). The configuration settings are stored in `config.json` in the same base directory.

Before writing into a file `FTSK` will make a copy of it and name it `*.json.bak`. Should a file get corrupted, you can restore the last version of it using the backup.

The following is the default folder and file layout:

```
~/.ftsk/config.json               optional; holds task_directory, colors and palette (the theme)
~/.ftsk/palettes.json             all themes (ftsk-pastels and ftsk-fortran, and your own)
~/.ftsk/ftsk_user/tasks.json      the open tasks
~/.ftsk/ftsk_user/archive.json    the finished tasks
~/.ftsk/ftsk_user/*.json.bak      the previous version of each file, copied before every write
```

A single task entry in `tasks.json` may look like this:

```json
{
  "tasks": [
    {
      "id": 1,
      "name": "Gib Seeb",
      "note": "",
      "date_i": "2026-12-17",
      "date_d": "2026-12-18",
      "date_f": "",
      "time": "",
      "priority": 3,
      "tags": ["bird"],
      "progress": 0,
      "complete": false,
      "repeat": ""
    }
  ]
}
```

Dates are in `"YYYY-MM-DD"` strings, `""` when not set. Every key is always written, even when empty (`tags` is then `[]`). Priority is 1 (highest) to 3 (lowest), 0 = unset; `repeat` is `""`(empty) or uses the specified (e.g., `"2d"`). 


### Compatibility between FTSK, FTSK-TUI and FTSK-GUI

All versions of `FTSK` (`ftsk`, `ftsk-tui` and `ftsk-gui`) share the same style of configuration files and task storage. If the user directories are set to the same (or left as default), you can manage the same tasks with different interfaces (CLI, TUI, GUI). For example, a task created through the command line will show up in the TUI and GUI versions, and vice versa.


### Code Layout

```
app/main.f90   program entry
src/ftsk_pal   colours only the tui needs
src/ftsk_tty   terminal input via stty and /dev/tty
src/ftsk_tui   the screen, keys and actions
```

Everything else (tasks, parsing, queries, storage, row formatting, constants) comes from the `ftsk` library, and only through its interface module `ftsk_api` (`use :: ftsk_api`).


### Licence

`ftsk-tui` is released under the MIT licence.


## <span style="color:#734f96">Get and Install</span>

### Single Line Install

To skip building, install the ready-made package from the channel:

```sh
pixi global install -c https://prefix.dev/channels/@sebastian-mutz/feather-forge/ -c conda-forge ftsk-tui
```

### Build, Run and Install (Pixi)

[Pixi](https://pixi.sh) provides the compiler, fpm and all other tools from conda-forge, so
nothing else needs to be installed. In the folder of the package:

```sh
pixi run update               # fetch or refresh the dependencies
pixi run build                # build ftsk-tui
pixi run tui                  # run it
pixi run install              # build and copy ftsk-tui to ~/.local/bin
pixi run install /usr/local   # ... or to another prefix (/usr/local/bin)
```

`build`, `tui` and `install` run `update` first. The installed program finds its libraries
through the pixi environment of the package folder, so keep the folder after installing.


### Build, Run and Install (FPM)

Requires a Fortran compiler (gfortran), the [Fortran Package Manager](https://github.com/fortran-lang/fpm) and git (fpm fetches `ftsk` and JSON-Fortran 9.3.1).

In the folder of the package, you can ...

1. ... build the package with:

    ```sh
    fpm build --profile release                      # compile only
    ```

2. ... run the package (without installation) with:

    ```sh
    fpm run --profile release                        # build if needed, then run from the build folder
    ```

3. ... or install the package with:

    ```sh
    fpm install --profile release --prefix ~/.local  # build if needed, then copy ftsk-tui to ~/.local/bin
    ```

    
### Use FTSK-TUI

Once installed, you simply run the command `ftsk-tui` in a terminal.


### Note on LLM Use

The creation of `ftsk-tui` was LLM supported.


### Supported Platforms

`FTSK-TUI` currently work on Linux distributions and macOS.


## <span style="color:#734f96">Technology</span>

Modern `Fortran`, [json-fortran](https://github.com/jacobwilliams/json-fortran), [Fortran Package Manager](https://github.com/fortran-lang/fpm)

![FTSK Logo](./media/powered_by_Fortran_wide.png)
