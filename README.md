# Kanban Task Manager

A terminal application for planning tasks that depend on each other. A task can
start or finish only when all its dependencies are complete. The board shows
which tasks are blocked and proposes a valid order for the remaining work.

## Run

From the repository root, use GHC 9.10.3 or 9.6.6. The project uses only
`base`, `time` and `directory`, included with GHC.

```sh
runghc -isrc app/Main.hs
```

To compile an executable, use `ghc -Wall -isrc app/Main.hs -o haskban`.
Run `.\haskban.exe` in Windows PowerShell or `./haskban` on Linux and macOS.

With Cabal, the equivalent commands are

```sh
cabal build
cabal run haskban
cabal test all --test-show-details=direct
```

## Try it

The program starts with six sample tasks. Choose **20** for an empty board
or **14** to load `data/demo.txt`. The latter contains ten website tasks.

1. Choose **12** and enter **8**. Mobile testing needs tasks 4 and 5.
2. Choose **4**, enter **8** and select **2** (Doing). The board rejects the change.
3. Use **4** to mark tasks **4** and **5** as **3** (Done), one at a time.
4. Choose **10** to see that task 8 is ready. It can now move to Doing.
5. Choose **15** and enter `board.csv`. Start an empty board, load the saved
   file with **14** and check the result with **1**.

The [presentation notes in Portuguese](docs/Demonstracao.md) include a second
example, a cycle, and questions about the code.

## Menu

| Options | What they do |
| --- | --- |
| 1–6 | View, add, remove, move, edit or find a task by ID |
| 7–8 | Filter by status or priority |
| 9–11 | List blocked, ready or overdue open tasks |
| 12–13 | Inspect dependencies and the tree, or view statistics |
| 14–15 | Open a board or save it as CSV |
| 16–17 | Filter by exact deadline or search part of a title, ignoring case |
| 18 | Plan the next N open tasks, or press Enter for all |
| 19 | Export a readable text summary with statistics, the board, the plan and deadlines |
| 20, 0 | Start an empty board or exit |

New tasks start in `Todo` with the first free positive ID. In option **5**,
press Enter to keep any field. Type the full list of dependency IDs separated
by spaces to add or remove links. Enter `n` to clear the list or deadline.
Status changes use option **4**.

A failed operation keeps the current board. Unsaved changes require confirmation
before loading, starting over or quitting. Only saving the CSV clears the
unsaved flag. Option **19** exports a summary that cannot be reloaded as a board.

## Board rules

- IDs are unique. A dependency must exist and cannot be repeated. Self-links
  and cycles are rejected, including cycles introduced by editing a task.
- `Doing` and `Done` both require all direct dependencies to be `Done`.
  Move dependent tasks back to `Todo` before reopening a prerequisite.
  Remove links to a task before deleting it.
- An open task is `Todo` or `Doing`. It is ready when all dependencies are
  complete. The execution plan selects these tasks first, removes their IDs
  from the pending lists and repeats. Each group uses High, Medium, Low
  priority, preserving board order on ties. Planning never changes the board.
- A task is overdue if its deadline is before the local date and it is open.
  The text summary lists completed tasks past their date separately.
- A shared dependency appears once in the list of reachable IDs and on every
  path that uses it in the tree. The terminal previews at most 200 tree lines
  because shared branches can produce many paths.

## Board files

CSV files use UTF-8, one task per line, with no header. The six fields are
ID, title, status, priority, optional date and space-separated dependency IDs.
For example,

```csv
1,"Plan the project",Done,High,2026-11-10,
2,"Build, test and review",Doing,Medium,,1
3,"Deliver the ""final"" version",Todo,Low,2026-11-20,1 2
```

Use `Todo`, `Doing`, `Done` and `Low`, `Medium`, `High` as shown.
Dates must be real calendar dates in `YYYY-MM-DD` format. A blank date or
`-` means no deadline. Titles must fit on one line. The writer encloses
titles in double quotes and doubles any quotation marks inside them.

The reader also accepts the original pipe-separated `data/demo.txt` with
comma-separated dependency IDs. It parses every row before validating links,
so dependencies may refer to later rows. Syntax errors identify the line.
An empty file represents an empty board.

## Tests

Run both suites from the repository root. They report the failing case and
exit with a nonzero status on failure.

```sh
runghc -isrc test/Spec.hs
runghc -isrc test/ReportsSpec.hs
```

The first covers rules, graphs, searches, statistics, parsing and file
operations. The second checks the exact text of the views and summaries.
[Interface checks](test/ManualTests.md) cover navigation, invalid input,
file errors and unsaved changes.

## Modules

| File | Responsibility |
| --- | --- |
| [Model](src/Model.hs) | Task records, statuses, priorities, board and dependency tree |
| [Dependencies](src/Dependencies.hs) | Link validation, topological order, shared subtrees and tree fold |
| [Domain](src/Domain.hs) | Task operations, status rules, filters, planning and statistics |
| [Parsing](src/Parsing.hs) | Pure conversions between text and board data |
| [Persistence](src/Persistence.hs) | File IO and error handling |
| [Reports](src/Reports.hs) | Pure formatting of lists, trees, plans and summaries |
| [Sample](src/Sample.hs) | Examples for the menu and tests |
| [Main](app/Main.hs) | Terminal interaction, local date and current board |
