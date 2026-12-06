# Kanban Task Manager

A Haskell project for the Functional Programming course at UTAD. Each task has
an ID, a title, a status, a priority, an optional deadline and a list of tasks
it depends on.

The Phase 2 demonstration uses a sample board in memory. It shows how task
dependencies affect which tasks can be completed, reopened or removed.

## Run the project

Install GHC and run these commands from the repository root. No extra Haskell
packages are needed.

```sh
runghc -isrc app/Main.hs
runghc -isrc test/Spec.hs
```

To build standalone executables, run

```sh
ghc -Wall -isrc app/Main.hs -o haskban
ghc -Wall -isrc test/Spec.hs -o tests
```

| Platform | Demonstration | Tests |
| --- | --- | --- |
| Windows PowerShell | `.\haskban.exe` | `.\tests.exe` |
| Linux or macOS | `./haskban` | `./tests` |

The demonstration includes deliberate errors to show how invalid operations
are handled. The test program reports each result and prints a single total
for both phases. Any failed test shows the expected and actual values and
causes the program to exit with a nonzero status.

## Board rules

Phase 1 introduced the task model, lookup by ID, direct and transitive
dependencies, cycle detection and dependency trees. Phase 2 adds board
validation, status changes, queries and statistics.

- Every task has a unique ID. Dependencies must exist and cannot form cycles,
  including a task depending on itself.
- A task can be added as `Done` or moved to `Done` only when all its dependencies
  are already `Done`.
- To reopen a task, first reopen any completed tasks that depend on it.
  Changing one task never changes the status of another.
- A task can be removed only when no other task depends on it.

Use `validateBoard` to check the IDs, dependencies and completion states of a
board constructed by hand. Starting from a valid board, `addTask`, `removeTask`
and `updateTaskStatus` return either an error (`Left`) or another valid board
(`Right`). A status change leaves the dependency graph intact, so it only needs
to check completion. Task lookup and tree construction use `Maybe` when a
result may be absent.

For example, tasks 1 and 2 are both complete on the sample board, and task 2
depends on task 1. Reopening task 1 first gives `Left "Reopen task 2 before task 1"`.
The following expression reopens them in the correct order. The second update
receives the board returned by the first.

```haskell
updateTaskStatus 2 Doing exampleBoard >>= updateTaskStatus 1 Todo
```

## Queries and statistics

| Function | Result |
| --- | --- |
| `blockedTasks` | Open tasks with at least one missing or unfinished dependency |
| `readyTasks` | Open tasks whose dependencies are all complete, including tasks with no dependencies |
| `overdueTasks` | All tasks with a deadline before the supplied date, including completed tasks |
| `tasksByStatus`, `tasksByPriority` | Tasks matching a status or priority |
| `countByStatus`, `countByPriority` | Number of matching tasks |
| `completionRate` | Percentage of completed tasks, or zero for an empty board |
| `readyHighPriority` | IDs of ready tasks with high priority |
| `countOverdueByPriority` | Number of open tasks of a given priority past their deadline |
| `blockedTasksByPriority` | Titles of blocked tasks ordered from low to high priority |

Open tasks have status `Todo` or `Doing`. Dates use zero-padded `YYYY-MM-DD`
strings so they can be compared directly. Tasks without a deadline are ignored
in date queries.

The demonstration uses 2026-11-16. Tasks 1, 2 and 3 are past their deadlines,
but only task 3 is still open. Tasks 3 and 5 are ready, and tasks 4 and 6 are
blocked. Two of the six tasks are complete (33.3%).

## Project structure

| File | Responsibility |
| --- | --- |
| [src/Model.hs](src/Model.hs) | Task, status, priority, board and dependency tree types |
| [src/Domain.hs](src/Domain.hs) | Pure board operations, validation, dependency traversal, queries and statistics |
| [src/Sample.hs](src/Sample.hs) | Example tasks, boards and an expected dependency tree |
| [app/Main.hs](app/Main.hs) | Console demonstration |
| [test/Spec.hs](test/Spec.hs) | Test cases, failure details and combined result |
