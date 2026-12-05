# Kanban Task Manager

A Kanban task manager with task dependencies, developed in Haskell for the Functional Programming course at UTAD. It models tasks with a status, priority, deadline, and dependencies, and checks board consistency (for example, by detecting dependency cycles).

## Phase 1

- Data model: `Status`, `Priority`, `Task`, `Board`, `DependencyTree`
- Task search, addition, and removal
- Direct and transitive dependencies
- Cycle detection
- Dependency tree construction
- Sample data and initial tests

## Requirements

- GHC (Glasgow Haskell Compiler)

## Compile and run the demonstration

From the project root directory:

```powershell
ghc -isrc app/Main.hs -o haskban
.\haskban.exe
```

You can also run the program directly without creating an executable:

```powershell
runghc -isrc app/Main.hs
```

## Run the tests

Run the tests directly:

```powershell
runghc -isrc test/Spec.hs
```

Alternatively, compile the tests and run the generated executable:

```powershell
ghc -isrc test/Spec.hs -o tests
.\tests.exe
```

## Project structure

```text
haskban/
├── app/Main.hs       -- demonstration program
├── src/
│   ├── Model.hs      -- data types
│   ├── Domain.hs     -- pure domain functions
│   └── Sample.hs     -- sample data
├── test/Spec.hs      -- tests
└── README.md
```

## Phase 2

Safe board operations (they return Either String ...: Left with an error message, Right with the result):

addTask rejects duplicate IDs, dependencies that do not exist, tasks that depend on themselves, and insertions that would create a cycle
removeTask rejects unknown IDs and tasks that other tasks still depend on
updateTaskStatus does not allow a task to become Done while some of its dependencies are not Done
validateBoard checks duplicate IDs, missing dependencies, self-dependencies, and cycles

Queries:

blockedTasks: tasks with at least one dependency that is not Done
readyTasks: tasks that are not Done and whose dependencies are all Done
overdueTasks: tasks whose deadline is before a given date (YYYY-MM-DD); tasks without a deadline are ignored
tasksByStatus, tasksByPriority

Statistics:

countByStatus, countByPriority
completionRate: percentage of tasks that are Done (0 for an empty board)

Pipelines (several transformations combined with function composition):

readyHighPriority: IDs of the ready tasks with High priority
countOverdueByPriority: number of overdue tasks of a priority that are not Done (uses a fold)
blockedTasksByPriority: titles of the blocked tasks, sorted by priority

Tests: 70+ tests with concrete expected values, covering normal cases, edge cases, and error cases. The test program ends with an error code if any test fails.

From the project root directory:

powershell
ghc -isrc app/Main.hs -o haskban
.\haskban.exe

You can also run the program directly without creating an executable:

powershell
runghc -isrc app/Main.hs
Run the tests

Run the tests directly:

powershell
runghc -isrc test/Spec.hs

Alternatively, compile the tests and run the generated executable:

powershell
ghc -isrc test/Spec.hs -o tests
.\tests.exe

Each test prints [PASS] or [FAIL] (with the expected and the actual value), followed by a summary.
