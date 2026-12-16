
# Manual Interface Tests

Run from the repository root with `runghc -isrc app/Main.hs`. Start with the
six sample tasks unless the case says to load another board. Use a disposable
path for saves and exports. For a failed load, try a file containing
`1,Test,Todo,High,2026-02-29,`.

The cases below passed on Linux with GHC 9.10.3 and 9.6.6. They were checked
by sending the indicated input to the compiled program and inspecting its
output and the saved files. The Haskell test suites are separate.

## 1. Menu and Navigation

| ID | Test | Expected Result | Status |
|---|---|---|---|
| M01 | Select option 1 | Board is displayed | Passed |
| M02 | Enter 99 | Invalid option message | Passed |
| M03 | Enter abc | Invalid option message | Passed |
| M04 | Select option 0 without changes | Program terminates | Passed |

## 2. Input Validation

| ID | Test | Expected Result | Status |
|---|---|---|---|
| V01 | Enter an empty title | Input rejected | Passed |
| V02 | Enter a title containing only spaces | Input rejected | Passed |
| V03 | Enter a valid title | Input accepted | Passed |
| V04 | Enter priority 4 | Input rejected | Passed |
| V05 | Enter an invalid status | Input rejected | Passed |
| V06 | Enter date 2026-02-30 | Input rejected | Passed |
| V07 | Enter date 2028-02-29 | Input accepted | Passed |
| V08 | Enter n as deadline | No deadline | Passed |
| V09 | Enter dependencies 1 2 3 | IDs accepted | Passed |
| V10 | Enter dependencies 1 abc 3 | Input rejected | Passed |
| V11 | Enter abc as task ID | Invalid ID message | Passed |
| V12 | Enter an invalid y/n answer | Input requested again | Passed |
| V13 | Press Enter when editing a title | Current title preserved | Passed |

## 3. Task Operations

| ID | Test | Expected Result | Status |
|---|---|---|---|
| T01 | Add a valid task | Task added | Passed |
| T02 | Add a task with an invalid dependency | Error, board unchanged | Passed |
| T03 | Remove an existing task without dependents | Task removed | Passed |
| T04 | Remove a nonexistent task | Error, board unchanged | Passed |
| T05 | Update a task's status | Status updated | Passed |
| T06 | Complete a task with unfinished dependencies | Error, board unchanged | Passed |
| T07 | Edit an existing task | Task updated | Passed |
| T08 | Find an existing task | Task displayed | Passed |
| T09 | Find a nonexistent task | Task not found | Passed |
| T10 | Filter tasks by status | Matching tasks displayed | Passed |
| T11 | Filter tasks by priority | Matching tasks displayed | Passed |
| T12 | View blocked tasks | Blocked tasks displayed | Passed |
| T13 | View ready tasks | Ready tasks displayed | Passed |
| T14 | View overdue tasks | Completed tasks excluded | Passed |
| T15 | View task dependencies | Dependencies and tree displayed | Passed |
| T16 | View statistics | Correct statistics displayed | Passed |

## 4. Unsaved Changes

| ID | Test | Expected Result | Status |
|---|---|---|---|
| U01 | Modify board and select Exit | Confirmation requested | Passed |
| U02 | Answer n when exiting | Return to menu | Passed |
| U03 | Answer y when exiting | Program terminates | Passed |
| U04 | Modify board, view tasks and exit | Confirmation requested | Passed |
| U05 | Save successfully and exit | No confirmation required | Passed |
| U06 | Modify board and attempt to load | Confirmation requested | Passed |
| U07 | Cancel loading | Current board preserved | Passed |
| U08 | Fail to load after modifying board | Board and modified flag preserved | Passed |
| U09 | Fail to save after modifying board | Modified flag preserved | Passed |
| U10 | Load successfully and exit | No confirmation required | Passed |

## 5. File Operations

| ID | Test | Expected Result | Status |
|---|---|---|---|
| F01 | Load a valid file | Board loaded | Passed |
| F02 | Load a nonexistent file | Error message | Passed |
| F03 | Load an invalid file | Error message | Passed |
| F04 | Save to a valid path | File created | Passed |
| F05 | Save to an invalid path | Error message | Passed |
| F06 | Save and reload a board | Original data recovered | Passed |

## 6. End of Input

| ID | Test | Expected Result | Status |
|---|---|---|---|
| E01 | Trigger EOF in the main menu | Warning and graceful termination | Passed |
| E02 | Trigger EOF while entering task data | Warning and graceful termination | Passed |

## 7. Final integration

| ID | Test | Expected result | Status |
|---|---|---|---|
| N01 | Filter by deadline and search for `pRoJEct` | Finds the date or no date, then tasks 1 and 6 | Passed |
| N02 | Load `data/demo.txt` and use 18 with Enter | Three ready tasks and four later tasks | Passed |
| N03 | In the same example, enter 0 and then 2 as the limit | Rejects 0 and shows only 4 and 5 | Passed |
| N04 | Change task 4 to Doing | Refused while task 3 is unfinished | Passed |
| N05 | Edit task 3 to depend on 6 | Cycle rejected, previous dependency preserved | Passed |
| N06 | Change the links of task 4 to `1 3`, then clear with `n` | Both edits visible in option 6 | Passed |
| N07 | Add a task, export with 19, then exit | Summary includes the task and exit still asks for confirmation | Passed |
| N08 | Start an empty board and inspect options 1, 13 and 18 | All columns empty, 0.0% complete, no planned tasks | Passed |
| N09 | Decline overwriting an existing file | Original contents preserved | Passed |
| N10 | Confirm overwriting an existing file | New board can be reloaded | Passed |
| N11 | Save and reload a title with accents, commas, pipes and quotes | Exact title recovered | Passed |
| N12 | Keep all fields when editing | No unsaved changes | Passed |
| N13 | Load invalid UTF-8 | Error, previous board preserved | Passed |
| N14 | Complete 3, then start 4 | Task 4 is Doing | Passed |
| N15 | Load UTF-8 with BOM, Windows line endings and a forward reference | Both tasks loaded and ordered correctly | Passed |
| N16 | In the demo, start 8 before and after completing 4 and 5 | First attempt refused, second accepted | Passed |
| N17 | Add a task, cancel a new board, then confirm | Changes preserved until confirmation | Passed |
