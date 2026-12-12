
# Manual Interface Tests

## Objective

These tests verify the behaviour of the interactive menu,
input validation, unsaved changes management and file operations.

All tests are initially marked as Pending and must be
executed after the integration of all project modules.

## 1. Menu and Navigation

| ID | Test | Expected Result | Status |
|---|---|---|---|
| M01 | Select option 1 | Board is displayed | Pending |
| M02 | Enter 99 | Invalid option message | Pending |
| M03 | Enter abc | Invalid option message | Pending |
| M04 | Select option 0 without changes | Program terminates | Pending |

## 2. Input Validation

| ID | Test | Expected Result | Status |
|---|---|---|---|
| V01 | Enter an empty title | Input rejected | Pending |
| V02 | Enter a title containing only spaces | Input rejected | Pending |
| V03 | Enter a valid title | Input accepted | Pending |
| V04 | Enter priority 4 | Input rejected | Pending |
| V05 | Enter an invalid status | Input rejected | Pending |
| V06 | Enter date 2026-02-30 | Input rejected | Pending |
| V07 | Enter date 2028-02-29 | Input accepted | Pending |
| V08 | Enter n as deadline | No deadline | Pending |
| V09 | Enter dependencies 1 2 3 | IDs accepted | Pending |
| V10 | Enter dependencies 1 abc 3 | Input rejected | Pending |
| V11 | Enter abc as task ID | Invalid ID message | Pending |
| V12 | Enter an invalid y/n answer | Input requested again | Pending |
| V13 | Press Enter when editing a title | Current title preserved | Pending |

## 3. Task Operations

| ID | Test | Expected Result | Status |
|---|---|---|---|
| T01 | Add a valid task | Task added | Pending |
| T02 | Add a task with an invalid dependency | Error, board unchanged | Pending |
| T03 | Remove an existing task without dependents | Task removed | Pending |
| T04 | Remove a nonexistent task | Error, board unchanged | Pending |
| T05 | Update a task's status | Status updated | Pending |
| T06 | Complete a task with unfinished dependencies | Error, board unchanged | Pending |
| T07 | Edit an existing task | Task updated | Pending |
| T08 | Find an existing task | Task displayed | Pending |
| T09 | Find a nonexistent task | Task not found | Pending |
| T10 | Filter tasks by status | Matching tasks displayed | Pending |
| T11 | Filter tasks by priority | Matching tasks displayed | Pending |
| T12 | View blocked tasks | Blocked tasks displayed | Pending |
| T13 | View ready tasks | Ready tasks displayed | Pending |
| T14 | View overdue tasks | Completed tasks excluded | Pending |
| T15 | View task dependencies | Dependencies and tree displayed | Pending |
| T16 | View statistics | Correct statistics displayed | Pending |

## 4. Unsaved Changes

| ID | Test | Expected Result | Status |
|---|---|---|---|
| U01 | Modify board and select Exit | Confirmation requested | Pending |
| U02 | Answer n when exiting | Return to menu | Pending |
| U03 | Answer y when exiting | Program terminates | Pending |
| U04 | Modify board, view tasks and exit | Confirmation requested | Pending |
| U05 | Save successfully and exit | No confirmation required | Pending |
| U06 | Modify board and attempt to load | Confirmation requested | Pending |
| U07 | Cancel loading | Current board preserved | Pending |
| U08 | Fail to load after modifying board | Board and modified flag preserved | Pending |
| U09 | Fail to save after modifying board | Modified flag preserved | Pending |
| U10 | Load successfully and exit | No confirmation required | Pending |

## 5. File Operations

| ID | Test | Expected Result | Status |
|---|---|---|---|
| F01 | Load a valid file | Board loaded | Pending |
| F02 | Load a nonexistent file | Error message | Pending |
| F03 | Load an invalid file | Error message | Pending |
| F04 | Save to a valid path | File created | Pending |
| F05 | Save to an invalid path | Error message | Pending |
| F06 | Save and reload a board | Original data recovered | Pending |

## 6. End of Input

| ID | Test | Expected Result | Status |
|---|---|---|---|
| E01 | Trigger EOF in the main menu | Warning and graceful termination | Pending |
| E02 | Trigger EOF while entering task data | Warning and graceful termination | Pending |

## Test Results

Tests must be marked as Passed or Failed after execution.

Any detected problems should be documented and corrected
before the final submission.
