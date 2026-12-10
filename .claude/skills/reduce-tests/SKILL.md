---
name: reduce-tests
description: Decide which tests a change earns and cut the ones that pin configuration, data or detail instead of behavior. Use before writing tests for a change, when reviewing tests, and when asked to trim, prune or reduce tests or overtesting.
---

# Reduce tests

A test is worth its upkeep when breaking it means a user or caller would be stuck.
Everything else makes small changes expensive and hides the tests that matter.
Cut drastically: when unsure, the test goes.

## What earns a test

- Behavior a user or caller relies on: without it they can't do what they came for.
- A fix's regression for breakage that would leave a user stuck again: the case that was broken, once, seen failing without the fix.
- A rule with real logic (branching, computation, state) — one representative case per branch, plus a boundary only where an off-by-one is plausible.

## What doesn't

- **Oddly specific edge cases**: a user is very unlikely to get there, and little is lost if it breaks
  (closing a sheet while its request is still running shows no error). Goes even when it is a fix's regression or the only test of it.
- **Polish and convenience**: nicer ordering, highlighting, smart defaults, what shows first.
  If it stopped working nobody would really mind, and it doesn't shift by accident.
- **Configuration and data restated as expectations**: hours, thresholds, counts, labels, lists, catalogs, orderings, fixtures.
  If the test changes whenever the data does, it checks the data against itself; test the rule that reads it, once.
- **Visual, layout and wording details**: what something looks like or says, unless the exact text is a contract with a machine.
- **Implementation steps**: which helper was called, intermediate values, internal timings — test the result instead.
- **Absence of behavior nobody would add**: a test that something does *not* happen, when making it happen would take deliberate work.
- **Logic that isn't ours**: platform, library or service behavior, especially once a stand-in replaces it in the test.
- **What a sibling test already covers**, through another entry point or a slightly different input.
- **Exhaustive tables** where one representative case shows the rule; and a pile of edge cases is often a sign the code wants simplifying, not more tests.
- **Soft guidelines as hard gates**: a number meant as orientation doesn't belong in an assertion.

## Rule of thumb

A small change should touch few tests.
If adjusting one value breaks many, those tests pinned detail: cut them down to the one that checks the rule.

## How to cut

1. List the tests in scope and name, per test, the behavior it guards in one line; a test that has none goes.
2. Merge tests that differ only in data; delete what a sibling covers; loosen expectations pinned to incidental detail
   (exact text, order that doesn't matter, fixture values) to the property that matters.
3. Keep the only test of a behavior that earns one under "What earns a test".
4. Delete fixtures and helpers left unused; run the touched suites; report `−lines` and what was kept and why.
