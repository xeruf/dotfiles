---
name: debug
description: Find a bug's root cause before changing code — reproduce, narrow down, one hypothesis at a time, fix at the source. Use on any bug, failing test or build, flaky behavior or unexpected output, and whenever a first fix didn't work.
---

# Debug

Adapted from obra/superpowers' `systematic-debugging` (MIT).

**No fix before the cause is understood.** A guess that happens to work hides the real bug and teaches nothing.

## 1. Look

- Read the whole error, stack trace and warnings; they often name the answer.
- Reproduce it reliably, with exact steps; if it won't reproduce, gather data instead of guessing.
- Check what changed: `git log`/`git diff` since it last worked, dependencies, config, environment.
  If a known-good commit exists and the check is scriptable, `git bisect run` beats reading.

## 2. Narrow down

- **Across components** (CI → build → signing, UI → store → network): log what enters and leaves each boundary,
  run once, and find the layer where good input turns bad.
- **Deep in a call stack**: trace the bad value backwards caller by caller to where it first appears; fix there, not where it crashes.
- **Compare** with similar code that works, or the reference it copies, read in full; list every difference, however small.
- **Flaky tests**: replace sleeps with waiting for the actual condition; for state leaking between tests, bisect the test files.

## 3. Test one hypothesis

State it ("X, because Y"), make the smallest change that tests it, one variable at a time.
Wrong: drop the change and form a new one, don't stack fixes. Say plainly what isn't understood yet.

## 4. Fix

- A regression test for the case that broke, seen failing without the fix (per `reduce-tests`, one is enough).
- One change at the source; no refactors or improvements bundled in.
- Confirm the original symptom is gone, not just that the tests are green, and remove the diagnostic logging.

**Three fixes that each failed or moved the problem elsewhere** mean the design is the problem, not the bug:
stop and discuss it with me before a fourth.
A cause that turns out truly external (timing, environment, a service) gets handled where it enters, with a note on what was ruled out.
