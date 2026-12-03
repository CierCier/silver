# Internal notes

Two running logs record why Silver is the way it is:

- [architecture-decisions.md](architecture-decisions.md): design and
  architecture decisions.
- [major-problems.md](major-problems.md): major bugs and blockers, with their
  root causes and status.

This file is the rule for what may go into them and how an entry gets there.
Agents must follow it exactly. **Nothing is written to either log without explicit maintainer approval of that exact entry.**

## 1. What qualifies

Apply the tests below to every change you make or learn about. An item
qualifies if it passes **at least one** inclusion test **and no** exclusion
test. If you can't tell, report it as a candidate (section 3) and let the user
decide; never drop it silently and never add it on your own.

### Architecture decision

Include if the decision:

- **A1** changes what Silver programs mean or which programs are accepted:
  syntax, semantics, ownership, borrowing, type rules, safety rules, or a
  diagnostic's severity;
- **A2** changes the compiler's structure: the order of passes, which compiler
  (stage0 or stage1) owns a check, a new pass or module boundary, or the
  bootstrap chain;
- **A3** changes a contract other code relies on: a public std API pattern, the
  C ABI, a file format (`.agm`, `silver.toml`), a CLI flag's meaning, or the LSP
  protocol;
- **A4** changes how the project is built, tested, released or reviewed: CI
  jobs, required suites, the release process, or these rules;
- **A5** chose between two or more credible designs, or the user picked an
  option on a question that was put to them;
- **A6** reverses or narrows an earlier entry. Mark the old one "Superseded by"
  instead of deleting it.

Exclude if it is:

- **X1** an internal refactor with no change visible through A1 to A4;
- **X2** a naming, formatting or file-layout choice;
- **X3** a bug fix that restores documented behavior (that may be a problem
  entry instead);
- **X4** still a proposal: no merged PR and no explicit decision by the user.

### Major problem

Include if the problem:

- **P1** corrupts memory, crashes the compiler or a compiled program, or
  miscompiles (wrong output with no error);
- **P2** let the checker accept unsound code (use after move, a dangling
  reference, a double drop, a leak of owned values, a type hole), or reject
  valid code that std or the compiler needs;
- **P3** silently dropped or ignored input (code, branches, flags, tests);
- **P4** blocked a merge, a release, CI, or the bootstrap for any length of time;
- **P5** had a root cause in a different place from its symptom, or took more
  than one attempt to diagnose;
- **P6** is a recurring environment or tooling limit that future work will hit
  again.

Exclude if it is:

- **Y1** a failure fixed on the first try whose cause was where the symptom was;
- **Y2** a review nit, typo or lint finding;
- **Y3** an expected test failure while developing a change;
- **Y4** already covered by an existing entry. Propose a status update to that
  entry instead.

## 2. Evidence each entry needs

An entry is ready to propose only when every line below holds.

- **E1 Source.** It names a PR or issue (`#N`), or says "not filed".
- **E2 Verified.** Each factual claim was checked against the repository, a
  test run, or the PR or issue text. Name the test, command or file that shows
  it where one exists.
- **E3 Reproducer.** A problem entry gives the smallest input or command that
  shows the symptom, or says why there is none (for example an environment
  limit).
- **E4 No guessing.** A reason, root cause or rejected alternative that is not
  known is written as "not recorded" or "unknown", never inferred.
- **E5 Decider.** A decision made by the user says so ("Decision (cier): ...").
- **E6 Dated.** The date is the day the decision was made or the problem was
  found, as YYYY-MM-DD.
- **E7 Template.** It uses the template at the top of the target file, word for
  word.

## 3. How to report
. Communications
1. **When.** Report a candidate as soon as it qualifies, not only at the end of
   the task. Check again before opening or updating a PR: walk through the
   tests in section 1 for everything the PR changes or found.
2. **Where.** Show the user the drafted entry in the conversation, and list it
   under "Internal notes" in the PR description (see
   `.github/PULL_REQUEST_TEMPLATE.md`), marked "proposed".
3. **What to show.** For each candidate: the target file, the drafted entry, the
   inclusion test it passes (A1 to A6 or P1 to P6), and the evidence for E2 and
   E3. For a borderline item, say which test is in doubt.
4. **Approval.** Write the entry only after the user approves that entry,
   possibly with edits. Approval of the PR or of other work is not approval of
   an entry. If the user rejects it, don't write it and don't propose it again.
5. **Commit.** Add approved entries in the same PR as the change, at the bottom
   of the file, and mark them "approved" in the PR description.
6. **Nothing qualifies.** Say so in the PR description ("Internal notes: none").
   An empty section is a claim that the tests in section 1 were applied.

## 4. Changing existing entries

- **Status updates.** When a recorded problem is fixed or its status changes,
  propose the new "Fix / status" line, naming the PR, and edit it in place only
  after approval.
- **Corrections.** Report a wrong entry with the evidence; fix it only after
  approval.
- **Reversals.** Add a new decision entry and propose "Superseded by
  <date> entry" on the old one. Never delete history.
