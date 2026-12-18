---
name: commit-changes
description: Commits the working tree as a series of incremental, reviewable commits with typed, present-tense messages that list the changes in each one. Use when asked to commit the current changes or to split work into commits.
---

# Commit changes

Invoke with an optional description of what to commit:

```text
/skill:commit-changes
/skill:commit-changes only the Reading Room work
```

## Choose the changes

Commit what the request names. With nothing named, commit every uncommitted change, including untracked files, which `git diff` does not show. Read the full diff before planning; the file list alone does not show where one step ends and the next begins.

Leave out anything that should not be in history: secrets, build output, editor files. If a file looks unrelated to the work, leave it uncommitted and say so in the report.

Run `make check` first. If it fails, stop and report instead of committing.

## Split into commits

Break the work into commits that build on each other, each one a step a reviewer can read and understand on its own.

- One commit per coherent step: a feature, a fix, a piece of tooling, a document.
- A feature's end-to-end tests and the documentation describing it belong in the same commit as the feature.
- Order commits so that none depends on a later one. Each commit should load and pass its tests without the commits after it.
- Not too small: do not give a rename, a typo fix or a test its own commit when it belongs to a step already in the series.
- Not too large: do not combine steps that a reviewer would want to assess separately, even when they touch the same file.
- If the changes are a single step, one commit is the right answer.

When one file holds changes for two commits, stage only the relevant hunks by writing a patch and running `git apply --cached`; `git add -p` is interactive and will hang.

## Write the message

```text
feat: Add support for FreshRSS

- List the feeds delivered by an elfeed-protocol account
- Skip the account URL itself in the Reading Room
- Cover Fever feed IDs in the end-to-end fixture
```

- The first line is `TYPE: Summary`, where TYPE is one of:
  - `feat`: new or changed behaviour, including its tests and tooling
  - `bug`: a fix for behaviour that was wrong
  - `documentation`: changes to documentation only
- A commit that fits none of these, such as a refactor, takes the type of the work it supports.
- Write the summary in the present tense, starting with a capitalised verb: "Add", not "Added" or "Adds". Keep it under about 70 characters, with no trailing full stop.
- After a blank line, list the changes in the commit as short bullets, also in the present tense. Say what changed, not which files; three to six bullets is typical. Do not pad the list to explain why the commit is good.

## Commit and report

Create the commits in order, checking `git status` between them so that nothing is staged by accident. Do not push, amend or rewrite existing commits unless the request asks for it.

Finish with `git log --oneline` for the new commits, and name anything left uncommitted and why.
