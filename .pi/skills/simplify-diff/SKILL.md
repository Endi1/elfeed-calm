---
name: simplify-diff
description: Reviews a diff for simplifications that leave net less code and applies them, covering overdefensive validation, over-generalized or one-time-use helpers, illegal states the type system could rule out, and redundant or low-value tests. Use when asked for a simplification pass over the current changes, a commit, or a branch.
---

# Simplification pass

Invoke with an optional diff to review:

```text
/skill:simplify-diff
/skill:simplify-diff HEAD~2..HEAD
```

## Choose the diff

Review the diff the request names: a commit, a range, a branch or a path. With no diff named, review the uncommitted changes, including untracked files, which `git diff` does not show. If the working tree is clean, review the current branch's commits against the default branch. If that is empty too, ask which diff to review.

Read the code around the changed lines as well. Whether a validation is already asserted upstream, or a helper has only one caller, is visible only outside the diff.

## Review

now do a pass through this diff and look for any simplification opportunities (result in net less code). We want to avoid overdefensive validations that are already asserted ahead of time or result in acceptable errors downstream. We want to avoid overly generalized functions or small one-time-use helpers. We want to be able to make illegal states impossible through the type system. We want to avoid tests that are redundant or not valuable enough. There may be none. If so, just say so.

## Apply

Apply every opportunity you find; do not stop at a report unless the request asks for one. Then run `make check`. If a change breaks it, fix the change or revert it and say why.

## Report

List each change with its file and line, what you changed, and why it is safe. Mention any opportunity you left out and why.
