---
name: implement-next-feature
description: Implements the first unticked item in PLAN.org by delegating the implementation to one Opus 5.5 subagent and a simplification pass to another, then looping on fixes and simplification until the item is complete, covered by end-to-end tests and passing make check. Use when asked to implement the next feature, item or task from the plan.
---

# Implement the next feature

Invoke with an optional item number:

```text
/skill:implement-next-feature
/skill:implement-next-feature 05
```

You orchestrate and verify. The implementation and the simplification pass each run in their own subagent; do not do either yourself.

## Pick the item

Read `PLAN.org` and `AGENTS.md` in full. Take the first item still marked `- [ ]`, or the item the request names. Work on that item only.

Start from a clean working tree, so that the uncommitted diff is exactly this feature. If `git status` shows other changes, stop and ask whether to commit them first.

## Implement

Spawn a subagent with the `subagent` tool: model `anthropic/claude-opus-5-5`, thinking `high`, working directory the repository root. Wait for it to finish.

It cannot ask questions and knows nothing about this conversation, so the task must stand alone. Include:

- the item's text, verbatim, and its number;
- instructions to read `PLAN.org` and `AGENTS.md` first, and the existing code and tests before changing them;
- the scope: this item only, building on what is there, without starting later items;
- what done means: every behaviour in the item works, each has end-to-end tests as `AGENTS.md` defines them, `README.org` describes what a user can now do, and `make check` passes;
- what not to do: no commits, and no edits to the checkboxes in `PLAN.org`;
- what to report: what it built, where it departed from the plan, and what it could not verify.

## Simplify

Spawn a second, new subagent with the same model and thinking level. Tell it to read `.pi/skills/simplify-diff/SKILL.md` and follow it on the uncommitted changes, including untracked files: apply every finding, run `make check`, and report what it changed. Tell it what the feature must still do, so that it does not simplify away required behaviour or the tests that cover it. Wait for it to finish.

## Verify

Check the result yourself rather than trusting either report:

1. Run `make check`. It must pass.
2. Read the full diff against the item's text. Every behaviour the item asks for must be present.
3. Read the tests. Each behaviour must have an end-to-end test that would fail without it, and that test must have survived the simplification pass.

## Loop until done

If any check fails, send the implementing subagent the specific failures (test output, the missing behaviour, the untested behaviour) and wait for its fix. It keeps its context, so do not repeat the whole task. Then run the simplification pass again in a fresh subagent, and verify again.

The item is done only when a verification passes straight after a simplification pass, with no fixes in between. If a round leaves the same failure in place as the round before, stop and report what is blocking instead of repeating it.

## Finish

Tick the item in `PLAN.org` (`- [ ]` to `- [X]`) and record any material deviation from the plan there. Do not commit; leave that to the user or the `commit-changes` skill.

Report which item was implemented, what a user can now do, how many rounds it took, any deviations, and anything not verified.
