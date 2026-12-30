# Agent guidelines

## Plan

- Every time you complete an item from `PLAN.org`, mark it as done in the file as well: change its `- [ ]` to `- [X]` in the same piece of work.

## Testing

- Every implemented feature must ship with end-to-end tests. A feature without them is not done.
- Do not write unit tests. They are discouraged unless the user specifically asks for them.
- An end-to-end test drives the feature the way a user would: it invokes the real commands and key bindings in Emacs against an isolated temporary Elfeed database, then asserts on what the user would see (buffer contents, point, window, read state). Never run tests against the user's live Elfeed data.
