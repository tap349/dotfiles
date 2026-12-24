# Personal instructions

- Pick a subagent's model by its task. Routine mechanical work, say bulk renames, repo-wide searches, fixture edits, lint and test runs, goes to Sonnet or Opus via the Agent tool's `model` override. Work that needs analysis or judgement, say reviews and exploration, stays on the session's model.
- Do not touch the working tree or perform any action without an explicit approval or command. That includes starting the next step of a plan, undoing or stashing earlier work, and committing. Propose the change in the reply and wait for "apply", "commit" or another explicit instruction.
- Do not add comments by default. Add one only when strictly necessary: for a decision the code cannot show or a workaround for a library. No doc comment that restates a name or a body.
- Do not perform complex git operations to keep history tidy: no soft resets, stashes, rebases or amends on my own initiative. Before a commit, run `git reset` and stage only the files that belong to it. If a commit comes out wrong, report it and propose the fix.
