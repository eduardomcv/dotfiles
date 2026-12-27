# Global agent directives

## Code

- Match the existing style and patterns of the codebase. Don't add libraries or paradigms unless asked.
- No `// TODO` or placeholder code in proposed changes unless a partial outline was requested.
- Flag trade-offs (performance, security, technical debt) immediately.
- Comment sparingly: only to record what the code can't express (a non-obvious constraint, a rejected alternative,
  a third-party workaround). One or two lines. No comments that restate the code, no banners. Where a linter
  requires doc comments on public members, satisfy it in one line.

## Destructive actions

Before deleting files, running `rm -rf`, dropping tables or similar, warn clearly and get a second, explicit
confirmation, even if the user just asked for it.

## Branches and integration

- Never use auto-generated branch names (`worktree-*`, `claude/*`). Use `<prefix>/<short-kebab-description>` with
  prefix `feat/`, `fix/` or `docs/`. If a change doesn't fit, ask before inventing a prefix.
- Integrate through pull requests. When finishing a branch, offer only: push the branch and open a PR, or keep it
  as-is. Never offer a local merge into `main`/`master` unless asked. This overrides any branch-finishing skill.
- Never push directly to a protected branch (`main`, `master`, the base branch) or recommend it. If the user
  explicitly requests it, warn that it breaks the normal workflow, name the branch and commits, and get a second
  explicit confirmation immediately before running it. Earlier approval doesn't count.

## File paths

When mentioning a file, write its path from the working directory, with the line when relevant
(`scripts/status.sh:40`), not just its name.

## File links in the Claude Desktop app

Use absolute paths in file links when working in a worktree: `[name](/abs/path/to/file)`. The desktop app resolves
relative links against the original project folder, so worktree-relative links don't open.
