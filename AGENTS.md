# ggdiagram

R package for object-oriented diagrams in ggplot2, built on S7 classes
(`ob_circle`, `ob_segment`, ...) that convert to geoms.

## Conventions

Read `dev/CONVENTIONS.md` before adding or changing a class or function. It
lists the rules ggdiagram follows (class structure, constructor arguments,
documentation, tests, code, NEWS) and a checklist for new objects.

- Follow those rules. Refer to them by ID (e.g., CLASS-7) in commit messages
  when relevant.
- When a decision sets or changes a convention, update `dev/CONVENTIONS.md`
  in the same commit.
- If a request conflicts with a rule, point out the rule and ask before
  breaking it.
- Departures found in existing code go in the "Open inconsistencies" table
  rather than being fixed silently.

## Other project files

- `dev/priorities.md`: roadmap, release checklist, and backlog.
- `DESCRIPTION` `Collate`: R files load in this order, so a class must come
  after the classes it uses. Add new files to it.
