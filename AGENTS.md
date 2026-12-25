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

## How it works

Read `dev/ARCHITECTURE.md` to find where something happens (the class
hierarchy, how an object becomes a ggplot2 layer, how a style value is
chosen, the verbs, draw-time work, the diagram builders). When a change
alters how the package works, update it in the same commit. It links to
rules by ID and does not repeat them.

## Other project files

- `dev/priorities.md`: roadmap, release checklist, and backlog.
- `vignettes/articles/_*.qmd` (e.g., `_elements.qmd`, `_euclid.qmd`,
  `_lavaan.qmd`): the maintainer's scratch articles. Do not edit them,
  report on them, or treat them as evidence of how the package is used.
- `DESCRIPTION` `Collate`: R files load in this order, so a class must come
  after the classes it uses. Add new files to it.
