---
sdd_project_id: 144
sdd_project: glean
---

# Specs

This directory is the primary root of spec-driven development (SDD) project
**glean** (id 144): every spec folder
of the project lives here, including specs for work under its other roots.
Engineers who do not opt in are asked at most once a week, before work
starts, whether to opt in, and can decline; nothing else changes for them.

One numbered spec/plan pair per piece of work, named `<n>-<slug>` where `n` is
the spec number allocated for this project (`1-faster-search`, `2-offline-cache`,
...). Each holds `spec.md` (intended behavior, reasons, decisions) and `plan.md`
(steps and verification). Separately initiated nontrivial changes to promised
behavior default to a new pair; current-task refinements stay in place.
Decision replacement references live only in the newer spec. Follow the plugin's
writing/execution workflow for the rules.

Ask your agent to start a spec; the `spec` skill decides whether a change
needs one, allocates the number and checks for duplicate in-flight work. No
spec for: a bug fix that restores promised behavior, added or hardened tests,
a small one-commit refactor, or a doc-only change. Any other change needs a
spec. The pair is committed as its own diff at the bottom
of the work's stack. Submitting it gives the spec authority; teammates review
it before it lands, and the last commit marks it implemented. The implementation
reviewer also reviews the accompanying spec.

To try spec-first work: `agent-market plugin install adopt-sdd`. Having the
plugin is your opt-in for every project, and uninstalling it is the opt-out.
Design and registry: `fbcode/claude-templates/components/plugins/adopt-sdd/README.md`. Support: oncall
`sdd_initiative`.

The frontmatter above was written by `fbcode/sdd/adopt-sdd/bin/enroll.sh` together with
the SDD registry; do not edit it by hand.
