# Implementation notes (Stage 2, Phase 0)

How Tasks 0–13 of `../PLAN.md` were implemented: each task was done by an
implementer agent from a brief, checked by a reviewer agent and fixed until the
review was clean. These files are a snapshot of that working folder (last refreshed 09.12.2026).

| File | What it is |
|---|---|
| `IMPLEMENTED.md` | What was built in each task, where it lives and why (the short version) |
| `progress.md` | The ledger: every task's status, review findings, fix rounds and the rulings (R1–R41) made on the team's behalf, each with its cost if wrong |
| `global-constraints.md` | The rules every implementer got: guardrails, global constraints, test and evidence strategy |
| `task-N-brief.md` | What the implementer of task N was asked to do (the plan section plus notes) |
| `task-N-report.md` | What the implementer reported: what was built, test runs, deviations, concerns |
| `final-fix-report.md` | Fixes after the final review of the whole branch |
| `task-handover-brief.md`, `task-handover-report.md` | Preparation for the team handover (08.12.): team keys without VM rebuilds, host keys in the repo, private image pull, prod deploy gate |

Not in the repo: the generated review diffs (each is `git diff` between two commits
named in `progress.md`, so they can be recreated) and the reviewers' full replies
(summarised with every finding in `progress.md`).

The plan and design are `../PLAN.md` and `../DESIGN.md`; `../REVIEW.md` is the
review of the plan before implementation; `../PLAN.state.md` is the current
position in the plan.
