# Phases

This file turns [`PLAN.md`](PLAN.md) (the milestone specification) into an
ordered set of implementable, independently testable phases.

- Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
- Design decisions that stay in force across phases live in
  [`DECISIONS.md`](DECISIONS.md).

Each phase is finished before the next begins, and is verified by running its
deterministic `clojure.test` suite in the running dev JVM (`R1`). New checks are
proven able to fail per `R5`.

- **P1 — `omkamra.dev.on-demand-http`: informative HTTP 500s** (PLAN §3).
  Defensive error formatting, fatal `Error` rethrow, and unit tests.

- **P2 — `omkamra.dev.playwright`: session tracking and `close-all!`**
  (PLAN §4). Process-global `active-sessions`, shared close helper, shutdown
  hook, and unit tests.

- **P3 — `omkamra.dev.tools` / `reload`: reload robustness** (PLAN §2).
  Cascading-skip on failure, stale-`Var` note, `ex-info` on `:refused`/`:errors`,
  `tools_test` isolation, and tests.

- **P4 — `omkamra.dev.frontend`: compilation state, pruning, clean-build!,
  auto-restart** (PLAN §1). Shared process-global runtime state, autobuild
  lifecycle tracking, fail-fast HTTP, stale-output pruning, `clean-build!`,
  `shadow-cljs.edn` auto-restart, and frontend test separation.

- **P5 — Documentation and final verification** (PLAN "Documentation Updates"
  and "Verification & Quality Gates"). Update `src/omkamra/dev/AGENTS.md`,
  `RULES.md`, and `TRAPS.md`; run `clj_kondo`/`cljfmt`; restart the dev JVM and
  re-run all touched suites against the fresh image.
