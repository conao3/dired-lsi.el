# CI execution time

The sole workflow, test.yml, runs make test once on each of six distinct Emacs versions. Make compiles once per job. All four actions use release tags matching actions.lock. There is no explicit Nix or Cargo build, forced serial build or source compilation of CI tools in the workflow. Keg dependencies have no explicit workflow cache. Restore overhead and dependency installation time are unmeasured.

PR runs lack concurrency cancellation and the job lacks an explicit timeout. A PR-number group with cancel-in-progress scoped to PRs would allow superseded runs to stop. Keep master and manual runs independent. A timeout limits stalls only.

Verified savings are 0 execution seconds. For scale, skipping six complete Cort invocations at the local median would avoid 6 x 0.465220777 = 2.791324662 aggregate process seconds per superseded matrix. This model excludes runner queues, setup, build and cancellation overhead. It assumes all six test phases are still pending. It gives no estimate of GitHub elapsed time. No measured CI win or workflow change.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
