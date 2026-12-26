# CI execution time

One conditional saving in `.github/workflows/test.yml` is to cancel superseded pull request runs. Group by workflow and PR number, fall back to the unique run ID for master pushes, and enable cancellation only for PRs.

The measured median for `make test` on Emacs 30.1 is 10.278 seconds over ten Cloud runs. Cancelling just before that step avoids approximately 10.28 runner-seconds for one comparable leg, or 61.67 runner-seconds if all six legs have that much work left. This scenario excludes queue time, setup, lint and cancellation overhead. Matrix legs run concurrently. Actual hosted savings depend on overlap and version. An isolated run saves zero seconds.

The six Nix checks each select a different Emacs. The source and compiled passes exercise different loading paths. Nix already has NixOS, nix-community and emacs-ci substituters. There is no explicit persistent runner store cache, forced single job, Cargo dependency, duplicate build or explicit tool compilation. Cache misses are unmeasured. A job timeout is absent and would bound stalls only.

Both actions use release tags matching actions.lock. No workflow edit or lock refresh is required.
