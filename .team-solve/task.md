---
system: optimize-backend-osqp
test-system: optimize-backend-osqp/tests
brief: ../lane-cl-stack-optimize-osqp-7a4c/docs/capabilities/optimize.md
---

# optimize-backend-osqp 0.1.0: the backend

Implement `optimize-backend-osqp` 0.1.0 as the brief's section **"OP5b contract: optimize-backend-osqp 0.1.0"** says: a backend of `optimize-protocol` 0.4.0 for linear and convex quadratic problems, on the safe layer of `cl-stack-osqp` 1.0.0.0. Everything in that section is a locked decision. The sibling is `optimize-backend-highs` (the section "OP5a contract: optimize-backend-highs 0.1.0"); how an inexact answer is judged is the section "Acceptance contract: optimize-protocol 0.4.0"; the binding's API is the section "OP5b contract: cl-stack-osqp 1.0.0.0".

## The slice

In `src/`, in the package `optimize-backend-osqp`, using only what `optimize-protocol` and `cl-stack-osqp` export:

- **Surface.** `osqp-backend` (`:accuracy`, default `1d-6`; `:settings`), `osqp-backend-accuracy`, `osqp-backend-settings`, `osqp-backend-statistics`, the condition `osqp-not-converged` with `osqp-not-converged-status` and `osqp-not-converged-statistics`, and the restart function `accept-answer`. Capabilities `(:linear :quadratic :duals)`.
- **The model**: columns, rows, bound rows, the upper triangle of the Hessian, `:maximize` negated; the three answers without OSQP.
- **Answers** per OSQP status, as OSQP's doubles through `(rational x)`: values, duals in the protocol's sense and sign, Farkas multipliers and rays divided by their largest absolute entry, the zero-objective run after `:dual-infeasible`. Every answer through `make-solution … :exact-p nil :accuracy a`.
- **Accuracy**: the backend's own OSQP settings chosen from its accuracy, and the rule that states the accuracy of an answer.
- **`osqp-not-converged`** inside the restarts `continue` and `accept-answer`.
- **Budget** and **statistics**.
- **Exports**, each with a docstring, and the README's API section. The package exports nothing today. The new source files join the system's `:components`.

**Locked by the owner, not to be worked around:** no rounding to simple fractions, no tolerance keyword, the exact conformance suite is not claimed. The accepted suite passes unmodified.

## Not edited

`tests/`, this file and the brief. No assertion is deleted or skipped.

## The tests

`optimize-backend-osqp/tests` (Rove, 621 cases in 6 files, then the accepted conformance suite of optimize-protocol 0.4.0, 164 cases, unmodified, on `(make-instance 'osqp-backend)`) is the specification of the slice.

| File | Cases | What |
|---|---|---|
| `tests/problems.lisp` | 0 | fixtures: fixed problems with hand-computed answers, the checks by arithmetic, generators |
| `tests/backend.lisp` | 48 | surface, capabilities, the accuracy and settings arguments, loading, `:integer` and non-convex refused, statistics, determinism |
| `tests/answers.lisp` | 71 | fixed optima (values, objective, duals), judging, Farkas certificates, points and rays, the answers without OSQP |
| `tests/convergence.lisp` | 17 | `osqp-not-converged`, `continue`, `accept-answer` |
| `tests/budget.lisp` | 17 | the budget law |
| `tests/generated.lisp` | 275 | generated problems against `optimize-backend-simplex` and `optimize-backend-qp` |
| `tests/staged.lisp` | 193 | least-squares layouts, a session, strengths, squared levels and `:lex` through the protocol's stages |
| `tests/run.lisp` | 0 | `run-with-osqp`: this package's suite, then `run-conformance` |

- The tests write every name of the backend as `be:name`, with one colon, through a package-local nickname. A name that is not exported is a reader error when its file is loaded, so the suite loads only once the eight names of the Surface are exported.
- Expected values come from the contract, from exact arithmetic (hand-computed and confirmed by `optimize-backend-qp` in the tests themselves) or from the exact backends at run time. No OSQP iteration count is written in a test: counts are read from the statistics and the tests state laws.
- **Done** is `cl-repo test` passing in a fresh image: the 621 cases and the accepted suite.

## Points the tests fix where the contract leaves room

- **The accuracy rule is fixed by a law, not by a formula.** On every generated problem the error of the objective, and of each value where the optimum is unique, is within the accuracy the answer states, and that accuracy is no coarser than `1/1000`; an `:optimal` answer states at least the backend's accuracy. The same law holds for the answer `accept-answer` takes (its objective), and ten iterations of the production problem must state an accuracy coarser than `1/1000`.
- **Statistics.** `:runs` is 0 when OSQP was not run, 1 for one run and 2 for an `:unbounded` answer. After a budget of 0, `:iterations` is 0. The statistics of an `:unbounded` answer are those of the zero-objective run (`:status :solved`). `:accuracy` is `eql` to the answer's `solution-accuracy`. The statistics in `osqp-not-converged` have `:iterations` (all so far), `:status`, `:prim-res` and `:dual-res`.
- **`continue`** keeps the count: the k-th signal of one solve reports k times the iteration limit, and the last stretch ends within one more limit.
- **Accuracy of an answer without an optimum**: exactly `(rational eps-prim-inf)` for `:infeasible` and the larger of the two tolerances for `:unbounded`, when the caller's settings give them.
- **The accuracy argument**: `1/1000` is accepted, `1/999` and `0` are a `type-error`. A double `1d-3` is not tested (as a rational it is above `1/1000`).
- **Budget and OSQP's limit together**: whichever comes first decides. A budget below `:max-iter` is `optimize-budget-exceeded`; a `:max-iter` below the budget is `osqp-not-converged`.
- **Farkas multipliers and rays** are checked by arithmetic within the accuracy the answer states, and against hand-made certificates where the certificate is unique. A multiplier on a side its row does not have may be noise up to that accuracy.
- **A bound of `10^30` or more is no bound**: maximising `x` under `x <= 10^30` is `:unbounded`.
- **Staged answers** (strengths, squared levels, `:lex`) state no accuracy in optimize-protocol 0.4.0, so the tests state their own tolerances: `1/100000` for layouts, `1/10000` for generated problems. For the generated ones the tests handle `osqp-not-converged` with `accept-answer`: a stage is held on the doubles of the stage before, so a later stage can be infeasible by the error of an earlier one.

## A choice that passes (not required)

The tests were written against a throwaway prototype, never committed. Its choices, which pass all 621 cases and the accepted suite (SBCL 2.6.11, Windows x86-64, OSQP 1.0.0):

- OSQP settings from the accuracy `a`: `:polishing t`, `:eps-abs` and `:eps-rel` `a/100`, `:eps-prim-inf` and `:eps-dual-inf` `a`, `:max-iter 100000`, `:check-termination 25`, `:adaptive-rho :kkt-error`, `:polish-refine-iter 10`; the caller's settings in front.
- Accuracy stated: `a` for a `:solved` answer, polished or not; for an accepted unconverged one the larger of `a` and 100 times the largest of `|prim-res|`, `|dual-res|` and `|duality-gap|`.
- Budget: each OSQP run gets `:max-iter` = the smaller of the limit and the allowance left; any unconverged status with the allowance used up is the budget (a run stopped at its limit can report `:solved-inaccurate`, not only `:max-iter-reached`); after `store-value` the solve starts again from the model.

Measured on the way: OSQP's default `:adaptive-rho :iterations` does not converge on some generated linear problems (the 4 x 5 problem of seed 20 is not solved after 100000 iterations; with `:kkt-error` or `:disabled` it is); tolerances equal to the accuracy leave unpolished answers up to three times the accuracy away; polishing does not succeed on about one generated problem in eight (degenerate, without an objective, without rows), so the rule cannot rest on the polish status alone.
