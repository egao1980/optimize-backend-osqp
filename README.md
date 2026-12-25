# optimize-backend-osqp

MIT. A backend of [optimize-protocol](https://github.com/egao1980/optimize-protocol)
for convex quadratic problems on the [OSQP](https://github.com/osqp/osqp)
solver, through the binding [`cl-stack-osqp`](https://github.com/egao1980/cl-stack-osqp)
(which ships the OSQP library; Apache-2.0).

| | |
|--|--|
| ASDF | `optimize-backend-osqp` |
| GHCR | `ghcr.io/egao1980/cl-systems/optimize-backend-osqp` |
| Tracks | [egao1980/cl-stack#1069](https://github.com/egao1980/cl-stack/issues/1069) (OP5b) |
| Contract | [optimize.md, "OP5b contract"](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/optimize.md) |

## API

Package `optimize-backend-osqp`. Loading the system never changes
`*optimize-backend*`: name the backend with `:backend` or bind the variable.

```lisp
(make-instance 'osqp-backend &key (accuracy 1d-6) settings) → backend
(osqp-backend-accuracy b)   → the accuracy as given
(osqp-backend-settings b)   → the settings plist as given
(osqp-backend-statistics b) → plist | NIL          ; of the last solve on B
(backend-capabilities b)    → (:linear :quadratic :duals)
osqp-not-converged                                 ; an optimize-error; restarts CONTINUE and ACCEPT-ANSWER
(osqp-not-converged-status c) (osqp-not-converged-statistics c)
(accept-answer &optional condition)                ; invokes the restart, as cl:continue does
```

- `accuracy` is a positive real that, as a rational, is at most `1/1000`
  (`1/1000` and `1d-4` are taken; the double `1d-3` lies just above and is a
  `type-error`, as is anything else).
- `settings` is a plist of `cl-stack-osqp` settings laid over the backend's
  own (`:max-iter`, `:rho`, `:time-limit`, `:verbose` …). A name OSQP does not
  know is the binding's `osqp-argument-error` at the first solve that runs
  OSQP.

`osqp-undecided` is a further condition, an `optimize-error` that is not
exported (handle it as `optimize-error`). It is signalled when OSQP gives
nothing an answer can be made of: a status that is no answer and that the
binding returns as a value (`:non-convex`, `:interrupted`, `:unsolved`), an
infinity or a NaN among the numbers of an answer, or a certificate of zeros.
It offers no restart.

OSQP computes in doubles. Every number of an answer is the double OSQP gave,
as the rational it is (`(rational x)`): nothing is rounded to a simpler
fraction. No answer is marked exact (`solution-exact-p` is false, `:budget`
included), and every answer states an accuracy (`solution-accuracy`),
relative to `max(1, |number|)`. Whether an answer is good enough for a
purpose is judged by `optimize-protocol/acceptance`:

```lisp
(let* ((backend (make-instance 'optimize-backend-osqp:osqp-backend))
       (problem (make-problem
                 :variables '((x :lower 0) (y :lower 0))
                 :constraints '((:constraint c1 (<= (+ x (* 2 y)) 14))
                                (:constraint c2 (>= (- (* 3 x) y) 0))
                                (:constraint c3 (<= (- x y) 2)))
                 :objective '(:maximize (+ (* 3 x) (* 4 y)))))
       (solution (solve problem :backend backend))
       ;; the purpose: worth at least 33.9, and no coarser than 1/100000
       (judgement (optimize-protocol/acceptance:judge
                   solution
                   :facts '((:at-least :objective 0 339/10)
                            (:accuracy-limit 1/100000)))))
  (list (solution-status solution)                              ; :optimal
        (float (solution-objective solution) 1d0)               ; 34.0d0
        (float (solution-accuracy solution) 1d0)                ; 1.0d-6
        (optimize-protocol/acceptance:judgement-accepted-p judgement)   ; T
        (getf (osqp-backend-statistics backend) :status)))      ; :solved
```

### Settings chosen from the accuracy

With `a` the accuracy as a rational, the backend gives OSQP, under the
caller's `settings`:

| Setting | Value | Why |
|---|---|---|
| `:polishing` | `t` | a polished answer is within about `1e-14` |
| `:polish-refine-iter` | `10` | |
| `:eps-abs`, `:eps-rel` | `a/100` | with tolerances equal to `a` an answer OSQP could not polish was up to `3a` away |
| `:eps-prim-inf`, `:eps-dual-inf` | `a` | |
| `:max-iter` | `100000` | |
| `:check-termination` | `25` | |
| `:adaptive-rho` | `:kkt-error` | OSQP's default (`:iterations`) does not converge on some small linear problems |

Each OSQP run gets as `:max-iter` the smaller of the limit in effect and
what is left of a budget. OSQP's scaling stays on. A bound of `10^30` or more
is no bound to OSQP.

OSQP prints nothing of its iteration log unless `:verbose` is among the
settings. OSQP 1.0.0 still writes the line `Polishing not needed - no active
set detected at optimal point`, and its `ERROR in …` lines for a setup it
refuses, to the process's standard output (the C stream, not
`*standard-output*`), whatever `:verbose` is: a gap of the binding
`cl-stack-osqp` 1.0.0.0, not worked around here.

### The accuracy an answer states

A statement about what OSQP was asked for and what it measured, not a proof.

| Answer | Accuracy stated |
|---|---|
| `:optimal`, OSQP `:solved` | the larger of `a` and 100 times the looser of `:eps-abs` and `:eps-rel` in effect: `a` itself, unless the caller's settings loosen those tolerances beyond `a/100` |
| `:infeasible` | `:eps-prim-inf` in effect (`a`, or the caller's number) |
| `:unbounded` | the larger of `:eps-prim-inf` and `:eps-dual-inf` in effect |
| taken with `accept-answer` | the larger of the above and 100 times the largest of OSQP's `|prim-res|`, `|dual-res|` and `|duality-gap|`; it can be coarser than `1/1000`, which a caller's `(:accuracy-limit L)` then refuses |
| `:budget`, and the answers without OSQP | `a` |

Three problems are answered without OSQP, by exact arithmetic (and still not
marked exact): a constant row that is false, a variable whose lower bound is
above its upper bound, a problem with no variables.

### Answers

- `:optimal`: values, and duals in the protocol's sense and sign, for rows
  and for bounds (`(:lower x)`, `(:upper x)`); only exact zeros are left out.
- `:infeasible`: OSQP's certificate as Farkas multipliers, divided by its
  largest absolute entry.
- `:unbounded`: OSQP reports a direction of unbounded descent; the backend
  then runs the same rows with a zero objective for a feasible point (or for
  the certificate that there is none, which answers `:infeasible`). The ray
  is divided by its largest absolute entry. The iterations of both runs count.

### Restarts

When OSQP stops before its tolerances are met (an `-inaccurate` status, its
iteration limit, its time limit) the backend signals `osqp-not-converged`,
with the OSQP status and the statistics so far, inside two restarts:

- `continue` runs OSQP on from where it stopped, with the same limits again.
  After `:primal-infeasible-inaccurate` or `:dual-infeasible-inaccurate` there
  is nowhere to go on from: OSQP keeps no iterate in those statuses and its
  next run starts from zero, so with the same limit it would stop at the same
  place for ever. `continue` then gives that run one iteration limit more
  than the run that just ended (limit, 2·limit, 3·limit, … while the status
  stays one of the two), still within what is left of a budget. The
  statistics' `:iterations` remain the sum of the iterations OSQP made, the
  repeated ones included.
- `accept-answer` takes OSQP's verdict as it stands: the last iterate as
  `:optimal`, or the inaccurate certificate as `:infeasible` or as the ray of
  an `:unbounded` answer, with the coarser accuracy above.

Unhandled it is an error: the backend never returns an unconverged answer on
its own.

```lisp
(handler-bind ((osqp-not-converged #'accept-answer))
  (solve problem :backend (make-instance 'osqp-backend :settings '(:max-iter 40))))
```

Conditions of `cl-stack-osqp` (`osqp-error` and its subclasses) pass through
as they are.

### Budget

A step is one ADMM iteration, plus one closing step: a solve whose OSQP runs
make N iterations takes N + 1 steps, an answer without OSQP takes 1. Out of
steps, the backend calls `signal-budget-exceeded`; `(store-value n)` allows n
more and the solve starts again from the model; unhandled, the answer is a
`:budget` solution. With a budget of 0 OSQP is not run. Without a budget only
OSQP's `:max-iter` limits a run, and reaching it is `osqp-not-converged`.
When both are there, whichever comes first decides.

### Statistics

`(osqp-backend-statistics b)` is NIL before the first solve, then a plist for
the last one: `:iterations` (all runs), `:runs` (0, 1 or 2), `:status` and
`:polish` (OSQP's keywords of the last run; `:unsolved` and `:not-performed`
when OSQP was not run), `:prim-res`, `:dual-res`, `:duality-gap`,
`:rel-kkt-error` (its doubles, or NIL) and `:accuracy` (what the answer
states). No timings: the same problem gives the same statistics.

### Not offered

- No `:exact`, and the exact conformance suite is not claimed: the accepted
  suite of optimize-protocol 0.4.0 is the one this backend passes.
- No `:certificate`: the answers carry a certificate's data in doubles, which
  the exact `check-certificate` is not expected to accept.
- No tolerance keyword and no rounding to simple fractions.
- No `:integer`, `:core` or `:nonconvex`.
- No `:sessions`, `:strengths` or `:lex` of its own: they work through the
  protocol's stages and its re-solving session, in doubles, and an answer
  made by stages states no accuracy.
