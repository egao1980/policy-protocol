# policy-protocol

Policies for cl-stack: permit / forbid / ask with feedback, resource patterns and context conditions, obligations, explicit layers where an inner layer only tightens, and decisions that carry their proof. A thin DSL (`defpolicy`, or the same model as JSON / TOML data) over [logic-protocol](https://github.com/egao1980/logic-protocol)'s analysable Datalog subset. Slice L1 of Track L.

Design: [cl-stack/docs/capabilities/logic.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/logic.md). 0.1.0 lands through team-solve: the contract is `tests/` plus the semantics in the `src/` file headers.

## Changes

### 0.3.0

- Thread safe: one policy (plain or layered) may be evaluated from many threads at once. Needs logic-protocol 0.3.0 (side-effect-free `:assume`); tests pin logic-backend-datalog 0.3.0 (#2).
- First compile and caches install under a per-policy lock, never held while the backend runs; the `defpolicy` registry and sexp read packages are locked too.
- `:budget` is per layer: a request on N layers may take N times the budget. Documented in `src/model.lisp`.
- Depends on `bordeaux-threads`.

### 0.2.0

- `(:exact "s")` resource pattern, JSON `{"exact": "s"}`: `*`, `?`, `\` are plain characters (#6).
- Named defaults: `:default (forbid :id "origin-not-allowed" :feedback "...")`, JSON `{"effect", "id", "feedback"}`. When no rule decides it is the deciding rule: `decision-rule`, `decision-feedback`, `decision-why-not`, `policy-explain`, proof. `policy-default-rule` (#7).
- Numeric thresholds: `(>= (in-progress client) 3)` holds on a context fact `(in-progress client 4)`; `<`, `<=`, `>`, `>=`, `=`; JSON `{">=": [["in-progress", "client"], 3]}` (#5).
- `policy-proof-text`: a decision's proof with rule ids, request values and conditions; no internal relations (#3).
- `load-policy` on sexp text: no uninterned symbols in rule or error forms; conditions canonical, so why-not literals read `("mode" "plan")`; `#n=` structure refused (#4).

## License

MIT — see [LICENSE](LICENSE).
