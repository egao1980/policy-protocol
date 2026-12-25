---
system: policy-protocol
test-system: policy-protocol/tests
brief: ../cl-stack/docs/capabilities/logic.md
---

# policy-protocol 0.8.0: `policy-relations` (#21)

Brief section: "Relations a policy reads (policy-protocol 0.8.0)" in cl-stack `docs/capabilities/logic.md`, on cl-stack branch `agent/policy-relations-brief-3b7d` (check it out at `../cl-stack` or read it from that branch). Locked decisions there stay locked.

- `policy-relations` (exported): policy, layered policy or `defpolicy` name → the context relation names its rule conditions read; lower-case strings, each once, sorted by `string<`, a fresh list. Undefined name or other object: `policy-error`.
- `policy-rule-relations` (exported): the same for one `policy-rule`; defaults → NIL; not a `policy-rule` → `type-error`.
- Names as in model.lisp; thresholds read their atom's relation; `(op arg arg)` with plain arguments is an atom (relation `"<"` etc.); relations under `not` / `and` / `or` count; never arguments.
- Docstrings; a short semantics note in the `src/` file header where it lives.
- README "Changes" entry for 0.8.0, `:version "0.8.0"` in the `.asd`.

Acceptance: `tests/relations-test.lisp` (sealed) plus the existing suite, unchanged.

Out of scope: command-protocol's switch to `policy-relations` (separate issue on command-protocol after the release); relations of actions or resources.
