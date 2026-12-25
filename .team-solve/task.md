---
system: policy-protocol
test-system: policy-protocol/tests
brief: ../cl-stack/docs/capabilities/logic.md
---

# policy-protocol 0.7.0: `policy-to-lisp` (#22)

Brief section: "Policies as plain Lisp (policy-protocol 0.7.0, contracted)" in `cl-stack/docs/capabilities/logic.md` (branch `agent/policy-to-lisp-brief-3936` of egao1980/cl-stack until it merges). Its locked decisions stay locked.

Implement:

- `policy-to-lisp` (exported): policy or layered policy → one `(defun FUNCTION-NAME (CONTEXT) ...)` form; the function returns effect and deciding rule id exactly as `evaluate-policy` decides on that context.
- `policy-compile-unsupported` (exported), a `policy-error` with `policy-error-form` and `policy-error-reason`, for rules outside the subset (action glob, resource pattern, obligations) and action-scoped defaults.
- `type-error` for a FUNCTION-NAME that is not a non-NIL symbol.
- The form: only CL symbols, keywords and symbols of FUNCTION-NAME's package; only conses, symbols, strings, characters, rationals; print / read round trip; deterministic; no logic backend needed to generate or to run.
- README "Changes" entry for 0.7.0, `:version "0.7.0"` in the `.asd`.

Acceptance: `tests/to-lisp-test.lisp` (sealed) plus the existing suite, unchanged.

Out of scope: action globs, resource patterns, obligations and feedback in generated code (later slice); proofs or `policy-explain` text from the generated function.
