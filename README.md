# policy-protocol

Policies for cl-stack: permit / forbid / ask with feedback, resource patterns and context conditions, obligations, explicit layers where an inner layer only tightens, and decisions that carry their proof. A thin DSL (`defpolicy`, or the same model as JSON / TOML data) over [logic-protocol](https://github.com/egao1980/logic-protocol)'s analysable Datalog subset. Slice L1 of Track L.

Design: [cl-stack/docs/capabilities/logic.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/logic.md). 0.1.0 lands through team-solve: the contract is `tests/` plus the semantics in the `src/` file headers.

## Changes

### 0.9.0

- **Changed decision (#30).** A comparison that meets a present fact whose value is not a number makes the layer decide `:forbid`. Before, the rule was skipped, so `(forbid :id "too-risky" :when (>= (risk) 80))` let `((risk "high"))` and `((risk "90"))` through.
- The same for `permit`, `ask` and `forbid` rules, both combining modes, and inside `not` / `and` / `or`. Only rules whose action and resource match the request count. An absent fact stays an ordinary non-match.
- `decision-rule` is the first such rule; `decision-feedback` names the rule and the fact, never the value. `policy-explain` and `policy-proof-text` say it too.
- `policy-to-lisp` code decides the same. Regenerate committed code.

### 0.8.1

- The `policy-to-lisp` form holds no character objects (#28). 0.8.0 had `#\?`, which SBCL prints as `#\QUESTION_MARK` under `with-standard-io-syntax`; committed generated files are again plain portable text.

### 0.8.0

- `policy-relations` (#21): the context relations a policy's rule conditions read, every layer included. `(policy-relations p)` → `("mode" "risk")`: lower-case strings, each once, sorted, a fresh list. Takes a policy, a layered policy or a `defpolicy` name; anything else signals `policy-error`. Needs no logic backend.
- `policy-rule-relations`: the same for one `policy-rule`; defaults read nothing; not a rule signals `type-error`.
- Thresholds read their atom's relation; `(< a b)` with plain arguments is an atom (`"<"`); `not` / `and` / `or` are walked. The code `policy-to-lisp` writes reads only these relations.
- `policy-to-lisp` code checks its context as `evaluate-policy` does (#26). A fact like `(:mode nil)`, a logic variable, a character or nested-list argument, or a context that is not a proper list signals an `error` (a `simple-error`: the form loads without policy-protocol, so it cannot name `policy-request-error`). Before, `nil` read as the name `"nil"`.

### 0.7.1

- `policy-to-lisp` strings are plain `(simple-array character (*))` (#24). On SBCL fact names were base-strings, printed as `#A((n) BASE-CHAR . "...")` under `with-standard-io-syntax`, which CCL and ABCL cannot read. A form printed on SBCL now reads and runs on CCL and ABCL.

### 0.7.0

- `policy-to-lisp` (#22): a policy or layered policy → one plain `(defun NAME (CONTEXT) ...)` form to commit. It returns the effect and deciding rule id `evaluate-policy` gives on that context, and loads and runs without policy-protocol or a logic backend.
- The form holds only CL symbols, keywords and symbols of NAME's package (its locals are interned there), and strings and rationals. It prints and reads back `equal`; the same policy always gives the same form.
- Subset: rules on action `"*"` and resource `"*"` with no obligations; defaults for every action. An action glob, a resource pattern, an obligation or an action-scoped default signals the new `policy-compile-unsupported` (a `policy-error` with `policy-error-form` and `policy-error-reason`; no restarts).
- A NAME that is not a non-NIL symbol with a home package (`keyword` and `common-lisp` excluded) signals `type-error`.

### 0.6.1

- Budget `use-value` fails closed (#17): `use-value` on a `logic-budget-exceeded` inside `evaluate-policy` now abandons that layer, which decides `:forbid` with no rule and a feedback string. Before, the given value (e.g. `logic-error-partial`) was read as the layer's full answer and a forbid could come out `:no-decision`. `continue` is unchanged.
- `:path` and `:host` compare canonical forms (#18). `:path`: `.`/`..` segments and repeated slashes resolved on both sides; a resource whose `..` climbs above its start matches no `:path` rule. `:host`: ASCII lower-cased, one trailing dot dropped, on both sides. `(:path "")`, `(:path ".")`, `(:path "..")` and `(:host "")` now signal `policy-syntax-error`. Callers still resolve symlinks and the working directory.

### 0.6.0

- `load-policy` on sexp text reads through sexp-protocol 0.5.0 `safe-read-sexp` (#15): nothing is interned, not even `pkg::x` or a new keyword; `#.`, `#S`, `#+`/`#-`, `#:`, `#n=`, backquote and deep nesting signal `policy-syntax-error` with `use-value`.
- DSL words, `not` / `and` / `or`, comparisons and option keywords read as symbols; any other word as its downcased name: `(defpolicy plan-mode ...)` is named `"plan-mode"`, `(defpolicy "MyPolicy" ...)` keeps its case.
- A package-qualified symbol (`cl:car`) is refused now.
- Needs sexp-protocol 0.5.0.

### 0.5.0

- Real thresholds (logic-protocol#18): in `(OP (REL ARG...) N)`, N and the context value V may be any finite real. A float is read exactly, as `(rational x)`, so `(>= (risk tool) 0.9d0)` decides as the double comparison does, also at the edges. JSON and TOML numbers work the same way. NaN and infinities are refused.
- Explanations print a ratio a double holds exactly as that double (`0.9`), other ratios as `1/3`.
- `policy-to-json` writes such a ratio as a JSON number; a ratio no double holds (`1/3`) signals `policy-syntax-error`, so a round trip never moves a threshold.
- Needs logic-protocol 0.6.0.

### 0.4.1

- `policy-proof-text` (#12): a condition prints once. A lone comparison or atom shows the whole-condition line, then its fact and check.
- The action match is now a sibling of the resource match, printed before it.

### 0.4.0

- Action-scoped named defaults (#10): `(default (forbid :id "method-not-allowed" :for-action "method" :feedback "..."))`, several per policy. First default whose glob matches the action applies, else the default for every action, else no decision. A default for one action never fires for another.
- `:default` takes a list of defaults; several `(default ...)` clauses in the body do the same. JSON / TOML: `"default"` may be an array; objects take `"for-action"`.
- `policy-defaults`: named defaults in the order they are tried. `policy-default` / `policy-default-rule` still mean the default for every action.
- Reported like 0.3.0 named defaults: `decision-rule`, `decision-feedback`, `decision-default-p`, proof. `decision-why-not` of a default for another action is `:action`. `policy-explain` and `policy-proof-text` name the action.
- 0.3.0 single `:default` unchanged; `:action` on a default is still refused.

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
