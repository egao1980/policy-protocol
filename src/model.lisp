(in-package #:policy-protocol)

;;; The policy model (brief: logic.md, "policy-protocol" and "Policy
;;; combining", locked). Everything below is normative for 0.2.0.
;;;
;;; NAMES. In conditions, context facts and obligations every symbol or
;;; string constant is a NAME, compared case-insensitively: it is normalized
;;; to (STRING-DOWNCASE (STRING x)). So :sandbox.failIfUnavailable,
;;; SANDBOX.FAILIFUNAVAILABLE and "sandbox.failIfUnavailable" are the same
;;; name, "sandbox.failifunavailable". Numbers stay numbers: rationals as
;;; they are, a float read exactly as (RATIONAL X) (logic-protocol's
;;; EXACT-FORM; since 0.5.0), compared with =. Nothing a policy or a request holds
;;; is ever interned: data loaded from
;;; JSON / TOML / sexp text stays strings (see load.lisp). Actions and
;;; resources are NOT names: they are case-sensitive strings.
;;;
;;; RULES. (EFFECT &key id action resource when obligation obligations
;;; feedback), EFFECT one of PERMIT, ASK, FORBID (by SYMBOL-NAME, any
;;; package); the policy's effect keywords are :PERMIT, :ASK, :FORBID.
;;;   :id          string; default "rule-<i>", I its 0-based position among
;;;                the policy's rules (after SKIP-RULE removals). Ids are
;;;                unique within a policy (a duplicate is a syntax error).
;;;   :action      a glob (string) on the tool / action name; default "*".
;;;   :resource    a resource pattern (below); default "*".
;;;   :when        a condition (below) over the request's context; default:
;;;                always true.
;;;   :obligation  one obligation (KIND ARG...), e.g. (:run :confined);
;;;   :obligations a list of them. Both may be given; :obligation comes
;;;                first. Only PERMIT rules carry obligations.
;;;   :feedback    string: what the model is told on an ask / forbid.
;;; Any other key, a missing value, a value of the wrong type, an unknown
;;; effect: POLICY-SYNTAX-ERROR (restarts SKIP-RULE, USE-VALUE).
;;;
;;; RESOURCE PATTERNS (canonical form in parentheses):
;;;   "glob" / (:glob "glob")  ("glob") whole-value glob, ai-agent-protocol's
;;;            PERMISSION-GLOB-MATCH-P exactly: * any run (including / and the
;;;            empty run), ? one character, any other character itself;
;;;            backslashes count as slashes on both sides; a pattern ending in
;;;            " *" also matches the bare command ("git status *" matches
;;;            "git status"). Actions use the same glob.
;;;   (:prefix "git ")  ((:prefix "git ")) the resource starts with the
;;;            string (case-sensitive, no backslash rewriting).
;;;   (:path "src")  ((:path "src")) both sides canonical first: backslashes
;;;            as slashes, empty and "." segments dropped, ".." resolved ("/.."
;;;            is "/"); a resource whose ".." climbs above its start matches no
;;;            :path rule. Then the resource equals the path or starts with
;;;            path + "/". "src" matches "src", "src/a/b", "src\\a", "./src//a"
;;;            and "lib/../src/a", not "srcx/a", "lib/src" or "src/../etc".
;;;            "/" matches every absolute resource. A pattern that names no
;;;            directory ("", ".", "a/..", "..") is a POLICY-SYNTAX-ERROR.
;;;            Text only: callers resolve symbolic links and the working
;;;            directory themselves.
;;;   (:host "example.com")  ((:host "example.com")) the resource is the
;;;            host or a subdomain of it: equal, or ends with "." + host,
;;;            both sides with ASCII letters lower-cased and one trailing "."
;;;            dropped. An empty host pattern is a POLICY-SYNTAX-ERROR. No URL
;;;            parsing or IDNA mapping: the resource is a host name (callers
;;;            pass A-labels for non-ASCII names).
;;;   (:exact "X-*")  ((:exact "X-*")) the resource equals the string, character
;;;            for character: no wildcards, no backslash rewriting. For data
;;;            whose *, ? or \ are plain characters (CORS header names).
;;;
;;; CONDITIONS (canonical form in parentheses):
;;;   (REL ARG...)    (("rel" "arg"...)) holds when the request's context has
;;;                   a fact with the same name and arity and equal arguments
;;;                   (names normalized). REL is a symbol other than NOT, AND,
;;;                   OR; ARGs are symbols, strings or numbers. No logic
;;;                   variables (?x), no nested lists.
;;;   (OP (REL ARG...) N)  ((:OP ("rel" "arg"...) N)) a numeric threshold: OP is
;;;                   <, <=, >, >= or = (by SYMBOL-NAME), N a finite real. Holds
;;;                   when the context has some fact (REL ARG... V), one
;;;                   argument longer than the atom, whose V is a number with
;;;                   V OP N (e.g. (>= (in-progress client) 3) and the fact
;;;                   (in-progress client 4)). With no such fact the comparison
;;;                   is false (its negation true). A fact (REL ARG... V) whose V
;;;                   is no number makes the layer :FORBID (NOT A NUMBER, below).
;;;                   (OP ARG ARG) with plain arguments stays an atom.
;;;   (not C)         ((:not C))
;;;   (and C C...)    ((:and C...)) at least one operand
;;;   (or C C...)     ((:or C...)) at least one operand
;;; NOT / AND / OR by SYMBOL-NAME.
;;;
;;; OBLIGATIONS. (KIND ARG...), KIND and ARGs names or integers; canonical
;;; form: the normalized list, ("run" "confined"). A permit decision carries
;;; its obligations; the caller must honour each one or treat the decision as
;;; a forbid. EVALUATE-POLICY's :OBLIGATIONS (default *POLICY-OBLIGATIONS*)
;;; lists the kinds the caller honours (names); a permit carrying any other
;;; kind becomes :FORBID (fail closed): DECISION-UNMET-OBLIGATIONS lists the
;;; unhonoured obligations, DECISION-OBLIGATIONS is NIL, DECISION-FEEDBACK
;;; names each unmet kind, DECISION-RULE stays the permit rule.
;;;
;;; REQUESTS. A POLICY-REQUEST, or a plist (:action A :resource R) /
;;; (:action A :resources (R...)) with optional :context (FACT...). ACTION is
;;; a string; resources are strings (NIL or no resources means ("*"), as in
;;; ai-agent-protocol); a context fact is a ground atom (REL ARG...) as in
;;; conditions. Anything else signals POLICY-REQUEST-ERROR.
;;;
;;; ONE POLICY, ONE REQUEST. A rule APPLIES TO a resource when its action
;;; glob matches the action, its resource pattern matches that resource, and
;;; its condition holds. A resource is UNDECIDED when no rule applies to it.
;;; Strictness: :forbid > :ask > :permit.
;;;   :forbid-overrides (default) Per resource, the strictest effect of the
;;;       rules applying to it. The policy's effect is the strictest over the
;;;       resources, except that when it would be :permit and some resource
;;;       is undecided it is :no-decision. The DECIDING RESOURCE is the first
;;;       resource (request order) whose effect is the policy's effect; the
;;;       DECIDING RULE the first rule (policy order) applying to it with
;;;       that effect. Obligations of a :permit: those of every permit rule
;;;       applying to any resource, policy order, without EQUAL duplicates.
;;;   :last-match  Per resource, the effect of the LAST rule (policy order)
;;;       applying to it. Across resources exactly as above (strictest;
;;;       :permit with an undecided resource → :no-decision) — this is
;;;       ai-agent-protocol's PERMISSION-RULES-EFFECT. The deciding resource is
;;;       the first one reaching the policy's effect, the deciding rule its
;;;       last match. Obligations of a :permit: the last match of each
;;;       resource, resource order, without EQUAL duplicates.
;;;   No rule applies to any resource, or the :no-decision above: the
;;;   policy's :DEFAULT effect when it has one (DECISION-DEFAULT-P true, no
;;;   obligations), else :NO-DECISION (the caller applies its own default).
;;;   A plain default (:default :forbid) has no deciding rule. A NAMED
;;;   DEFAULT, :default (forbid :id "origin-not-allowed" :feedback "..."),
;;;   takes only :id (default "default", unique among the rule ids) and
;;;   :feedback; it is POLICY-DEFAULT-RULE (POLICY-DEFAULT is its effect), and
;;;   when it applies it is the deciding rule: DECISION-RULE, its feedback,
;;;   a proof of the default, and named by POLICY-EXPLAIN. It is not one of
;;;   POLICY-RULES. Its DECISION-WHY-NOT is NIL when it decided, else
;;;   :OVERRIDDEN (a rule decided).
;;;   ACTION-SCOPED DEFAULTS (0.4.0). A named default may take :for-action
;;;   GLOB (an action glob, as a rule's :action; default "*"): it applies
;;;   only to requests whose action matches. A policy has any number of
;;;   scoped defaults and at most one default for every action (a plain
;;;   effect or a named default without :for-action). When no rule decides,
;;;   the first scoped default (policy order) whose glob matches the action
;;;   applies; else the default for every action; else :NO-DECISION. So a
;;;   default for one action never fires for another. Two scoped defaults
;;;   with the same glob, or two defaults for every action: syntax error.
;;;   A scoped default's id defaults to "default-<glob>"; ids are unique
;;;   among rules and defaults. POLICY-DEFAULT and POLICY-DEFAULT-RULE
;;;   describe the default for every action only; POLICY-DEFAULTS lists the
;;;   named defaults in the order they are tried (scoped ones, then the
;;;   named default for every action); POLICY-RULE-ACTION of a default is
;;;   its glob. A scoped default is reported like the named default above;
;;;   its DECISION-WHY-NOT, when it did not decide: :ACTION when its glob
;;;   does not match the action, else :OVERRIDDEN (a rule or an earlier
;;;   default decided).
;;;
;;; NOT A NUMBER (0.9.0). A comparison (OP (REL ARG...) N) in a rule whose
;;; action matches and whose resource pattern matches some resource, met by a
;;; context fact (REL ARG... V) with V no number, makes the layer decide
;;; :FORBID, whatever the rule's effect, the combining mode, the rest of the
;;; condition and the other rules (a rule that cannot be checked is neither
;;; skipped nor true). The first such rule (policy order) is the deciding
;;; rule; the feedback names it and the fact, never the value, in place of
;;; the rule's own feedback. An absent fact is an ordinary non-match.
;;;
;;; LAYERS. MAKE-LAYERED-POLICY takes layers outer first (a layered policy
;;; given as a layer is flattened in place). Each layer is evaluated on its
;;; own (with its own combining mode and default); then, starting from the
;;; outermost layer's effect, each inner layer can only TIGHTEN: an inner
;;; :ask or :forbid replaces the running effect when it is stricter (or the
;;; running effect is :no-decision); an inner :permit or :no-decision never
;;; changes it. So an inner permit cannot turn an outer :no-decision (the
;;; caller's default, which may be an ask) into a permit. The DECIDING LAYER
;;; is the outermost layer whose own effect equals the result (NIL when the
;;; result is :no-decision); its deciding rule, resource, feedback and
;;; DEFAULT-P are the decision's. A plain POLICY is its own only layer:
;;; DECISION-LAYER is the policy itself, or NIL for :no-decision. Obligations of a :permit
;;; result: those of every layer whose own effect is :permit, outer first,
;;; without EQUAL duplicates.
;;;
;;; DECISIONS. DECISION-EFFECT is :permit, :ask, :forbid or :no-decision.
;;; DECISION-FEEDBACK is the deciding rule's feedback for an ask / forbid
;;; (NIL for a permit, a plain default or no decision), or the unmet-obligation
;;; text. DECISION-PROOF is the deciding layer's TRACE-PROOF. DECISION-TRACE
;;; is one POLICY-TRACE per layer, outer first (one entry for a plain
;;; policy): that layer's own effect, deciding rule, deciding resource,
;;; DEFAULT-P, the rules that applied to some resource (policy order), and
;;; TRACE-PROOF: a logic-protocol PROOF of the deciding rule applying (its
;;; base facts include the request facts it used; for a named default, of
;;; the default applying), NIL when no rule decided. POLICY-PROOF-TEXT
;;; renders it in policy terms (explain.lisp).
;;;
;;; WHY NOT. (DECISION-WHY-NOT decision rule), RULE a POLICY-RULE or a rule
;;; id (searched in the layers, outer first): NIL when RULE is its layer's
;;; deciding rule. Otherwise a POLICY-WHY-NOT whose REASON is the first of:
;;;   :action      its action glob does not match the action;
;;;   :resource    its resource pattern matches none of the resources;
;;;   :condition   its condition is false; LITERAL is the first top-level
;;;                conjunct that is false, as written in the rule (a
;;;                condition that is not an AND is its own only conjunct);
;;;                for a policy read from text (LOAD-POLICY), the rule's
;;;                condition is canonical, so the literal is too;
;;;   :overridden  it applied, and another rule (or a stricter effect)
;;;                decided.
;;;
;;; EVALUATION is on logic-protocol: a policy compiles once (POLICY-PROGRAM,
;;; on first use, with logic-protocol:*LOGIC-BACKEND*) to a program in the
;;; analysable subset (stratified Datalog, built-ins =, /=, <, <=, >, >=,
;;; glob, prefix only). Each request is evaluated with :ASSUME (the
;;; request's facts hold for that call only), so the program is never
;;; rebuilt or changed by a request: same object, same base facts afterwards. EVALUATE-POLICY's
;;; :BUDGET (a logic-protocol budget designator) bounds each LAYER's query,
;;; not the request as a whole: a request on N layers may take up to N times
;;; BUDGET (logic-protocol meters one call; a layer is one call). The
;;; one-time compilation and the deciding rule's proof are not metered.
;;; LOGIC-BUDGET-EXCEEDED and LOGIC-NO-BACKEND propagate with their
;;; restarts. For LOGIC-BUDGET-EXCEEDED: CONTINUE finishes the evaluation
;;; with the right decision; USE-VALUE (whatever its value) abandons that
;;; layer, which then decides :FORBID with no rule and a feedback string
;;; saying so: a partial answer is never taken as a decision.
;;;
;;; THREADS. One policy (plain or layered) may be evaluated from many
;;; threads at once: EVALUATE-POLICY, DECISION-WHY-NOT, POLICY-EXPLAIN,
;;; POLICY-PROOF-TEXT. Requests only read the shared program (:ASSUME is
;;; side-effect free from logic-protocol 0.3.0). The first use compiles the
;;; program; threads that race may each compile, and all get the first one
;;; stored. DEFPOLICY, FIND-POLICY and LOAD-POLICY are safe too. No lock is
;;; held while the logic backend or caller code runs. Building a policy and
;;; evaluating it are separate: a policy is never changed after it is made.

(defvar *policy-obligations* '(:run)
  "Obligation kinds (names) the caller honours: the default of
EVALUATE-POLICY's :OBLIGATIONS. A permit carrying another kind is a forbid.")

(defclass policy ()
  ((name :initarg :name :initform nil :reader policy-name
         :documentation "A string (a DEFPOLICY symbol's name, downcased) or NIL.")
   (combining :initarg :combining :initform :forbid-overrides :reader policy-combining
              :documentation ":FORBID-OVERRIDES or :LAST-MATCH.")
   (default :initarg :default :initform nil :reader policy-default
            :documentation "The default for every action: NIL, :PERMIT, :ASK or :FORBID.")
   (default-rule :initarg :default-rule :initform nil :reader policy-default-rule
                 :documentation "The named default (a POLICY-RULE: effect, id,
feedback; action and resource \"*\"), or NIL.")
   (scoped-defaults :initarg :scoped-defaults :initform '() :reader %policy-scoped-defaults
                    :documentation "Action-scoped named defaults (POLICY-RULEs whose
action is the :for-action glob), in the order they are tried.")
   (rules :initarg :rules :initform '() :reader policy-rules
          :documentation "POLICY-RULEs in order.")
   (program :initform nil :accessor %policy-program
            :documentation "The compiled logic-protocol program, or NIL until first use.")
   (extra :initform nil :accessor %policy-extra
          :documentation "Free for the implementation (caches).")
   (lock :initform (bt2:make-lock :name "policy") :reader %policy-lock
         :documentation "Guards PROGRAM and EXTRA while they are first set."))
  (:documentation "One policy layer: rules, a combining mode, an optional default."))

(defun policy-defaults (policy)
  "POLICY's named defaults in the order they are tried: the action-scoped
ones, then the named default for every action (POLICY-DEFAULT-RULE)."
  (append (%policy-scoped-defaults policy)
          (and (policy-default-rule policy) (list (policy-default-rule policy)))))

(defmethod print-object ((p policy) stream)
  (print-unreadable-object (p stream :type t :identity t)
    (format stream "~@[~A ~]~S, ~D rule~:P"
            (policy-name p) (policy-combining p) (length (policy-rules p)))))

(defclass layered-policy ()
  ((layers :initarg :layers :initform '() :reader layered-policy-layers
           :documentation "POLICY objects, outer first, flattened."))
  (:documentation "Layers where an inner layer only tightens (see the header)."))

(defmethod policy-name ((p layered-policy)) nil)

(defclass policy-rule ()
  ((id :initarg :id :reader policy-rule-id)
   (effect :initarg :effect :reader policy-rule-effect)
   (action :initarg :action :initform "*" :reader policy-rule-action)
   (resource :initarg :resource :initform "*" :reader policy-rule-resource
             :documentation "The canonical resource pattern.")
   (condition :initarg :condition :initform nil :reader policy-rule-condition
              :documentation "The condition as written (NIL: always true).")
   (obligations :initarg :obligations :initform '() :reader policy-rule-obligations
                :documentation "Canonical obligations, in order.")
   (feedback :initarg :feedback :initform nil :reader policy-rule-feedback)
   (form :initarg :form :initform nil :reader policy-rule-form
         :documentation "The rule as written (a DSL form, or the canonical form
for data sources)."))
  (:documentation "One permit / ask / forbid rule."))

(defmethod print-object ((r policy-rule) stream)
  (print-unreadable-object (r stream :type t)
    (format stream "~A ~S ~S ~S" (policy-rule-id r) (policy-rule-effect r)
            (policy-rule-action r) (policy-rule-resource r))))

(defclass policy-request ()
  ((action :initarg :action :reader request-action)
   (resources :initarg :resources :initform '("*") :reader request-resources)
   (context :initarg :context :initform '() :reader request-context))
  (:documentation "One tool call: an action, the resources it touches, context facts."))

(defclass decision ()
  ((effect :initarg :effect :reader decision-effect)
   (obligations :initarg :obligations :initform '() :reader decision-obligations)
   (unmet :initarg :unmet-obligations :initform '() :reader decision-unmet-obligations)
   (feedback :initarg :feedback :initform nil :reader decision-feedback)
   (rule :initarg :rule :initform nil :reader decision-rule)
   (layer :initarg :layer :initform nil :reader decision-layer
          :documentation "The deciding layer (a POLICY), or NIL.")
   (resource :initarg :resource :initform nil :reader decision-resource)
   (default-p :initarg :default-p :initform nil :reader decision-default-p)
   (proof :initarg :proof :initform nil :reader decision-proof)
   (trace :initarg :trace :initform '() :reader decision-trace)
   (request :initarg :request :initform nil :reader %decision-request))
  (:documentation "The result of EVALUATE-POLICY (see the header)."))

(defmethod print-object ((d decision) stream)
  (print-unreadable-object (d stream :type t)
    (format stream "~S~@[ by ~A~]" (decision-effect d)
            (and (decision-rule d) (policy-rule-id (decision-rule d))))))

(defclass policy-trace ()
  ((policy :initarg :policy :reader trace-policy)
   (effect :initarg :effect :reader trace-effect)
   (rule :initarg :rule :initform nil :reader trace-rule)
   (resource :initarg :resource :initform nil :reader trace-resource)
   (default-p :initarg :default-p :initform nil :reader trace-default-p)
   (proof :initarg :proof :initform nil :reader trace-proof)
   (applicable :initarg :applicable :initform '() :reader trace-applicable-rules)
   (request :initarg :request :initform nil :reader %trace-request)
   (abandoned-p :initarg :abandoned-p :initform nil :reader %trace-abandoned-p
                :documentation "True when the layer's query was abandoned on its budget.")
   (bad-fact :initarg :bad-fact :initform nil :reader %trace-bad-fact
             :documentation "The canonical atom (REL ARG...) whose value is no number, when
that made the layer :FORBID; else NIL."))
  (:documentation "One layer's part of a decision."))

(defclass policy-why-not ()
  ((rule :initarg :rule :reader policy-why-not-rule)
   (reason :initarg :reason :reader policy-why-not-reason
           :documentation ":ACTION, :RESOURCE, :CONDITION or :OVERRIDDEN.")
   (literal :initarg :literal :initform nil :reader policy-why-not-literal))
  (:documentation "Why a rule did not decide (see the header)."))

(defmethod print-object ((w policy-why-not) stream)
  (print-unreadable-object (w stream :type t)
    (format stream "~A ~S~@[ ~S~]" (policy-rule-id (policy-why-not-rule w))
            (policy-why-not-reason w) (policy-why-not-literal w))))
