(in-package #:policy-protocol)

;;; POLICY-EXPLAIN: the trace as text, for people and for the model.
;;;
;;; The text is English prose, one line per sentence, and always contains:
;;;   - the effect, downcased ("permit", "ask", "forbid", "no decision");
;;;   - for a rule decision: the deciding rule's id, its resource pattern
;;;     unless it is "*" (a glob as a quoted string, ~S; other patterns as
;;;     their canonical form, ~S), the deciding resource as a quoted string
;;;     (~S), and its condition when it has one, rendered in the canonical
;;;     lower-case surface form: atoms (rel arg...) with names bare and
;;;     integers as digits, a ratio a double holds exactly as
;;;     that double (0.9), any other ratio as N/D, (not C), (and C...), (or C...); e.g.
;;;     "(not (sandbox confined))";
;;;   - the feedback, when the decision has any;
;;;   - for a layered policy: the deciding layer's name (when it has one);
;;;   - for a default: the word "default", and for a named default its id
;;;     and, for an action-scoped one, its action glob as a quoted string;
;;;   - for :no-decision: the words "no rule";
;;;   - for unmet obligations: the word "obligation" and each unmet kind.

(defun %value-text (x)
  "One argument as text: a ratio that a double holds exactly prints as that
double (the 0.9 a policy was written with), any other ratio as N/D,
integers as digits, names bare."
  (if (and (rationalp x) (not (integerp x))
           (= x (rational (float x 1d0))))
      (let ((*read-default-float-format* 'double-float))
        (princ-to-string (float x 1d0)))
      (princ-to-string x)))

(defun %render-condition (c)
  "Canonical condition C in the lower-case surface form."
  (case (and (keywordp (first c)) (first c))
    (:not (format nil "(not ~A)" (%render-condition (second c))))
    ((:< :<= :> :>= :=)
     (format nil "(~A ~A ~A)" (symbol-name (first c)) (%render-condition (second c))
             (%value-text (third c))))
    ((:and :or) (format nil "(~(~A~)~{ ~A~})" (first c) (mapcar #'%render-condition (rest c))))
    (t (format nil "(~{~A~^ ~})" (mapcar #'%value-text c)))))

(defun %effect-text (effect)
  (if (eq effect :no-decision) "no decision" (string-downcase (symbol-name effect))))

(defun %write-explanation (decision s)
  (let ((rule (decision-rule decision))
        (layer (decision-layer decision)))
    (format s "Decision: ~A.~%" (%effect-text (decision-effect decision)))
    (when (and layer (policy-name layer))
      (format s "Deciding layer: ~A.~%" (policy-name layer)))
    (cond ((and rule (decision-default-p decision))
           (format s "No rule decided; the layer's default ~A (~A)~@[ for action ~S~] applies.~%"
                   (policy-rule-id rule) (%effect-text (policy-rule-effect rule))
                   (let ((glob (policy-rule-action rule)))
                     (and (not (equal glob "*")) glob))))
          ((and rule (%trace-bad-fact (find layer (decision-trace decision) :key #'trace-policy)))
           (format s "Deciding rule: ~A cannot compare a value that is not a number, on resource ~S; the layer forbids.~%"
                   (policy-rule-id rule) (decision-resource decision)))
          (rule
           (format s "Deciding rule: ~A (~A) on resource ~S.~%"
                   (policy-rule-id rule) (%effect-text (policy-rule-effect rule))
                   (decision-resource decision))
           (let ((pattern (policy-rule-resource rule)))
             (unless (equal pattern "*")
               (format s "Resource pattern: ~S.~%" pattern)))
           (let ((c (%rule-canonical-condition rule)))
             (when c
               (format s "Condition: ~A.~%" (%render-condition c)))))
          ((decision-default-p decision)
           (format s "No rule decided; the layer's default effect applies.~%"))
          ((and (decision-layer decision)
                (some #'%trace-abandoned-p (decision-trace decision)))
           (format s "The deciding layer's query was abandoned on its budget; it forbids.~%"))
          (t
           (format s "There is no rule that decides this request; the caller's default applies.~%")))
    (when (decision-unmet-obligations decision)
      (format s "Unmet obligation kinds (the caller does not honour them):~{ ~A~}.~%"
              (remove-duplicates (mapcar #'first (decision-unmet-obligations decision))
                                 :test #'equal :from-end t)))
    (when (decision-feedback decision)
      (format s "Feedback: ~A~%" (decision-feedback decision)))))

(defun policy-explain (decision &optional stream)
  "Render DECISION's trace (see the file header). With STREAM, write there and
return NIL; else return the string."
  (if stream
      (progn (%write-explanation decision stream) nil)
      (with-output-to-string (s) (%write-explanation decision s))))

;;; POLICY-PROOF-TEXT: a decision's proof in policy terms (rule ids, the
;;; request's action and resources, conditions in the surface form above),
;;; one line per proof step, each premise indented two spaces under the step
;;; it supports. Under a rule: the action match, the resource match, then the
;;; condition. A step that restates its parent's condition (a lone conjunct,
;;; a comparison under its leaf) is left out: each condition prints once.
;;; Lines:
;;;   rule ID (EFFECT) applies to resource "R"
;;;   action "A" matches rule ID's action "GLOB"
;;;   resource "R" matches rule ID's resource pattern PATTERN
;;;   rule ID's condition holds: C        (C: the whole condition)
;;;   C holds                             (C: a part of it)
;;;   context fact (REL ARG...)
;;;   no context fact (REL ARG...)        (a negated atom)
;;;   (OP (REL ARG...) N) holds           (a comparison; its premise is the
;;;                                       context fact, then check (OP V N))
;;;   no context fact satisfies (OP (REL ARG...) N)   (a negated comparison)
;;;   rule ID cannot compare (OP (REL ARG...) N) on resource "R": the value
;;;                                       is not a number   (a layer that
;;;                                       forbids for it, in place of "applies")
;;;   request action "A" / request resource "R" / host suffix "S" of "R"
;;;   check (BUILTIN ARG...)              (glob, prefix, comparisons)
;;;   no rule decided; default ID (EFFECT) applies
;;;   action "A" matches default ID's action "GLOB"
;;;   action "A" does not match default ID's action "GLOB"   (an earlier
;;;                                       action-scoped default)
;;; The request action fact carries the action twice (as given, and with
;;; backslashes as slashes, which the globs read): it prints once.

(defun %rule-label (policy i)
  (policy-rule-id (aref (%rule-vector policy) i)))

(defun %node-condition (policy i n)
  "The canonical condition node N of rule I stands for (0: the whole one)."
  (let ((c (%rule-canonical-condition (aref (%rule-vector policy) i))))
    (if (eql n 0)
        c
        (cdr (assoc n (nth-value 1 (%condition-rules i (%condition-conjuncts c))))))))

(defun %node-text (policy i n)
  (let ((c (%node-condition policy i n)))
    (if c (%render-condition c) "?")))

(defun %node-comparison (policy i n)
  "The comparison of node N, without the negation pushed onto it."
  (let ((c (%node-condition policy i n)))
    (if (eq (first c) :not) (second c) c)))

(defun %cmp-text (policy i n)
  (%render-condition (%node-comparison policy i n)))

(defun %pattern-text (pattern)
  (format nil "~S" pattern))

(defun %proof-line (policy request fact)
  (let ((resources (request-resources request)))
    (flet ((res (p) (nth p resources)))
      (case (first fact)
        (%applies (destructuring-bind (i e p) (rest fact)
                    (format nil "rule ~A (~A) applies to resource ~S"
                            (%rule-label policy i) (%effect-text e) (res p))))
        (%action (let ((r (aref (%rule-vector policy) (second fact))))
                   (format nil "action ~S matches rule ~A's action ~S"
                           (request-action request) (policy-rule-id r) (policy-rule-action r))))
        (%resource (let ((r (aref (%rule-vector policy) (second fact))))
                     (format nil "resource ~S matches rule ~A's resource pattern ~A"
                             (res (third fact)) (policy-rule-id r)
                             (%pattern-text (policy-rule-resource r)))))
        (%holds (destructuring-bind (i n) (rest fact)
                  (if (eql n 0)
                      (format nil "rule ~A's condition holds: ~A"
                              (%rule-label policy i) (%node-text policy i 0))
                      (format nil "~A holds" (%node-text policy i n)))))
        (%cmp (format nil "~A holds" (%cmp-text policy (second fact) (third fact))))
        (%bad (destructuring-bind (i n p) (rest fact)
                (format nil "rule ~A cannot compare ~A on resource ~S: the value is not a number"
                        (%rule-label policy i) (%cmp-text policy i n) (res p))))
        (%ctx (format nil "context fact ~A" (%render-condition (rest fact))))
        (%not-number (format nil "~A is not a number" (%value-text (second fact))))
        (%req-action (format nil "request action ~S" (second fact)))
        (%req-resource (format nil "request resource ~S" (third fact)))
        (%req-path (format nil "path ~S of ~S" (third fact) (res (second fact))))
        (%req-host (format nil "host ~S of ~S" (third fact) (res (second fact))))
        (%req-host-suffix (format nil "host suffix ~S of ~S" (third fact) (res (second fact))))
        (%default (let ((d (%default-label policy (third fact))))
                    (format nil "no rule decided; default~@[ ~A~] (~A) applies"
                            d (%effect-text (second fact)))))
        (%default-action (format nil "action ~S matches ~A"
                                 (request-action request)
                                 (%default-action-text policy (second fact))))
        (t (format nil "~(~S~)" fact))))))

(defun %default-label (policy k)
  "The id of default K, or NIL for a plain default."
  (let ((r (third (aref (%default-vector policy) k))))
    (and r (policy-rule-id r))))

(defun %default-action-text (policy k)
  (let ((entry (aref (%default-vector policy) k)))
    (format nil "default~@[ ~A~]'s action ~S" (%default-label policy k) (second entry))))

(defun %negated-line (policy request fact)
  (case (first fact)
    (%default-action (format nil "action ~S does not match ~A"
                             (request-action request)
                             (%default-action-text policy (second fact))))
    (%ctx (format nil "no context fact ~A" (%render-condition (rest fact))))
    (%cmp (format nil "no context fact satisfies ~A"
                  (%cmp-text policy (second fact) (third fact))))
    (%decided-by-rule "no rule decided the request")
    (t (format nil "not ~(~S~)" fact))))

(defun %builtin-text (b)
  (if (and (consp b) (symbolp (first b)) (string= (symbol-name (first b)) "NOT"))
      (format nil "(not ~A)" (%builtin-text (second b)))
      (format nil "(~(~A~)~{ ~A~})" (symbol-name (first b))
              (mapcar (lambda (x) (if (realp x) (%value-text x) (prin1-to-string x))) (rest b)))))

(defun %indent (s depth)
  (write-string (make-string (* 2 depth) :initial-element #\Space) s))

(defun %fact-of (proof) (logic-protocol:proof-fact proof))

(defun %same-condition-p (policy parent child)
  "CHILD restates PARENT's condition: a lone conjunct under the whole one,
or a comparison under its leaf."
  (let ((pf (%fact-of parent)) (cf (%fact-of child)))
    (and (eq (first pf) '%holds)
         (member (first cf) '(%holds %cmp))
         (eql (second pf) (second cf))
         (string= (%node-text policy (second pf) (third pf))
                  (if (eq (first cf) '%cmp)
                      (%cmp-text policy (second cf) (third cf))
                      (%node-text policy (second cf) (third cf)))))))

(defun %write-premises (policy request proof s depth)
  "PROOF's premises, negations and checks at DEPTH. A premise restating
PROOF's condition is spliced in; (%action I) shows once, before the
resource match, as its sibling."
  (let ((kind (first (%fact-of proof))))
    (dolist (p (logic-protocol:proof-premises proof))
      (let ((pk (first (%fact-of p))))
        (cond ((and (member kind '(%holds %cmp %resource)) (eq pk '%action)))
              ((%same-condition-p policy proof p)
               (%write-premises policy request p s depth))
              (t
               (when (and (eq kind '%applies) (eq pk '%resource))
                 (dolist (a (logic-protocol:proof-premises p))
                   (when (eq (first (%fact-of a)) '%action)
                     (%write-proof policy request a s depth))))
               (%write-proof policy request p s depth)))))
    (dolist (n (logic-protocol:proof-negated proof))
      (%indent s depth)
      (write-line (%negated-line policy request n) s))
    (dolist (b (logic-protocol:proof-builtins proof))
      (%indent s depth)
      (format s "check ~A~%" (%builtin-text b)))))

(defun %write-proof (policy request proof s depth)
  (%indent s depth)
  (write-line (%proof-line policy request (%fact-of proof)) s)
  (%write-premises policy request proof s (1+ depth)))

(defun policy-proof-text (decision &optional stream)
  "DECISION's proof (or a POLICY-TRACE's) in policy terms, as text (see
above); NIL when it has none. With STREAM, write there and return NIL."
  (let* ((trace (etypecase decision
                  (policy-trace decision)
                  (decision (find (decision-layer decision) (decision-trace decision)
                                  :key #'trace-policy))))
         (proof (and trace (trace-proof trace))))
    (when proof
      (flet ((write-it (s)
               (%write-proof (trace-policy trace) (%trace-request trace) proof s 0)))
        (if stream
            (progn (write-it stream) nil)
            (with-output-to-string (s) (write-it s)))))))
