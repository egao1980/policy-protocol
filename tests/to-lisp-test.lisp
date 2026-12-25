(in-package #:policy-protocol/tests)

;;; POLICY-TO-LISP (#22, contract): a policy as one plain DEFUN. The function
;;; takes a request context and returns the effect and the deciding rule id,
;;; as EVALUATE-POLICY decides them; it needs neither policy-protocol nor a
;;; logic backend. Expected values come from EVALUATE-POLICY (the oracle) over
;;; every subset of a small fact universe, plus a few literal rows.

(defpackage #:policy-protocol/tests/compiled
  (:use #:cl))

(defparameter *sink* nil
  "Holds results so the compiler cannot drop a call.")

(defun compiled-name (name)
  (intern (string-upcase name) '#:policy-protocol/tests/compiled))

(defparameter *sandbox-form*
  '(defpolicy sandbox (:combining :forbid-overrides)
    (permit :id "confined" :when (sandbox :confined))
    (ask :id "unconfined" :when (not (sandbox :confined))
     :feedback "Runs unconfined.")
    (forbid :id "required"
     :when (and (setting :sandbox.failIfUnavailable) (not (sandbox :confined)))
     :feedback "Sandbox required.")))

(defparameter *sandbox-facts*
  '((sandbox :confined) (setting :sandbox.failIfUnavailable) (mode :plan)))

(defparameter *domains-form*
  '(defpolicy domains (:combining :last-match :default (forbid :id "not-an-anchor"))
    (permit :id "system-anchor" :when (anchor))
    (permit :id "admin-trust" :when (admin trust))
    (forbid :id "admin-deny" :when (admin deny))
    (permit :id "user-trust" :when (user trust))
    (forbid :id "user-deny" :when (user deny))
    (forbid :id "user-unspecified" :when (user unspecified))))

(defparameter *domains-facts*
  '((anchor) (admin trust) (admin deny) (user trust) (user deny) (user unspecified)))

(defparameter *limits-form*
  '(defpolicy limits (:combining :forbid-overrides :default :ask)
    (forbid :id "busy" :when (>= (in-progress client) 3))
    (permit :id "low-risk" :when (or (< (risk tool) 1/2) (mode trusted)))
    (ask :id "risky" :when (and (> (risk tool) 0.9d0) (not (mode trusted))))))

(defparameter *limits-facts*
  '((in-progress client 2) (in-progress client 3) (risk tool 1/4)
    (risk tool 0.95d0) (mode trusted) (mode "TRUSTED")))

(defparameter *open-form*
  '(defpolicy open (:combining :forbid-overrides)
    (permit :id "on" :when (feature on))
    (forbid :id "off" :when (and (feature off) (not (feature on))))))

(defparameter *open-facts* '((feature on) (feature off) ("FEATURE" "On")))

(defun subsets (facts)
  (if (null facts)
      (list '())
      (let ((rest (subsets (rest facts))))
        (append rest (mapcar (lambda (s) (cons (first facts) s)) rest)))))

(defun oracle (policy context)
  "(effect rule-id) of EVALUATE-POLICY on a context-only request."
  (let ((d (evaluate-policy policy (list :action "any" :context context))))
    (list (decision-effect d) (rule-id d))))

(defun compile-policy-function (policy name)
  "Define NAME from POLICY-TO-LISP's form; → the function."
  (let ((form (policy-to-lisp policy :function-name name)))
    (eval form)
    (fdefinition name)))

(defun form-symbols (form)
  (let ((out '()))
    (labels ((walk (x)
               (cond ((symbolp x) (pushnew x out))
                     ((consp x) (walk (car x)) (walk (cdr x))))))
      (walk form))
    out))

(defun form-atoms-ok-p (form)
  "Only conses, symbols, strings, characters and rationals."
  (cond ((consp form) (and (form-atoms-ok-p (car form)) (form-atoms-ok-p (cdr form))))
        (t (typep form '(or symbol string character rational)))))

(deftest to-lisp-is-exported
  (multiple-value-bind (s status) (find-symbol "POLICY-TO-LISP" '#:policy-protocol)
    (ok (and s (eq status :external)) "policy-to-lisp"))
  (multiple-value-bind (s status) (find-symbol "POLICY-COMPILE-UNSUPPORTED" '#:policy-protocol)
    (ok (and s (eq status :external)) "policy-compile-unsupported")
    (ok (and s (subtypep s 'policy-error)) "a policy-error")))

(deftest-parametrize to-lisp-agrees-with-evaluate-policy
    ((label form facts)
     ("forbid-overrides, not / and" *sandbox-form* *sandbox-facts*)
     ("last-match, named default" *domains-form* *domains-facts*)
     ("thresholds, or, plain default" *limits-form* *limits-facts*)
     ("no default: no-decision" *open-form* *open-facts*))
  (let* ((policy (parse-policy form))
         (fn (compile-policy-function policy (compiled-name label)))
         (bad '()))
    (dolist (context (subsets facts))
      (let ((want (oracle policy context))
            (got (multiple-value-list (funcall fn context))))
        (unless (equal want got)
          (push (list context want got) bad))))
    (ok (null bad) (format nil "~a: ~d contexts differ, e.g. ~s" label (length bad) (first bad)))))

(deftest-parametrize to-lisp-reads-only-policy-relations
    ((label form facts)
     ("sandbox" *sandbox-form* *sandbox-facts*)
     ("domains" *domains-form* *domains-facts*)
     ("limits" *limits-form* *limits-facts*)
     ("open" *open-form* *open-facts*))
  ;; #21: the generated code decides on the facts of POLICY-RELATIONS only,
  ;; and names each of them.
  (let* ((policy (parse-policy form))
         (relations (policy-relations policy))
         (fn (compile-policy-function policy (compiled-name (format nil "relations ~a" label))))
         (unread '((unread-relation x) (unread-relation 7)))
         (bad '()))
    (dolist (context (subsets facts))
      (let ((want (multiple-value-list (funcall fn context)))
            (got (multiple-value-list (funcall fn (append unread context)))))
        (unless (equal want got)
          (push (list context want got) bad))))
    (ok (null bad) (format nil "~a: a fact outside ~s changes ~d decisions" label relations (length bad)))
    (ok (subsetp relations (form-strings (policy-to-lisp policy :function-name (compiled-name (format nil "named ~a" label))))
                 :test #'string=)
        (format nil "~a: the form names every relation" label))))

(deftest-parametrize to-lisp-refuses-what-evaluate-policy-refuses
    ((label context)
     ("a NIL argument" '((:mode nil)))
     ("a NIL relation" '((nil on)))
     ("a logic variable relation" '((?x on)))
     ("a logic variable argument" '((feature ?y)))
     ("a character argument" '((feature #\a)))
     ("a nested list argument" '((feature (on))))
     ("a number relation" '((1 on)))
     ("a dotted fact" '((feature . on)))
     ("a fact that is not a list" '(feature))
     ("an empty fact" '(()))
     ("a context that is not a list" :feature)
     ("a dotted context" '((feature on) . (mode plan))))
  ;; #26: the generated code checks facts as EVALUATE-POLICY does.
  (let* ((policy (parse-policy *open-form*))
         (fn (compile-policy-function policy (compiled-name "refuses bad facts"))))
    (ok (signals (evaluate-policy policy (list :action "x" :context context))
                 'policy-request-error)
        (format nil "~a: evaluate-policy refuses it" label))
    (ok (signals (setf *sink* (funcall fn context)) 'error)
        (format nil "~a: the generated code refuses it" label))))

(deftest to-lisp-accepts-what-evaluate-policy-accepts
  (let* ((policy (parse-policy *limits-form*))
         (fn (compile-policy-function policy (compiled-name "accepts good facts")))
         (context '(("MODE" plan) (:risk tool 0.25) (in-progress client 3) (|?| x) (:?y "z") (r))))
    (ok (equal (oracle policy context) (multiple-value-list (funcall fn context)))
        "strings, keywords, floats, a lone ? and an argument-less fact")))

(deftest to-lisp-literal-decisions
  (let ((fn (compile-policy-function (parse-policy *domains-form*) (compiled-name "literal-domains"))))
    (ok (equal '(:forbid "user-deny") (multiple-value-list (funcall fn '((anchor) (user deny) (admin trust)))))
        "user over admin over the anchor")
    (ok (equal '(:permit "admin-trust") (multiple-value-list (funcall fn '((admin trust)))))
        "admin trust")
    (ok (equal '(:permit "system-anchor") (multiple-value-list (funcall fn '((anchor)))))
        "the anchor alone")
    (ok (equal '(:forbid "not-an-anchor") (multiple-value-list (funcall fn '())))
        "the named default"))
  (let ((fn (compile-policy-function (parse-policy *limits-form*) (compiled-name "literal-limits"))))
    (ok (equal '(:forbid "busy") (multiple-value-list (funcall fn '((in-progress client 3) (mode trusted))))))
    (ok (equal '(:ask nil) (multiple-value-list (funcall fn '((in-progress client 2))))) "plain default")
    (ok (equal '(:permit "low-risk") (multiple-value-list (funcall fn '((mode "TRUSTED")))))
        "names compare case-insensitively"))
  (let ((fn (compile-policy-function (parse-policy *open-form*) (compiled-name "literal-open"))))
    (ok (equal '(:no-decision nil) (multiple-value-list (funcall fn '()))))))

(deftest to-lisp-layers-only-tighten
  (let* ((outer (parse-policy *sandbox-form*))
         (inner (parse-policy *open-form*))
         (layered (make-layered-policy outer inner))
         (fn (compile-policy-function layered (compiled-name "layered")))
         (bad '()))
    (dolist (context (subsets (append *sandbox-facts* '((feature on) (feature off)))))
      (let ((want (oracle layered context))
            (got (multiple-value-list (funcall fn context))))
        (unless (equal want got)
          (push (list context want got) bad))))
    (ok (null bad) (format nil "~d contexts differ, e.g. ~s" (length bad) (first bad)))))

(deftest to-lisp-form-is-plain-lisp
  (let* ((name (compiled-name "plain"))
         (form (policy-to-lisp (parse-policy *limits-form*) :function-name name))
         (home (symbol-package name)))
    (ok (and (consp form) (eq 'defun (first form)) (eq name (second form))) "one DEFUN of NAME")
    (ok (every (lambda (s)
                 (let ((p (symbol-package s)))
                   (or (eq p (find-package '#:common-lisp))
                       (eq p (find-package '#:keyword))
                       (eq p home))))
               (form-symbols form))
        "only CL symbols, keywords and NAME's package")
    (ok (form-atoms-ok-p form) "only conses, symbols, strings, characters and rationals")
    (let ((text (with-standard-io-syntax
                  (let ((*package* home)) (prin1-to-string form)))))
      (ok (equal form (with-standard-io-syntax
                        (let ((*package* home)) (read-from-string text))))
          "prints and reads back EQUAL"))))

(defun form-strings (form)
  (let ((out '()))
    (labels ((walk (x)
               (cond ((stringp x) (push x out))
                     ((consp x) (walk (car x)) (walk (cdr x))))))
      (walk form))
    out))

(deftest to-lisp-strings-are-portable
  ;; #24: SBCL base-strings print as #A((n) BASE-CHAR . "...") under
  ;; WITH-STANDARD-IO-SYNTAX, which only SBCL reads back.
  (dolist (src (list *sandbox-form* *domains-form* *limits-form* *open-form*))
    (let* ((name (compiled-name "portable"))
           (form (policy-to-lisp (parse-policy src) :function-name name))
           (home (symbol-package name))
           (text (with-standard-io-syntax
                     (let ((*package* home)) (prin1-to-string form)))))
      (ok (form-strings form) (format nil "~a has strings" (second src)))
      (ok (every (lambda (s) (typep s '(simple-array character (*)))) (form-strings form))
          (format nil "~a: every string is a (simple-array character (*))" (second src)))
      (ok (null (search "#A" text)) (format nil "~a: no #A in the printed form" (second src)))
      (ok (equal form (with-standard-io-syntax
                          (let ((*package* home)) (read-from-string text))))
          (format nil "~a: reads back EQUAL" (second src))))))

(deftest to-lisp-form-has-no-characters
  ;; #28: SBCL prints #\? as #\QUESTION_MARK under WITH-STANDARD-IO-SYNTAX.
  (let* ((form (policy-to-lisp (parse-policy *limits-form*) :function-name (compiled-name "no chars")))
         (chars '()))
    (labels ((walk (x)
               (cond ((characterp x) (push x chars))
                     ((consp x) (walk (car x)) (walk (cdr x))))))
      (walk form))
    (ok (null chars) (format nil "no character objects, found ~s" chars))
    (ok (null (search "#\\" (with-standard-io-syntax (prin1-to-string form))))
        "the printed form has no #\\ character syntax")))

(deftest to-lisp-is-deterministic
  (let ((name (compiled-name "same")))
    (ok (equal (policy-to-lisp (parse-policy *domains-form*) :function-name name)
               (policy-to-lisp (parse-policy *domains-form*) :function-name name))
        "the same policy text twice")
    (ok (equal (policy-to-lisp (parse-policy *sandbox-form*) :function-name name)
               (policy-to-lisp (load-policy "(defpolicy sandbox (:combining :forbid-overrides)
  (permit :id \"confined\" :when (sandbox :confined))
  (ask :id \"unconfined\" :when (not (sandbox :confined)) :feedback \"Runs unconfined.\")
  (forbid :id \"required\"
   :when (and (setting :sandbox.failIfUnavailable) (not (sandbox :confined)))
   :feedback \"Sandbox required.\"))"
                                            :format :sexp)
                               :function-name name))
        "the same policy from DSL and from sexp data")))

(deftest to-lisp-needs-no-logic-backend
  (let* ((policy (parse-policy *domains-form*))
         (want (oracle policy '((user trust))))
         (name (compiled-name "no-backend")))
    (let ((logic-protocol:*logic-backend* nil))
      (let ((form (policy-to-lisp policy :function-name name)))
        (eval form)
        (ok (equal want (multiple-value-list (funcall name '((user trust)))))
            "generated and called with *LOGIC-BACKEND* NIL")))))

(deftest-parametrize to-lisp-refuses-what-it-cannot-compile
    ((label rule)
     ("an action glob" '(permit :id "bash" :action "bash"))
     ("a resource pattern" '(forbid :id "src" :resource (:path "src")))
     ("an obligation" '(permit :id "run" :when (mode x) :obligation (:run :confined))))
  (let ((c (handler-case
               (progn (setf *sink* (policy-to-lisp (make-policy :rules (list rule))
                                                   :function-name (compiled-name "refused")))
                 nil)
             (error (e) e))))
    (ok (typep c 'policy-compile-unsupported) label)
    (ok (typep c 'policy-error) "a policy-error")
    (ok (and (typep c 'policy-compile-unsupported)
             (stringp (policy-error-reason c))
             (plusp (length (policy-error-reason c))))
        "says why")
    (ok (and (typep c 'policy-compile-unsupported)
             (equal rule (policy-error-form c)))
        "names the rule by its POLICY-RULE-FORM")))

(deftest to-lisp-refuses-an-action-scoped-default
  (ok (signals (setf *sink* (policy-to-lisp
                             (parse-policy '(defpolicy scoped (:combining :forbid-overrides)
                                             (permit :id "a" :when (mode x))
                                             (default (forbid :id "no-fetch" :for-action "fetch"))))
                             :function-name (compiled-name "scoped")))
               'policy-compile-unsupported)))

(deftest to-lisp-function-name-is-a-symbol
  (ok (signals (setf *sink* (policy-to-lisp (parse-policy *open-form*) :function-name nil))
               'type-error))
  (ok (signals (setf *sink* (policy-to-lisp (parse-policy *open-form*) :function-name "open"))
               'type-error)))
