(in-package #:policy-protocol/tests)

;;; POLICY-RELATIONS / POLICY-RULE-RELATIONS (#21, contract): the context
;;; relation names a policy's rule conditions read, so a caller (e.g.
;;; command-protocol's COMMAND-DEPENDENCIES) asks again only when a fact of
;;; one of them changes. Lower-case strings (names as in model.lisp), each
;;; once, sorted by STRING<. Uses the policy forms of to-lisp-test.lisp.

(defparameter *relations-sink* nil
  "Holds results so the compiler cannot drop a call.")

(defparameter *names-form*
  '(defpolicy names (:combining :forbid-overrides)
    (permit :id "plain-op" :when (< a b))
    (permit :id "cases" :when (and (Mode x) ("MODE" y) (:mode z) (not (= (Risk "T") 1))))
    (forbid :id "always")))

(defparameter *patterns-form*
  '(defpolicy patterns (:combining :last-match)
    (permit :id "git" :action "git *" :resource (:path "src") :when (repo clean)
     :obligation (:run :confined))
    (forbid :id "keys" :resource "*.key")
    (default (ask :id "fetch-default" :for-action "fetch"))))

(defun rule-named (policy id)
  (find id (policy-rules policy) :key #'policy-rule-id :test #'string=))

(deftest relations-are-exported
  (dolist (name '("POLICY-RELATIONS" "POLICY-RULE-RELATIONS"))
    (multiple-value-bind (s status) (find-symbol name '#:policy-protocol)
      (ok (and s (eq status :external)) (string-downcase name))
      (ok (and s (fboundp s)) (format nil "~(~a~) is a function" name)))))

(deftest-parametrize policy-relations-of-a-policy
    ((label form want)
     ("atoms, not, and" *sandbox-form* '("sandbox" "setting"))
     ("named default reads nothing" *domains-form* '("admin" "anchor" "user"))
     ("thresholds name their atom's relation" *limits-form* '("in-progress" "mode" "risk"))
     ("one relation, many rules" *open-form* '("feature"))
     ("names: case folded, each once; (op arg arg) is an atom" *names-form* '("<" "mode" "risk"))
     ("any action, resource or obligation; defaults read nothing" *patterns-form* '("repo")))
  (ok (equal want (policy-relations (parse-policy form))) label))

(deftest policy-relations-of-no-conditions
  (ok (null (policy-relations
             (parse-policy '(defpolicy bare (:default :ask) (permit :id "all") (forbid :id "none" :action "rm *")))))
      "rules without :when read no relation")
  (ok (null (policy-relations (parse-policy '(defpolicy empty (:default :forbid)))))
      "a policy with no rules"))

(deftest policy-relations-of-layers
  (let ((outer (parse-policy *sandbox-form*))
        (inner (parse-policy *open-form*)))
    (ok (equal '("feature" "sandbox" "setting")
               (policy-relations (make-layered-policy outer inner)))
        "every layer, merged and sorted")
    (ok (equal '("feature" "sandbox" "setting")
               (policy-relations (make-layered-policy inner outer)))
        "layer order does not matter")
    (ok (equal '("sandbox" "setting")
               (policy-relations (make-layered-policy outer (parse-policy *sandbox-form*))))
        "a relation in two layers is listed once")))

(deftest policy-relations-of-a-name
  (eval '(defpolicy relations-named (:combining :forbid-overrides)
          (permit :id "on" :when (feature on))
          (ask :id "risky" :when (> (risk tool) 1/2))))
  (ok (equal '("feature" "risk") (policy-relations 'relations-named))
      "a DEFPOLICY name, as POLICY-TO-LISP takes")
  (ok (signals (setf *relations-sink* (policy-relations 'no-such-policy-for-relations))
          'policy-error)
      "an undefined name: policy-error")
  (ok (signals (setf *relations-sink* (policy-relations 42)) 'policy-error)
      "not a policy: policy-error"))

(deftest policy-relations-of-data
  (ok (equal '("sandbox" "setting")
             (policy-relations (load-policy (prin1-to-string *sandbox-form*) :format :sexp)))
      "read from sexp text")
  (ok (equal '("in-progress" "mode" "risk")
             (policy-relations (load-policy (policy-to-json (parse-policy *limits-form*)) :format :json)))
      "read from JSON"))

(deftest policy-relations-is-fresh
  (let* ((policy (parse-policy *limits-form*))
         (first-list (policy-relations policy)))
    (setf (first first-list) "changed")
    (ok (equal '("in-progress" "mode" "risk") (policy-relations policy))
        "changing a result does not change the next one")))

(deftest-parametrize policy-rule-relations-of-a-rule
    ((label form id want)
     ("one atom" *sandbox-form* "confined" '("sandbox"))
     ("and, not" *sandbox-form* "required" '("sandbox" "setting"))
     ("or, a threshold" *limits-form* "low-risk" '("mode" "risk"))
     ("no :when" *names-form* "always" '())
     ("case folded, each once" *names-form* "cases" '("mode" "risk"))
     ("(op arg arg) is an atom" *names-form* "plain-op" '("<")))
  (ok (equal want (policy-rule-relations (rule-named (parse-policy form) id))) label))

(deftest policy-rule-relations-of-defaults-and-non-rules
  (let ((policy (parse-policy *domains-form*)))
    (ok (null (policy-rule-relations (policy-default-rule policy)))
        "a named default reads nothing"))
  (ok (null (policy-rule-relations (first (policy-defaults (parse-policy *patterns-form*)))))
      "an action-scoped default reads nothing")
  (ok (signals (setf *relations-sink* (policy-rule-relations "confined")) 'type-error)
      "not a POLICY-RULE: type-error"))
