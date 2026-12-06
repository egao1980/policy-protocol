(in-package #:policy-protocol/tests)

;;; POLICY-PROOF-TEXT (#3) and sexp-text policies holding no uninterned
;;; symbols (#4).

(defun split-lines (text)
  (with-input-from-string (in text)
    (loop for line = (read-line in nil) while line collect line)))

(deftest proof-text-uses-policy-terms
  (let* ((p (plan-mode))
         (text (policy-proof-text (decide p (req "bash" "make test" '((sandbox :confined)))))))
    (ok (stringp text))
    (ok (contains "rule rule-0 (permit) applies to resource \"make test\"" text))
    (ok (contains "action \"bash\" matches rule rule-0's action \"bash\"" text))
    (ok (contains "rule rule-0's condition holds: (sandbox confined)" text))
    (ok (contains "context fact (sandbox confined)" text))
    (ok (contains "request action \"bash\"" text))
    (ok (equal '("request action \"bash\"")
               (loop for line in (split-lines text)
                     when (search "request action" line)
                       collect (string-left-trim " " line)))
        "the action shows once, not twice")
    (ng (find #\% text) "no internal relation names")
    (ok (char= #\Space (char (second (split-lines text)) 0)) "premises are indented"))
  (testing "negation and conjunctions"
    (let ((text (policy-proof-text
                 (decide (plan-mode) (req "bash" "make" '((setting :sandbox.failIfUnavailable)))))))
      (ok (contains "rule rule-2 (forbid)" text))
      (ok (contains "(setting sandbox.failifunavailable) holds" text))
      (ok (contains "no context fact (sandbox confined)" text))))
  (testing "resource globs show the check"
    (let ((text (policy-proof-text
                 (decide (policy-of :forbid-overrides '(permit :id "git" :action "bash" :resource "git *"))
                         (req "bash" "git log")))))
      (ok (contains "resource \"git log\" matches rule git's resource pattern \"git *\"" text))
      (ok (contains "check (glob \"git *\" \"git log\")" text))))
  (testing "no proof: NIL; a stream; a trace"
    (ok (null (policy-proof-text (decide (plan-mode) (req "read" "x")))))
    (let ((d (decide (plan-mode) (req "bash" "make" '((sandbox :confined))))))
      (ok (equal (policy-proof-text d)
                 (with-output-to-string (s) (ok (null (policy-proof-text d s))))))
      (ok (equal (policy-proof-text d) (policy-proof-text (first (decision-trace d))))))))

(defun no-uninterned-p (x)
  (cond ((symbolp x) (or (null x) (symbol-package x)))
        ((consp x) (and (no-uninterned-p (car x)) (no-uninterned-p (cdr x))))
        (t t)))

(deftest sexp-text-holds-no-uninterned-symbols
  (let* ((p (load-policy "(defpolicy proj (:combining :last-match)
  (permit :id \"proj-plan-edit\" :action \"Edit\" :when (mode :plan))
  (permit :id \"edit\" :action \"Edit\"))"))
         (d (decide p (req "Edit" "src/main.lisp" '((mode :normal)))))
         (w (decision-why-not d "proj-plan-edit")))
    (ok (eq :condition (policy-why-not-reason w)))
    (ok (equal '("mode" "plan") (policy-why-not-literal w)) "the canonical literal")
    (ok (every (lambda (r) (and (no-uninterned-p (policy-rule-condition r))
                                (no-uninterned-p (policy-rule-form r))))
               (policy-rules p)))
    (ng (search "#:" (prin1-to-string (policy-rule-form (first (policy-rules p)))))))
  (testing "syntax errors from text name no uninterned symbols"
    (let ((c (handler-case (load-policy "(defpolicy p () (permitt :id \"proj-typo\"))")
               (policy-syntax-error (c) c))))
      (ok (typep c 'policy-syntax-error))
      (ok (no-uninterned-p (policy-error-form c)))
      (ng (search "#:" (princ-to-string c)))))
  (testing "shared or circular structure is refused"
    (ok (signals (load-policy "(defpolicy p () . #1=((permit) . #1#))") 'policy-syntax-error))
    (ok (signals (load-policy "(defpolicy p () #1=(permit :action \"a\") #1#)") 'policy-syntax-error))))
