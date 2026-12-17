(in-package #:policy-protocol/tests)

;;; A budget handler around EVALUATE-POLICY (#17): USE-VALUE must not turn a
;;; forbid into a weaker effect; CONTINUE still gives the right decision.

(defun rm-policy ()
  (make-policy :default :permit
               :rules '((forbid :action "Bash" :resource "rm *")
                        (permit :action "Bash" :resource "ls *"))))

(deftest use-value-on-budget-fails-closed
  (let ((p (rm-policy))
        (r (req "Bash" "rm -rf /")))
    (ok (eq :forbid (effect p r)))
    (dolist (n '(0 1 2 3 5 8 12 20 40))
      (let ((d (handler-bind ((logic-protocol:logic-budget-exceeded
                                (lambda (c) (use-value (logic-protocol:logic-error-partial c) c))))
                 (evaluate-policy p r :budget n))))
        (ok (eq :forbid (decision-effect d)) (format nil "budget ~D → :FORBID" n))
        (ok (or (decision-rule d) (stringp (decision-feedback d)))
            (format nil "budget ~D: a rule or feedback says why" n))))
    (testing "USE-VALUE with no condition argument"
      (ok (eq :forbid
              (decision-effect
               (handler-bind ((logic-protocol:logic-budget-exceeded
                                (lambda (c) (declare (ignore c)) (use-value nil))))
                 (evaluate-policy p r :budget 0))))))
    (testing "a layered policy fails closed too"
      (ok (eq :forbid
              (decision-effect
               (handler-bind ((logic-protocol:logic-budget-exceeded
                                (lambda (c) (use-value nil c))))
                 (evaluate-policy (make-layered-policy (policy-of :last-match '(permit :action "*")) p)
                                  r :budget 0))))))))

(deftest abandoned-layer-explains-itself
  (let ((d (handler-bind ((logic-protocol:logic-budget-exceeded (lambda (c) (use-value nil c))))
             (evaluate-policy (rm-policy) (req "Bash" "rm -rf /") :budget 0))))
    (ok (null (decision-rule d)))
    (ok (contains "budget" (decision-feedback d)))
    (ok (contains "abandoned" (policy-explain d)))))

(deftest continue-on-budget-still-decides
  (let ((p (rm-policy)))
    (dolist (n '(0 1 5 20))
      (ok (eq :forbid
              (decision-effect
               (handler-bind ((logic-protocol:logic-budget-exceeded #'continue))
                 (evaluate-policy p (req "Bash" "rm -rf /") :budget n))))
          (format nil "budget ~D, CONTINUE → :FORBID" n))
      (ok (eq :permit
              (decision-effect
               (handler-bind ((logic-protocol:logic-budget-exceeded #'continue))
                 (evaluate-policy p (req "Bash" "ls -l") :budget n))))))))

(deftest unhandled-budget-condition-still-signals
  (ok (signals (evaluate-policy (rm-policy) (req "Bash" "rm -rf /") :budget 0)
               'logic-protocol:logic-budget-exceeded)))
