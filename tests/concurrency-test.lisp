(in-package #:policy-protocol/tests)

;;; One shared policy, many threads (#2): every thread must get the decision
;;; a single thread gets. 8 threads x 200 requests with mixed effects
;;; (permit, ask, forbid, no decision), for a plain and a layered policy.

(defparameter *threads* 8)

(defun decision-key (d)
  (list (decision-effect d) (rule-id d) (decision-resource d)
        (and (decision-layer d) (policy-name (decision-layer d)))))

(defun concurrent-mismatches (policy requests)
  "Run REQUESTS on POLICY in *THREADS* threads at once, each in its own
rotated order; → the number of decisions that differ from one thread's,
and the kinds of errors the threads saw."
  (let* ((expected (mapcar (lambda (r) (decision-key (evaluate-policy policy r))) requests))
         (n (length requests))
         (go nil)
         (errors '())
         (lock (bt2:make-lock :name "start"))
         (cv (bt2:make-condition-variable))
         (threads
           (loop for k below *threads*
                 collect (let ((k k))
                           (bt2:make-thread
                            (lambda ()
                              (bt2:with-lock-held (lock)
                                (loop until go do (bt2:condition-wait cv lock)))
                              (loop for j below n
                                    for i = (mod (+ j (* k 25)) n)
                                    count (not (equal (nth i expected)
                                                      (handler-case
                                                          (decision-key
                                                           (evaluate-policy policy (nth i requests)))
                                                        (error (c)
                                                          (bt2:with-lock-held (lock)
                                                            (pushnew (type-of c) errors))
                                                          (list :error (type-of c))))))))
                            :name (format nil "policy-~D" k))))))
    (bt2:with-lock-held (lock)
      (setf go t)
      (bt2:condition-broadcast cv))
    (values (reduce #'+ (mapcar #'bt2:join-thread threads)) errors)))

(deftest one-policy-many-threads
  (let* ((p (make-policy :name "big" :rules (big-policy-rules)))
         (requests (big-requests)))
    (policy-program p)
    (ok (>= (length (remove-duplicates (mapcar #'expected-effect requests))) 3)
        "the requests have distinct expected decisions")
    (multiple-value-bind (wrong errors) (concurrent-mismatches p requests)
      (ok (zerop wrong) (format nil "~D of ~D decisions wrong~@[ (errors: ~{~(~A~)~^, ~})~]"
                                wrong (* *threads* (length requests)) errors)))))

(deftest one-layered-policy-many-threads
  (let* ((outer (make-policy :name "user" :rules (big-policy-rules)))
         (inner (make-policy :name "project"
                             :rules '((ask :id "plan" :action "tool-1*" :when (mode :plan))
                                      (forbid :id "c" :action "*" :resource "*/c.lisp"
                                       :when (sandbox :confined)))))
         (p (make-layered-policy outer inner))
         (requests (big-requests)))
    (multiple-value-bind (wrong errors) (concurrent-mismatches p requests)
      (ok (zerop wrong) (format nil "~D of ~D decisions wrong~@[ (errors: ~{~(~A~)~^, ~})~]"
                                wrong (* *threads* (length requests)) errors)))))

(deftest policies-compile-once-under-contention
  (let* ((p (make-policy :name "big" :rules (big-policy-rules)))
         (backend logic-protocol:*logic-backend*)
         (programs (mapcar #'bt2:join-thread
                           (loop repeat *threads*
                                 collect (bt2:make-thread
                                          (lambda ()
                                            (let ((logic-protocol:*logic-backend* backend))
                                              (policy-program p))))))))
    (ok (every (lambda (x) (eq x (first programs))) programs)
        "every thread gets the same program")
    (ok (eq (first programs) (policy-program p)))))

(deftest the-budget-is-per-layer
  ;; A budget one layer fits in fits each layer of a stack of them.
  (let* ((p (make-policy :name "big" :rules (big-policy-rules)))
         (r (req "tool-4" '("dir-4/a.lisp")))
         (layered (make-layered-policy p p p)))
    (ok (eq :permit (decision-effect (evaluate-policy p r :budget *request-budget*))))
    (ok (eq :permit (decision-effect (evaluate-policy layered r :budget *request-budget*))))))
