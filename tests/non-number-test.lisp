(in-package #:policy-protocol/tests)

;;; A comparison that meets a present fact whose value is no number (#30): the
;;; layer decides :FORBID with that rule's id, for every rule kind.

(defun too-risky-policy (kind &rest options)
  (apply #'make-policy
         :rules `((,kind :id "too-risky" :when (>= (risk) 80) :feedback "Too risky."))
         options))

(deftest-parametrize non-number-forbids
    ((kind context expected id)
     (:forbid '((risk 90)) :forbid "too-risky")
     (:forbid '((risk 10)) :permit nil)
     (:forbid '() :permit nil)
     (:forbid '((risk "high")) :forbid "too-risky")
     (:forbid '((risk "90")) :forbid "too-risky")
     (:forbid '((risk :high)) :forbid "too-risky")
     (:ask '((risk "high")) :forbid "too-risky")
     (:permit '((risk "high")) :forbid "too-risky")
     ;; One bad value among several is enough.
     (:forbid '((risk 10) (risk "high")) :forbid "too-risky")
     ;; Other arities and relations are other facts.
     (:forbid '((risk tool "high")) :permit nil)
     (:forbid '((risk)) :permit nil)
     (:forbid '((mode "high")) :permit nil))
  (let ((d (evaluate-policy (too-risky-policy kind :default :permit) (req "x" "r" context))))
    (ok (eq expected (decision-effect d)))
    (ok (equal id (rule-id d)))))

(deftest-parametrize non-number-in-any-position
    ((condition)
     ('(not (< (risk) 80)))
     ('(not (>= (risk) 80)))
     ('(and (mode strict) (= (risk) 1)))
     ('(or (mode lax) (> (risk) 80)))
     ('(not (and (mode strict) (or (mode odd) (<= (risk) 80))))))
  (dolist (combining '(:forbid-overrides :last-match))
    (let ((d (evaluate-policy (make-policy :combining combining :default :permit
                                           :rules `((permit :id "p" :when ,condition)
                                                    (permit :id "last")))
                              (req "x" "r" '((mode lax) (risk "high"))))))
      (ok (eq :forbid (decision-effect d)))
      (ok (equal "p" (rule-id d))))))

(deftest non-number-names-the-fact
  (let* ((policy (make-policy :rules '((permit :id "cheap" :when (< (cost tool) 5)
                                        :obligation (:run :confined)))))
         (d (evaluate-policy policy (req "x" "r" '((cost tool "s3cret"))))))
    (ok (eq :forbid (decision-effect d)))
    (ok (null (decision-obligations d)))
    (ok (null (decision-default-p d)))
    (ok (equal "r" (decision-resource d)))
    (ok (contains "(cost tool)" (decision-feedback d)))
    (ok (contains "cheap" (decision-feedback d)))
    (ok (not (contains "s3cret" (decision-feedback d))) "the value stays out")
    (ok (contains "cheap" (policy-explain d)))
    (ok (contains "not a number" (policy-explain d)))
    (ok (not (contains "s3cret" (policy-explain d))))
    (ok (not (contains "(permit)" (policy-explain d)))
        "the text does not present the rule as permitting")
    (ok (contains "rule cheap cannot compare" (policy-proof-text d)))
    (ok (contains "context fact (cost tool" (policy-proof-text d)))
    (ok (null (decision-why-not d "cheap")))))

(deftest non-number-counts-only-where-the-rule-does
  (let ((policy (make-policy :default :permit
                             :rules '((forbid :id "db" :action "db_*" :resource (:prefix "prod/")
                                       :when (> (risk) 80))))))
    (ok (eq :forbid (effect policy (req "db_drop" '("dev/a" "prod/a") '((risk "high"))))))
    (ok (eq :permit (effect policy (req "db_drop" "dev/a" '((risk "high")))))
        "no resource of the rule")
    (ok (eq :permit (effect policy (req "read" "prod/a" '((risk "high")))))
        "another action")))

(deftest non-number-in-layers
  (let ((outer (make-policy :rules '((permit :id "all"))))
        (inner (too-risky-policy :permit)))
    (dolist (layers (list (list outer inner) (list inner outer)))
      (let ((d (evaluate-policy (apply #'make-layered-policy layers)
                                (req "x" "r" '((risk "high"))))))
        (ok (eq :forbid (decision-effect d)))
        (ok (equal "too-risky" (rule-id d)))
        (ok (eq inner (decision-layer d)))))))

(deftest non-number-first-rule-is-named
  (let ((policy (make-policy :rules '((forbid :id "always")
                                      (permit :id "a" :when (> (n) 1))
                                      (ask :id "b" :when (> (m) 1))))))
    (ok (equal "a" (rule-id (evaluate-policy policy (req "x" "r" '((m "?") (n "?")))))))
    (ok (equal "b" (rule-id (evaluate-policy policy (req "x" "r" '((m "?") (n 2)))))))))

;;; Generated code against EVALUATE-POLICY on random policies and contexts.
;;; DRAW is a function: N → the next integer below N, the same on every Lisp.

(defun make-draw (seed)
  (lambda (n)
    (setf seed (mod (+ (* seed 1103515245) 12345) (expt 2 31)))
    (mod (ash seed -12) n)))

(defun pick (draw list)
  (nth (funcall draw (length list)) list))

(defun random-condition (draw depth)
  (flet ((sub () (random-condition draw (1- depth))))
    (cond ((and (plusp depth) (< (funcall draw 10) 6))
           (ecase (funcall draw 3)
             (0 (list 'not (sub)))
             (1 (list 'and (sub) (sub)))
             (2 (list 'or (sub) (sub)))))
          ((zerop (funcall draw 3)) (pick draw '((mode strict) (mode lax) (n 2))))
          (t (list (pick draw '(< <= > >= =)) (pick draw '((n) (m) (n tool)))
                   (pick draw '(0 1 2 1/2)))))))

(defun random-layer (draw)
  (apply #'make-policy
         :combining (pick draw '(:forbid-overrides :last-match))
         :rules (loop repeat (1+ (funcall draw 4))
                      collect (list (pick draw '(permit ask forbid))
                                    :when (random-condition draw 2)))
         (pick draw '(() (:default :permit) (:default :ask) (:default :forbid)))))

(defun random-context (draw)
  (loop for fact in '((mode strict) (mode lax) (n 0) (n 2) (n "2") (n high) (m 1) (m 1.5d0)
                      (m "x") (n tool 1) (n tool "y") (n tool))
        when (zerop (funcall draw 5)) collect fact))

(deftest to-lisp-checks-numbers-only-where-it-compares
  (flet ((checks-p (when)
           (contains "NOT-NUMBER-P"
                     (prin1-to-string
                      (policy-to-lisp (make-policy :rules `((permit :id "p" :when ,when)))
                                      :function-name (compiled-name "plain"))))))
    (ok (checks-p '(not (and (mode strict) (> (risk) 1)))))
    (ng (checks-p '(not (mode strict))))))

(deftest to-lisp-agrees-on-random-cases
  (let ((draw (make-draw 30)) (bad '()) (mismatches 0) (cases 0))
    (dotimes (i 60)
      (let* ((layers (loop repeat (1+ (funcall draw 2)) collect (random-layer draw)))
             (policy (if (rest layers) (apply #'make-layered-policy layers) (first layers)))
             (fn (compile-policy-function policy (compiled-name "random-policy"))))
        (dotimes (j 25)
          (let* ((context (random-context draw))
                 (d (evaluate-policy policy (list :action "any" :context context)))
                 (want (list (decision-effect d) (rule-id d)))
                 (got (multiple-value-list (funcall fn context))))
            (incf cases)
            (when (and (decision-feedback d) (contains "not a number" (decision-feedback d)))
              (incf mismatches))
            (unless (equal want got)
              (push (list policy context want got) bad))))))
    (ok (null bad) (format nil "~d of ~d agree" (- cases (length bad)) cases))
    (ok (< 100 mismatches (- cases 100))
        (format nil "~d of ~d cases have a value that is not a number" mismatches cases))))
