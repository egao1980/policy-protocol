(in-package #:policy-protocol/tests)

;;; Numeric thresholds (#5): (OP (REL ARG...) N) holds when some context fact
;;; (REL ARG... V) has an integer V with V OP N.

(defun per-client ()
  (make-policy :rules '((permit :id "submit" :action "submit")
                        (forbid :id "per-client" :action "submit"
                         :when (>= (in-progress client) 3)
                         :feedback "Already 3 in progress."))))

(deftest threshold-decides
  (loop for (count expected) in '((nil :permit) (0 :permit) (2 :permit) (3 :forbid) (5 :forbid))
        do (ok (eq expected (effect (per-client)
                                    (req "submit" "job"
                                         (and count `((in-progress client ,count))))))
               (format nil "~A in progress → ~S" count expected)))
  (testing "a value that is not a number forbids (#30)"
    (ok (eq :forbid (effect (per-client) (req "submit" "job" '((in-progress client "5")))))))
  (testing "another client's count does not count"
    (ok (eq :permit (effect (per-client) (req "submit" "job" '((in-progress other 5))))))))

(deftest threshold-operators
  (loop for (op n value expected)
          in '((< 3 2 t) (< 3 3 nil) (<= 3 3 t) (<= 3 4 nil) (> 3 4 t) (> 3 3 nil)
               (>= 3 3 t) (>= 3 2 nil) (= 3 3 t) (= 3 4 nil) (< 0 -1 t))
        do (let ((p (make-policy :rules `((permit :action "x" :when (,op (used quota) ,n))))))
             (ok (eq (if expected :permit :no-decision)
                     (effect p (req "x" "r" `((used quota ,value)))))
                 (format nil "(~A ~D ~D) → ~A" op value n expected))))
  (testing "negated, and inside and / or"
    (let ((p (make-policy :rules '((permit :id "under" :action "x"
                                    :when (and (mode :normal) (not (>= (used quota) 10))))
                                   (ask :id "either" :action "y"
                                    :when (or (> (used quota) 100) (mode :strict)))))))
      (ok (eq :permit (effect p (req "x" "r" '((mode :normal) (used quota 9))))))
      (ok (eq :no-decision (effect p (req "x" "r" '((mode :normal) (used quota 10))))))
      (ok (eq :permit (effect p (req "x" "r" '((mode :normal)))))
          "no value: the comparison is false, its negation true")
      (ok (eq :ask (effect p (req "y" "r" '((used quota 101))))))
      (ok (eq :no-decision (effect p (req "y" "r" '((used quota 100)))))))))

(deftest threshold-is-reported
  (let ((d (decide (per-client) (req "submit" "job" '((in-progress client 5))))))
    (ok (equal "per-client" (rule-id d)))
    (ok (contains "(>= (in-progress client) 3)" (policy-explain d)))
    (let ((proof (policy-proof-text d)))
      (ok (contains "condition holds: (>= (in-progress client) 3)" proof))
      (ng (search "3) holds" proof) "the comparison prints once (#12)")
      (ok (contains "context fact (in-progress client 5)" proof))
      (ok (contains "check (>= 5 3)" proof))))
  (let ((d (decide (per-client) (req "submit" "job" '((in-progress client 1))))))
    (let ((w (decision-why-not d "per-client")))
      (ok (eq :condition (policy-why-not-reason w)))
      (ok (equal '(>= (in-progress client) 3) (policy-why-not-literal w)) "as written"))))

(deftest threshold-canonical-and-data
  (ok (equal '(:>= ("in-progress" "client") 3)
             (getf (second (getf (policy-form (per-client)) :rules)) :when)))
  (let ((j (load-policy "{\"rules\": [
  {\"effect\": \"permit\", \"id\": \"submit\", \"action\": \"submit\"},
  {\"effect\": \"forbid\", \"id\": \"per-client\", \"action\": \"submit\",
   \"when\": {\">=\": [[\"in-progress\", \"client\"], 3]}, \"feedback\": \"Already 3 in progress.\"}]}"
                        :format :json))
        (tm (load-policy "[[rules]]
effect = \"permit\"
id = \"submit\"
action = \"submit\"

[[rules]]
effect = \"forbid\"
id = \"per-client\"
action = \"submit\"
when = { \">=\" = [[\"in-progress\", \"client\"], 3] }
feedback = \"Already 3 in progress.\"
" :format :toml)))
    (ok (equal (policy-form (per-client)) (policy-form j)))
    (ok (equal (policy-form (per-client)) (policy-form tm)))
    (ok (equal (policy-form j) (policy-form (load-policy (policy-to-json j) :format :json)))
        "POLICY-TO-JSON round trip")
    (ok (eq :forbid (effect j (req "submit" "job" '((in-progress client 3)))))))
  (testing "invalid comparisons"
    (ok (signals (make-policy :rules '((permit :when (>= (x) "3")))) 'policy-syntax-error))
    (ok (signals (make-policy :rules '((permit :when (>= (x) 3 4)))) 'policy-syntax-error))
    (ok (signals (make-policy :rules '((permit :when (>= (not (x)) 3)))) 'policy-syntax-error))
    (ok (signals (load-policy "{\"rules\": [{\"effect\": \"permit\", \"when\": {\"<\": [[\"x\"], \"3\"]}}]}"
                              :format :json)
                 'policy-syntax-error))))
