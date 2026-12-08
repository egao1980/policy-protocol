(in-package #:policy-protocol/tests)

;;; Real thresholds (logic-protocol#18): N and the context value V may be any
;;; finite real. Floats are read exactly, as (RATIONAL X), so a decision is
;;; the one the float comparison gives, also at the edges.

(defun risk-policy (&optional (deny-at 0.9d0) (ask-at 0.33d0))
  (make-policy :combining :forbid-overrides
               :rules `((forbid :id "deny" :action "tool" :when (>= (risk tool) ,deny-at))
                        (ask :id "ask" :action "tool" :when (>= (risk tool) ,ask-at))
                        (permit :id "allow" :action "tool"))))

(deftest real-threshold-table
  (let ((p (risk-policy)))
    (dolist (v '(0 0d0 0.1d0 0.32999999999999996d0 0.33d0 1/3 0.5d0 0.5f0
                 0.8999999999999999d0 0.9d0 9/10 0.95d0 1 1d0))
      (ok (eq (effect p (req "tool" "r" `((risk tool ,v))))
              (cond ((>= v 0.9d0) :forbid) ((>= v 0.33d0) :ask) (t :permit)))
          (format nil "risk ~S" v)))))

(deftest real-threshold-rational-and-integer
  (let ((p (risk-policy 9/10 1/3)))
    (ok (eq :forbid (effect p (req "tool" "r" '((risk tool 9/10))))))
    (ok (eq :forbid (effect p (req "tool" "r" '((risk tool 0.9d0)))))
        "0.9d0 is a little above 9/10")
    (ok (eq :ask (effect p (req "tool" "r" '((risk tool 0.8999999999999999d0))))))
    (ok (eq :permit (effect p (req "tool" "r" '((risk tool 0.33d0)))))
        "0.33d0 is below 1/3")
    (ok (eq :forbid (effect p (req "tool" "r" '((risk tool 1))))))))

(deftest real-threshold-canonical
  (ok (equal (list :>= '("risk" "tool") (rational 0.9d0))
             (getf (first (getf (policy-form (risk-policy)) :rules)) :when)))
  (ok (equal (list :>= '("risk" "tool") 1/3)
             (getf (second (getf (policy-form (risk-policy 9/10 1/3)) :rules)) :when))))

(deftest real-threshold-explained
  (let ((d (decide (risk-policy) (req "tool" "r" '((risk tool 0.95d0))))))
    (ok (equal "deny" (rule-id d)))
    (ok (contains "(>= (risk tool) 0.9)" (policy-explain d)) (policy-explain d))
    (let ((proof (policy-proof-text d)))
      (ok (contains "context fact (risk tool 0.95)" proof) proof)
      (ok (contains "check (>= 0.95 0.9)" proof) proof)))
  (let ((d (decide (risk-policy 9/10 1/3) (req "tool" "r" '((risk tool 1/2))))))
    (ok (contains "(>= (risk tool) 1/3)" (policy-explain d)) (policy-explain d))))

(deftest real-threshold-data
  (let ((j (load-policy "{\"combining\": \"forbid-overrides\", \"rules\": [
  {\"effect\": \"forbid\", \"id\": \"deny\", \"action\": \"tool\", \"when\": {\">=\": [[\"risk\", \"tool\"], 0.9]}},
  {\"effect\": \"ask\", \"id\": \"ask\", \"action\": \"tool\", \"when\": {\">=\": [[\"risk\", \"tool\"], 0.33]}},
  {\"effect\": \"permit\", \"id\": \"allow\", \"action\": \"tool\"}]}" :format :json))
        (tm (load-policy "combining = \"forbid-overrides\"

[[rules]]
effect = \"forbid\"
id = \"deny\"
action = \"tool\"
when = { \">=\" = [[\"risk\", \"tool\"], 0.9] }

[[rules]]
effect = \"ask\"
id = \"ask\"
action = \"tool\"
when = { \">=\" = [[\"risk\", \"tool\"], 0.33] }

[[rules]]
effect = \"permit\"
id = \"allow\"
action = \"tool\"
" :format :toml)))
    (ok (equal (policy-form (risk-policy)) (policy-form j)))
    (ok (equal (policy-form (risk-policy)) (policy-form tm)))
    (ok (equal (policy-form j) (policy-form (load-policy (policy-to-json j) :format :json)))
        "POLICY-TO-JSON round trip")
    (ok (contains "0.9" (policy-to-json j)))
    (ok (eq :ask (effect j (req "tool" "r" '((risk tool 0.5d0))))))
    (ok (signals (policy-to-json (risk-policy 9/10 1/3)) 'policy-syntax-error)
        "1/3 has no exact JSON number")))

(deftest real-threshold-invalid
  (ok (make-policy :rules '((permit :when (>= (x) 1/2)))))
  #+sbcl
  (ok (signals (make-policy :rules `((permit :when (>= (x) ,sb-ext:double-float-positive-infinity))))
               'policy-syntax-error))
  #+sbcl
  (ok (signals (make-policy-request :action "a" :context `((x ,sb-ext:double-float-positive-infinity)))
               'policy-request-error)))
