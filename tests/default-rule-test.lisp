(in-package #:policy-protocol/tests)

;;; Named defaults (#7): :default (forbid :id ID :feedback TEXT) decides when
;;; no rule does, and is reported like a rule.

(defun allow-list ()
  (make-policy :name "origins"
               :default '(forbid :id "origin-not-allowed" :feedback "Origin not allowed.")
               :rules '((permit :id "a" :action "origin" :resource "https://a.example")
                        (permit :id "b" :action "origin" :resource "https://b.example"))))

(deftest named-default-decides-when-no-rule-does
  (let* ((p (allow-list))
         (d (decide p (req "origin" "https://evil.example"))))
    (ok (eq :forbid (policy-default p)) "POLICY-DEFAULT stays the effect")
    (ok (equal "origin-not-allowed" (policy-rule-id (policy-default-rule p))))
    (ok (eq :forbid (decision-effect d)))
    (ok (decision-default-p d))
    (ok (equal "origin-not-allowed" (rule-id d)))
    (ok (equal "Origin not allowed." (decision-feedback d)))
    (ok (eq p (decision-layer d)))
    (ok (null (decision-resource d)))
    (ok (typep (decision-proof d) 'logic-protocol:proof))
    (ok (null (decision-why-not d "origin-not-allowed")))
    (ok (eq :resource (policy-why-not-reason (decision-why-not d "a"))))
    (let ((text (policy-explain d)))
      (ok (contains "origin-not-allowed" text))
      (ok (contains "default" text))
      (ok (contains "Origin not allowed." text)))
    (ok (contains "default origin-not-allowed (forbid)" (policy-proof-text d))))
  (testing "a listed resource: the rule decides, the default is overridden"
    (let ((d (decide (allow-list) (req "origin" "https://a.example"))))
      (ok (eq :permit (decision-effect d)))
      (ok (equal "a" (rule-id d)))
      (ng (decision-default-p d))
      (ok (eq :overridden (policy-why-not-reason (decision-why-not d "origin-not-allowed"))))))
  (testing "one undecided resource among several"
    (let ((d (decide (allow-list) (req "origin" '("https://a.example" "https://c.example")))))
      (ok (eq :forbid (decision-effect d)))
      (ok (equal "origin-not-allowed" (rule-id d))))))

(deftest named-default-forms
  (testing "permit and ask defaults; the id defaults to \"default\""
    (let ((d (decide (make-policy :default '(permit) :rules '((forbid :action "rm")))
                     (req "ls" "x"))))
      (ok (eq :permit (decision-effect d)))
      (ok (equal "default" (rule-id d)))
      (ok (null (decision-feedback d))))
    (let ((d (decide (parse-policy '(defpolicy p ()
                                     (permit :action "read")
                                     (default (ask :id "unlisted" :feedback "Not listed."))))
                     (req "write" "x"))))
      (ok (eq :ask (decision-effect d)))
      (ok (equal "unlisted" (rule-id d)))
      (ok (equal "Not listed." (decision-feedback d)))))
  (testing "plain keyword defaults are unchanged"
    (let ((p (make-policy :default :forbid :rules '((permit :action "read")))))
      (ok (null (policy-default-rule p)))
      (ok (eq :forbid (getf (policy-form p) :default)))
      (ok (null (decision-rule (decide p (req "write" "x")))))))
  (testing "canonical form"
    (ok (equal '(:id "origin-not-allowed" :effect :forbid :feedback "Origin not allowed.")
               (getf (policy-form (allow-list)) :default))))
  (testing "in a layer"
    (let ((d (decide (make-layered-policy
                      (make-policy :name "user" :rules '((permit :action "origin")))
                      (allow-list))
                     (req "origin" "https://evil.example"))))
      (ok (eq :forbid (decision-effect d)))
      (ok (equal "origins" (policy-name (decision-layer d))))
      (ok (equal "origin-not-allowed" (rule-id d)))
      (ok (equal "Origin not allowed." (decision-feedback d))))))

(deftest named-default-invalid
  (ok (signals (make-policy :default '(forbid :id "a") :rules '((permit :id "a")))
               'policy-syntax-error)
      "the default's id clashes with a rule's")
  (ok (signals (make-policy :default '(forbid :action "x")) 'policy-syntax-error)
      "only :id and :feedback")
  (ok (signals (make-policy :default '(forbid :id 3)) 'policy-syntax-error))
  (ok (signals (make-policy :default '(maybe)) 'policy-syntax-error))
  (testing "USE-VALUE replaces the default"
    (let ((p (handler-bind ((policy-syntax-error (lambda (c) (use-value :ask c))))
               (make-policy :default '(forbid :action "x")))))
      (ok (eq :ask (policy-default p)))
      (ok (null (policy-default-rule p))))))

(deftest named-default-data
  (let* ((json "{\"name\": \"origins\", \"combining\": \"forbid-overrides\",
 \"default\": {\"effect\": \"forbid\", \"id\": \"origin-not-allowed\", \"feedback\": \"Origin not allowed.\"},
 \"rules\": [{\"effect\": \"permit\", \"id\": \"a\", \"action\": \"origin\", \"resource\": \"https://a.example\"},
            {\"effect\": \"permit\", \"id\": \"b\", \"action\": \"origin\", \"resource\": \"https://b.example\"}]}")
         (toml "name = \"origins\"
default = { effect = \"forbid\", id = \"origin-not-allowed\", feedback = \"Origin not allowed.\" }

[[rules]]
effect = \"permit\"
id = \"a\"
action = \"origin\"
resource = \"https://a.example\"

[[rules]]
effect = \"permit\"
id = \"b\"
action = \"origin\"
resource = \"https://b.example\"
")
         (j (load-policy json :format :json))
         (tm (load-policy toml :format :toml)))
    (ok (equal (policy-form (allow-list)) (policy-form j)))
    (ok (equal (policy-form (allow-list)) (policy-form tm)))
    (ok (equal (policy-form j) (policy-form (load-policy (policy-to-json j) :format :json)))
        "POLICY-TO-JSON round trip")
    (ok (equal "origin-not-allowed" (rule-id (decide j (req "origin" "https://evil.example")))))
    (ok (signals (load-policy "{\"default\": {\"effect\": \"forbid\", \"action\": \"x\"}, \"rules\": []}"
                              :format :json)
                 'policy-syntax-error))))
