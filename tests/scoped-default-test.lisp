(in-package #:policy-protocol/tests)

;;; Action-scoped named defaults (#10): one policy, a named default per
;;; action, (forbid :id ID :for-action GLOB :feedback TEXT). The first default
;;; whose glob matches the action applies; a default for one action never
;;; fires for another.

(defparameter *cors-like-form*
  '(defpolicy cors (:combining :forbid-overrides)
    (permit :id "origin-0" :action "origin" :resource (:exact "https://a.example"))
    (permit :id "method-0" :action "method" :resource (:exact "PUT"))
    (forbid :id "header-not-token" :action "header" :resource "*/*"
     :feedback "Not a token.")
    (permit :id "header-0" :action "header" :resource (:exact "x-token"))
    (default (forbid :id "origin-not-allowed" :for-action "origin"
                     :feedback "Origin not allowed."))
    (default (forbid :id "method-not-allowed" :for-action "method"
                     :feedback "Method not allowed."))
    (default (forbid :id "header-not-allowed" :for-action "header"
                     :feedback "Header not allowed."))))

(defun cors-like ()
  (parse-policy *cors-like-form*))

(deftest scoped-default-per-action
  (let ((p (cors-like)))
    (testing "each action gets its own default"
      (loop for (action resource id feedback)
              in '(("origin" "https://evil.example" "origin-not-allowed" "Origin not allowed.")
                   ("method" "DELETE" "method-not-allowed" "Method not allowed.")
                   ("header" "x-other" "header-not-allowed" "Header not allowed."))
            do (let ((d (decide p (req action resource))))
                 (ok (eq :forbid (decision-effect d)) action)
                 (ok (decision-default-p d))
                 (ok (equal id (rule-id d)))
                 (ok (equal feedback (decision-feedback d)))
                 (ok (eq p (decision-layer d)))
                 (ok (typep (decision-proof d) 'logic-protocol:proof)))))
    (testing "permits name their own rule"
      (ok (equal "origin-0" (rule-id (decide p (req "origin" "https://a.example")))))
      (ok (equal "method-0" (rule-id (decide p (req "method" "PUT")))))
      (ok (equal "header-0" (rule-id (decide p (req "header" "x-token"))))))
    (testing "a hard forbid beats the default"
      (ok (equal "header-not-token" (rule-id (decide p (req "header" "a/b"))))))
    (testing "an action without a default: no decision"
      (let ((d (decide p (req "credentials" "x"))))
        (ok (eq :no-decision (decision-effect d)))
        (ng (decision-default-p d))
        (ok (null (decision-rule d)))))
    (testing "accessors"
      (ok (null (policy-default p)) "no default for every action")
      (ok (null (policy-default-rule p)))
      (ok (equal '("origin-not-allowed" "method-not-allowed" "header-not-allowed")
                 (mapcar #'policy-rule-id (policy-defaults p))))
      (ok (equal '("origin" "method" "header")
                 (mapcar #'policy-rule-action (policy-defaults p)))))))

(deftest scoped-default-explained
  (let* ((p (cors-like))
         (d (decide p (req "method" "DELETE"))))
    (testing "why not"
      (ok (null (decision-why-not d "method-not-allowed")))
      (ok (eq :action (policy-why-not-reason (decision-why-not d "origin-not-allowed")))
          "another action's default does not match the action")
      (ok (eq :action (policy-why-not-reason (decision-why-not d "header-not-allowed"))))
      (ok (eq :resource (policy-why-not-reason (decision-why-not d "method-0")))))
    (testing "a rule decided: every default is overridden or off-action"
      (let ((d (decide p (req "method" "PUT"))))
        (ok (eq :overridden (policy-why-not-reason (decision-why-not d "method-not-allowed"))))
        (ok (eq :action (policy-why-not-reason (decision-why-not d "origin-not-allowed"))))))
    (testing "policy-explain"
      (let ((text (policy-explain d)))
        (ok (contains "method-not-allowed" text))
        (ok (contains "default" text))
        (ok (contains "\"method\"" text) "names the action the default is for")
        (ok (contains "Method not allowed." text))))
    (testing "policy-proof-text"
      (let ((text (policy-proof-text d)))
        (ok (contains "default method-not-allowed (forbid)" text))
        (ok (contains "action \"method\" matches default method-not-allowed's action \"method\"" text))
        (ok (contains "action \"method\" does not match default origin-not-allowed's action \"origin\""
                      text)
            "earlier defaults that did not match")
        (ng (find #\% text) "no internal relation names")))))

(deftest scoped-default-order-and-fallback
  (testing "first match by glob"
    (let ((p (make-policy :default '((forbid :id "m-exact" :for-action "method")
                                     (ask :id "m-any" :for-action "m*")))))
      (ok (equal "m-exact" (rule-id (decide p (req "method" "x")))))
      (ok (equal "m-any" (rule-id (decide p (req "move" "x")))))
      (ok (eq :ask (decision-effect (decide p (req "move" "x")))))
      (ok (eq :overridden (policy-why-not-reason
                           (decision-why-not (decide p (req "method" "x")) "m-any")))
          "an earlier default matched first")
      (ok (eq :no-decision (decision-effect (decide p (req "origin" "x")))))))
  (testing "a plain default for every other action"
    (let ((p (make-policy :default '((forbid :id "m" :for-action "method") :ask))))
      (ok (equal "m" (rule-id (decide p (req "method" "x")))))
      (let ((d (decide p (req "origin" "x"))))
        (ok (eq :ask (decision-effect d)))
        (ok (decision-default-p d))
        (ok (null (decision-rule d))))
      (ok (eq :ask (policy-default p)))
      (ok (null (policy-default-rule p)))))
  (testing "a named default for every other action, in the body, any order"
    (let ((p (parse-policy '(defpolicy p ()
                             (permit :action "read")
                             (default (forbid :id "rest" :feedback "Not listed."))
                             (default (ask :id "w" :for-action "write"))))))
      (ok (equal "w" (rule-id (decide p (req "write" "x")))))
      (ok (equal "rest" (rule-id (decide p (req "exec" "x")))))
      (ok (equal "Not listed." (decision-feedback (decide p (req "exec" "x")))))
      (ok (eq :forbid (policy-default p)))
      (ok (equal "rest" (policy-rule-id (policy-default-rule p))))
      (ok (equal '("w" "rest") (mapcar #'policy-rule-id (policy-defaults p)))
          "tried order: scoped defaults, then the one for every action")))
  (testing "default ids"
    (let ((p (make-policy :default '((forbid :for-action "method") (forbid)))))
      (ok (equal '("default-method" "default") (mapcar #'policy-rule-id (policy-defaults p))))))
  (testing "a single scoped default"
    (let ((p (make-policy :default '(forbid :id "m" :for-action "method"))))
      (ok (equal "m" (rule-id (decide p (req "method" "x")))))
      (ok (eq :no-decision (decision-effect (decide p (req "origin" "x"))))))))

(deftest scoped-default-in-layers
  (testing "a per-action layer's default does not fire for other actions"
    (let* ((outer (make-policy :name "outer" :rules '((permit :action "*"))))
           (inner (make-policy :name "methods"
                               :rules '((permit :action "method" :resource (:exact "GET")))
                               :default '(forbid :id "method-not-allowed" :for-action "method")))
           (l (make-layered-policy outer inner)))
      (ok (eq :permit (decision-effect (decide l (req "origin" "https://a.example")))))
      (let ((d (decide l (req "method" "DELETE"))))
        (ok (eq :forbid (decision-effect d)))
        (ok (equal "method-not-allowed" (rule-id d)))
        (ok (equal "methods" (policy-name (decision-layer d))))))))

(deftest scoped-default-canonical-and-data
  (let ((form (getf (policy-form (cors-like)) :default)))
    (ok (equal '((:id "origin-not-allowed" :effect :forbid :for-action "origin"
                  :feedback "Origin not allowed.")
                 (:id "method-not-allowed" :effect :forbid :for-action "method"
                  :feedback "Method not allowed.")
                 (:id "header-not-allowed" :effect :forbid :for-action "header"
                  :feedback "Header not allowed."))
               form)))
  (ok (equal '((:id "m" :effect :forbid :for-action "method" :feedback nil) :ask)
             (getf (policy-form (make-policy :default '((forbid :id "m" :for-action "method") :ask)))
                   :default))
      "a plain default for every other action comes last")
  (let* ((json "{\"name\": \"cors\", \"combining\": \"forbid-overrides\",
 \"default\": [{\"effect\": \"forbid\", \"id\": \"origin-not-allowed\", \"for-action\": \"origin\", \"feedback\": \"Origin not allowed.\"},
              {\"effect\": \"forbid\", \"id\": \"method-not-allowed\", \"for-action\": \"method\", \"feedback\": \"Method not allowed.\"},
              {\"effect\": \"forbid\", \"id\": \"header-not-allowed\", \"for-action\": \"header\", \"feedback\": \"Header not allowed.\"}],
 \"rules\": [{\"effect\": \"permit\", \"id\": \"origin-0\", \"action\": \"origin\", \"resource\": {\"exact\": \"https://a.example\"}},
            {\"effect\": \"permit\", \"id\": \"method-0\", \"action\": \"method\", \"resource\": {\"exact\": \"PUT\"}},
            {\"effect\": \"forbid\", \"id\": \"header-not-token\", \"action\": \"header\", \"resource\": \"*/*\", \"feedback\": \"Not a token.\"},
            {\"effect\": \"permit\", \"id\": \"header-0\", \"action\": \"header\", \"resource\": {\"exact\": \"x-token\"}}]}")
         (toml "name = \"cors\"
default = [
  { effect = \"forbid\", id = \"origin-not-allowed\", for-action = \"origin\", feedback = \"Origin not allowed.\" },
  { effect = \"forbid\", id = \"method-not-allowed\", for-action = \"method\", feedback = \"Method not allowed.\" },
  { effect = \"forbid\", id = \"header-not-allowed\", for-action = \"header\", feedback = \"Header not allowed.\" },
]

[[rules]]
effect = \"permit\"
id = \"origin-0\"
action = \"origin\"
resource = { exact = \"https://a.example\" }

[[rules]]
effect = \"permit\"
id = \"method-0\"
action = \"method\"
resource = { exact = \"PUT\" }

[[rules]]
effect = \"forbid\"
id = \"header-not-token\"
action = \"header\"
resource = \"*/*\"
feedback = \"Not a token.\"

[[rules]]
effect = \"permit\"
id = \"header-0\"
action = \"header\"
resource = { exact = \"x-token\" }
")
         (j (load-policy json :format :json))
         (tm (load-policy toml :format :toml))
         (s (load-policy (let ((*package* (find-package '#:policy-protocol/tests)))
                            (prin1-to-string *cors-like-form*)))))
    (ok (equal (policy-form (cors-like)) (policy-form j)))
    (ok (equal (policy-form (cors-like)) (policy-form tm)))
    (ok (equal (policy-form (cors-like)) (policy-form s)) "sexp text")
    (ok (equal (policy-form j) (policy-form (load-policy (policy-to-json j) :format :json)))
        "POLICY-TO-JSON round trip")
    (ok (equal "method-not-allowed" (rule-id (decide j (req "method" "DELETE")))))
    (let ((mixed (make-policy :default '((forbid :id "m" :for-action "method") :ask))))
      (ok (equal (policy-form mixed)
                 (policy-form (load-policy (policy-to-json mixed) :format :json)))
          "round trip with a plain default last"))
    (let ((one (make-policy :default '(forbid :id "m" :for-action "method"))))
      (ok (equal (policy-form one)
                 (policy-form (load-policy (policy-to-json one) :format :json)))
          "round trip of a single scoped default"))
    (ok (equal "m" (rule-id (decide (load-policy "{\"default\": {\"effect\": \"forbid\", \"id\": \"m\", \"for-action\": \"method\"}, \"rules\": []}"
                                                 :format :json)
                                    (req "method" "x"))))
        "a single scoped default object")))

(deftest scoped-default-invalid
  (ok (signals (make-policy :default '((forbid :id "a") (ask :id "b"))) 'policy-syntax-error)
      "two defaults for every action")
  (ok (signals (make-policy :default '((forbid :id "a" :for-action "m") :ask :forbid))
               'policy-syntax-error)
      "two plain defaults")
  (ok (signals (make-policy :default '((forbid :id "a" :for-action "m")
                                       (ask :id "b" :for-action "m")))
               'policy-syntax-error)
      "the same action twice: the second never applies")
  (ok (signals (make-policy :default '((forbid :id "a" :for-action "m")
                                       (ask :id "a" :for-action "n")))
               'policy-syntax-error)
      "duplicate default ids")
  (ok (signals (make-policy :default '((forbid :id "a" :for-action "m"))
                            :rules '((permit :id "a")))
               'policy-syntax-error)
      "a default's id is a rule's id")
  (ok (signals (make-policy :default '(forbid :for-action 3)) 'policy-syntax-error))
  (ok (signals (make-policy :default '(forbid :for-action "m" :action "m")) 'policy-syntax-error)
      ":action stays refused on a default")
  (ok (signals (parse-policy '(defpolicy p (:default :forbid)
                               (default (forbid :for-action "m"))))
               'policy-syntax-error)
      "the option and body defaults together")
  (ok (signals (load-policy "{\"default\": [{\"effect\": \"forbid\", \"action\": \"x\"}], \"rules\": []}"
                            :format :json)
               'policy-syntax-error))
  (testing "USE-VALUE replaces the defaults"
    (let ((p (handler-bind ((policy-syntax-error (lambda (c) (use-value :ask c))))
               (make-policy :default '((forbid :id "a") (ask :id "b"))))))
      (ok (eq :ask (policy-default p)))
      (ok (null (policy-defaults p))))))
