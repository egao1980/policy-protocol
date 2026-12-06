(in-package #:policy-protocol/tests)

;;; (:exact "s") resource patterns (#6): the resource equals the string;
;;; *, ?, / and \ in it are plain characters.

(defun exact-policy (s)
  (policy-of :forbid-overrides `(permit :id "x" :action "allow" :resource (:exact ,s))))

(deftest exact-matches-only-the-string
  (loop for (pattern resource expected)
          in '(("X-*" "X-*" :permit)
               ("X-*" "X-Foo" :no-decision)
               ("*" "*" :permit)
               ("*" "GET" :no-decision)
               ("a?c" "a?c" :permit)
               ("a?c" "abc" :no-decision)
               ("a/b" "a/b" :permit)
               ("a/b" "a\\b" :no-decision)
               ("a\\b" "a\\b" :permit)
               ("a\\b" "a/b" :no-decision)
               ("src" "src/a" :no-decision))
        do (ok (eq expected (effect (exact-policy pattern) (req "allow" resource)))
               (format nil "(:exact ~S) on ~S → ~S" pattern resource expected))))

(deftest exact-canonical-form-and-data
  (let ((p (exact-policy "X-*")))
    (ok (equal '(:exact "X-*") (policy-rule-resource (first (policy-rules p)))))
    (ok (equal '(:exact "X-*") (getf (first (getf (policy-form p) :rules)) :resource))))
  (testing "JSON {\"exact\": S} and TOML"
    (let ((j (load-policy "{\"rules\": [{\"effect\": \"permit\", \"id\": \"x\", \"action\": \"allow\",
                                       \"resource\": {\"exact\": \"X-*\"}}]}"
                          :format :json))
          (tm (load-policy "[[rules]]
effect = \"permit\"
id = \"x\"
action = \"allow\"
resource = { exact = \"X-*\" }
" :format :toml)))
      (ok (equal (policy-form (exact-policy "X-*")) (policy-form j)))
      (ok (equal (policy-form j) (policy-form tm)))
      (ok (eq :no-decision (effect j (req "allow" "X-Foo"))))
      (ok (equal (policy-form j) (policy-form (load-policy (policy-to-json j) :format :json)))
          "POLICY-TO-JSON round trip")))
  (testing "explain shows the pattern"
    (ok (contains "(:EXACT \"X-*\")"
                  (policy-explain (decide (exact-policy "X-*") (req "allow" "X-*"))))))
  (testing "invalid"
    (ok (signals (make-policy :rules '((permit :resource (:exact 3)))) 'policy-syntax-error))
    (ok (signals (load-policy "{\"rules\": [{\"effect\": \"permit\", \"resource\": {\"exact\": 3}}]}"
                              :format :json)
                 'policy-syntax-error))))
