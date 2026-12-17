(in-package #:policy-protocol/tests)

;;; :path and :host patterns compare canonical forms (#18): . and ..
;;; segments and repeated slashes are resolved, host names are lower-cased
;;; (ASCII) and lose one trailing dot, on both sides.

(defun path-host-policy ()
  (make-policy :default :permit
               :rules '((permit :action "Read" :resource (:path "src"))
                        (forbid :action "Fetch" :resource (:host "evil.com")))))

(defun read-only-src ()
  (policy-of :last-match '(permit :action "Read" :resource (:path "src"))))

(deftest path-dot-segments-do-not-escape
  (loop for (resource expected)
          in '(("src" :permit)
               ("src/a/b" :permit)
               ("src\\a" :permit)
               ("./src/a" :permit)
               ("src//a" :permit)
               ("src/./a" :permit)
               ("src/a/../b" :permit)
               ("lib/../src/a" :permit)
               ("src/.." :no-decision)
               ("src/../../etc/passwd" :no-decision)
               ("src/../lib" :no-decision)
               ("../src/a" :no-decision)
               ("srcx/a" :no-decision))
        do (ok (eq expected (effect (read-only-src) (req "Read" resource)))
               (format nil "(:path \"src\") on ~S → ~S" resource expected)))
  (ok (eq :forbid (effect (policy-of :last-match '(permit :action "Read")
                                     '(forbid :action "Read" :resource (:path "/etc")))
                          (req "Read" "/tmp/../etc/passwd")))
      "a forbid sees through ..")
  (ok (eq :forbid (effect (policy-of :last-match '(permit :action "Read")
                                     '(forbid :action "Read" :resource (:path "/etc")))
                          (req "Read" "/../../etc//passwd")))
      "/.. stays at the root")
  (ok (eq :permit (effect (policy-of :last-match '(permit :action "Read" :resource (:path "src/lib/")))
                          (req "Read" "src/lib/x")))
      "the pattern is canonical too"))

(deftest path-issue-trigger
  (ok (eq :permit (effect (path-host-policy) (req "Read" "src/a"))))
  (ok (eq :permit (effect (path-host-policy) (req "Read" "src/../../etc/passwd")))
      "the default, not the path rule")
  (ok (null (decision-rule (decide (path-host-policy) (req "Read" "src/../../etc/passwd"))))
      "no rule matched"))

(deftest host-case-and-trailing-dot
  (dolist (h '("evil.com" "evil.com." "EVIL.com" "a.evil.com" "A.Evil.COM."))
    (ok (eq :forbid (effect (path-host-policy) (req "Fetch" h)))
        (format nil "Fetch ~S → :FORBID" h)))
  (dolist (h '("notevil.com" "evil.com.org" "evil.co"))
    (ok (eq :permit (effect (path-host-policy) (req "Fetch" h)))
        (format nil "Fetch ~S → :PERMIT" h)))
  (ok (eq :forbid (effect (make-policy :default :permit
                                       :rules '((forbid :action "Fetch" :resource (:host "Evil.COM."))))
                          (req "Fetch" "x.evil.com")))
      "the pattern is canonical too"))

(deftest empty-path-and-host-are-syntax-errors
  (dolist (pattern '((:path "") (:host "") (:host ".") (:path "..") (:path "a/../..")))
    (ok (signals (make-policy :rules `((permit :action "Read" :resource ,pattern)))
                 'policy-syntax-error)
        (format nil "~S" pattern)))
  (ok (signals (load-policy "{\"rules\": [{\"effect\": \"permit\", \"resource\": {\"path\": \"\"}}]}"
                            :format :json)
               'policy-syntax-error)))
