(in-package #:policy-protocol)

;;; POLICY-TO-LISP (#22): a policy as one plain DEFUN to commit and load
;;; without policy-protocol or a logic backend.
;;;
;;; The generated (defun NAME (CONTEXT) ...) takes ground facts, as
;;; EVALUATE-POLICY's :CONTEXT, and returns (values EFFECT RULE-ID): the
;;; effect and deciding rule id EVALUATE-POLICY gives on that context, for
;;; any action and resources (model.lisp: NAMES, CONDITIONS, LAYERS).
;;;
;;; Shape: CONTEXT is normalised once (symbols and strings downcased,
;;; floats exact by RATIONAL), then each layer is one COND. Its first clauses
;;; forbid when a rule compares a fact whose value is no number (#30, policy
;;; order). The order of the others
;;; is the combining mode (:FORBID-OVERRIDES: forbids, asks, permits, each in
;;; policy order; :LAST-MATCH: rules reversed), the last clause the default.
;;; Layers fold outer first: an inner :ASK / :FORBID replaces the running
;;; effect when stricter, or when it is :NO-DECISION (%DECIDE).
;;;
;;; The form holds only conses, symbols, strings and rationals. Its symbols
;;; are CL's, keywords, NAME, and the fixed locals of +TO-LISP-TEMPLATE+,
;;; interned in NAME's home package. Built from canonical conditions, so
;;; it depends only on what POLICY-FORM shows.
;;;
;;; Subset: rules on action "*" and resource "*" with no obligations;
;;; defaults for every action. Anything else signals
;;; POLICY-COMPILE-UNSUPPORTED (no restarts) before a form is built.
;;;
;;; The function checks CONTEXT as EVALUATE-POLICY does (#26): a context
;;; that is not a proper list, or a fact that is not a ground atom (REL
;;; ARG...) of names and numbers (model.lisp: REQUESTS), signals an ERROR
;;; (a SIMPLE-ERROR: the form cannot name POLICY-REQUEST-ERROR).

(defparameter +to-lisp-template+
  '(defun %function-name% (context)
    (flet ((proper-list-p (x)
             (and (listp x) (handler-case (list-length x) (type-error () nil)) t))
           (constant-symbol-p (x)
             (and x (symbolp x)
                  (or (keywordp x)
                      (let ((n (symbol-name x)))
                        (not (and (> (length n) 1) (string= n "?" :end1 1)))))))
           (finite-real-p (x)
             (or (rationalp x)
                 (and (floatp x) (<= (- most-positive-long-float) x most-positive-long-float)))))
      (unless (proper-list-p context)
        (error "~S: the context must be a list of facts" context))
      (let ((facts (mapcar (lambda (fact)
                             (unless (and (consp fact) (proper-list-p fact)
                                          (or (stringp (first fact)) (constant-symbol-p (first fact)))
                                          (every (lambda (x)
                                                   (or (stringp x) (finite-real-p x) (constant-symbol-p x)))
                                                 (rest fact)))
                               (error "~S: a context fact is a ground atom (REL ARG...) of names and numbers"
                                      fact))
                             (mapcar (lambda (x)
                                       (cond ((rationalp x) x)
                                             ((floatp x) (rational x))
                                             (t (string-downcase (string x)))))
                                     fact))
                           context)))
        (declare (ignorable facts))
        (flet ((compares (op prefix n)
                 (some (lambda (fact)
                         (let ((x (car (last fact))))
                           (and (= (length fact) (1+ (length prefix)))
                                (equal prefix (butlast fact))
                                (rationalp x)
                                (funcall op x n))))
                       facts)))
          (declare (ignorable (function compares)))
          %body%))))
  "The generated DEFUN. Symbols of this package other than the two
placeholders are locals, re-interned by name in the function name's package.")

(defparameter +to-lisp-comparing-body+
  '(flet ((not-number-p (prefix)
                        (some (lambda (fact)
                                (and (= (length fact) (1+ (length prefix)))
                                     (equal prefix (butlast fact))
                                     (not (rationalp (car (last fact))))))
                              facts)))
    %body%)
  "Around the body when some rule compares (#30); a policy without comparisons
keeps the plain template, so its committed form does not change.")

(defun %to-lisp-name-p (x)
  (and x (symbolp x)
       (let ((p (symbol-package x)))
         (and p
              (not (eq p (find-package '#:keyword)))
              (not (eq p (find-package '#:common-lisp)))))))

(defun %to-lisp-layers (policy)
  "POLICY's layers, outer first."
  (typecase policy
    (policy (list policy))
    (layered-policy (layered-policy-layers policy))
    (symbol (let ((p (and policy (find-policy policy))))
              (unless p
                (error 'policy-error :policy policy))
              (%to-lisp-layers p)))
    (t (error 'policy-error :policy policy))))

(defun %refuse-to-compile (layer form reason)
  (error 'policy-compile-unsupported :policy layer :form form :reason reason))

(defun %check-compilable (layers)
  "Signal POLICY-COMPILE-UNSUPPORTED for the first part of LAYERS outside
the subset: layers outer first, rules in order, then scoped defaults."
  (dolist (layer layers)
    (dolist (r (policy-rules layer))
      (cond ((not (equal (policy-rule-action r) "*"))
             (%refuse-to-compile layer (policy-rule-form r)
                                 "Rules on an action glob other than \"*\" are not compiled to Lisp."))
            ((not (equal (policy-rule-resource r) "*"))
             (%refuse-to-compile layer (policy-rule-form r)
                                 "Rules with a resource pattern are not compiled to Lisp."))
            ((policy-rule-obligations r)
             (%refuse-to-compile layer (policy-rule-form r)
                                 "Rules with obligations are not compiled to Lisp."))))
    (dolist (d (%policy-scoped-defaults layer))
      (unless (equal (policy-rule-action d) "*")
        (%refuse-to-compile layer (policy-rule-form d)
                            "Action-scoped defaults are not compiled to Lisp.")))))

(defun %lisp-comparison (op)
  (ecase op (:< '<) (:<= '<=) (:> '>) (:>= '>=) (:= '=)))

(defun %lisp-condition (c)
  "CL code for canonical condition C (NIL: always true)."
  (if (null c)
      t
      (case (and (keywordp (first c)) (first c))
        (:not (list 'not (%lisp-condition (second c))))
        (:and (cons 'and (mapcar #'%lisp-condition (rest c))))
        (:or (cons 'or (mapcar #'%lisp-condition (rest c))))
        ((:< :<= :> :>= :=)
         (list 'compares (list 'function (%lisp-comparison (first c)))
               (list 'quote (second c)) (third c)))
        (t (list 'member (list 'quote c) 'facts :test (list 'function 'equal))))))

(defun %lisp-default (layer)
  (let ((entry (first (%default-entries layer))))
    (if entry
        (list 'values (first entry) (and (third entry) (policy-rule-id (third entry))))
        (list 'values :no-decision nil))))

(defun %lisp-bad-value-clauses (layer)
  "COND clauses, policy order: a rule that compares a fact whose value is no
number forbids (#30)."
  (loop for r in (policy-rules layer)
        for atoms = (%condition-compared (%rule-canonical-condition r))
        when atoms
          collect (list (cons 'or (mapcar (lambda (a) (list 'not-number-p (list 'quote a))) atoms))
                        (list 'values :forbid (policy-rule-id r)))))

(defun %lisp-layer (layer)
  "One COND giving LAYER's (values EFFECT ID)."
  (let ((ordered (if (eq (policy-combining layer) :last-match)
                     (reverse (policy-rules layer))
                     (stable-sort (copy-list (policy-rules layer)) #'>
                                  :key (lambda (r) (%rank (policy-rule-effect r))))))
        (clauses '()))
    (dolist (r ordered)
      (let ((test (%lisp-condition (%rule-canonical-condition r))))
        (push (list test (list 'values (policy-rule-effect r) (policy-rule-id r))) clauses)
        (when (eq test t)
          (return))))
    (unless (and clauses (eq (first (first clauses)) t))
      (push (list t (%lisp-default layer)) clauses))
    (cons 'cond (append (%lisp-bad-value-clauses layer) (reverse clauses)))))

(defun %lisp-layers (layers)
  (cond ((null layers) (list 'values :no-decision nil))
        ((null (rest layers)) (%lisp-layer (first layers)))
        (t (list* 'multiple-value-bind (list 'effect 'id) (%lisp-layer (first layers))
                  (append
                   (mapcar (lambda (layer)
                             (list 'multiple-value-bind (list 'inner 'inner-id) (%lisp-layer layer)
                                   (list 'when
                                         (list 'or
                                               (list 'and (list 'eq 'inner :forbid)
                                                     (list 'not (list 'eq 'effect :forbid)))
                                               (list 'and (list 'eq 'inner :ask)
                                                     (list 'member 'effect
                                                           (list 'quote (list :permit :no-decision)))))
                                         (list 'setq 'effect 'inner 'id 'inner-id))))
                           (rest layers))
                   (list (list 'values 'effect 'id)))))))

(defun %to-lisp-localize (tree function-name body)
  "A fresh copy of TREE: %FUNCTION-NAME% and %BODY% filled in, this
package's symbols re-interned in FUNCTION-NAME's package, strings copied
as (SIMPLE-ARRAY CHARACTER (*)): an SBCL base-string prints as #A under
WITH-STANDARD-IO-SYNTAX, which other Lisps cannot read (#24)."
  (let ((home (symbol-package function-name))
        (own (find-package '#:policy-protocol))
        (seen '()))
    (labels ((local (s)
               (or (cdr (assoc s seen))
                   (let ((new (intern (symbol-name s) home)))
                     (unless (eq (symbol-package new) home)
                       (error "POLICY-TO-LISP: the local ~A would be ~S, which ~A inherits; ~
                               the form needs a symbol of ~A's own."
                              (symbol-name s) new (package-name home) (package-name home)))
                     (push (cons s new) seen)
                     new)))
             (walk (x)
               (cond ((consp x) (cons (walk (car x)) (walk (cdr x))))
                     ((eq x '%function-name%) function-name)
                     ((eq x '%body%) (walk body))
                     ((stringp x) (make-array (length x) :element-type 'character :initial-contents x))
                     ((and (symbolp x) (eq (symbol-package x) own)) (local x))
                     (t x))))
      (walk tree))))

(defun policy-to-lisp (policy &key function-name)
  "One form (defun FUNCTION-NAME (CONTEXT) ...) that returns (values EFFECT
RULE-ID) as EVALUATE-POLICY decides on CONTEXT (see the file header).
POLICY is a POLICY, a LAYERED-POLICY or a DEFPOLICY name. FUNCTION-NAME is a
non-NIL symbol whose home package is neither KEYWORD nor COMMON-LISP (else
TYPE-ERROR); the form's locals are interned there. Needs no logic backend.
A rule or default outside the subset signals POLICY-COMPILE-UNSUPPORTED."
  (check-type function-name (satisfies %to-lisp-name-p)
              "a non-NIL symbol with a home package other than KEYWORD and COMMON-LISP")
  (let ((layers (%to-lisp-layers policy)))
    (%check-compilable layers)
    (let ((body (%lisp-layers layers)))
      (%to-lisp-localize +to-lisp-template+ function-name
                         (if (some #'%compares-p layers)
                             (subst body '%body% +to-lisp-comparing-body+)
                             body)))))
