(in-package #:policy-protocol)

;;; POLICY-RELATIONS / POLICY-RULE-RELATIONS (#21): the context relations a
;;; policy's rule conditions read, so a caller asks again only when a fact
;;; of one of them changes.
;;;
;;; A relation is a NAME (model.lisp: NAMES), a lower-case string. An atom
;;; (REL ARG...) reads REL; a threshold (OP (REL ARG...) N) reads REL; NOT,
;;; AND and OR read what their operands read. (OP ARG ARG) with plain
;;; arguments is an atom, so it reads OP ("<"). Arguments are never
;;; relations. Named and scoped defaults have no condition and read nothing.
;;;
;;; Result: a fresh list, each relation once, sorted by STRING<; NIL when no
;;; rule has a condition. Read from canonical conditions, so a policy gives
;;; the same answer whether it came from the DSL, sexp text or JSON. Needs no
;;; logic backend.

(defun %condition-relations (c)
  "The relations canonical condition C reads, in order, with repeats."
  (cond ((null c) '())
        ((member (first c) '(:not :and :or))
         (mapcan #'%condition-relations (rest c)))
        ((member (first c) '(:< :<= :> :>= :=))
         (list (first (second c))))
        (t (list (first c)))))

(defun %sorted-relations (relations)
  (sort (remove-duplicates relations :test #'string=) #'string<))

(defun policy-rule-relations (rule)
  "The context relations RULE's condition reads: lower-case strings, each
once, sorted by STRING<, a fresh list (see the file header). A default
reads nothing. RULE not a POLICY-RULE: TYPE-ERROR."
  (check-type rule policy-rule)
  (%sorted-relations (%condition-relations (%rule-canonical-condition rule))))

(defun policy-relations (policy)
  "The context relations POLICY's rule conditions read, every layer
included: lower-case strings, each once, sorted by STRING<, a fresh list
(see the file header). POLICY is a POLICY, a LAYERED-POLICY or a DEFPOLICY
name. An undefined name or any other object: POLICY-ERROR."
  (%sorted-relations
   (loop for layer in (%to-lisp-layers policy)
         nconc (loop for rule in (policy-rules layer)
                     nconc (%condition-relations (%rule-canonical-condition rule))))))
