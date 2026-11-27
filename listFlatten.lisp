(defun list-flatten (lst)
  (labels ((concat (a b)
             (cond ((not a) b)
                   (t (cons (car a) (concat (cdr a) b)))))
           (flatten-helper (x)
             (cond ((not x) nil)
                   ((atom x) (list x))
                   (t (concat (flatten-helper (car x)) (flatten-helper (cdr x)))))))
    (flatten-helper lst)))












;;;; =====================================================================
;;;; TESTS
;;;;
;;;; Run this single file on its own:   sbcl --script <this-file>
;;;;
;;;; Three kinds of checks:
;;;;   CHECK        right data   -> the function must return EXACTLY the
;;;;                                expected value, otherwise FAIL.
;;;;   CHECK-WRONG  wrong answer -> a deliberately WRONG expected value
;;;;                                must NOT match what the function
;;;;                                returns (proves the test can fail).
;;;;   CHECK-ERROR  wrong data   -> bad input (a non-list where a list is
;;;;                                required) must signal an error.
;;;;
;;;; Exit code is 0 if every check passes, 1 otherwise.
;;;; (Test scaffolding uses ordinary Common Lisp; only the solution above
;;;; is bound by the Project 3 primitive restrictions.)
;;;; =====================================================================

(defvar *passed* 0)
(defvar *failed* 0)

(defun record (ok label name detail)
  (if ok
      (progn (incf *passed*) (format t "PASS  [~a] ~a~%" label name))
      (progn (incf *failed*) (format t "FAIL  [~a] ~a~%        ~a~%" label name detail))))

(defmacro check (name expected form)
  `(let ((exp ,expected))
     (handler-case
         (let ((act ,form))
           (record (equal exp act) "right data" ,name
                   (format nil "expected ~s but got ~s" exp act)))
       (error (e) (record nil "right data" ,name (format nil "unexpected error: ~a" e))))))

(defmacro check-wrong (name wrong-value form)
  `(let ((bad ,wrong-value))
     (handler-case
         (let ((act ,form))
           (record (not (equal bad act)) "wrong answer rejected" ,name
                   (format nil "function returned the known-wrong value ~s" bad)))
       (error (e) (record nil "wrong answer rejected" ,name (format nil "unexpected error: ~a" e))))))

(defmacro check-error (name form)
  `(handler-case
       (let ((act ,form))
         (record nil "wrong data errors" ,name
                 (format nil "no error signaled; returned ~s" act)))
     (error () (record t "wrong data errors" ,name nil))))

;;; ---- test cases ----
(check "spec: mixed nesting"      '(1 2 3 4 5) (list-flatten '(1 (2 (3 4)) 5)))
(check "spec: list of pairs"      '(1 2 3 4)   (list-flatten '((1 2) (3 4))))
(check "spec: empty"              nil          (list-flatten '()))
(check "already flat"             '(1 2 3)     (list-flatten '(1 2 3)))
(check "deep nesting"             '(1)         (list-flatten '(((((1)))))))
(check "empty sublists vanish"    '(1 2)       (list-flatten '(1 () (()) 2)))
(check "symbols"                  '(a b c)     (list-flatten '(a (b (c)))))

(check-wrong "nesting must not remain"   '(1 (2 (3 4)) 5) (list-flatten '(1 (2 (3 4)) 5)))
(check-wrong "order must be preserved"   '(5 4 3 2 1)     (list-flatten '(1 (2 (3 4)) 5)))
(check-wrong "empty sublists must not appear as NIL" '(1 nil 2) (list-flatten '(1 () 2)))

;; NOTE: list-flatten has no input that signals an error -- a bare atom
;; is simply wrapped as a one-element list -- so there are no CHECK-ERROR
;; cases for this file.

(format t "~%~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
