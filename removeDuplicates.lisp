(defun list-remove-duplicates (lst)
  (labels ((member-of (item seen)
             (cond ((not seen) nil)
                   ((equal (car seen) item) t)
                   (t (member-of item (cdr seen)))))
           (helper (remaining seen)
             (cond ((not remaining) nil)
                   ((member-of (car remaining) seen)
                    (helper (cdr remaining) seen))
                   (t (cons (car remaining)
                            (helper (cdr remaining) (cons (car remaining) seen)))))))
    (helper lst nil)))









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
(check "spec: several repeats"    '(1 2 3 4) (list-remove-duplicates '(1 2 2 3 1 4)))
(check "spec: all the same"       '(5)       (list-remove-duplicates '(5 5 5)))
(check "empty"                    nil        (list-remove-duplicates '()))
(check "no duplicates unchanged"  '(1 2 3)   (list-remove-duplicates '(1 2 3)))
(check "symbols"                  '(a b c)   (list-remove-duplicates '(a b a c b)))
(check "equal sublists collapse"  '((1) (2)) (list-remove-duplicates '((1) (1) (2))))

(check-wrong "keeps first, not last occurrence" '(2 3 1 4) (list-remove-duplicates '(1 2 2 3 1 4)))
(check-wrong "duplicates still present"         '(1 2 2 3 1 4) (list-remove-duplicates '(1 2 2 3 1 4)))
(check-wrong "must not sort"                    '(1 2 3 4 5) (list-remove-duplicates '(5 1 5 2 3 4)))

(check-error "argument is a number" (list-remove-duplicates 5))
(check-error "argument is a symbol" (list-remove-duplicates 'abc))

(format t "~%~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
