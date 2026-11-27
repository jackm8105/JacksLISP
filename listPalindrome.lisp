(defun list-palindrome (lst)
  (labels ((reverse-helper (remaining acc)
             (cond ((not remaining) acc)
                   (t (reverse-helper (cdr remaining) (cons (car remaining) acc))))))
    (equal lst (reverse-helper lst nil))))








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
(check "spec: odd palindrome"     t   (list-palindrome '(1 2 3 2 1)))
(check "spec: not a palindrome"   nil (list-palindrome '(1 2 3)))
(check "spec: single element"     t   (list-palindrome '(1)))
(check "spec: empty list"         t   (list-palindrome '()))
(check "even palindrome"          t   (list-palindrome '(a b b a)))
(check "two different elements"   nil (list-palindrome '(1 2)))
(check "nested sublists"          t   (list-palindrome '((1 2) 3 (1 2))))

(check-wrong "non-palindrome is not T"  t   (list-palindrome '(1 2 3)))
(check-wrong "palindrome is not NIL"    nil (list-palindrome '(1 2 3 2 1)))
(check-wrong "almost-palindrome rejected" t (list-palindrome '(1 2 3 1 2)))

(check-error "argument is a number" (list-palindrome 5))
(check-error "argument is a symbol" (list-palindrome 'abc))

(format t "~%~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
