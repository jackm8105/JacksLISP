(defun list-reverse (lst)
  (labels ((rev-helper (remaining acc)
             (cond ((not remaining) acc)
                   (t (rev-helper (cdr remaining) (cons (car remaining) acc))))))
    (rev-helper lst nil)))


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
(check "spec: four elements"      '(4 3 2 1) (list-reverse '(1 2 3 4)))
(check "spec: one element"        '(1)       (list-reverse '(1)))
(check "spec: empty"              nil        (list-reverse '()))
(check "symbols"                  '(c b a)   (list-reverse '(a b c)))
(check "nested list stays intact" '(d (b c) a) (list-reverse '(a (b c) d)))
(check "double reverse = original" '(1 2 3)  (list-reverse (list-reverse '(1 2 3))))
(let* ((s (list 1 2 3)) (copy (copy-list s)))
  (list-reverse s)
  (check "input not modified" copy s))

(check-wrong "list unchanged"     '(1 2 3 4) (list-reverse '(1 2 3 4)))
(check-wrong "only swapped ends"  '(4 2 3 1) (list-reverse '(1 2 3 4)))
(check-wrong "nested list not reversed inside" '(d (c b) a) (list-reverse '(a (b c) d)))

(check-error "argument is a number" (list-reverse 5))
(check-error "argument is a symbol" (list-reverse 'abc))

(format t "~%~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
