(defun set-union (set-1 set-2)
  (labels ((member-of (item lst)
             (cond ((not lst) nil)
                   ((equal (car lst) item) t)
                   (t (member-of item (cdr lst)))))
           (filter-new (lst)
             (cond ((not lst) nil)
                   ((member-of (car lst) set-1)
                    (filter-new (cdr lst)))          ; already in set-1: drop it
                   (t (cons (car lst) (filter-new (cdr lst))))))
           (concat (a b)
             (cond ((not a) b)
                   (t (cons (car a) (concat (cdr a) b))))))
    (concat set-1 (filter-new set-2))))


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
(check "spec: overlap"            '(1 2 4)   (set-union '(1 2) '(2 4)))
(check "spec: disjoint"           '(1 3 2 4) (set-union '(1 3) '(2 4)))
(check "spec: empty first"        '(1 2)     (set-union '() '(1 2)))
(check "empty second"             '(1 2)     (set-union '(1 2) '()))
(check "identical sets"           '(1 2)     (set-union '(1 2) '(1 2)))
(check "both empty"               nil        (set-union '() '()))
(check "symbols"                  '(a b c)   (set-union '(a b) '(b c)))

(check-wrong "duplicates not allowed"  '(1 2 2 4)   (set-union '(1 2) '(2 4)))
(check-wrong "overlap dropped"         '(1 4)       (set-union '(1 2) '(2 4)))
(check-wrong "order: set-1 comes first" '(2 4 1 3)  (set-union '(1 3) '(2 4)))

(check-error "set-1 is not a list" (set-union 5 '(1 2)))
(check-error "set-2 is not a list" (set-union '(1) 5))

(format t "~%~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
