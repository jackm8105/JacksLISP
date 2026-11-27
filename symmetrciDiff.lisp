(defun set-symmetric-diff (set-1 set-2)
  (labels ((member-of (item lst)
             (cond ((not lst) nil)
                   ((equal (car lst) item) t)
                   (t (member-of item (cdr lst)))))
           (diff (a b)
             (cond ((not a) nil)
                   ((member-of (car a) b) (diff (cdr a) b))
                   (t (cons (car a) (diff (cdr a) b)))))
           (concat (a b)
             (cond ((not a) b)
                   (t (cons (car a) (concat (cdr a) b))))))
    (concat (diff set-1 set-2) (diff set-2 set-1))))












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
(check "overlap"                  '(1 4)     (set-symmetric-diff '(1 2 3) '(2 3 4)))
(check "disjoint"                 '(1 2 3 4) (set-symmetric-diff '(1 2) '(3 4)))
(check "identical sets"           nil        (set-symmetric-diff '(1 2) '(1 2)))
(check "empty first"              '(1 2)     (set-symmetric-diff '() '(1 2)))
(check "empty second"             '(1 2)     (set-symmetric-diff '(1 2) '()))
(check "both empty"               nil        (set-symmetric-diff '() '()))
(check "symbols"                  '(a c)     (set-symmetric-diff '(a b) '(b c)))

(check-wrong "not the union"        '(1 2 3 4) (set-symmetric-diff '(1 2 3) '(2 3 4)))
(check-wrong "not the intersection" '(2 3)     (set-symmetric-diff '(1 2 3) '(2 3 4)))
(check-wrong "not just set-1 minus set-2" '(1) (set-symmetric-diff '(1 2 3) '(2 3 4)))

(check-error "set-1 is not a list" (set-symmetric-diff 5 '(1 2)))
(check-error "set-2 is not a list" (set-symmetric-diff '(1 2) 5))

(format t "~%~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
