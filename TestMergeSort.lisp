(defun merge-sort (lst predicate)
  (labels ((first-half (remaining fast)
             ;; Elements of REMAINING before the midpoint.
             (cond ((not fast) nil)
                   ((not (cdr fast)) nil)
                   (t (cons (car remaining)
                            (first-half (cdr remaining) (cdr (cdr fast)))))))
           (second-half (remaining fast)
             ;; Elements of REMAINING from the midpoint onward.
             (cond ((not fast) remaining)
                   ((not (cdr fast)) remaining)
                   (t (second-half (cdr remaining) (cdr (cdr fast))))))
           (merge-lists (left right)
             (cond ((not left) right)
                   ((not right) left)
                   ((funcall predicate (car right) (car left))
                    (cons (car right) (merge-lists left (cdr right))))
                   (t (cons (car left) (merge-lists (cdr left) right)))))
           (sort-list (items)
             (cond ((not items) nil)
                   ((not (cdr items)) (list (car items)))
                   (t (merge-lists
                       (sort-list (first-half items items))
                       (sort-list (second-half items items)))))))
    (sort-list lst)))







;;;; =====================================================================
;;;; TESTS  (Project 3, Section 9 format)
;;;;
;;;; Run this single file on its own:   sbcl --script test_6_merge-sort.lisp
;;;;
;;;; Every test prints:
;;;;     1. the function being tested
;;;;     2. the input (the exact call being evaluated)
;;;;     3. the expected result
;;;;     4. the actual result
;;;;     5. PASS or FAIL
;;;;
;;;; Test kinds:
;;;;   TEST        right data    -> actual must EQUAL expected.
;;;;   TEST-WRONG  wrong answer  -> a known-WRONG value must NOT equal
;;;;                                the actual result (proves a test can
;;;;                                fail).
;;;;   TEST-ERROR  wrong data    -> bad input must signal an error.
;;;;
;;;; Exit code is 0 if every test passes, 1 otherwise. Test scaffolding
;;;; (FORMAT, HANDLER-CASE, ...) is ordinary Common Lisp; only the
;;;; solution above is bound by the Project 3 restrictions.
;;;; =====================================================================

(defvar *test-number* 0)
(defvar *passed* 0)
(defvar *failed* 0)

(defun print-result (kind fn-name input expected actual pass)
  (incf *test-number*)
  (if pass (incf *passed*) (incf *failed*))
  (format t "Test ~d  (~a)~%" *test-number* kind)
  (format t "  Function: ~a~%" fn-name)
  (format t "  Input:    ~s~%" input)
  (format t "  Expected: ~a~%" expected)
  (format t "  Actual:   ~a~%" actual)
  (format t "  Result:   ~a~%~%" (if pass "PASS" "FAIL")))

(defmacro test (form expected)
  `(let ((exp ,expected))
     (handler-case
         (let ((act ,form))
           (print-result "right data" 'merge-sort ',form (format nil "~s" exp)
                   (format nil "~s" act) (equal exp act)))
       (error (e)
         (print-result "right data" 'merge-sort ',form (format nil "~s" exp)
                 (format nil "ERROR: ~a" e) nil)))))

(defmacro test-wrong (form wrong-value)
  `(let ((bad ,wrong-value))
     (handler-case
         (let ((act ,form))
           (print-result "wrong answer must be rejected" 'merge-sort ',form
                   (format nil "anything except ~s" bad)
                   (format nil "~s" act) (not (equal bad act))))
       (error (e)
         (print-result "wrong answer must be rejected" 'merge-sort ',form
                 (format nil "anything except ~s" bad)
                 (format nil "ERROR: ~a" e) nil)))))

(defmacro test-error (form)
  `(handler-case
       (let ((act ,form))
         (print-result "wrong data must error" 'merge-sort ',form "an error"
                 (format nil "no error; returned ~s" act) nil))
     (error () (print-result "wrong data must error" 'merge-sort ',form "an error"
                       "an error was signaled" t))))

;;; ---- Spec examples ----
(test (merge-sort '(2 1 5 0) #'<) '(0 1 2 5))
(test (merge-sort '(2 1 5 0) #'>) '(5 2 1 0))
(test (merge-sort '(3 1 3 2) #'<) '(1 2 3 3))
(test (merge-sort '() #'<) nil)

;;; ---- Right data: other inputs and predicates ----
(test (merge-sort '(7) #'<) '(7))
(test (merge-sort '(5 3 1 4 2) #'<) '(1 2 3 4 5))
(test (merge-sort '(1 2 3 4 5) #'>) '(5 4 3 2 1))
(test (merge-sort '(4 4 4) #'<) '(4 4 4))
(test (merge-sort '(2 -1 0 -5) #'<) '(-5 -1 0 2))
(test (merge-sort '("pear" "apple" "fig") #'string<) '("apple" "fig" "pear"))
(test (merge-sort '((2 c) (1 a) (2 d) (1 b))
                  (lambda (x y) (< (first x) (first y))))
      '((1 a) (1 b) (2 c) (2 d)))   ; ties keep original order (stable)

;;; ---- Original list must not be modified ----
(let* ((original (list 3 1 2))
       (snapshot (copy-list original)))
  (merge-sort original #'<)
  (test original snapshot))

;;; ---- Wrong answers must be rejected ----
(test-wrong (merge-sort '(2 1 5 0) #'<) '(2 1 5 0))      ; unsorted
(test-wrong (merge-sort '(2 1 5 0) #'<) '(5 2 1 0))      ; wrong direction
(test-wrong (merge-sort '(3 1 3 2) #'<) '(1 2 3))        ; duplicate lost

;;; ---- Wrong data must signal an error ----
(test-error (merge-sort 5 #'<))                           ; not a list
(test-error (merge-sort '(2 1 3) 5))                      ; not a function

(format t "Summary: ~d passed, ~d failed (~d tests)~%" *passed* *failed* *test-number*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
