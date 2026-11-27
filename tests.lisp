(defparameter *project-file* "jack_project3.lisp")

(load (merge-pathnames *project-file* *load-truename*))

(defvar *test-number* 0)
(defvar *passed* 0)
(defvar *failed* 0)

(defun section (title)
  (format t "~%=== ~a ===~%~%" title))

(defun print-result (kind form expected actual pass)
  (incf *test-number*)
  (if pass (incf *passed*) (incf *failed*))
  (format t "Test ~d  (~a)~%" *test-number* kind)
  (format t "  Function: ~a~%" (if (consp form) (car form) form))
  (format t "  Input:    ~s~%" form)
  (format t "  Expected: ~a~%" expected)
  (format t "  Actual:   ~a~%" actual)
  (format t "  Result:   ~a~%~%" (if pass "PASS" "FAIL")))

(defmacro test (form expected)
  `(let ((exp ,expected))
     (handler-case
         (let ((act ,form))
           (print-result "right data" ',form (format nil "~s" exp)
                         (format nil "~s" act) (equal exp act)))
       (error (e)
         (print-result "right data" ',form (format nil "~s" exp)
                       (format nil "ERROR: ~a" e) nil)))))

(defmacro test-wrong (form wrong-value)
  `(let ((bad ,wrong-value))
     (handler-case
         (let ((act ,form))
           (print-result "wrong answer must be rejected" ',form
                         (format nil "anything except ~s" bad)
                         (format nil "~s" act) (not (equal bad act))))
       (error (e)
         (print-result "wrong answer must be rejected" ',form
                       (format nil "anything except ~s" bad)
                       (format nil "ERROR: ~a" e) nil)))))

(defmacro test-error (form)
  `(handler-case
       (let ((act ,form))
         (print-result "wrong data must error" ',form "an error"
                       (format nil "no error; returned ~s" act) nil))
     (error () (print-result "wrong data must error" ',form "an error"
                             "an error was signaled" t))))

;;; Checks that FN leaves its (list) argument unchanged.
(defmacro test-unmodified (fn-name list-form &rest other-args)
  `(let* ((original ,list-form)
          (snapshot (copy-tree original)))
     (,fn-name original ,@other-args)
     (print-result "input not modified" '(,fn-name ,list-form ,@other-args)
                   (format nil "~s" snapshot) (format nil "~s" original)
                   (equal snapshot original))))

;;; =====================================================================
;;; 3. SET OPERATIONS
;;; =====================================================================

(section "3a set-member")
(test (set-member '(1 2 3) 2) t)
(test (set-member '(1 2 3) 5) nil)
(test (set-member '() 1) nil)
(test (set-member '((1 2) (3 4)) '(3 4)) t)
(test-wrong (set-member '(1 2 3) 5) t)
(test-error (set-member 5 1))

(section "3b set-union")
(test (set-union '(1 2) '(2 4)) '(1 2 4))
(test (set-union '(1 3) '(2 4)) '(1 3 2 4))
(test (set-union '() '(1 2)) '(1 2))
(test (set-union '(1 2) '()) '(1 2))
(test-wrong (set-union '(1 2) '(2 4)) '(1 2 2 4))
(test-error (set-union 5 '(1 2)))
(test-unmodified set-union (list 1 2) (list 2 4))

(section "3c set-intersection")
(test (set-intersection '(1 2 3) '(2 4 3)) '(2 3))
(test (set-intersection '(1 2) '(3 4)) nil)
(test (set-intersection '(1 2 3) '(3 2 1)) '(1 2 3))
(test (set-intersection '() '(1 2)) nil)
(test-wrong (set-intersection '(1 2 3) '(2 4 3)) '(1 2 3 4))
(test-error (set-intersection '(1 2) 5))
(test-unmodified set-intersection (list 1 2 3) (list 2 4 3))

(section "3d set-diff")
(test (set-diff '(1 2 3) '(2 4)) '(1 3))
(test (set-diff '(1 2) '(1 2)) nil)
(test (set-diff '(1 2) '()) '(1 2))
(test (set-diff '() '(1 2)) nil)
(test-wrong (set-diff '(1 2 3) '(2 4)) '(2))
(test-error (set-diff '(1 2) 5))
(test-unmodified set-diff (list 1 2 3) (list 2 4))

(section "3e set-symmetric-diff")
(test (set-symmetric-diff '(1 2 3) '(2 4)) '(1 3 4))
(test (set-symmetric-diff '(1 2) '(1 2)) nil)
(test (set-symmetric-diff '(1 2) '(3 4)) '(1 2 3 4))
(test (set-symmetric-diff '() '(1 2)) '(1 2))
(test-wrong (set-symmetric-diff '(1 2 3) '(2 4)) '(1 2 3 4))
(test-error (set-symmetric-diff 5 '(1 2)))
(test-unmodified set-symmetric-diff (list 1 2 3) (list 2 4))


;;; =====================================================================
;;; 4.
;;; =====================================================================





















;;; =====================================================================
;;; 5. RECURSIVE LIST PROCESSING
;;; =====================================================================

(section "5a list-reverse")
(test (list-reverse '(1 2 3 4)) '(4 3 2 1))
(test (list-reverse '(1)) '(1))
(test (list-reverse '()) nil)
(test (list-reverse '(a (b c) d)) '(d (b c) a))
(test-wrong (list-reverse '(1 2 3 4)) '(1 2 3 4))
(test-error (list-reverse 5))
(test-unmodified list-reverse (list 1 2 3))

(section "5b list-flatten")
(test (list-flatten '(1 (2 (3 4)) 5)) '(1 2 3 4 5))
(test (list-flatten '((1 2) (3 4))) '(1 2 3 4))
(test (list-flatten '()) nil)
(test (list-flatten '(1 () (()) 2)) '(1 2))
(test-wrong (list-flatten '(1 (2 (3 4)) 5)) '(1 (2 (3 4)) 5))
(test-unmodified list-flatten (list 1 (list 2 (list 3 4)) 5))

(section "5c list-remove-duplicates")
(test (list-remove-duplicates '(1 2 2 3 1 4)) '(1 2 3 4))
(test (list-remove-duplicates '(5 5 5)) '(5))
(test (list-remove-duplicates '()) nil)
(test (list-remove-duplicates '(1 2 3)) '(1 2 3))
(test-wrong (list-remove-duplicates '(1 2 2 3 1 4)) '(2 3 1 4))   ; must keep FIRST occurrence
(test-error (list-remove-duplicates 5))
(test-unmodified list-remove-duplicates (list 1 2 2 3 1 4))

(section "5d list-palindrome")
(test (list-palindrome '(1 2 3 2 1)) t)
(test (list-palindrome '(1 2 3)) nil)
(test (list-palindrome '(1)) t)
(test (list-palindrome '()) t)
(test (list-palindrome '(a b b a)) t)
(test-wrong (list-palindrome '(1 2 3)) t)
(test-error (list-palindrome 5))

;;; =====================================================================
;;; 6. MERGE SORT
;;; =====================================================================

(section "6 merge-sort")
(test (merge-sort '(2 1 5 0) #'<) '(0 1 2 5))
(test (merge-sort '(2 1 5 0) #'>) '(5 2 1 0))
(test (merge-sort '(3 1 3 2) #'<) '(1 2 3 3))
(test (merge-sort '() #'<) nil)
(test (merge-sort '(7) #'<) '(7))
(test (merge-sort '("pear" "apple" "fig") #'string<) '("apple" "fig" "pear"))
(test (merge-sort '((2 c) (1 a) (2 d) (1 b))
                  (lambda (x y) (< (first x) (first y))))
      '((1 a) (1 b) (2 c) (2 d)))                       ; ties keep original order
(test-wrong (merge-sort '(2 1 5 0) #'<) '(2 1 5 0))
(test-wrong (merge-sort '(3 1 3 2) #'<) '(1 2 3))        ; a duplicate was lost
(test-error (merge-sort 5 #'<))
(test-error (merge-sort '(2 1 3) 5))
(test-unmodified merge-sort (list 3 1 2) #'<)





;;; =====================================================================
;;; 7. 
;;; =====================================================================


















;;; =====================================================================
;;; SUMMARY
;;; =====================================================================

(format t "=====================================~%")
(format t "Summary: ~d passed, ~d failed (~d tests)~%" *passed* *failed* *test-number*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
