;;;; ---------------------------------------------------------------------
;;;; LIST OF PROGRAMS:
;;;; 3a. set-member
;;;; 3b. set-union
;;;; 3c. set-intersection
;;;; 3d. set-diff
;;;; 3e. set-symmetric-diff
;;;;
;;;; 4a. boolean-xor
;;;; 4b. boolean-implies
;;;; 4c. boolean-iff
;;;; 4d. boolean-eval
;;;; 4e. boolean-simplify
;;;;
;;;; 5a. list-reverse
;;;; 5b. list-flatten
;;;; 5c. list-remove-duplicates
;;;; 5d. list-palindrome
;;;;
;;;; 6. merge-sort
;;;;
;;;; 7a. get-student-courses
;;;; 7b. student-average
;;;; 7c. common-courses
;;;; ---------------------------------------------------------------------


;;;; ---------------------------------------------------------------------
;;;; 3a. set-member
;;;; ---------------------------------------------------------------------

(defun set-member (set item)
  (cond ((not set) nil)                       ; empty set: no match possible
        ((equal (car set) item) t)             ; first element matches ITEM
        (t (set-member (cdr set) item))))      ; otherwise keep searching

;;;; ---------------------------------------------------------------------
;;;; 3b. set-union
;;;; ---------------------------------------------------------------------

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

;;;; ---------------------------------------------------------------------
;;;; 3c. set-intersection
;;;; ---------------------------------------------------------------------

(defun set-intersection (set-1 set-2)
  (labels ((member-of (item lst)
             (cond ((not lst) nil)
                   ((equal (car lst) item) t)
                   (t (member-of item (cdr lst))))))
    (cond ((not set-1) nil)
          ((member-of (car set-1) set-2)
           (cons (car set-1) (set-intersection (cdr set-1) set-2)))
          (t (set-intersection (cdr set-1) set-2)))))

;;;; ---------------------------------------------------------------------
;;;; 3d. set-diff
;;;; ---------------------------------------------------------------------

(defun set-diff (set-1 set-2)
  (labels ((member-of (item lst)
             (cond ((not lst) nil)
                   ((equal (car lst) item) t)
                   (t (member-of item (cdr lst))))))
    (cond ((not set-1) nil)
          ((member-of (car set-1) set-2)
           (set-diff (cdr set-1) set-2))              ; in set-2: drop it
          (t (cons (car set-1) (set-diff (cdr set-1) set-2))))))

;;;; ---------------------------------------------------------------------
;;;; 3e. set-symmetric-diff
;;;; ---------------------------------------------------------------------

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









;;;; ---------------------------------------------------------------------
;;;; 4a. boolean-xor
;;;; ---------------------------------------------------------------------

(defun boolean-xor (a b)
  ;; True when exactly one operand is true.
  (or (and a (not b))
      (and (not a) b)))

;;;; ---------------------------------------------------------------------
;;;; 4b. boolean-implies
;;;; ---------------------------------------------------------------------

(defun boolean-implies (a b)
  ;; False only when A is true and B is false.
  (or (not a) b))

;;;; ---------------------------------------------------------------------
;;;; 4c. boolean-iff
;;;; ---------------------------------------------------------------------

(defun boolean-iff (a b)
  ;; True when both operands have the same Boolean value.
  (not (boolean-xor a b)))

;;;; ---------------------------------------------------------------------
;;;; 4d. boolean-eval
;;;; ---------------------------------------------------------------------

(defun boolean-eval (exp)
  (cond ((equal exp t) t)
        ((equal exp nil) nil)
        ((equal (first exp) 'not)
         (not (boolean-eval (second exp))))
        ((equal (first exp) 'and)
         (and (boolean-eval (second exp))
              (boolean-eval (third exp))))
        ((equal (first exp) 'or)
         (or (boolean-eval (second exp))
             (boolean-eval (third exp))))
        ((equal (first exp) 'xor)
         (boolean-xor (boolean-eval (second exp))
                      (boolean-eval (third exp))))
        ((equal (first exp) 'implies)
         (boolean-implies (boolean-eval (second exp))
                          (boolean-eval (third exp))))
        ((equal (first exp) 'iff)
         (boolean-iff (boolean-eval (second exp))
                      (boolean-eval (third exp))))))

;;;; ---------------------------------------------------------------------
;;;; 4e. boolean-simplify
;;;; ---------------------------------------------------------------------

(defun boolean-simplify (exp)
  (labels ((simplify (e)
             ;; Variables and Boolean constants are already simple.
             ;; ATOM tells those apart from a compound expression, the
             ;; same distinction list-flatten is allowed to make.
             (cond ((atom e) e)
                   ((equal (first e) 'not)
                    (simplify-not (simplify (second e))))
                   (t (simplify-binary (first e)
                                       (simplify (second e))
                                       (simplify (third e))))))
           (simplify-not (a)
             ;; (not (not A)) => A. Every other NOT form is kept.
             (cond ((and (not (atom a))
                         (equal (first a) 'not))
                    (second a))
                   (t (list 'not a))))
           (simplify-and (a b)
             (cond ((equal a nil) nil)          ; (and nil A) => NIL
                   ((equal b nil) nil)          ; (and A nil) => NIL
                   ((equal a t) b)              ; (and t A) => A
                   ((equal b t) a)              ; (and A t) => A
                   ((equal a b) a)              ; (and A A) => A
                   (t (list 'and a b))))
           (simplify-or (a b)
             (cond ((equal a t) t)              ; (or t A) => T
                   ((equal b t) t)              ; (or A t) => T
                   ((equal a nil) b)            ; (or nil A) => A
                   ((equal b nil) a)            ; (or A nil) => A
                   ((equal a b) a)              ; (or A A) => A
                   (t (list 'or a b))))
           (simplify-binary (op a b)
             (cond ((equal op 'and) (simplify-and a b))
                   ((equal op 'or) (simplify-or a b))
                   ;; XOR, IMPLIES, and IFF have no rules of their own.
                   ;; Their operands are already simplified.
                   (t (list op a b)))))
    (simplify exp)))

;;;; ---------------------------------------------------------------------
;;;; 5a. list-reverse
;;;; ---------------------------------------------------------------------

(defun list-reverse (lst)
  (labels ((rev-helper (remaining acc)
             (cond ((not remaining) acc)
                   (t (rev-helper (cdr remaining) (cons (car remaining) acc))))))
    (rev-helper lst nil)))

;;;; ---------------------------------------------------------------------
;;;; 5b. list-flatten
;;;; ---------------------------------------------------------------------

(defun list-flatten (lst)
  (labels ((concat (a b)
             (cond ((not a) b)
                   (t (cons (car a) (concat (cdr a) b)))))
           (flatten-helper (x)
             (cond ((not x) nil)
                   ((atom x) (list x))
                   (t (concat (flatten-helper (car x)) (flatten-helper (cdr x)))))))
    (flatten-helper lst)))

;;;; ---------------------------------------------------------------------
;;;; 5c. list-remove-duplicates
;;;; ---------------------------------------------------------------------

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

;;;; ---------------------------------------------------------------------
;;;; 5d. list-palindrome
;;;; ---------------------------------------------------------------------

(defun list-palindrome (lst)
  (labels ((reverse-helper (remaining acc)
             (cond ((not remaining) acc)
                   (t (reverse-helper (cdr remaining) (cons (car remaining) acc))))))
    (equal lst (reverse-helper lst nil))))

;;;; ---------------------------------------------------------------------
;;;; 6. merge-sort
;;;; ---------------------------------------------------------------------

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

;;;; ---------------------------------------------------------------------
;;;; 7. Student Course Analyzer
;;;; ---------------------------------------------------------------------

(defun find-student (students student-id)
  ;; The record (id (course grade) ...) for STUDENT-ID, or NIL.
  (cond ((not students) nil)
        ((equal (car (car students)) student-id) (car students))
        (t (find-student (cdr students) student-id))))

;;;; ---------------------------------------------------------------------
;;;; 7a. get-student-courses
;;;; ---------------------------------------------------------------------

(defun get-student-courses (students student-id)
  (labels ((course-ids (enrollments)
             (cond ((not enrollments) nil)
                   (t (cons (first (car enrollments))
                            (course-ids (cdr enrollments)))))))
    (course-ids (cdr (find-student students student-id)))))

;;;; ---------------------------------------------------------------------
;;;; 7b. student-average
;;;; ---------------------------------------------------------------------

(defun student-average (students student-id)
  (labels ((sum-grades (enrollments)
             (cond ((not enrollments) 0)
                   (t (+ (second (car enrollments))
                         (sum-grades (cdr enrollments)))))))
    (let ((enrollments (cdr (find-student students student-id))))
      (/ (sum-grades enrollments)
         (length enrollments)))))

;;;; ---------------------------------------------------------------------
;;;; 7c. common-courses
;;;; ---------------------------------------------------------------------

(defun common-courses (students student-1 student-2)
  ;; Order follows the first student. set-intersection removes duplicates.
  (set-intersection (get-student-courses students student-1)
                    (get-student-courses students student-2)))
