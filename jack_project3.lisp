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
;;;; 4c. boolean-diff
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
;;;; 7. student-course-analyzer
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
;;;; 4a. - 4e.
;;;; ---------------------------------------------------------------------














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
