;; Define a function that substitutes all instances of an element with another in a multilevel list.

(defun substitute_deep (old new L)
  (cond
    ((null L) nil) ; Base Case: Empty list
    ((equal (car L) old) (cons new (substitute_deep old new (cdr L)))) ; Substitute at top level
    ((atom (car L)) (cons (car L) (substitute_deep old new (cdr L))))  ; Keep non-matching atoms
    (t (cons (substitute_deep old new (car L))                         ; Recurse into nested list
             (substitute_deep old new (cdr L))))))                     ; Recurse on rest of the list


(write (substitute_deep 'a 'x '(1 (a (3 (4 a) a)) (7 (a 9)))))

#|
(substitute_deep 'a 'x '(1 (a) b)):
CAR is 1 -> Not 'a', keep 1
Recurse on CDR: ((a) b)
CAR is (a) -> It is a list -> Enter Deep Recursion:
CAR is 'a', replace with 'x'. Result: (x)
Recurse on CDR: (b)
CAR is 'b', keep 'b'. Result: (b)
Rebuild with CONS: (1 (x) b)
|#