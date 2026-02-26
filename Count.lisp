(defun count-unique-elements-primitive (lst)
  "Returns a list of pairs (element count) using only primitives."

  (labels ((key-matches (item pair)
             (equal item (car pair)))
             
           (find-pair (item pairs-list)
             (cond
               ((null pairs-list) nil) ; Not found
               ((key-matches item (car pairs-list)) (car pairs-list)) ; Found
               (t (find-pair item (cdr pairs-list))))) ; Recurse through pairs-list
               
           ; Helper function to increment the count in a specific pair
           (increment-pair-count (pair)
             (cons (car pair) (cons (+ 1 (cadr pair)) nil)))

           ; Main recursive function to build the final list of pairs
           (count-aux (input-list result-pairs)
             (cond
               ((null input-list) result-pairs)
               (t 
                (let* ((current-item (car input-list))
                       (existing-pair (find-pair current-item result-pairs)))
                  (cond
                    (existing-pair
                     (let ((new-pair (increment-pair-count existing-pair)))
                       (count-aux (cdr input-list) 
                                  (cons new-pair (remove existing-pair result-pairs :test 'equal :count 1)))))
                    (t
                     (count-aux (cdr input-list) 
                                (cons (list current-item 1) result-pairs)))))))))
    
    (count-aux lst nil)))
    
; Example usage:
; (count-unique-elements-primitive '(A B A B A C A)) 
; => ((C 1) (B 2) (A 4)) - The order is reversed due to CONS/PUSH-like behavior.