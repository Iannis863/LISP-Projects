(defun find-ordered-pairs (lst)
  "Finds all ordered pairs (x y)."
  
  ; Helper function to determine if x < y (using standard LISP functions)
  (labels ((is-less-than (x y)
             (cond
               ((and (numberp x) (numberp y)) (< x y))
               ((and (symbolp x) (symbolp y)) (string< (symbol-name x) (symbol-name y)))
               (t nil)))

           (generate-ordered-pairs (x list-rem)
             (cond
               ((null list-rem) nil)
               (t 
                (let ((y (car list-rem)))
                  (cond
                    ((is-less-than x y) 
                     (cons (cons x (cons y nil)) 
                           (generate-ordered-pairs x (cdr list-rem))))
                    (t 
                     (generate-ordered-pairs x (cdr list-rem))))))))

           (outer-iterator (x-list)
             (cond
               ((null x-list) nil)
               (t 
                (append (generate-ordered-pairs (car x-list) (cdr x-list))
                        (outer-iterator (cdr x-list)))))))
                        
    (outer-iterator lst)))

; Example usage (Numerically Ordered):
; (find-ordered-pairs '(3 1 4 2))
; x=3: (3 4)
; x=1: (1 4) (1 2)
; x=4: ()
; x=2: ()
; => ((3 4) (1 4) (1 2))

; Example usage (Lexicographically Ordered):
; (find-ordered-pairs '(D B A C))
; x=D: ()
; x=B: (B C)
; x=A: (A C)
; x=C: ()
; => ((B C) (A C))