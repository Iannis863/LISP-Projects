(defun evaluate-prefix-expression-primitive (expr)
  "Computes an arithmetic expression in prefix notation using primitives."
  (cond
    ((numberp expr) expr)
    (t 
     (let ((val1 (evaluate-prefix-expression-primitive (cadr expr)))
           (val2 (evaluate-prefix-expression-primitive (caddr expr))))
       (cond
         ((eq (car expr) '+) (+ val1 val2))
         ((eq (car expr) '-) (- val1 val2))
         ((eq (car expr) '*) (* val1 val2))
         ((eq (car expr) '/) (/ val1 val2))
         (t (error "Unknown operator: ~A" (car expr))))))))

; Example usage:
; (evaluate-prefix-expression-primitive '(+ (* 2 4) (- 5 (* 2 2)))) ; => 9