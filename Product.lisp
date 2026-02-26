(defun product (lst)
  "Finds the product of all numeric atoms in a list at the top level."
  (loop for item in lst
        when (numberp item)
          collect item into numbers
        finally
          (return (if (null numbers)
                      1
                      (reduce #'* numbers)))))

; Example usage:
; (product '(1 A 2 (3 4) 5 B)) ; => 10 (1 * 2 * 5)