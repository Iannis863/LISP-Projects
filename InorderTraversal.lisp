(defun preorder-traversal (tree)
  "Returns the list of nodes of a Type (2) tree in pre-order."
  (cond
    ((null tree) nil)
    ((atom tree) (cons tree nil))
    (t 
     (cons (car tree)
           (append (preorder-traversal (cadr tree))
                   (preorder-traversal (caddr tree)))))))

; Example usage:
; (preorder-traversal '(A (B (D E) F) (C G H))) ; => (A B D E F C G H)