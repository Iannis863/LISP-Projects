;; Considering a tree represented as (node num-subtrees subtree1 subtree2 ...)
;; Display the list of node values along the path from the root to the furthest leaf. If there are multiple such pths, display the left-most.
;; Eg: (a 2 b 2 c 1 d 0 e 0 f 2 g 0 h 1 i 0) -> (a b c d)

;; Extract one complete subtree structure from a linear list.
(defun get_one_subtree (tree ne nn)
  (cond
    ((null tree) nil)          ;; No more tree to process
    ((= nn (+ 1 ne)) nil)      ;; Completed processing the required subtree
    (t (cons (car tree)        
             (cons (cadr tree) 
                   (get_one_subtree (cddr tree) (+ (cadr tree) ne) (+ 1 nn)))))))     ;; Recursively process the rest of the tree.
 
;; Returns the remainder of the list after skipping one subtree.
(defun skip_one_subtree (tree ne nn)
  (cond
    ((null tree) nil)          ;; No more tree to process
    ((= nn (+ 1 ne)) tree)     ;; Completed skipping the required subtree
    (t (skip_one_subtree (cddr tree) (+ (cadr tree) ne) (+ 1 nn)))))  ;; Recursively process the rest of the tree.


;; Splits the linear children into a list of separate tree lists.
(defun split_subtrees (tree count)
  (cond
    ((= count 0) nil)                    ;; No more subtrees to process
    (t (cons (get_one_subtree tree 0 0)  ;; Extract one subtree
             (split_subtrees (skip_one_subtree tree 0 0) (- count 1))))))  ;; Recursively process the rest of the subtrees.


;; Compares two paths and returns the longer one.
(defun longer_path (p1 p2)
  (cond 
    ((>= (length p1) (length p2)) p1)  ;; If p1 is longer or equal, return p1
    (t p2)))                           ;; Else return p2                               


;; Find the longest path among a list of paths.
(defun find_max_path (list_of_paths)
  (cond
    ((null (cdr list_of_paths)) (car list_of_paths))  ;; Base Case: Only one path left
    (t (longer_path (car list_of_paths) (find_max_path (cdr list_of_paths))))))  ;; Recursive Case: Compare head with longest of tail


;; Recursively builds the path from root to furthest leaf.
(defun furthest_path (tree)
  (cond
    ((null tree) nil)                         ;; Base Case: Empty tree
    ((= (cadr tree) 0) (list (car tree)))     ;; Base Case: Node has 0 children (leaf)
    (t (cons (car tree)
             (find_max_path                   ;; Find the longest path among all subtrees
              (mapcar #'furthest_path         ;; Apply furthest_path to all subtrees
                      (split_subtrees (cddr tree) (cadr tree))))))))   ;; Recursive Case: Root + the longest path from its children

(write (furthest_path '(a 2 b 2 c 1 d 0 e 0 f 2 g 0 h 1 i 0))) 


#| STEP-BY-STEP EXECUTION:
Root "a" -> 2 subtrees
   - Calls 'split_subtrees' to parse the linear list -> (b 2 c 1 d 0 e 0), (f 2 g 0 h 1 i 0)

Subtree 1: (b 2 c 1 d 0 e 0)
   - Node "b" has 2 children: (c 1 d 0) and (e 0)
   - Sub-path from "c": (c d) -> length 2
   - Sub-path from "e": (e)   -> length 1
   - 'longer_path' picks (c d).
   - result -> (b c d) -> length 3

Subtree 2: (f 2 g 0 h 1 i 0)
   - Node "f" has 2 children: (g 0) and (h 1 i 0)
   - Sub-path from "g": (g)   -> length 1
   - Sub-path from "h": (h i) -> length 2
   - 'longer_path' picks (h i)
   - result -> (f h i) -> length 3

Root "a":
   - Path 1: (b c d) -> length 3
   - Path 2: (f h i) -> length 3
   - Since 3 = 3 it keeps Path 1 (the LEFT-MOST).
   - Result: (a b c d)
|#