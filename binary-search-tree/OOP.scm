(define with (lambda (l f) (apply f l)))

(define concat
  (letrec
    ((c-two (lambda (l1 l2)
             (if (null? l1)
               l2
               (with l1 (lambda (a . s)
                         (cons a (c-two s l2)))))))
      (c-all (lambda (first rest)
              (if (null? rest)
                first
                (with rest (lambda (second . remaining) (c-all (c-two first second) remaining)))))))
    (lambda (a . s)
      (c-all a s))))

(define ^ctor
  (lambda (t fn a)

    (letrec ((get-val
               (lambda (t)
                 (t (lambda (v l r n) v))))
             (get-left (lambda (t)
                        (t (lambda (v l r n) l))))
             (get-right (lambda (t)
                         (t (lambda (v l r n) r))))
             (empty?
               (lambda()
                 (#f)))
             (leaf?
               (lambda (t)
                 (if (t 'empty?)
                   #f
                   (and ((t 'get-left) 'empty?) ((t 'get-right) 'empty?)))))
             (pre-order
               (lambda (t)
                 (if (t 'empty?)
                   '()
                   (concat (list (t 'get-val)) (pre-order (t 'get-left)) (pre-order (t 'get-right))))))
             (in-order
               (lambda (t)
                 (if (t 'empty?)
                   '()
                   (concat (in-order (t 'get-left)) (list (t 'get-val)) (in-order (t 'get-right))))))
             (post-order
               (lambda (t)
                 (if (t 'empty?)
                   '()
                   (concat (post-order (t 'get-left)) (post-order (t 'get-right)) (list (t 'get-val))))))
             (add-val
               (lambda (t n)
                 (if (t 'empty?)
                   (^leaf n)
                   (let
                     ((v (t 'get-val))
                       (l (t 'get-left))
                       (r (t 'get-right)))
                     (if (> v n)
                       (^node v (add-val l n) r)
                       (^node v l (add-val r n)))))))
             (search
               (lambda (t n)
                 (if (t 'empty?)
                   #f
                   (let
                     ((v (t 'get-val))
                       (l (t 'get-left))
                       (r (t 'get-right)))
                     (if (= v n)
                       #t
                       (if (< v n)
                         (search r n)
                         (search l n)))))))
             (find-min
               (lambda (t)
                 (if ((t 'get-left) 'empty?)
                   (t 'get-val)
                   (find-min (t 'get-left)))))
             (find-max
               (lambda (t)
                 (if ((t 'get-right) 'empty?)
                   (t 'get-val)
                   (find-max (t 'get-right)))))
             (remove-val
               (lambda (t n)
                 (let
                   ((v (t 'get-val))
                     (l (t 'get-left))
                     (r (t 'get-right)))
                   (if (t 'empty?)
                     t
                     (if (= v n)
                       (if (r 'empty?)
                         l
                         (let
                           ((r-m (r 'find-min)))
                           (^node r-m l (remove-val r r-m))))
                       (if (> v n)
                         (^node v (remove-val l n) r)
                         (^node v l (remove-val r n))))))))
             (remove-all-val
               (lambda (t n)
                 (let
                   ((v (t 'get-val))
                     (l (t 'get-left))
                     (r (t 'get-right)))
                   (if (t 'empty?)
                     t
                     (if (= v n)
                       (if (r 'empty?)
                         (remove-all-val l n)
                         (let
                           ((r-m (r 'find-min)))
                           (remove-all-val (^node r-m l (remove-val r r-m)) n)))
                       (if (> v n)
                         (^node v (remove-all-val l n) r)
                         (^node v l (remove-all-val r n))))))))
             (f
               (cond
                 ((equals? fn 'get-val) get-val)
                 ((equals? fn 'get-left) get-left)
                 ((equals? fn 'get-right) get-right)
                 ((equals? fn 'empty?) empty?)
                 ((equals? fn 'leaf?) leaf?)
                 ((equals? fn 'pre-order) pre-order)
                 ((equals? fn 'in-order) in-order)
                 ((equals? fn 'post-order) post-order)
                 ((equals? fn 'add-val) add-val)
                 ((equals? fn 'search) search)
                 ((equals? fn 'find-min) find-min)
                 ((equals? fn 'find-max) find-max)
                 ((equals? fn 'remove-val) remove-val)
                 ((equals? fn 'remove-all-val) remove-all-val)
                 ((equals? fn 'height) height)
                 ((equals? fn 'balanced?) balanced?)
                 ((equals? fn 'balance) balance)
                 (else (display 'oops) (display fn) (newline) (exit 1)))))
      (if (null? a)
        (f t)
        (apply f t a)))))

(define ^node
  (lambda (v l r)
    (letrec
      ((f
          (lambda (fn . a)
            (if (procedure? fn)
              (fn v l r #f)
              (^ctor f fn a))))) ; For some reason it got messy with what variables it could see and what it couldn't, the idea is to get it back to the ^node function to keep it within the same closure
      f)))

;; (^empty): constructor for empty tree
(define ^empty
  (lambda ()
    (letrec
      ((f
          (lambda (fn . a)
            (if (procedure? fn)
              (fn 'bla 'bla 'bla #t)
              (^ctor f fn a)))))
      f)))

;; (^leaf v): constructor for node holding v with two empty subtrees
(define ^leaf
  (lambda (v) (^node v (^empty) (^empty))))

;; (get-val t): value stored at node t
; (define get-val)

;; (get-left t): left subtree of node t
; (define get-left)

;; (get-right t): right subtree of node t
; (define get-right)

;; (empty? t): #t if t is an empty tree (no values), #f otherwise
; (define empty?)

;; (leaf? t): #t if t is a node with no children, #f otherwise (including empty tree)
; (define leaf?)

;; (pre-order t): list of values in node, left, right order
; (define pre-order)

;; (in-order t): list of values in left, node, right order (sorted ascending)
; (define in-order)

;; (post-order t): list of values in left, right, node order
; (define post-order)

; (add-val t n): new tree with n inserted; duplicates go to the right subtree
; (define add-val)

;; (search t n): #t if n is in t, #f otherwise
; (define search)

;; (find-min t): smallest value in t (leftmost node); assumes t is non-empty
; (define find-min)

;; (find-max t): largest value in t (rightmost node); assumes t is non-empty
; (define find-max)

;; (remove-val t n): new tree with first value matching n removed; unchanged if n doesn't exist in t
;; if the removed node has a right sub-tree, have the right sub-tree's minimum take its place
;; otherwise have the left sub-tree take its place
; (define remove-val)

;; (remove-all-val t n): new tree with all values matching n removed, if any such exist
(define remove-all-val
  (letrec
    ((r-a-v))
    r-a-v))

;; (height t): number of nodes on the longest root-to-leaf path; (height (^empty)): 0
(define height
  (lambda (t)
    (letrec
      ((h
          (lambda (t n)
            (if (t 'empty?)
              n
              (max (h (t 'get-left) (+ 1 n)) (h (t 'get-right) (+ 1 n)))))))
      (h t 0))))

;; (balanced? t): #t if for every node, the difference between its subtrees' heights is at most 1
(define balanced?
  (lambda (t)
    (letrec
      ((b? (lambda (node)
            (if (node 'empty?)
              (cons #t 1)
              (let*
                ((l (node 'get-left))
                  (r (node 'get-right))
                  (l-result (b? l))
                  (r-result (b? r)))
                (if (and (car l-result) (car r-result) (<= (abs (- (cdr l-result) (cdr r-result))) 1))
                  (cons #t (+ (max (cdr l-result) (cdr r-result)) 1))
                  (cons #f (+ (cdr l-result) (cdr r-result)))))))))
      (car (b? t)))))

;; (balance t): returns a tree t* for which (and (balanced? t*) (equal? (in-order t) (in-order t*))) is #t,
;; and t* has the smallest possible height for its number of values
(define balance
  (letrec
    ((s (lambda (l n) ;split
          (if (= n 0)
            (cons '() l)
            (let
              ((r (s (cdr l) (- n 1))))
              (cons (cons (car l) (car r)) (cdr r))))))

      (l-n
        (lambda (l)
          (if (null? l)
            0
            (+ 1 (l-n (cdr l))))))

      (l-t-b-t ;list-to-balanced-tree
        (lambda (l)
          (if (null? l)
            (^empty)
            (let*
              ((m (quotient (l-n l) 2))
                (parts (s l m))
                (first (car parts))
                (second (cdr parts)))
              (^node (car second)
                (l-t-b-t first)
                (l-t-b-t (cdr second)))))))
      (b
        (lambda (t)
          (l-t-b-t (in-order t)))))
    b))
