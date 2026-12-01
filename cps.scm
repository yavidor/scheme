(define with (lambda (l f) (apply f l)))
(define id (lambda (x) x))

(define zero?$
  (lambda (n f)
    (f (zero? n))))

(define null?$
  (lambda (n f)
    (f (null? n))))

(define -$
  (lambda (a b f)
    (f (- a b))))

(define +$
  (lambda (a b f)
    (f (+ a b))))

(define *$
  (lambda (a b f)
    (f (* a b))))

(define and$
  (lambda (a b f)
    (f (and a b))))

(define or$
  (lambda (a b f)
    (f (or a b))))

(define factorial$
  (letrec
    ((fac$
        (lambda (n f)
          (zero?$ n (lambda (b)
                     (if b
                       (f 1)
                       (-$ n 1 (lambda (nn)
                                (fac$ nn (lambda (r)
                                          (*$ n r f)))))))))))
    fac$))

(define ackermann$
  (letrec
    ((ack$
        (lambda (m n f)
          (zero?$ m (lambda (b)
                     (if b
                       (+$ n 1 f)
                       (zero?$ n (lambda (bb) ;Only bb!
                                  (if bb
                                    (-$ m 1 (lambda (mn)
                                             (ack$ mn 1 f)))
                                    (-$ n 1 (lambda (nn)
                                             (ack$ m nn (lambda (a)
                                                         (-$ m 1 (lambda (mn)
                                                                  (ack$ mn a f))))))))))))))))
    ack$))

(ackermann$ 2 3 id)

;;;
; Lists
;;;

(define foldr$
  (letrec
    ((fr$
        (lambda (l f i c) ;list, function, initial, callback
          (null?$ l (lambda (b)
                     (if b
                       (c i)
                       (with l (lambda (a . s)
                                (fr$ s f i
                                  (lambda (r) (f a r c)))))))))))
    fr$))

(define all$
  (letrec
    ((fa$
        (lambda (l p f)
          (null?$ l (lambda (b)
                     (if b
                       (f #t)
                       (with l (lambda (a . s)
                                (fa$ s p (lambda (b)
                                          (and$ b (p a) f)))))))))))
    fa$))

(all$ '(1 2 3 4 5) (lambda (x) (= 0 (mod x 2))) id)
