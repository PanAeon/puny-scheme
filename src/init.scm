;  
; 
;
(define (caar x) (car (car x)))
(define (cadr x) (car (cdr x)))
(define (cdar x) (cdr (car x)))
(define (cddr x) (cdr (cdr x)))

(define (sub1 n) (- n 1))
(let fac ([n 10])
    (if (zero? n)
        1
        (* n (fac (sub1 n)))))

; cool, but we need variable number of lists
(define (append list1 list2)
        (if (null? list1) list2
            (cons (car list1) (append (cdr list1) list2))))
;(append '(1 2 3) '(4 5 6))
;; (+ 2 3 4 5)
(define (length xs)
        (if (null? xs) 0
            (+ 1 (length (cdr xs)))))

(define (member? x list)
     (if (null? list) #f                                ;(1)
         (if (equal? x (car list)) #t                   ;(2)
              (member? x (cdr list)))))                 ;(3)

(define list (lambda x x))

(define (make-list n . f) 
     (if (= 0 n) '()
       (if (null? f) (cons 0 (make-list (- n 1)))
            (cons (car f) (make-list (- n 1) (car f)))
         )))
     ; (define retry #f)
     ; (define factorial
     ;   (lambda (x)
     ;     (if (zero? x)
     ;         (call/cc (lambda (k) (set! retry k) 1))
     ;         (* x (factorial (- x 1))))))
     ; (define (factorial x)
     ;     (if (zero? x)
     ;         (call/cc (lambda (k) (set! retry k) 1))
     ;         (* x (factorial (- x 1)))))
     ; (factorial 5)

        ; (define (fact n r)
        ;   (cond
        ;     [(zero? n) r]
        ;     [else (fact (- n 1) (* r n))]
        ;   )
        ; )
        ; (fact 12 1)
    ; (define (foo x . xs) xs)
    ; (foo 3 4 5 6 7 8)
    ; ((lambda xs xs) 1 2 3 4 5)

        ; (define (add1 a) (+ a 1))
         (define (myadd n r) (begin )
           (if (zero? n)
              r
             (myadd (- n 1) (+ r 1))
           )
         )
        ; (fact 3000 1)
        ; (fact 50 1)


;; (define (myadd n r)
;;   (cond
;;     [(zero? n) r]
;;     [else (myadd (- n 1) (* r n))]
;;   )
;; )
; (myadd 5 1)
; (+ 1 (call/cc (lambda (cc) (+ 20 300))))
; (+ 1 (call/cc (lambda (cc) (+ 20 (cc 300)) 1)))
; (define foo (+ 1 (call/cc (lambda (cc) (+ 20 (cc 300)))))
; (+ 1  ((lambda (cc) (+ 20 300)) 5))
; (((call/cc (lambda (k) k)) (lambda (x) x)) "HEY!")
; (define x 12)
; (set! x (+ 1 x))
; x
; (set! i-am-not-defined 10)
; '(+ 2 3) '(quote (1 2 . (3))) '(you can 'me) '(+ 2 3)
; (+ 2 3)
; (define (add1 a) (+ a 5) (+ a 1)) (add1 3)
; ((lambda (a b) (+ b a) ) 3 4)
; (define pi 3) (define (add a b) (+ a (add1 b))) (add pi pi)
; (define pi 3) (+ pi 2)
; (+ 2 3) (+) (+ 1) (+ (+ 2 3) 3)
; (+ 2 3) (define (pi x y) (+ x y)) (pi 0 3) (1 2) ()
; (define (pi x y) (+ x y)) (pi 2 3)
; (define (cond . xs) (
;    (if (head (head xs))
;        (tail (head xs))
;        (cond (tail xs))
;    )
; ))
; (cond '[(zero? 0) 1] '[else 5])
; 1 2 (begin 1 2 5)
;(begin
;(define x 10)
;x)
; (+ 1 2 3 4 5)
; (zero? 0)
; (add1  3)  (add1 5) )
; ((lambda (x y) (+ x y)) 3 4)
; (if #f 1 2)
; (add1 5)
; (define (add2 a) (add1 a))
; (cond [#f 0] [else 3])
; (cond [else 1] )
; (define (add a b) (+ a b)) (add 2 3)
; (cond [(zero? 0) 1] [else 5])
; (define (factorial n)
;      (if (zero? n)
;         1
;        (* n (factorial (- n 1)))
;      )
;    )
;  (factorial 5)
; (define (mysumm n)
;      (cond
;        [(zero? n) 1]
;        [else (* 1 (add1 (- n 1)))] ; Recursive step: n * factorial of (n-1)
;      )
;    )
;  (mysumm 0)
