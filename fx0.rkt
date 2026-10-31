#lang racket
;Val : value -> computation
(struct Val (v) #:transparent)
;FX : (value -> computation) * action -> computation
(struct FX (k a) #:transparent)
;inV : value -> computation
(define inV Val)
;inA : action -> computation
(define (inA a) (FX inV a))
;bind : computation * (value -> computation) -> computation
(define (bind comp consume)
  (match comp
    [(Val v) (consume v)]
    [(FX k a) (FX (λ (x) (bind (k x) consume)) a)]))
(define-syntax bind*
  (syntax-rules ()
    ((_ () body) body)
    ((_ ((var comp) more ...) body)
     (bind comp (λ (var) (bind* (more ...) body))))))

(struct choose (v*) #:transparent)
(define (Choose* v*)
  (inA (choose v*)))
(define (Choose . v*)
  (Choose* v*))
(define (Fail) (Choose))
(define (undet comp)
  (match comp
    ((Val v) (list v))
    ((FX k (choose v*))
     (append-map (compose undet k) v*))))

(define c0
  (bind* ((x (Choose* (range 1 100)))
          (y (Choose* (range x 100)))
          (z (Choose* (range y 100))))
    (if (= (+ (* x x) (* y y)) (* z z))
        (inV (list x y z))
        (Fail))))
(undet c0)
