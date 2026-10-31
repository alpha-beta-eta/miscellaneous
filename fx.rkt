#lang racket
(struct Val (v) #:transparent)
(struct FX (k a) #:transparent)
(define inVal Val)
(define (inAC action) (FX inVal action))
(struct Exc (msg) #:transparent)
(define (inExc msg) (inAC (Exc msg)))
(define (handle comp consume)
  (match comp
    [(Val v) (consume v)]
    [(FX k a) (FX (λ (x) (handle (k x) consume)) a)]))
