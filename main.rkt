#lang racket

(require syntax/parse/define)

(define (expr->metal e)
  (match e
    [(list '+ a b) (format "(~a + ~a)" (expr->metal a) (expr->metal b))]
    [(list '- a b) (format "(~a - ~a)" (expr->metal a) (expr->metal b))]
    [(list '* a b) (format "(~a * ~a)" (expr->metal a) (expr->metal b))]
    [(list '/ a b) (format "(~a / ~a)" (expr->metal a) (expr->metal b))]
    [(list 'aref arr idx) (format "~a[~a]" (expr->metal arr) (expr->metal idx))]
    [(? number?) (number->string e)]
    [(? symbol?) (symbol->string e)]
    [_ (format "/* TODO ~a */" e)]))

(define (stmt->metal s)
  (match s
    [(list 'set! target expr)
     (format "~a = ~a;" (expr->metal target) (expr->metal expr))]
    [_ (format "/* unkonwn form: ~a */")]))

(define (args->metal args)
  (define (arg-line a idx)
    (match a
      [(list name 'float*)
       (format "device float* ~a [[buffer(~a)]]" (symbol->string name) idx)]
      [(list name 'uint)
       (format "uint ~a [[buffer(~a)]]" (symbol->string name) idx)]
      [_ (format "/* unknown arg ~a */" a)]))
  (string-join
   (for/list ([a args] [i (in-naturals 0)])
     (arg-line a i))
   ",\n"))


(define-syntax (metal-kernel stx)
  (syntax-parse stx
    [(_ name (args ...) body ...)
     #'(begin
         (define args-text (args->metal (quote (args ...))))
         (define metal-body
           (string-join
            (map stmt->metal (list 'body ...))
            "\n    "))
         (define out
           (string-append
            "kernel void " (symbol->string 'name) "("
            args-text
            ",\nuint i [[thread_position_in_grid]])\n{\n    "
            metal-body
            "\n}\n"))
         (call-with-output-file
             (string-append (symbol->string 'name) ".metal")
           (λ (port) (display out port))
           #:exists 'replace))]))

(metal-kernel add ((a float*) (b float*) (out float*) (n uint))
              (set! (aref out i) (+ (aref a i) (* (aref b i) (aref b i))))
              (set! a i))
