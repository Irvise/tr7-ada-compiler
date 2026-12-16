;;; Utilities and diagnostics for the tr7-ada compiler.
(define-library (tr7-ada util)
  (export ada-error ada-internal-error
          string-ci=? string-ci<?
          string-prefix? string-suffix? string-join
          remove-underscores display-to-string
          string-trim-whitespace remove-eq
          caddr cadddr cdddr cddddr)
  (import (scheme base) (scheme char) (scheme write))
  (begin

(define (caddr x) (car (cddr x)))
(define (cdddr x) (cdr (cddr x)))
(define (cadddr x) (car (cdddr x)))
(define (cddddr x) (cdr (cdddr x)))
;; ---------------------------------------------------------------------------
;;; Utilities
;; ---------------------------------------------------------------------------

(define (string-ci=? a b) (string=? (string-downcase a) (string-downcase b)))
(define (string-ci<? a b) (string<? (string-downcase a) (string-downcase b)))

(define (string-prefix? prefix s)
  (and (<= (string-length prefix) (string-length s))
       (string=? prefix (substring s 0 (string-length prefix)))))

(define (string-suffix? suffix s)
  (let ((n (string-length suffix)) (m (string-length s)))
    (and (<= n m) (string=? suffix (substring s (- m n) m)))))

(define (string-join strings separator)
  (if (null? strings)
      ""
      (let loop ((acc (car strings)) (rest (cdr strings)))
        (if (null? rest)
            acc
            (loop (string-append acc separator (car rest)) (cdr rest))))))

(define (remove-underscores s)
  (let loop ((chars (string->list s)) (acc '()))
    (cond ((null? chars) (list->string (reverse acc)))
          ((char=? (car chars) #\_) (loop (cdr chars) acc))
          (else (loop (cdr chars) (cons (car chars) acc))))))

(define (string-trim-whitespace text)
  (let ((n (string-length text)))
    (let loop ((start 0))
      (if (and (< start n) (char-whitespace? (string-ref text start)))
          (loop (+ start 1))
          (let loop2 ((end n))
            (if (and (> end start)
                     (char-whitespace? (string-ref text (- end 1))))
                (loop2 (- end 1))
                (substring text start end)))))))

(define (remove-eq item items)
  (let loop ((xs items) (acc '()))
    (cond ((null? xs) (reverse acc))
          ((eq? (car xs) item) (loop (cdr xs) acc))
          (else (loop (cdr xs) (cons (car xs) acc))))))

(define (display-to-string v)
  (let ((port (open-output-string)))
    (write v port)
    (get-output-string port)))

;; ---------------------------------------------------------------------------
;;; Errors
;; ---------------------------------------------------------------------------

(define (ada-error message line column)
  (raise (list 'ada-error message line column)))

(define (ada-internal-error message)
  (raise (list 'ada-error message #f #f)))
))
