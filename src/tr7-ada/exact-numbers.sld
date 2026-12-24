;;; Exact arbitrary-precision rational numbers for Ada universal_real.
;;;
;;; TR7 fixnums are limited (and its expt/string->number paths lose exactness),
;;; so universal real literals and static expressions use a small pure-Scheme
;;; bigint/rational implementation.  Bigints are (sign . limbs) with limbs in
;;; base 10^6, least-significant first.
(define-library (tr7-ada exact-numbers)
  (export exact-rational?
          exact-rational-zero?
          integer->exact-rational
          parse-exact-real
          exact-rational-add
          exact-rational-sub
          exact-rational-mul
          exact-rational-div
          exact-rational-neg
          exact-rational-abs
          exact-rational-pow
          exact-rational-compare
          exact-rational-floor
          exact-rational-fraction
          exact-rational->flonum
          exact-rational->fixnum
          numeric-compare)
  (import
          (scheme base)
          (scheme char)
          )
  (begin

(define big-base 1000000)

;;; ---------------------------------------------------------------------------
;;; Big unsigned/signed integers
;;; ---------------------------------------------------------------------------

(define big-zero (cons 0 '()))
(define big-one (cons 1 (list 1)))

(define (big-zero? x) (= (car x) 0))
(define (big-negative? x) (< (car x) 0))

;; LIMBS are little-endian; strip high zeros.
(define (big-make sign limbs)
  ;; LIMBS is little-endian; strip high (trailing in little-endian) zeros.
  (let loop ((rs (reverse limbs)))
    (cond
      ((null? rs) (cons 0 '()))
      ((= (car rs) 0) (loop (cdr rs)))
      (else (cons (if (< sign 0) -1 1) (reverse rs))))))

(define (big-from-small n)
  (if (= n 0)
      big-zero
      (let loop ((m (abs n)) (acc '()))
        (if (= m 0)
            (cons (if (< n 0) -1 1) (reverse acc))
            (loop (quotient m big-base)
                  (cons (remainder m big-base) acc))))))

(define (big-negate x)
  (if (big-zero? x)
      big-zero
      (cons (- (car x)) (cdr x))))

(define (big-abs x)
  (if (big-negative? x) (big-negate x) x))

(define (big-set-sign x sign)
  (if (big-zero? x)
      big-zero
      (cons (if (< sign 0) -1 1) (cdr x))))

(define (big-cmp-abs a b)
  (let* ((ra (reverse (cdr a)))
         (rb (reverse (cdr b)))
         (na (length ra))
         (nb (length rb)))
    (cond
      ((< na nb) -1)
      ((> na nb) 1)
      (else
       (let loop ((xa ra) (xb rb))
         (cond
           ((null? xa) 0)
           ((< (car xa) (car xb)) -1)
           ((> (car xa) (car xb)) 1)
           (else (loop (cdr xa) (cdr xb)))))))))

(define (big-cmp a b)
  (let ((sa (car a))
        (sb (car b)))
    (cond
      ((and (= sa 0) (= sb 0)) 0)
      ((not (= sa sb)) (if (< sa sb) -1 1))
      ((= sa 0) 0)
      ((> sa 0) (big-cmp-abs a b))
      (else (- (big-cmp-abs a b))))))

(define (big-add-abs a b)
  (let loop ((as (cdr a)) (bs (cdr b)) (carry 0) (acc '()))
    (if (and (null? as) (null? bs))
        (let ((ls (if (= carry 0) acc (cons carry acc))))
          (if (null? ls)
              big-zero
              (big-make 1 (reverse ls))))
        (let* ((ad (if (null? as) 0 (car as)))
               (bd (if (null? bs) 0 (car bs)))
               (s (+ ad bd carry))
               (d (remainder s big-base))
               (c (quotient s big-base)))
          (loop (if (null? as) '() (cdr as))
                (if (null? bs) '() (cdr bs))
                c
                (cons d acc))))))

(define (big-sub-abs a b)
  ;; assumes |a| >= |b|
  (let loop ((as (cdr a)) (bs (cdr b)) (borrow 0) (acc '()))
    (if (and (null? as) (null? bs))
        (if (null? acc)
            big-zero
            (big-make 1 (reverse acc)))
        (let* ((ad (if (null? as) 0 (car as)))
               (bd (if (null? bs) 0 (car bs)))
               (s (- ad bd borrow)))
          (if (< s 0)
              (loop (if (null? as) '() (cdr as))
                    (if (null? bs) '() (cdr bs))
                    1
                    (cons (+ s big-base) acc))
              (loop (if (null? as) '() (cdr as))
                    (if (null? bs) '() (cdr bs))
                    0
                    (cons s acc)))))))

(define (big-add a b)
  (cond
    ((big-zero? a) b)
    ((big-zero? b) a)
    ((= (car a) (car b))
     (big-set-sign (big-add-abs a b) (car a)))
    (else
     (let ((c (big-cmp-abs a b)))
       (cond
         ((= c 0) big-zero)
         ((> c 0) (big-set-sign (big-sub-abs a b) (car a)))
         (else (big-set-sign (big-sub-abs b a) (car b))))))))

(define (big-sub a b) (big-add a (big-negate b)))

(define (big-add-small a n)
  (big-add a (big-from-small n)))

(define (big-mul-small a n)
  (big-mul a (big-from-small n)))

(define (big-mul a b)
  (if (or (big-zero? a) (big-zero? b))
      big-zero
      (let* ((la (cdr a))
             (lb (cdr b))
             (na (length la))
             (nb (length lb))
             (prod (make-vector (+ na nb) 0)))
        (let loopi ((i 0) (as la))
          (unless (null? as)
            (let loopj ((j 0) (bs lb))
              (unless (null? bs)
                (vector-set! prod (+ i j)
                             (+ (vector-ref prod (+ i j))
                                (* (car as) (car bs))))
                (loopj (+ j 1) (cdr bs))))
            (loopi (+ i 1) (cdr as))))
        (let loop ((k 0) (carry 0) (acc '()))
          (if (and (>= k (vector-length prod)) (= carry 0))
              (let ((sign (if (= (car a) (car b)) 1 -1)))
                (if (null? acc)
                    big-zero
                    (big-make sign (reverse acc))))
              (let* ((pk (if (< k (vector-length prod))
                             (vector-ref prod k)
                             0))
                     (total (+ pk carry))
                     (d (remainder total big-base))
                     (c (quotient total big-base)))
                (loop (+ k 1) c (cons d acc))))))))

(define (big-div-digit rem b)
  ;; largest q in [0, big-base-1] with b*q <= rem
  (let loop ((lo 0) (hi (- big-base 1)) (best 0))
    (if (> lo hi)
        best
        (let* ((mid (quotient (+ lo hi) 2))
               (prod (big-mul-small b mid))
               (c (big-cmp prod rem)))
          (cond
            ((<= c 0) (loop (+ mid 1) hi mid))
            (else (loop lo (- mid 1) best)))))))

(define (big-divmod-positive a b)
  ;; a, b positive; returns (cons quotient remainder)
  (let loop ((ds (reverse (cdr a))) (rem big-zero) (qdigits '()))
    (if (null? ds)
        (cons (if (null? qdigits) big-zero (big-make 1 qdigits))
              rem)
        (let* ((newrem (big-add-small (big-mul-small rem big-base)
                                      (car ds)))
               (q (big-div-digit newrem b))
               (rem2 (big-sub newrem (big-mul-small b q))))
          (loop (cdr ds) rem2 (cons q qdigits))))))

(define (big-quotient a b)
  (if (or (big-zero? b)
          (= (car a) (car b)))
      (car (big-divmod-positive (big-abs a) (big-abs b)))
      (big-negate (car (big-divmod-positive (big-abs a) (big-abs b))))))

(define (big-remainder a b)
  (if (= (car a) (car b))
      (cdr (big-divmod-positive (big-abs a) (big-abs b)))
      (big-negate (cdr (big-divmod-positive (big-abs a) (big-abs b))))))

(define (big-gcd a b)
  (let loop ((x (big-abs a)) (y (big-abs b)))
    (if (big-zero? y)
        x
        (loop y (big-remainder x y)))))

(define (big-pow-pos base exp)
  (let loop ((b base) (e exp) (acc big-one))
    (cond
      ((= e 0) acc)
      ((odd? e) (loop (big-mul b b) (quotient e 2) (big-mul acc b)))
      (else (loop (big-mul b b) (quotient e 2) acc)))))

(define (digit-value ch)
  (let ((c (char-downcase ch)))
    (cond
      ((and (char>=? c #\0) (char<=? c #\9))
       (- (char->integer c) (char->integer #\0)))
      ((and (char>=? c #\a) (char<=? c #\f))
       (+ 10 (- (char->integer c) (char->integer #\a))))
      (else #f))))

(define (big-from-digits str base)
  (if (= (string-length str) 0)
      (error "empty digit string")
      (let loop ((i 0) (acc big-zero))
        (if (= i (string-length str))
            acc
            (let ((d (digit-value (string-ref str i))))
              (if (or (not d) (>= d base))
                  (error "invalid digit")
                  (loop (+ i 1)
                        (big-add-small (big-mul-small acc base) d))))))))

(define (pad-left-zero s width)
  (if (>= (string-length s) width)
      s
      (string-append (make-string (- width (string-length s)) #\0) s)))

(define (big->decimal-string b)
  (if (big-zero? b)
      "0"
      (let* ((ms (reverse (cdr b)))
             (parts (map (lambda (limb) (number->string limb)) ms)))
        (let loop ((ps (cdr parts)) (acc (car parts)))
          (if (null? ps)
              (if (big-negative? b)
                  (string-append "-" acc)
                  acc)
              (loop (cdr ps)
                    (string-append acc
                                   (pad-left-zero (car ps) 6))))))))

(define (big->safe-integer b)
  (if (big-zero? b)
      0
      (let* ((neg (big-negative? b))
             (s (big->decimal-string (if neg (big-negate b) b)))
             (n (string-length s)))
        (if (> n 18)
            #f
            (let ((v (string->number s)))
              (if (and v (integer? v) (exact? v))
                  (if neg (- v) v)
                  #f))))))

(define (big->flonum b)
  (if (big-zero? b)
      0.0
      (let* ((s (big->decimal-string b))
             (v (string->number (string-append s ".0"))))
        (if v v 0.0))))

(define (strip-underscores s)
  (let loop ((i 0) (acc '()))
    (if (= i (string-length s))
        (list->string (reverse acc))
        (let ((c (string-ref s i)))
          (if (char=? c #\_)
              (loop (+ i 1) acc)
              (loop (+ i 1) (cons c acc)))))))

(define (string-index-char s ch)
  (let loop ((i 0))
    (cond
      ((>= i (string-length s)) #f)
      ((char=? (string-ref s i) ch) i)
      (else (loop (+ i 1))))))

(define (string-index-ci s ch1 ch2)
  (let loop ((i 0))
    (cond
      ((>= i (string-length s)) #f)
      ((or (char=? (string-ref s i) ch1)
           (char=? (string-ref s i) ch2))
       i)
      (else (loop (+ i 1))))))

;;; ---------------------------------------------------------------------------
;;; Rationals: #(rat numerator denominator), normalized and den > 0
;;; ---------------------------------------------------------------------------

(define (exact-rational? v)
  (and (vector? v)
       (= (vector-length v) 3)
       (eq? (vector-ref v 0) 'rat)))

(define (rat-num r) (vector-ref r 1))
(define (rat-den r) (vector-ref r 2))

(define (make-rat-big num den)
  (cond
    ((big-zero? den) (error "zero rational denominator"))
    ((big-zero? num) (vector 'rat big-zero big-one))
    (else
     (let* ((neg (not (= (car num) (car den))))
            (an (big-abs num))
            (ad (big-abs den))
            (g (big-gcd an ad))
            (n (big-quotient an g))
            (d (big-quotient ad g))
            (n (if neg (big-negate n) n)))
       (vector 'rat n d)))))

(define (integer->exact-rational n)
  (if (= n 0)
      (vector 'rat big-zero big-one)
      (vector 'rat (big-from-small n) big-one)))

(define (exact-rational-zero? r)
  (and (exact-rational? r) (big-zero? (rat-num r))))

(define (exact-rational-add a b)
  (make-rat-big
   (big-add (big-mul (rat-num a) (rat-den b))
            (big-mul (rat-num b) (rat-den a)))
   (big-mul (rat-den a) (rat-den b))))

(define (exact-rational-sub a b)
  (make-rat-big
   (big-sub (big-mul (rat-num a) (rat-den b))
            (big-mul (rat-num b) (rat-den a)))
   (big-mul (rat-den a) (rat-den b))))

(define (exact-rational-mul a b)
  (make-rat-big (big-mul (rat-num a) (rat-num b))
                (big-mul (rat-den a) (rat-den b))))

(define (exact-rational-div a b)
  (if (big-zero? (rat-num b))
      (error "division by zero")
      (make-rat-big (big-mul (rat-num a) (rat-den b))
                    (big-mul (rat-den a) (rat-num b)))))

(define (exact-rational-neg a)
  (if (big-zero? (rat-num a))
      a
      (vector 'rat (big-negate (rat-num a)) (rat-den a))))

(define (exact-rational-abs a)
  (if (big-negative? (rat-num a))
      (vector 'rat (big-negate (rat-num a)) (rat-den a))
      a))

(define (exact-rational-pow a exp)
  (let* ((e (abs exp))
         (n (big-pow-pos (rat-num a) e))
         (d (big-pow-pos (rat-den a) e)))
    (cond
      ((= exp 0) (integer->exact-rational 1))
      ((< exp 0)
       (if (big-zero? n)
           (error "zero to negative power")
           (make-rat-big d n)))
      (else (make-rat-big n d)))))

(define (exact-rational-compare a b)
  (big-cmp (big-mul (rat-num a) (rat-den b))
           (big-mul (rat-num b) (rat-den a))))

(define (exact-rational-floor r)
  (let* ((n (rat-num r))
         (d (rat-den r))
         (q (big-quotient n d))
         (rem (big-remainder n d)))
    (big->safe-integer
     (if (and (big-negative? n) (not (big-zero? rem)))
         (big-add-small q -1)
         q))))

(define (exact-rational-fraction r)
  (let* ((n (rat-num r))
         (d (rat-den r))
         (q (big-quotient n d))
         (rem (big-remainder n d)))
    (if (and (big-negative? n) (not (big-zero? rem)))
        (make-rat-big (big-add d rem) d)
        (make-rat-big rem d))))

(define (exact-rational->flonum r)
  (/ (big->flonum (rat-num r))
     (big->flonum (rat-den r))))

(define (exact-rational->fixnum r)
  (if (and (exact-rational? r)
           (= (big-cmp (rat-den r) big-one) 0))
      (big->safe-integer (rat-num r))
      #f))

(define (parse-decimal-exponent text)
  ;; text begins with E/e
  (let* ((n (string-length text))
         (i 1)
         (sign 1))
    (if (and (> n 1)
             (or (char=? (string-ref text 1) #\+)
                 (char=? (string-ref text 1) #\-)))
        (begin
          (if (char=? (string-ref text 1) #\-)
              (set! sign -1))
          (set! i 2)))
    (let ((digits (substring text i n)))
      (if (= (string-length digits) 0)
          (error "missing exponent digits")
          (* sign (string->number digits))))))

(define (parse-based-clean clean)
  (let* ((hash (string-index-char clean #\#))
         (base-text (substring clean 0 hash))
         (base (string->number base-text)))
    (if (or (not base) (< base 2) (> base 16))
        (error "invalid base")
        (let* ((rest (substring clean (+ hash 1) (string-length clean)))
               (close (string-index-char rest #\#)))
          (if (not close)
              (error "missing closing #")
              (let* ((mant-text (substring rest 0 close))
                     (after (substring rest (+ close 1)
                                       (string-length rest)))
                     (dot (string-index-char mant-text #\.))
                     (int-digits (if dot
                                     (substring mant-text 0 dot)
                                     mant-text))
                     (frac-digits (if dot
                                      (substring mant-text (+ dot 1)
                                                 (string-length mant-text))
                                      ""))
                     (exp (if (> (string-length after) 0)
                              (parse-decimal-exponent after)
                              0))
                     (all-digits (string-append int-digits frac-digits))
                     (mant (big-from-digits all-digits base))
                     (exp2 (- exp (string-length frac-digits))))
                (if (>= exp2 0)
                    (make-rat-big
                     (big-mul mant
                              (big-pow-pos (big-from-small base) exp2))
                     big-one)
                    (make-rat-big
                     mant
                     (big-pow-pos (big-from-small base) (- exp2))))))))))

(define (parse-decimal-clean clean)
  (let* ((eidx (string-index-ci clean #\e #\E))
         (mant-text (if eidx (substring clean 0 eidx) clean))
         (exp (if eidx
                  (parse-decimal-exponent (substring clean eidx
                                                     (string-length clean)))
                  0))
         (dot (string-index-char mant-text #\.))
         (int-digits (if dot (substring mant-text 0 dot) mant-text))
         (frac-digits (if dot
                          (substring mant-text (+ dot 1)
                                     (string-length mant-text))
                          ""))
         (all-digits (string-append int-digits frac-digits)))
    (if (or (= (string-length int-digits) 0)
            (= (string-length all-digits) 0))
        (error "invalid decimal literal")
        (let* ((mant (big-from-digits all-digits 10))
               (scale (- exp (string-length frac-digits))))
          (if (>= scale 0)
              (make-rat-big
               (big-mul mant
                        (big-pow-pos (big-from-small 10) scale))
               big-one)
              (make-rat-big
               mant
               (big-pow-pos (big-from-small 10) (- scale))))))))

(define (parse-exact-real text)
  (let ((clean (strip-underscores text)))
    (if (string-index-char clean #\#)
        (parse-based-clean clean)
        (parse-decimal-clean clean))))

(define (numeric-compare a b)
  (cond
    ((and (not (exact-rational? a))
          (not (exact-rational? b)))
     (cond ((< a b) -1)
           ((> a b) 1)
           (else 0)))
    ((and (exact-rational? a) (exact-rational? b))
     (exact-rational-compare a b))
    ((exact-rational? a)
     (if (and (integer? b) (exact? b))
         (exact-rational-compare a (integer->exact-rational b))
         (let ((fa (exact-rational->flonum a)))
           (cond ((< fa b) -1)
                 ((> fa b) 1)
                 (else 0)))))
    (else
     (if (and (integer? a) (exact? a))
         (- (exact-rational-compare b (integer->exact-rational a)))
         (let ((fb (exact-rational->flonum b)))
           (cond ((< a fb) -1)
                 ((> a fb) 1)
                 (else 0)))))))

))
