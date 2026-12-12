;;; SPDX-FileCopyrightText: 2026 Braadley J Lucier
;;; SPDX-License-Identifier: MIT
;;;
(define *max-precision*
  (make-parameter
   16496    ;; will be overridden when *testing* is #t
   (lambda (n)
     (if (and (exact-integer? n)
              (not (negative? n)))
         n
         (error "The parameter *max-precision* must be a nonnegative exact integer: " n)))))

(define *warn*
  (make-parameter
   #f    ; don't warn on conversion from computable to inexact by default
   (lambda (obj)
     (if (boolean? obj)
         obj
         (error "The paramater *warn* must be a boolean: " obj)))))

(define *debug*
  (make-parameter
   #f    ; don't print debugging information in elementary functions
   (lambda (obj)
     (if (boolean? obj)
         obj
         (error "The paramater *debug* must be a boolean: " obj)))))

(define-macro (setup-primitives)

  (define strict? #f)

  (if strict?

      '(begin

         (define *strict-testing* #t)

         ;; when testing, we don't memoize anything so there are no
         ;; extra-precision results hanging around from previous
         ;; computations.

         (define (k->k* k) k)

         ;; reduce the number of bits to compute before returning +0. in
         ;; computable->inexact.

         (*max-precision* 1100)

         (define (computable-memoize x)
           x)

         (define (table-memoize x)
           x))

      `(begin

         (define *strict-testing* #f)

         ;; When not testing, we memoize the crap out of everything

         (define (k->k* k)
           (+ k (integer-length k)))

         (define (computable-memoize x)
           #|
           Assume
           $$
           |x_n-2^n x|<1;
           $$
           if $k\leq n$ and $x_k$ is $x_n$ shifted right by $n-k$, so that
           $$
           |2^{n-k}x_k-x_n|\leq 2^{n-k}-1,
           $$
           then
           $$
           |2^{n-k}x_k-2^nx|\leq |2^{n-k}x_k-x_n|+|x_n-2^nx|< 2^{n-k}-1 + 1=2^{n-k}.
           $$
           Divide by $2^{n-k}$ to see that $|x_k-2^kx|<1$.
           |#
           (let ((result-so-far #f))
             (lambda (k)
               (let loop ()
                 (if (and result-so-far
                          (<= k (car result-so-far)))
                     (arithmetic-shift  (cdr result-so-far) (- k (car result-so-far)))
                     ;; Here we need to compute a result with more digits than in result-so-far.
                     ;; Experiments have shown that adding log_2(k) more digits
                     ;; speeds algorithms. log_2(k) is about (integer-length k).
                     (let* ((k* (+ k (integer-length k)))
                            (result (x k*)))
                       (set! result-so-far (cons k* result))
                       (loop)))))))

         (define (table-memoize x)
           (let ((table (make-table weak-keys: #t
                                    weak-values: #t
                                    test: eqv?)))
             (lambda (y)
               (cond ((table-ref table y #f))
                     (else
                      (let ((result (x y)))
                        (table-set! table y result)
                        result)))))))
      ))

(setup-primitives)

(define computable->inexact
  (case-lambda
   ((x)
    (computable->inexact x (*max-precision*) (*warn*)))
   ((x precision)
    (computable->inexact x precision (*warn*)))
   ((x precision warn?)

    ;; correctly rounding a number that is exactly zero or halfway between two
    ;; representable floating-point numbers is not computable, and
    ;; this procedure may give a warning if perhaps given such a number

    ;; This routine has a lot of "magic numbers" that work for IEEE double-precision
    ;; floating-point arithmetic; these constants should be parameterized for
    ;; various formats.

    (define (two^p p)
      (arithmetic-shift 1 p))

    (define (maybe-warn-zero)
      (if warn?
          (pp "computable->inexact: May be trying to convert computable exact 0 to inexact; arbitrarily returning +0.0, not -0.0.")))

    (define (maybe-warn-half)
      (if warn?
          (pp (string-append
               "computable->inexact: May be trying to convert to inexact a computable number halfway between two adjacent double-precision "
               "floating-point numbers; arbitrarily rounding to even."))))

    (define (maybe-warn-small)
      (if warn?
          (pp (string-append
               "computable->inexact: May be trying to convert a computable number halfway between zero and the first nonzero floating-point-number; "
               "arbitrarily returning a zero with the correct sign."))))

    (define (maybe-warn-infinity)
      (if warn?
          (pp (string-append
               "computable->inexact: May be trying to convert to inexact a computable number exactly at the cutoff to round to infinity; "
               "arbitrarily returning an infinity with the correct sign."))))

    (define nonzero-seen? #f)   ;; once a nonzero (x p) is returned, this contains the value for future reference

    (if (<= precision 1075)
        (error "computable->inexact: The precision argument must be at least 1076 bits:" precision))

    (cond
     ((eq? x computable-zero)          0.)
     ((eq? x computable-one)           1.)
     ((eq? x computable-negative-one) -1.)
     (else
      (let loop ((p 64))
        (let* ((x_p (x p))
               (x_l (inexact (/ (- x_p 1) (two^p p))))
               (x_h (inexact (/ (+ x_p 1) (two^p p)))))

          (if (not (or nonzero-seen?
                       (zero? x_p)))
              ;; we have not yet seen a nonzero result *and*
              ;; x_p is not zero.  We record the sign in case
              ;; when it comes time to make a decision after
              ;; computing many bits, x_p is zero.
              (if (positive? x_p)
                  (set! nonzero-seen? +1.)
                  (set! nonzero-seen? -1.)))

          ;; (/ (- x_p 1) (two^p p)) < x < (/ (+ x_p 1) (two^p p))
          ;; so if they round to the same inexact (distinguishing -0.
          ;; and 0.), so does x
          (cond ((eqv? x_l x_h)
                 x_l)
                ((< precision p)
                 ;; (expt 2 -1076) is half the distance between two closest
                 ;; floating-point numbers, so the interval (x_l, x_h)
                 ;; crosses a rounding boundary. (Remember, 1075 < precision.)
                 (cond ((and (flzero? x_l) (flzero? x_h))
                        (if nonzero-seen?
                            (fl* nonzero-seen? 0.)
                            (begin
                              (maybe-warn-zero)
                              +0.)))
                       ((or (flinfinite? x_l) (flinfinite? x_h))
                        (maybe-warn-infinity)
                        (if (flfinite? x_h) x_l x_h))
                       (else
                        ;; Both high and low bounds are finite, and we
                        ;; may be trying to round a number halfway between
                        ;; two finite floating-point numbers

                        ;; First we choose the warning
                        (if (or (flzero? x_l) (flzero? x_h))
                            (maybe-warn-small)
                            (maybe-warn-half))

                        ;; x_l and x_h are adjacent, round the halfway
                        ;; point between them
                        (let ((halfway (/ (+ (exact x_l) (exact x_h))
                                          2)))
                          (inexact halfway)))))
                (else
                 (let ((L (integer-length (abs x_p))))
                   (loop (min (+ precision 1)
                              (cond ((<= L 1)
                                     ;; we don't have any significant bits
                                     (* 2 p))
                                    ((< L 64)
                                     ;; we have some significant bits, let's
                                     ;; give it one go-around with 72 bits
                                     ;; to see whether the number is away
                                     ;; from a rounding boundary
                                     (+ p (- 72 L)))
                                    (else
                                     ;; punt
                                     (* 2 p)))))))))))))))

#|
Let's say that we can know
$$
|x_k - 2^k x|<1,
$$
and we want to find an integer that satisfies
$$
|X_m - 10^m x| < 1.
$$
So we have
$$
|10^m2^{-k}x_k - 10^m x| < 10^m/2^k.
$$
We'd like the right-hand side to be less than or equal $1/2$, so then
$$
|\round(10^m 2^{-k} x_k)-10^mx|<1.
$$
Taking logs base 2 we want
$$
m\log_2 10 - k \leq -1
$$
or
$$
k \geq m\log_2 10 + 1.
$$
We're going to add two more bits, though, to make it more
likely that the digital value is correctly rounded.
|#

(define (compute-decimal-digits x m)
  ;; (log 10 2) = 3.321928094887362
  (let ((k (exact (ceiling (+ (* m 3.321928094887362) 3)))))
    (NDIV-2^p (* (expt 10 m) (x k))
              k)))

#|

We're going to employ power series in x for some functions, and
(approximately) how big x is determines how many terms how many terms
we're going to need.

Here we know that |x|<2^{-l}.

|#

(define (abs-x<2^-l x)

  ;; we need to assume that |x| will be
  ;; noticeably less than 1, so the result
  ;; will be nonzero.

  (let* ((p 40) ;; the precision of the number of bits to compute
         (abs-x_p (abs (x p))))
    (- p (log (+ abs-x_p 1) 2))))
