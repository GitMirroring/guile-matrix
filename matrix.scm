;;;; Copyright (C) 2000, 2001, 2002 Free Software Foundation, Inc.
;;;; 
;;;; This program is free software; you can redistribute it and/or modify
;;;; it under the terms of the GNU General Public License as published by
;;;; the Free Software Foundation; either version 2, or (at your option)
;;;; any later version.
;;;; 
;;;; This program is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU General Public License for more details.
;;;; 
;;;; You should have received a copy of the GNU General Public License
;;;; along with this software; see the file COPYING.  If not, write to
;;;; the Free Software Foundation, Inc., 59 Temple Place, Suite 330,
;;;; Boston, MA 02111-1307 USA
;;;; 

(define-module (math matrix)
  :use-module (oop goops)
  :use-module (math matrix uarray)
  :use-module (math matrix 2d-array)
  :use-module (math constants)
  :export (<matrix> make-matrix
	   matrix-getter matrix-setter matrix-set!
	   array rows cols
	   size
	   matrix
	   zeros ones ident array->matrix
	   range->matrix
	   transpose vflip reshape
	   trace
	   sign
	   fix
	   .+ .- .* ./ .expt .^ ^
	   dot
	   svd
	   matrix->uniform-vector
	   uniform-vector->matrix
	   scalar-map-rows scalar-map-cols map-rows map-cols
	   for-each-index matrix-tabulate
	   vector-index-forward vector-index-backward
	   vector-index-forward-2
	   equal-to less-than greater-than
	   less-than-or-equal-to greater-than-or-equal-to
	   sum
	   <range> <bounded-range> <unbounded-range> .. start stop step
	   \
	   exp sin cos log
	   sqrt
	   tan
	   asin acos atan sinh cosh
	   tanh asinh acosh atanh)
  :re-export (max
	      + -
	      ))

(load-extension "libguile-math-matrix" "scm_init_math_matrix")

;;; Representation

(define-generic matrix-getter)

(define-class <abstract-matrix> ()
  (array #:accessor array #:init-keyword #:array)
  #:metaclass <operator-class>
  #:procedure matrix-getter)

(define-class <matrix> (<abstract-matrix>)
  (rows #:getter rows
	#:allocation #:virtual
	#:slot-ref (lambda (o) (array:dim1 (array o)))
	#:slot-set! (lambda (o x) #f))
  (cols #:getter cols
	#:allocation #:virtual
	#:slot-ref (lambda (o) (array:dim2 (array o)))
	#:slot-set! (lambda (o x) #f))
  (next #:accessor next #:class <opaque-slot>)
  (bin  #:accessor bin  #:class <int-slot>)
  #:procedure matrix-getter)

(define-class <generic-matrix> (<abstract-matrix>)
  (rows #:getter rows
	#:allocation #:virtual
	#:slot-ref (lambda (o) (car (array-dimensions (array o))))
	#:slot-set! (lambda (o x) #f))
  (cols #:getter cols
	#:allocation #:virtual
	#:slot-ref (lambda (o) (cadr (array-dimensions (array o))))
	#:slot-set! (lambda (o x) #f))
  #:procedure matrix-getter)

(define (make-generic-matrix rows cols)
  (make <generic-matrix> #:array (make-array #f rows cols)))

(if (defined? 'matrix:init)
    (matrix:init <matrix>)
    (define (make-matrix rows cols)
      (make <matrix> #:array (array:2d-make rows cols))))
;;;(define (make-matrix rows cols)
;;;  (make <matrix> #:array (array:2d-make rows cols)))

(define-class <range> ())

;; Unbounded range
(define-class <unbounded-range> (<range>))

;; Singleton
(define the-unbounded-range (make <unbounded-range>))

;; Limited range
(define-class <bounded-range> (<range>) 
  (start #:accessor start #:init-keyword #:start)
  (step #:accessor step #:init-keyword #:step)
  (stop #:accessor stop #:init-keyword #:stop))

;; .........................................................
;; Mutators

(define-method (setter (m <abstract-matrix>))
  (lambda (i j v)
    (matrix-setter m i j v)))

(define-generic matrix-setter)

(define-method (matrix-setter (m <abstract-matrix>) (i <integer>) (j <integer>) v)
  (array:2d-set! (array m) v i j))

;;; Coercions

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <range>)
			      (j <integer>)
			      (v <vector>))
  (matrix-setter m i j (make <matrix> #:array (vector->array v))))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <range>)
			      (j <integer>)
			      (r <bounded-range>))
  (matrix-setter m i j (range->matrix r)))

;;; Unbounded ranges

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <unbounded-range>)
			      (j <integer>)
			      (v <matrix>))
  (array-copy! (array v) (array:2d-range-ref (array m) 0 (- (rows m) 1) j j)))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <integer>)
			      (j <unbounded-range>)
			      (v <matrix>))
  (array-copy! (array v) (array:2d-range-ref (array m) i i 0 (- (cols m) 1))))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <unbounded-range>)
			      (j <unbounded-range>)
			      (v <matrix>))
  (array-copy! (array v) (array m)))

;;; Bounded ranges

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <bounded-range>)
			      (j <integer>)
			      (v <matrix>))
  (array-copy! (array v) (array:2d-range-ref (array m) (start i) (stop i) j j)))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <integer>)
			      (j <bounded-range>)
			      (v <matrix>))
  (array-copy! (array v) (array:2d-range-ref (array m) i i (start j) (stop j))))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <bounded-range>)
			      (j <bounded-range>)
			      (v <matrix>))
  (array-copy! (array v)
	       (array:2d-range-ref (array m) (start i) (stop i) (start j) (stop j))))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <unbounded-range>)
			      (j <bounded-range>)
			      (v <matrix>))
  (array-copy! (array v)
	       (array:2d-range-ref (array m) 0 (- (rows m) 1) (start j) (stop j))))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <bounded-range>)
			      (j <unbounded-range>)
			      (v <matrix>))
  (array-copy! (array v)
	       (array:2d-range-ref (array m) (start i) (stop i) 0 (- (cols m) 1))))

;;; Vectors

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <unbounded-range>)
			      (v <matrix>))
  (array-copy! (array v) (array m)))

(define-method (matrix-setter (m <abstract-matrix>)
			      (i <bounded-range>)
			      (v <matrix>))
  (array-copy! (array v) (array:2d-range-ref (array m) (start i) (stop i) 0 0)))

;;; Setting column in matrix

(define-method (matrix-setter (m <abstract-matrix>) (i <integer>) v)
  (array:2d-set! (array m) v i 0))

(define-method (matrix-set! (a <abstract-matrix>) (b <abstract-matrix>))
  (array-copy! (array b) (array a)))

(define-method (matrix-set! (a <array>) (b <array>))
  (array-copy! b a))

(define-method (matrix-set! (a <array>) (b <vector>))
  (array-copy! b a))

(define-method (matrix-set! (a <array>) (b <abstract-matrix>))
  (let ((dim (array-dimensions a))
	(b (array b)))
    (if (null (cdr dim))
	(array-index-map! a (lambda (i) (array-ref b i 0)))
	(array-index-map! a (lambda (i j) (array-ref b i j))))))

;; matrix fr matrix
;; copy matrix
;; map

;; .........................................................
;; Inspectors

(define-method (matrix-getter (m <abstract-matrix>) (i <integer>) (j <integer>))
  (array:2d-ref (array m) i j))

(define-method (matrix-getter (m <abstract-matrix>)
			      (i <range>)
			      (j <range>))
  (let ((starti (if (is-a? i <bounded-range>)
		    (start i)
		    0))
	(startj (if (is-a? j <bounded-range>)
		    (start j)
		    0))
	(stopi (if (is-a? i <bounded-range>)
		   (stop i)
		   (- (rows m) 1)))
	(stopj (if (is-a? j <bounded-range>)
		   (stop j)
		   (- (cols m) 1))))
    (make (class-of m) #:array
	  (array:2d-range-ref (array m) starti stopi startj stopj))))

(define-method (matrix-getter (m <abstract-matrix>) (i <number>) (j <range>))
  (let ((startj (if (is-a? j <bounded-range>)
		    (start j)
		    0))
	(stopj (if (is-a? j <bounded-range>)
		   (stop j)
		   (- (cols m) 1))))
    (make (class-of m) #:array 
	  (array:2d-range-ref (array m) i i startj stopj))))

(define-method (matrix-getter (m <abstract-matrix>) (i <range>) (j <number>))
  (let ((starti (if (is-a? i <bounded-range>)
		    (start i)
		    0))
	(stopi (if (is-a? i <bounded-range>)
		   (stop i)
		   (- (rows m) 1))))
    (make (class-of m) #:array
	  (array:2d-range-ref (array m) starti stopi j j))))

(define-method (matrix-getter (m <matrix>) (i <integer>))
  (array:2d-ref (array m) i 0))

(define-method (matrix-getter (m <abstract-matrix>) (i <range>))
  (let ((starti (if (is-a? i <bounded-range>)
		    (start i)
		    0))
	(stopi (if (is-a? i <bounded-range>)
		   (stop i)
		   (- (rows m) 1))))
    (make (class-of m) #:array
	  (array:2d-range-ref (array m) starti stopi 0 0))))

;; Add (M (..)) to turn into vector?

(define-generic size)

(define-method (size (c <abstract-matrix>))
  (list (rows c) (cols c)))

(define-method (rows (c <bounded-range>))
  (inexact->exact (floor (+ 1 (/ (- (stop c) (start c)) (step c))))))

;; Writing

(define (fancy-printing? ps) (not (zero? (struct-ref ps 3))))
(define (print-length ps) (struct-ref ps 5))

(define-method (write (m <matrix>) port)
  (let ((a (array m))
	(m (rows m))
	(n (cols m)))
    (let ((number-width 0)
	  (first-column-width 0)
	  ;;*fixme* don't access print-states!
	  ;;instead introduce new print primitive in Guile repl
	  (fancy? (fancy-printing? (get-print-state port)))
	  (rows-cut? #f)
	  (cols-cut? #f))
      (if fancy?
	  (let* ((ps (get-print-state port))
		 (pl (print-length ps)))
	    (if (> m pl)
		(begin
		  (set! m pl)
		  (set! rows-cut? #t)))
	    (if (> n pl)
		(begin
		  (set! n pl)
		  (set! cols-cut? #t)))
	    (if (or rows-cut? cols-cut?)
		(set! a (array:2d-range-ref a 0 (- m 1) 0 (- n 1))))))
      (array-for-each (lambda (x)
			(set! number-width
			      (max (string-length (number->string x))
				   number-width)))
		      a)
      (if (> n 0)
	  (do ((i 0 (+ i 1)))
	      ((= i m))
	    (set! first-column-width
		  (max (string-length (number->string (array:2d-ref a i 0)))
		       first-column-width))))
      (letrec ((write-number
		(lambda (x width)
		  (let ((x (number->string x)))
		    (display (make-string (- width (string-length x))
					  #\space)
			     port)
		    (display x port))))
	       (write-row
		(lambda (i)
		  (display #\( port)
		  (if (> n 0)
		      (begin
			(write-number (array:2d-ref a i 0) first-column-width)
			(do ((j 1 (+ j 1)))
			    ((= j n))
			  (display #\space port)
			  (write-number (array:2d-ref a i j) number-width))))
		  (if cols-cut? (display " ..." port))
		  (display #\) port))))
	(display "#M(" port)
	(if (> m 0)
	    (begin
	      (write-row 0)
	      (do ((i 1 (+ i 1)))
		  ((= i m))
		(display (if fancy? #\space "\n   ") port)
		(write-row i))))
	(if rows-cut? (display " ..." port))
	(display ")" port)))))

;; Reading

(read-hash-extend #\M
		  (lambda (c port)
		    (let ((numbers (read port)))
		      (make <matrix> #:array (array:list->array numbers)))))

;; .........................................................
;; Constructors

;; The following is extremely urkig code---reimplement!

(define-method (compute-dim)
  '(0 0))

(define-method (compute-dim x . rest)
  (let ((dim-x (apply compute-row-dim x))
	(dim-rest (apply compute-dim rest)))
    ;; Check that # columns agree
    (if (and (not (zero? (car dim-rest)))
	     (not (= (cadr dim-x) (cadr dim-rest))))
	(matrix-error "Matrix dimensions don't agree"))
    (list (+ (car dim-x) (car dim-rest)) (cadr dim-x))))

(define-method (compute-row-dim)
  '(0 0))

(define-method (compute-row-dim (x <number>) . rest)
  (merge-dims-in-row '(1 1) (apply compute-row-dim rest)))

(define-method (compute-row-dim (x <bounded-range>) . rest)
  (merge-dims-in-row (size x) (apply compute-row-dim rest)))

(define-method (compute-row-dim (x <matrix>) . rest)
  (merge-dims-in-row (size x) (apply compute-row-dim rest)))

(define (merge-dims-in-row dim-x dim-rest)
  (if (and (not (zero? (cadr dim-rest)))
	   (not (= (car dim-x) (car dim-rest))))
      (matrix-error "Matrix dimensions don't agree"))
  (list (car dim-x) (+ (cadr dim-x) (cadr dim-rest))))

(define (fill-array-from-matrix! a ls row)
  (if (not (null? ls))
      (begin
	(fill-array-from-row! a row (car ls) 0)
	(fill-array-from-matrix! a (cdr ls) (+ row (car (size (caar ls))))))))

(define (fill-array-from-row! a row ls col)
  (if (not (null? ls))
      (let* ((m (coerce-matrix (car ls)))
	     (b (array m))
	     (dim (size m))
	     (ni (car dim))
	     (nj (cadr dim)))
	(do ((i 0 (+ i 1)))
	    ((= i ni))
	  (do ((j 0 (+ j 1)))
	      ((= j nj))
	    (array-set! a (array-ref b i j) (+ row i) (+ col j))))
	(fill-array-from-row! a row (cdr ls) (+ col nj)))))

(define-method (matrix . ls)
  (if (pair? (car ls))
      (let* ((dim (apply compute-dim ls))
	     (a (array:2d-make (car dim) (cadr dim))))
	(fill-array-from-matrix! a ls 0)
	(make <matrix> #:array a))
      (let* ((dim (apply compute-row-dim ls))
	     (a (array:2d-make (car dim) (cadr dim))))
	(fill-array-from-row! a 0 ls 0)
	(make <matrix> #:array a))))

(define-method (matrix (e0 <number>) . rest)
  (make <matrix> #:array (list->uniform-array 2 1/3 (list (cons e0 rest)))))

;; antar att sätts till noll vid start
(define (zeros m n)
  (let ((a (array:2d-make m n)))
    (array:fill! a 0.0)
    (make <matrix> #:array a)))

(define (ones m n)
  (let ((a (array:2d-make m n)))
    (array:fill! a 1.0)
    (make <matrix> #:array a)))

(define (ident n)
  (let ((a (array:2d-make n n)))
    (array:fill! a 0.0)
    (do ((i 0 (+ i 1)))
	((= i n) (make <matrix> #:array a))
      (array:2d-set! a 1.0 i i))))

(define (array->matrix a1)
  (let* ((dim (array-dimensions a1))
	 (a2 (array:2d-make (car dim) (cadr dim))))
    (array:copy! a2 a1)
    (make <matrix> #:array a2)))

(define (matrix->uniform-vector m)
  (array->uniform-vector (array m)))

(define (range->matrix range)
  (let* ((d (- (stop range) (start range)))
	 (s (step range))
	 (a (array:2d-make (+ 1 (inexact->exact (truncate (/ d s)))) 1)))
    (array:2d-index-map! a (lambda (i j)
			     (+ (start range) (* i s))))
    (make <matrix> #:array a)))

(define-method (coerce-matrix (m <matrix>))
  m)

(define-method (coerce-matrix (r <bounded-range>))
  (range->matrix r))

(define-method (size (c <bounded-range>))
  (list (+ 1 (inexact->exact (truncate (/ (- (stop c) (start c)) (step c)))))
	1))

(define (uniform-vector->matrix v)
  (make <matrix> #:array (uniform-vector->array v)))

;;; Error handling

(define matrix-error goops-error)

(define (assert-dim2 c m n op)
  (if (not (and (= (rows c) m)
		(= (cols c) n)))
      (matrix-error "Matrix dimensions don't agree: (~A, A) != (~A, A)"
		    m
		    n
		    (rows c)
		    (cols c))))

(define (assert-dim1 c d)
  (if (not (= (cols c) (rows d)))
      (matrix-error "Matrix dimensions don't agree")))

;; .........................................................
;; Operations

;(enable-primitive-generic! + - * / round floor ceiling abs map max)

(define-generic transpose)

(define-method (transpose (m <bounded-range>))
  (transpose (range->matrix m)))

(define-method (transpose (m <matrix>))
  (make <matrix>
    #:array (transpose-array (array m) 1 0)))

(define-method (transpose (v <vector>))
  (make <matrix>
    #:array (transpose-array (vector->array v) 1 0)))

(define-method (reshape (m <matrix>) . dims)
  (make <matrix>
    #:array (apply array:reshape (array m) dims)))

(define-generic vflip)

(define-method (vflip (m <bounded-range>))
  (vflip (range->matrix m)))

(define-method (vflip (m <matrix>))
  (let ((n1 (- (rows m) 1)))
    (make <matrix>
      #:array (make-shared-array (array m)
				 (lambda (i j)
				   (list (- n1 i) j))
				 (rows m)
				 (cols m)))))
(define-method (+ (a <matrix>))
  a)

(define-method (+ (a <matrix>) (b <matrix>))
  (make <matrix> #:array (array:fop2 array:.+ (array a) (array b) '+)))

(define-method (+ (a <number>) (b <matrix>))
  (+ b a))

(define-method (+ (a <matrix>) (b <number>))
  (let* ((n-rows (rows a))
	 (n-cols (cols a))
	 (c (make <matrix> #:array (array:2d-make n-rows n-cols))))
    (array:+scalar (array c) (array a) b)
    c))

(define-method (+ a (b <vector>))
  (+ a (make <matrix> #:array (vector->array b))))

(define-method (+ (a <vector>) b)
  (+ (make <matrix> #:array (vector->array a)) b))

(define-method (+ a (b <array>))
  (+ a (make <matrix> #:array (vector->array b))))

(define-method (+ (a <array>) b)
  (+ (make <matrix> #:array (vector->array a)) b))

(define-method (- (a <matrix>))
  (* a -1))

(define-method (- (a <matrix>) (b <matrix>))
  (make <matrix> #:array (array:fop2 array:.- (array a) (array b) '-)))

(define-method (- (a <matrix>) (b <number>))
  (let* ((n-rows (rows a))
	 (n-cols (cols a))
	 (c (make <matrix> #:array (array:2d-make n-rows n-cols))))
    (array:-scalar (array c) (array a) b)
    c))

(define-method (- (a <number>) (b <matrix>))
  (let* ((n-rows (rows b))
	 (n-cols (cols b))
	 (c (make <matrix> #:array (array:2d-make n-rows n-cols))))
    (array:scalar- (array c) a (array b))
    c))

(define-method (* (a <bounded-range>) (b <top>))
  (* (range->matrix a) b))

(define-method (* (a <top>) (b <bounded-range>))
  (* a (range->matrix b)))

(define-method (* (a <number>) (b <vector>))
  (* a (make <matrix> #:array (vector->array b))))

(define-method (* (a <matrix>) (b <matrix>))
  (let* ((n-rows (rows a))
	 (n-cols (cols b))
	 (c (make <matrix> #:array (array:2d-make n-rows n-cols))))
    (assert-dim1 a b)
    (array:* (array c) (array a) (array b))
    c))

(define-method (* (a <number>) (b <matrix>))
  (* b a))

(define-method (* (a <matrix>) (b <number>))
  (let* ((n-rows (rows a))
	 (n-cols (cols a))
	 (c (make <matrix> #:array (array:2d-make n-rows n-cols))))
    (array:*scalar (array c) (array a) b)
    c))

(define-method (* (a <matrix>) (b <vector>))
  (* a (make <matrix> #:array (vector->array b))))

(define-method (/ (a <matrix>) (b <number>))
  (let* ((n-rows (rows a))
	 (n-cols (cols a))
	 (c (make <matrix> #:array (array:2d-make n-rows n-cols))))
    (array:/scalar (array c) (array a) b)
    c))

(define-method (\ (a <matrix>) (b <matrix>))
  (let ((n (rows a)))
    (let ((l (array:2d-make n n))
	  (u (array:2d-make n n))
	  (p (make-uniform-vector n 0))
	  (x (array:2d-make n 1)))
      (array:lu (array a) l u p)
      (array:solve l u p (array b) x)
      (make <matrix> #:array x))))

(define-method (dot (a <matrix>) (b <matrix>))
  (array:dot (array a) (array b)))

(define-method (dot (a <matrix>) (b <vector>))
  ;;*fixme* Solve this for all operators
  (array:dot (array a) (vector->array b)))

(define-method (dot (a <matrix>) (b <array>))
  (array:dot (array a) (vector->array b)))

(define-method (svd (a <matrix>))
  (let* ((m (rows a))
	 (n (cols a))
	 (k (min m n))
	 (s (make-uniform-vector k 1/3))
	 (aa (array:2d-make m n))
	 (ut (array:2d-make k m))
	 (v (array:2d-make k n))
	 (u (array:2d-make m k))
	 (d (array:2d-make k k)))
    (array:copy! (transpose-array (array a) 1 0) aa)
    (array:svd aa s ut v)
    (array:copy! (transpose-array ut 1 0) u)
    (array:fill! d 0.0)
    (do ((i 0 (+ 1 i)))
	((= i k))
      (array:2d-set! d (uniform-vector-ref s i) i i))
    (list (make <matrix> #:array u)
	  (make <matrix> #:array d)
	  (make <matrix> #:array v))))

;;; {Element-wise operations}
;;;

;; Some utilities
(define define-many-using
  (procedure->memoizing-macro
    (lambda (exp env)
      (let ((constructor (cadr exp)))
	`(begin
	   ,@(map (lambda (spec)
		    `(define ,(car spec)
		       (,constructor ',(car spec) ,@(cdr spec))))
		  (cddr exp)))))))

(define (make-unary-mapper operator)
  (lambda (x)
    (let ((z (make <matrix> #:array (array:2d-make (rows x) (cols x)))))
      (array:2d-map! (array z) operator (array x))
      z)))

(define (make-unary-range-mapper operator)
  (lambda (x)
    (let ((z (make <matrix> #:array (array:2d-make (rows x) (cols x)))))
      (array:2d-map! (array z) operator (array x))
      z)))

(define (element-wise-unary-constructor name operator)
  (let ((g (ensure-generic operator name)))
    ;; The actual mapping
    (add-method! g (make-method (list <matrix>)
				(make-unary-mapper operator)))
    (add-method! g (make-method (list <bounded-range>)
				(lambda (x)
				  (g (range->matrix x)))))
    g))

(define (element-wise-unary-primitive-generic-constructor name operator)
  ;; The actual mapping
  (add-method! operator (make-method (list <matrix>)
			      (make-unary-mapper operator)))
  (add-method! operator (make-method (list <bounded-range>)
				     (lambda (x)
				       (operator (range->matrix x)))))
  )

(define (make-binary-mapper operator)
  (lambda (x y)
    (let* ((n-rows (rows x))
	   (n-cols (cols x))
	   (z (make <matrix> #:array (array:2d-make n-rows n-cols))))
      (assert-dim2 y n-rows n-cols (procedure-name operator))
      (array:2d-map! (array z) operator (array x) (array y))
      z)))

(define (make-matrix-number-mapper operator)
  (lambda (x y)
    (let* ((n-rows (rows x))
	   (n-cols (cols x))
	   (z (make <matrix> #:array (array:2d-make n-rows n-cols))))
      (array:2d-map! (array z) (lambda (x) (operator x y)) (array x))
      z)))

(define (make-number-matrix-mapper operator)
  (lambda (x y)
    (let* ((n-rows (rows y))
	   (n-cols (cols y))
	   (z (make <matrix> #:array (array:2d-make n-rows n-cols))))
      (array:2d-map! (array z) (lambda (y) (operator x y)) (array y))
      z)))

(define (element-wise-binary-constructor name operator)
  (let ((g (ensure-generic operator name)))
    ;; Base case
    (add-method! g (make-method (list <top> <top>)
				(lambda (x y)
				  (operator x y))))
    ;; Range 1
    (add-method! g (make-method (list <bounded-range> <top>)
				(lambda (x y)
				  (g (range->matrix x) y))))
    ;; Range 2
    (add-method! g (make-method (list <top> <bounded-range>)
				(lambda (x y)
				  (g x (range->matrix y)))))
    ;; Generalization to multiple arguments
    (add-method! g (make-method (cons* <top> <top> <top>)
				(lambda (x y . rest)
				  (apply g (g x y) rest))))
    ;; The actual mapping
    (add-method! g (make-method (list <matrix> <matrix>)
				(make-binary-mapper operator)))
    ;; *fixme*
    (add-method! g (make-method (list <matrix> <vector>)
				(lambda (x y)
				  (g x (make <matrix>
					 #:array (vector->array y))))))
    (add-method! g (make-method (list <matrix> <number>)
				(make-matrix-number-mapper operator)))
    (add-method! g (make-method (list <number> <matrix>)
				(make-number-matrix-mapper operator)))
    g))

;; Unary operators
;;
(define-many-using element-wise-unary-constructor
  (round round)
  (floor floor)
  (ceiling ceiling)
  (sign $sign)
  ;(fix fix)
  ;(abs abs)
  (sqrt $sqrt)
  (exp $exp)
  (sin $sin)
  (cos $cos)
  (tan $tan)
  (asin $asin)
  (acos $acos)
  (atan $atan)
  (sinh $sinh)
  (cosh $cosh)
  (tanh $tanh)
  (asinh $asinh)
  (acosh $acosh)
  (atanh $atanh))

(define-many-using element-wise-unary-primitive-generic-constructor
  (abs abs))

(define-method (fix (x <integer>))
  x)

(define-method (fix (x <real>))
  (inexact->exact (truncate x)))

(define-method (exp (z <complex>))
  (make-polar ($exp (real-part z)) (imag-part z)))

(define-generic log)

(define-method (log (z <real>))
  (if (>= z 0)
      ($log z)
      (make-rectangular ($log (magnitude z)) (angle z))))

(define-method (log (z <complex>))
  (make-rectangular ($log (magnitude z)) (angle z)))

(add-method! log (make-method (list <matrix>) (make-unary-mapper $log)))

(define-method (log (z <bounded-range>))
  (log (range->matrix z)))

(define-method (sqrt (z <real>))
  (if (negative? z)
      (make-rectangular 0 ($sqrt (- z)))
      ($sqrt z)))

(define-method (sqrt (z <complex>))
  (make-polar ($sqrt (magnitude z)) (/ (angle z) 2)))

(define-generic expt)

(define-method (expt (z1 <complex>) (z2 <integer>))
  (integer-expt z1 z2))

(define-method (expt (z1 <real>) (z2 <real>))
  (if (>= z1 0)
      ($expt z1 z2)
      (exp (* z2 (log z1)))))

(define-method (expt (z1 <complex>) (z2 <complex>))
  (exp (* z2 (log z1))))

(define-generic sinh)

(define-method (sinh (z <real>))
  ($sinh z))

(define-method (sinh (z <complex>))
  (let ((x (real-part z)) (y (imag-part z)))
    (make-rectangular (* ($sinh x) ($cos y))
		      (* ($cosh x) ($sin y)))))

(define (cosh z)
  (if (real? z) ($cosh z)
      (let ((x (real-part z)) (y (imag-part z)))
	(make-rectangular (* ($cosh x) ($cos y))
			  (* ($sinh x) ($sin y))))))
(define (tanh z)
  (if (real? z) ($tanh z)
      (let* ((x (* 2 (real-part z)))
	     (y (* 2 (imag-part z)))
	     (w (+ ($cosh x) ($cos y))))
	(make-rectangular (/ ($sinh x) w) (/ ($sin y) w)))))

(define (asinh z)
  (if (real? z) ($asinh z)
      (log (+ z (sqrt (+ (* z z) 1))))))

(define (acosh z)
  (if (and (real? z) (>= z 1))
      ($acosh z)
      (log (+ z (sqrt (- (* z z) 1))))))

(define (atanh z)
  (if (and (real? z) (> z -1) (< z 1))
      ($atanh z)
      (/ (log (/ (+ 1 z) (- 1 z))) 2)))

(define-method (sin (z <complex>))
  (let ((x (real-part z)) (y (imag-part z)))
    (make-rectangular (* ($sin x) ($cosh y))
		      (* ($cos x) ($sinh y)))))

(define-method (cos (z <complex>))
  (let ((x (real-part z)) (y (imag-part z)))
    (make-rectangular (* ($cos x) ($cosh y))
		      (- (* ($sin x) ($sinh y))))))

(define-method (tan (z <complex>))
  (let* ((x (* 2 (real-part z)))
	 (y (* 2 (imag-part z)))
	 (w (+ ($cos x) ($cosh y))))
    (make-rectangular (/ ($sin x) w) (/ ($sinh y) w))))

(define (asin z)
  (if (and (real? z) (>= z -1) (<= z 1))
      ($asin z)
      (* -i (asinh (* +i z)))))

(define (acos z)
  (if (and (real? z) (>= z -1) (<= z 1))
      ($acos z)
      (+ (/ (angle -1) 2) (* +i (asinh (* +i z))))))

(define (atan z . y)
  (if (null? y)
      (if (real? z) ($atan z)
	  (/ (log (/ (- +i z) (+ +i z))) +2i))
      ($atan2 z (car y))))

		
;; Binary operators
;;
(define .+ +)

(define .- -)

(define-method (.* a b)
  (* a b))

(define-method (.* a b . rest)
  (apply .* (.* a b) rest))

(define-method (.* (a <bounded-range>) b)
  (.* (range->matrix a) b))

(define-method (.* a (b <bounded-range>))
  (.* a (range->matrix b)))

(define-method (.* (a <vector>) b)
  (.* (make <matrix> #:array (vector->array a)) b))

(define-method (.* a (b <vector>))
  (.* a (make <matrix> #:array (vector->array b))))

(define-method (.* (a <matrix>) (b <matrix>))
  (make <matrix> #:array (array:fop2 array:.* (array a) (array b) '.*)))

(define-method (./ a b)
  (/ a b))

(define-method (./ a b . rest)
  (apply ./ (./ a b) rest))

(define-method (./ (a <bounded-range>) b)
  (./ (range->matrix a) b))

(define-method (./ a (b <bounded-range>))
  (./ a (range->matrix b)))

(define-method (./ (a <vector>) b)
  (./ (make <matrix> #:array (vector->array a)) b))

(define-method (./ a (b <vector>))
  (./ a (make <matrix> #:array (vector->array b))))

(define-method (./ (a <matrix>) (b <matrix>))
  (make <matrix> #:array (array:fop2 array:./ (array a) (array b) './)))

(define-many-using element-wise-binary-constructor
  (.expt $expt)
  (.^ $expt))

(define-method (^ (a <matrix>) (b <number>))
  (let ((z (make <matrix> #:array (array:2d-make (rows a) (cols a)))))
    (array:2d-map! (array z) (lambda (x) ($expt x b)) (array a))
      z))
  

;; Scalar functions

(define-method (trace (m <matrix>))
  (let loop ((n 0)
	     (sum 0))
    (if (< n (rows m))
	(loop (+ n 1) (+ sum (array:2d-ref (array m) n n)))
	sum)))

(define-method (max (a <matrix>) (b <number>))
  (make <matrix>
    #:array (array:max-scalar (array:2d-make (rows a) (cols a))
			      (array a)
			      b)))

(define-method (max (a <number>) (b <matrix>))
  (make <matrix>
   #:array (array:max-scalar (array:2d-make (rows b) (cols b))
			     (array b)
			     a)))

(define-method (max (a <matrix>) (b <vector>))
  (max a (make <matrix> #:array (vector->array b))))

(define-method (max (m <matrix>))
  (let ((r (rows m))
        (c (cols m)))
    (let loop-i ((i 0)
		 (mx (- infinity)))
      (if (< i r)
	  (let loop-j ((j 0)
		       (mx mx))
	    (if (< j c)
		(loop-j (+ j 1) (max mx (m i j)))
		(loop-i (+ i 1) mx)))
	  mx))))

(define-method (min (m <matrix>))
  (let ((r (rows m))
        (c (cols m)))
    (let loop-i ((i 0)
		 (mx infinity))
      (if (< i r)
	  (let loop-j ((j 0)
		       (mx mx))
	    (if (< j c)
		(loop-j (+ j 1) (min mx (m i j)))
		(loop-i (+ i 1) mx)))
	  mx))))

(define-method (min (a <matrix>) (b <number>))
  (make <matrix>
    #:array (array:min-scalar (array:2d-make (rows a) (cols a))
			      (array a)
			      b)))

(define-method (min (a <number>) (b <matrix>))
  (make <matrix>
   #:array (array:min-scalar (array:2d-make (rows b) (cols b))
			     (array b)
			     a)))

(define-method (map (proc <top>) (m <number>))
  (proc m))

(define-method (map (proc <top>) (m <bounded-range>))
  (map proc (range->matrix m)))

(define-method (map (proc <top>) (m <matrix>))
  (let ((z (make <matrix> #:array (array:2d-make (rows m) (cols m)))))
    (array:2d-map! (array z) proc (array m))
    z))

;;;*fixme*
(define-method (map (proc <top>) (m <matrix>) (m2 <matrix>))
  (let ((z (make <matrix> #:array (array:2d-make (rows m) (cols m)))))
    (array:2d-map! (array z) proc (array m) (array m2))
    z))

(define-method (map (proc <top>) (m <matrix>) (m2 <matrix>) (m3 <matrix>))
  (let ((z (make <matrix> #:array (array:2d-make (rows m) (cols m)))))
    (array:2d-map! (array z) proc (array m) (array m2) (array m3))
    z))

(define-method (scalar-map-rows (proc <top>) (m <matrix>))
  (let ((z (make-matrix (rows m) 1)))
    (array-index-map! (array z)
		      (lambda (i j)
			(proc (m i (..)))))
    z))

(define-method (scalar-map-cols (proc <top>) (m <matrix>))
  (let ((z (make-matrix 1 (cols m))))
    (array-index-map! (array z)
		      (lambda (i j)
			(proc (m (..) j))))
    z))

(define-method (map-rows (proc <top>) (m <matrix>))
  (let* ((n (rows m))
	 (z (make-matrix n (cols m))))
    (do ((i 0 (+ 1 i)))
	((= i n) z)
      (array-copy! (array (proc (m i (..)))) (array (z i (..)))))))

(define-method (map-cols (proc <top>) (m <matrix>))
  (let* ((n (cols m))
	 (z (make-matrix (rows m) n)))
    (do ((i 0 (+ 1 i)))
	((= i n) z)
      (array-copy! (array (proc (m (..) i))) (array (z (..) i))))))

(define-method (for-each-index (proc <top>) (m <matrix>))
  (array:for-each-index proc (array m)))

(define-method (matrix-tabulate m n proc)
  (let ((a (array:2d-make m n)))
    (array-index-map! a proc)
    (make <matrix> #:array a)))

(define-method (vector-index-forward pred? (m <matrix>) (start <integer>))
  (let ((n (rows m)))
    (let loop ((i start))
      (cond ((= i n) #f)
	    ((pred? (m i)) i)
	    (else (loop (+ 1 i)))))))

(define-method (vector-index-forward pred? (m <matrix>))
  (vector-index-forward pred? m 0))

(define-method (vector-index-backward pred? (m <matrix>) (start <integer>))
  (let loop ((i start))
    (cond ((< i 0) #f)
	  ((pred? (m i)) i)
	  (else (loop (- i 1))))))

(define-method (vector-index-backward pred? (m <matrix>))
  (vector-index-backward pred? m (- 1 (rows n))))

(define ((equal-to x0) x) (= x x0))
(define ((less-than x0) x) (< x x0))
(define ((greater-than x0) x) (> x x0))
(define ((less-than-or-equal-to x0) x) (<= x x0))
(define ((greater-than-or-equal-to x0) x) (>= x x0))

(define-method (vector-index-forward-2 pred-2? (m <matrix>) (start <integer>))
  (let ((n (- (rows m) 1)))
    (let loop ((i start))
      (cond ((= i n) #f)
	    ((pred-2? (m i) (m (+ 1 i))) i)
	    (else (loop (+ 1 i)))))))

(define-method (vector-index-forward-2 pred-2? (m <matrix>))
  (vector-index-forward-2 pred-2? m 0))

(define-method (sum (m <matrix>))
  (let ((r (rows m))
	(c (cols m))
	(sum 0.0))
    (do ((i 0 (+ 1 i)))
	((= i r))
      (do ((j 0 (+ 1 j)))
	  ((= j c))
	(set! sum (+ sum (m i j)))))
    sum))

(define-method (sum (m <matrix>) (dim <integer>))
  (if (zero? dim)
      (let* ((r (rows m))
	     (sum (zeros 1 (cols m))))
	(do ((i 0 (+ 1 i)))
	    ((= i r))
	  (set! sum (+ sum (m i (..)))))
	sum)
      (let* ((c (cols m))
	     (sum (zeros (rows m) 1)))
	(do ((j 0 (+ 1 j)))
	    ((= j c))
	  (set! sum (+ sum (m (..) j))))
	sum)))

(define-method (sum (m <matrix>))
  (let ((r (rows m))
	(c (cols m))
	(sum 0.0))
    (do ((i 0 (+ 1 i)))
	((= i r))
      (do ((j 0 (+ 1 j)))
	  ((= j c))
	(set! sum (+ sum (m i j)))))
    sum))


;;; Ranges

;; Constructor
(define-generic ..)

(define-method (..)
  the-unbounded-range)
  
(define-method (.. a b)
  (make <bounded-range> #:start a #:step 1 #:stop b))

(define-method (.. a b c)
  (make <bounded-range> #:start a #:stop b #:step c))


;; Display a range as #R(start start+step .. stop)

(define-method (write (r <bounded-range>) port)
  (display "#R(" port)
  (display (start r) port)
  (display " " port)
  (display (+ (start r) (step r)) port)
  (display " .. " port)
  (display (stop r) port)
  (display ")" port))

(define-method (write (r <unbounded-range>) port)
  (display "#R(..)" port))


;; Numerics - to be extended

(define-method (+ (a <number>) (b <bounded-range>))
  (make <bounded-range>
    #:start (+ (start b) a)
    #:stop  (+ (stop b) a)
    #:step (step b)))

(define-method (+ (a <bounded-range>) (b <number>))
  (+ b a))


(define-method (- (a <bounded-range>))
  (make <bounded-range>
    #:start (- (start a))
    #:stop  (- (stop a))
    #:step (- (step a))))

(define-method (- (a <bounded-range>) (b <number>))
  (make <bounded-range>
    #:start (- (start a) b)
    #:stop  (- (stop a) b)
    #:step (step a)))

(define-method (- (a <number>) (b <bounded-range>))
  (make <bounded-range>
    #:start (- a (start b))
    #:stop  (- a (stop b))
    #:step (- (step b))))

(define-method (* (a <number>) (b <bounded-range>))
  (make <bounded-range>
    #:start (* (start b) a)
    #:stop  (* (stop b) a)
    #:step (* (step b) a)))

(define-method (* (a <bounded-range>) (b <number>))
  (* b a))

(define-method (/ (a <bounded-range>) (b <number>))
  (make <bounded-range>
    #:start (/ (start a) b)
    #:stop  (/ (stop a) b)
    #:step (/ (step a) b)))

(define-method (/ (a <number>) (b <bounded-range>))
  (make <bounded-range>
    #:start (/ a (start b))
    #:stop  (/ a (stop b))
    #:step (/ a (step b))))

(module-use! %module-public-interface (resolve-interface '(math matrix plot)))
