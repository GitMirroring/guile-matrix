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

(define-module (math distributions)
  :use-module (math matrix)
  :use-module (math constants)
  :use-module (math specfun)
  :export (standard-normal-pdf standard-normal-cdf standard-normal-inv
	   exponential-pdf exponential-cdf exponential-inv
	   gamma-pdf gamma-cdf gamma-inv
	   beta-pdf beta-cdf beta-inv
	   chisquare-pdf chisquare-cdf chisquare-inv
	   t-pdf t-cdf t-inv
	   poisson-pdf2 poisson-cdf2 poisson-inv2
	   binomial-pdf2 binomial-cdf2 binomial-inv2
	   )
  :re-export (poisson-pdf poisson-cdf poisson-inv
	      binomial-pdf binomial-cdf binomial-inv))

;;; Utilities

(define eps (expt 0.5 47))

(define epss (sqrt eps))

(define (cdf-inv cdf pdf y0 x)
  (let loop ((y0 y0)
	     (y (- y0 (./ (- (cdf y0) x) (pdf y0)))))
    (if (< (max (abs (- y y0))) epss)
	y
	(loop y
	      (- y (./ (- (cdf y) x) (pdf y)))))))

;;; Continuous distributions

(define sqrt2 (sqrt 2.0))

(define k (sqrt (* 2.0 pi)))

(define (standard-normal-pdf x)
  (/ (exp (- (/ (*. x x) 2.0))) k))

(define (standard-normal-cdf x)
  (/ (+ (erf (/ x sqrt2)) 1.0) 2.0))

(define (standard-normal-inv x)
  (* sqrt2 (erfinv (- (* 2.0 x) 1.0))))

(define (exponential-pdf l x)
  (* l (exp (- (* l x)))))

(define (exponential-cdf l x)
  (- 1 (exp (- (* l x)))))

(define (exponential-inv l x)
  (- (/ (log (- 1 x)) l)))

(define (gamma-pdf a b x)
  (./ (.* (.^ b a) (.^ x (- a 1.0)) (exp (- (.* b x))))
      (gamma a)))

(define (gamma-cdf a b x)
  (gammainc (.* b x) a))

(define (gamma-inv a b p) ; *fixme* compare to gamma_inv.m (eps)
  (cdf-inv (lambda (x) (gamma-cdf a b x))
	   (lambda (x) (gamma-pdf a b x))
	   (./ a b)
	   p))

(define (beta-pdf a b x)
  (/ (exp (+ (.* (- a 1.0) (log x))
	     (.* (- b 1.0) (log (- 1.0 x)))))
     (beta a b)))

(define (beta-cdf a b x)
  (betainc x a b))

(define (beta-inv a b p)
  (cdf-inv (lambda (x) (beta-cdf a b x))
	   (lambda (x) (beta-pdf a b x))
	   (./ a (+ a b)) ; *fixme* compare to beta_inv.m (eps)
	   p))

(define half (/ 1 2))

(define (chisquare-pdf f x)
  (gamma-pdf (/ f 2) half x))

(define (chisquare-cdf f x)
  (gamma-cdf (/ f 2) half x))

(define (chisquare-inv f p)
  (gamma-inv (/ f 2) half p))

(define (t-pdf f x)
  (./ (exp (- (/ (.* (+ f 1) (log (+ 1.0 (./ (.* x x) f)))) 2.0)))
      (.* (sqrt f) (beta (/ f 2) half))))

(define (t-cdf f x)
  (- 1.0 (/ (betainc (/ 1.0 (+ 1.0 (/ (.* x x) f))) (/ f 2) half) 2.0)))

(define (t-inv f p)
  (if (>= f 10000)
      (standard-normal-inv p)
      (.* (sign (- p half))
	  (sqrt (.* f
		    (- (/ 1.0
			  (beta-inv (/ f 2) half (* 2.0 (min p (- 1.0 p)))))
		       1.0))))))

;;; Discrete distributions

(define (poisson-pdf2 lda m)
  0)

(define (poisson-cdf2 lda m)
  0)

(define (poisson-inv2 lda p)
  0)

(define (binomial-pdf2 n p m)
  0)

(define (binomial-cdf2 n p m)
  0)

(define (binomial-inv2 n p x)
  0)
