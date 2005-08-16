;;;; Copyright (C) 2002, 2005 Free Software Foundation, Inc.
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

(define-module (math filter)
  :use-module (math matrix)
  :use-module (math matrix uarray)
  :use-module (math fftw)
  :use-module (oop goops)
  :export (power-spectrum band-pass
	   fft2 ifft2
	   )
  )

(define-method (power-spectrum (signal <matrix>))
  (let* ((m (rows signal))
	 (m1 (+ 1 (quotient m 2)))
	 (n (cols signal))
	 (z (make-matrix m1 n))
	 (res (make-uniform-vector m1 1e100))
	 (u (make-uniform-vector m 1e100)))
    (do ((i 0 (+ 1 i)))
	((= i n) z)
      (array-copy! (matrix->uniform-vector (signal (..) i)) u)
      (f64vector-power! res u)
      (array-copy! res (matrix->uniform-vector (z (..) i))))))

(define-method (band-pass (signal <matrix>) (from <real>) (to <real>) (rate <real>))
  (let* ((fnyi (quotient (rows signal) 2))
	 (scale (/ fnyi rate)))
    (band-pass signal
	       (inexact->exact (* scale from))
	       (inexact->exact (* scale to)))))

(define-method (band-pass (signal <matrix>) (from <integer>) (to <integer>))
  (let* ((m (rows signal))
	 (n (cols signal))
	 (z (make-matrix m n))
	 (res (make-uniform-vector m 1e100))
	 (u (make-uniform-vector m 1e100)))
    (do ((i 0 (+ 1 i)))
	((= i n) z)
      (array-copy! (matrix->uniform-vector (signal (..) i)) u)
      (f64vector-band-pass! res u from to)
      (array-copy! res (matrix->uniform-vector (z (..) i))))))

(define (fftshift-copy! src dst)
  (let* ((dims (array-dimensions src))
	 (nr (car dims))
	 (nc (cadr dims))
	 (dr (quotient nr 2))
	 (dc (quotient nc 2))
	 (sr (quotient (+ 1 nr) 2))
	 (sc (quotient (+ 1 nc) 2)))
    ;; quadrant 1
    (array-copy! (array:2d-range-ref src sr (- nr 1) 0 (- sc 1))
		 (array:2d-range-ref dst 0 (- dr 1) dc (- nc 1)))
    ;; quadrant 2
    (array-copy! (array:2d-range-ref src sr (- nr 1) sc (- nc 1))
		 (array:2d-range-ref dst 0 (- dr 1) 0 (- dc 1)))
    ;; quadrant 3
    (array-copy! (array:2d-range-ref src 0 (- sr 1) sc (- nc 1))
		 (array:2d-range-ref dst dr (- nr 1) 0 (- dc 1)))
    ;; quadrant 4
    (array-copy! (array:2d-range-ref src 0 (- sr 1) 0 (- sc 1))
		 (array:2d-range-ref dst dr (- nr 1) dc (- nc 1)))))

(define-method (fft2 (m <f64-array-matrix>))
  (fft2 (coerce-c64-array-matrix m)))

(define-method (fft2 (m <c64-array-matrix>))
  (let ((a (make-typed-array 'c64 *unspecified* (rows m) (cols m)))
	(c (make-c64-array-matrix (rows m) (cols m)))) 
    (array-copy! (array m) a)
    (c64-fft2! a)
    (fftshift-copy! a (array c))
    c))

(define-method (ifft2 (m <f64-array-matrix>))
  (ifft2 (coerce-c64-array-matrix m)))

(define-method (ifft2 (m <c64-array-matrix>))
  (let ((c (make-c64-array-matrix (rows m) (cols m)))) 
    (fftshift-copy! (array m) (array c))
    (c64-ifft2! (array c))
    c))
