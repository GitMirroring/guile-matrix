;;;; Copyright (C) 2002 Free Software Foundation, Inc.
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
  :use-module (math fftw)
  :use-module (oop goops)
  :export (power-spectrum band-pass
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
