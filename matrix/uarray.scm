;;;; Copyright (C) 2000, 2001, 2002, 2005 Free Software Foundation, Inc.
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

(define-module (math matrix uarray)
  :use-module (math matrix 2d-array)
  )

;;; Low level interface to Guile's uniform arrays

;;; Representation

(define-public array:2d-ref array-ref)

(define-public (array:2d-range-ref a istart istop jstart jstop . incr)
  (let ((iinc 1)
	(jinc 1))
    (if (not (null? incr))
	(begin
	  (set! iinc (car incr))
	  (set! jinc (cadr incr))))
    (make-shared-array a
		       (lambda (ii jj)
			 (list (+ istart (* iinc ii))
			       (+ jstart (* jinc jj))))
		       (+ 1 (quotient (- istop istart) iinc))
		       (+ 1 (quotient (- jstop jstart) jinc)))))

(define (subdivide n dims)
  (let loop ((n n) (dims (reverse dims)) (indices '()))
    (if (null? dims)
	indices
	(loop (quotient n (car dims))
	      (cdr dims)
	      (cons (remainder n (car dims)) indices)))))

(define (make-index-expr formals dims)
  (let loop ((formals (cdr formals)) (dims (cdr dims)) (expr (car formals)))
    (if (null? formals)
	expr
	(loop (cdr formals)
	      (cdr dims)
	      `(+ (* ,(car dims) ,expr) ,(car formals))))))

(define (make-coord-change old-dims new-dims)
  (let ((formals (list-tail '(a b c d e f g h i j) (- 10 (length new-dims)))))
    (local-eval `(lambda ,formals
		   (subdivide ,(make-index-expr formals new-dims)
			      ',old-dims))
		(the-environment))))

(define-public (array:reshape a . dims)
  (apply make-shared-array
	 a
	 (make-coord-change (array-dimensions a) dims)
	 dims))

(define-public array:2d-set! array-set!)

(define-public (array:list->array ls)
  (list->uniform-array 2 1e100 ls))

(define-public (array->uniform-vector a)
  (make-shared-array a (lambda (i) (list i 0)) (car (array-dimensions a))))

(define-public (uniform-vector->array v)
  (make-shared-array v (lambda (i j) (list i)) (uniform-vector-length v) 1))

;;*fixme*
(define-public (vector->array v)
  (let* ((m (if (array? v)
		(car (array-dimensions v))
		(uniform-vector-length v)))
	 (a (array:2d-make m 1)))
    (array-copy! v (make-shared-array a (lambda (i) (list i 0)) m))
    a))

;;; Operations

(define-public array:fill! array-fill!)

(define-public array:copy! array-copy!)

(define-public array:2d-map! array-map!)

(define-public array:2d-index-map! array-index-map!)
