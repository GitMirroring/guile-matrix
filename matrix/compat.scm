;;;; Copyright (C) 2003 Free Software Foundation, Inc.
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


;;; The following code patches process-define-module if it doesn't
;;; support the define-module option #:replace.
;;;
(if (not (let contains? ((x (procedure-source process-define-module)))
	   (and (pair? x)
		(or (eq? (car x) #:replace)
		    (contains? (car x))
		    (contains? (cdr x))))))
    (begin

      (define (patch-pairs pair key new-pair)
	(cond ((not (pair? pair)) pair)
	      ((eq? (car pair) key) new-pair)
	      (else (cons (patch-pairs (car pair) key new-pair)
			  (patch-pairs (cdr pair) key new-pair)))))

      (define (patch-function! proc-path key new-pair)
	(let ((proc (nested-ref the-root-module proc-path)))
	  (nested-set! the-root-module
		       proc-path
		       (local-eval (patch-pairs (procedure-source proc)
						key new-pair)
				   (procedure-environment proc)))))

      (patch-function! '(app modules guile process-define-module)
		       #:export-syntax
		       '(#:export-syntax #:replace))))
