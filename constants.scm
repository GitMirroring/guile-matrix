;;;; Copyright (C) 2000, 2002, 2005 Free Software Foundation, Inc.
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

(define-module (math constants)
  :export (not-a-number
	   positive-infinity positive-infinity?
	   negative-infinity negative-infinity?
	   infinity infinity?
	   pi eps))

(load-extension "libguile-math-constants" "scm_init_math_constants")

(define (positive-infinity? x)
  (eqv? x positive-infinity))

(define (negative-infinity? x)
  (eqv? x negative-infinity))

(define infinity positive-infinity)

(define infinity? positive-infinity?)

(define eps 2.2204e-16)
