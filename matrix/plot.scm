;;;; Copyright (C) 2000, 2001, 2002, 2003 Free Software Foundation, Inc.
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

(define-module (math matrix plot)
  :use-module (oop goops)
  :use-module (math matrix)
  :use-module (math constants)
  :use-module (ice-9 popen)
  :export (<figure> port
	    figure current-figure axis plot hold print replot legend graphs
	    clear inhibit? ratio title-label printer
	    held?
	    <graph> new-graphs new-graph
	    n-traces options title? xrange yrange title plot-graph
	    xlabel key title-append!
	    plot-graph type
	    <multiline-graph> units xoffset ymin
	    <continuous-graph>
	    separate
	    )
  )

(define gnuplot-program "gnuplot -noraise")

(define-class <device> ()
  (terminal #:accessor terminal #:init-keyword #:terminal)
  (output #:accessor output #:init-keyword #:output))

(define-class <figure> ()
  (port #:accessor port
	#:init-form (open-output-pipe gnuplot-program))
  (graphs #:accessor graphs #:init-value '())
  (held? #:accessor held? #:init-value #f)
  (inhibit? #:accessor inhibit? #:init-value #f)
  (legend? #:accessor legend? #:init-value #f)
  (xrange #:accessor xrange #:init-value #f)
  (yrange #:accessor yrange #:init-value #f)
  (ratio #:accessor ratio #:init-value #f)
  (title-label #:accessor title-label #:init-value #f)
  (xlabel #:accessor xlabel #:init-value #f)
  (key #:accessor key #:init-value #f)
  )

(define *current-figure* #f)

(define *current-device* (make <device> #:terminal "x11" #:output #f))

(define *current-printer* (getenv "PRINTER"))

(define-method (figure)
  (let ((fig (make <figure>)))
    (set! *current-figure* fig)
    fig))

(define-method (figure (fig <figure>))
  (set! *current-figure* fig))

(define (current-figure)
  (or *current-figure*
      (figure)))

(define-accessor printer)

(define-method (printer)
  *current-printer*)

(define-method ((setter printer) printer-name)
  (set! *current-printer* printer-name))

(define-method (print . options)
  (let ((tmp (tmpnam))
	(printer (or (get-keyword #:printer options #f)
		     *current-printer*)))
    (apply print tmp options)
    (system (string-append "lpr "
			   (if printer
			       (string-append "-P" printer " ")
			       "")
			   tmp))
    (delete-file tmp)))

(define-method (print (file <string>) . options)
  (let* ((old-device #f)
	 (color? (get-keyword #:color options #t))
	 (fig? (get-keyword #:fig options #f))
	 (device (make <device>
		   #:terminal (if fig?
				  (if color?
				      "fig color big"
				      "fig big")
				  (if color?
				      "postscript eps color 22"
				      "postscript eps 22"))
		   #:output file)))
    (dynamic-wind
	(lambda ()
	  (set! old-device *current-device*)
	  (set! *current-device* device))
	(lambda ()
	  (replot))
	(lambda ()
	  (set! *current-device* old-device)))))

(define-method (axis xmin xmax ymin ymax)
  (let ((fig (current-figure)))
    (set! (xrange fig) (list xmin xmax))
    (set! (yrange fig) (list ymin ymax))
    (replot fig)))

(define-method (xrange (b <boolean>))
  (xrange (current-figure) b))

(define-method (xrange (min <number>) (max <number>))
  (xrange (current-figure) min max))

(define-method (xrange (fig <figure>) (b <boolean>))
  (set! (xrange fig) b)
  (replot))

(define-method (xrange (fig <figure>) (min <number>) (max <number>))
  (set! (xrange fig) (list min max))
  (replot))

(define-method (yrange (b <boolean>))
  (yrange (current-figure) b))

(define-method (yrange (min <number>) (max <number>))
  (yrange (current-figure) min max))

(define-method (yrange (fig <figure>) (b <boolean>))
  (set! (yrange fig) b)
  (replot))

(define-method (yrange (fig <figure>) (min <number>) (max <number>))
  (set! (yrange fig) (list min max))
  (replot))

(define-method (title (fig <figure>) (t <string>))
  (set! (title-label fig) t)
  (replot))

(define-method (title (fig <figure>) (b <boolean>))
  (if (not b)
      (set! (title-label fig) b))
  (replot))

(define-method (title-append! (fig <figure>) (suffix <string>))
  (set! (title-label fig)
	(string-append (title-label fig) suffix))
  (replot))

(define-method (xlabel x)
  (xlabel (current-figure) x))

(define-method (xlabel (fig <figure>) (t <string>))
  (set! (xlabel fig) t)
  (replot))

(define-method (xlabel (fig <figure>) (b <boolean>))
  (if (not b)
      (set! (xlabel fig) b))
  (replot))

(define-method (key x)
  (key (current-figure) x))

(define-method (key (fig <figure>) (t <string>))
  (set! (key fig) t)
  (replot))

(define-method (key (fig <figure>) (b <boolean>))
  (if (not b)
      (set! (key fig) b))
  (replot))

(define-method (title (t <string>))
  (title (current-figure) t))

(define-method (title (b <boolean>))
  (title (current-figure) b))

(define-method (title-append! (suffix <string>))
  (title-append! (current-figure) suffix))

(define-method (hold)
  (hold (current-figure)))

(define-method (hold (fig <figure>))
  (if (held? fig)
      (begin
	(set! (held? fig) #f)
	(display "Plot released\n"))
      (begin
	(set! (held? fig) #t)
	(display "Plot held\n"))))

(define-class <graph> ()
  (n-traces #:accessor n-traces #:init-keyword #:n-traces)
  (options #:accessor options #:init-value "with lines" #:init-keyword #:options)
  (title? #:accessor title? #:init-keyword #:title?)
  (title #:accessor title #:init-value #f)
  (type #:accessor type #:init-keyword #:type #:init-value #f)
  )

(define-method (new-graphs (fig <figure>) gs)
  (if (not (held? fig))
      (set! (graphs fig) '()))
  (set! (graphs fig)
	(append! (graphs fig) gs))
  (replot fig))

(define-method (new-graphs gs)
  (new-graphs (current-figure) gs))

(define (new-graph g)
  (new-graphs (list g)))

(define-class <multiline-graph> (<graph>)
  (units #:accessor units #:init-keyword #:units)
  (xoffset #:accessor xoffset #:init-keyword #:xoffset #:init-value 0.0)
  (ymin #:accessor ymin #:init-keyword #:ymin #:init-value 0.0))

(define-method (initialize (g <multiline-graph>) initargs)
  (next-method)
  (set! (n-traces g) (length (units g)))
  (if (not (slot-bound? g 'options))
      (set! (options g)
	    (if (type g)
		(string-append "with lines " (number->string (type g)))
		"with lines")))
  )

(define-class <continuous-graph> (<graph>)
  (xdata #:accessor xdata #:init-keyword #:xdata)
  (ydata #:accessor ydata #:init-keyword #:ydata)
  (inc #:accessor inc #:init-value 1 #:init-keyword #:inc)
  )

(define-method (plot-graph (g <continuous-graph>) (fig <figure>))
  (let ((port (port fig))
	(x (xdata g))
	(y (ydata g))
	(inc (inc g)))
    (let ((n (rows y)))
      (do ((i 0 (+ i inc)))
	  ((>= i (n-traces g)))
	(case inc
	  ((1)
	   (do ((j 0 (+ j 1)))
	       ((= j n))
	     (if (not (= (y j i) infinity))
		 (begin
		   (display (x j 0) port)
		   (display #\space port)
		   (display (y j i) port)))
	     (newline port))
	   (display "e\n" port))
	  ((2)
	   (do ((j 0 (+ j 1)))
	       ((= j n))
	     (if (not (= (y j i) infinity))
		 (begin
		   (display (x j 0) port)
		   (display #\space port)
		   (display (y j i) port)
		   (display #\space port)
		   (display (y j (+ 1 i)) port)))
	     (newline port))
	   (display "e\n" port)))))))

(define-method (legend x)
  (legend (current-figure) x))

(define-method (legend (fig <figure>) (name <string>))
  (legend fig (list name)))

(define-method (legend (fig <figure>) (ls <pair>))
  (let loop ((graphs (graphs fig))
	     (titles ls))
    (cond ((null? graphs) *unspecified*)
	  ((title? (car graphs)) 
	   (set! (title (car graphs)) (car titles))
	   (loop (cdr graphs) (cdr titles)))
	  (else (loop (cdr graphs) titles))))
  (set! (legend? fig) #t)
  (replot))

(define-method (legend (fig <figure>) (b <boolean>))
  (set! (legend? (current-figure)) b)
  (replot))

(define-method (plot (x <matrix>))
  (plot (.. 1 (rows x)) x))

(define-method (plot (x <matrix>) (flag <symbol>))
  (plot (.. 1 (rows x))
	x
	(if (eq? flag 'errorbars)
	    2
	    1)))

(define-method (plot x y . options)
  (apply plot x y 1 options))

(define-method (plot (x <range>) y (inc <integer>) . options)
  (apply plot (range->matrix x) y inc options))

(define-method (plot x (y <range>) (inc <integer>) . options)
  (apply plot x (range->matrix y) inc options))

(define-method (plot (x <matrix>) (y <matrix>) (inc <integer>) . options)
  (let ((fig (current-figure))
	(n-traces (/ (cols y) inc))
	(options (get-keyword #:options options "with lines"))
	(extra (get-keyword #:extra options '()))
	(title (get-keyword #:title options #f)))
    (set! (title-label fig) title)
    (new-graphs fig
		(cons (make <continuous-graph>
			#:n-traces n-traces
			#:xdata x
			#:ydata y
			#:inc inc
			#:options options
			#:title? #t)
		      (if (= inc 2)
			  (cons (make <continuous-graph>
				  #:n-traces n-traces
				  #:xdata x
				  #:ydata y
				  #:inc inc
				  #:options "with errorbars"
				  #:title? #f)
				extra)
			  extra)))))

(define-method (start-plot (fig <figure>))
  (format (port fig) "set terminal ~A\n" (terminal *current-device*))
  (if (output *current-device*)
      (format (port fig) "set output \"~A\"\n" (output *current-device*))
      (format (port fig) "set output\n"))
  (if (ratio fig)
      (format (port fig) "set size ratio ~A\n" (ratio fig))
      (display "set size noratio\n" (port fig)))
  (if (xrange fig)
      (apply format (port fig) "set xrange [~A:~A]\n" (xrange fig))
      (display "set autoscale x\n" (port fig)))
  (if (yrange fig)
      (apply format (port fig) "set yrange [~A:~A]\n" (yrange fig))
      (display "set autoscale y\n" (port fig)))
  (if (title-label fig)
      (format (port fig) "set tmargin 2\nset label 1 \"~A\" at graph ~A,1.05\n"
	      (title-label fig)
	      (- 0.5 (* ;; 0.0052
		      0.0065
		      (string-length (title-label fig))))
	      )
      (display "set tmargin\nset nolabel\n" (port fig)))
  (if (xlabel fig)
      (format (port fig) "set xlabel \"~A\"\n"
	      (xlabel fig)))
  (if (key fig)
      (format (port fig) "set key ~A\n"
	      (key fig)))
  (display "plot" (port fig))
  (let ((first? #t))
    (for-each (lambda (g)
		(do ((i 0 (+ 1 i)))
		    ((= i (n-traces g)))
		  (if first?
		      (set! first? #f)
		      (display ", " (port fig)))
		  (display " '-'" (port fig))
		  (cond ((or (not (legend? fig))
			     (not (title? g)))
			 (display " notitle" (port fig)))
			((title g)
			 (format (port fig)
				 " title \"~A\""
				 (list-ref (title g) i))))
		  (display #\space (port fig))
		  (display (options g) (port fig)))
		)
	      (graphs fig)))
  (newline (port fig)))

(define-method (clear)
  (clear (current-figure)))

(define-method (clear (fig <figure>))
  (set! (graphs fig) '()))

(define-method (replot)
  (replot (current-figure)))

(define-method (replot (fig <figure>))
  (if (not (inhibit? fig))
      (begin
	(start-plot fig)
	(for-each (lambda (g)
		    (plot-graph g fig))
		  (graphs fig))))
  )

(define-method (separate (m <matrix>))
  (let* ((h (max (- (scalar-map-cols max m) (scalar-map-cols min m))))
	 (y (- h)))
    (map-cols (lambda (m)
		(set! y (+ y h))
		(+ m y))
	      m)))
