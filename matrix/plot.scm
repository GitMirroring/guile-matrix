;;;; Copyright (C) 2000, 2001, 2002, 2003, 2005, 2006 Free Software Foundation, Inc.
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
  :use-module (oop goops composite-slot)
  :use-module (math matrix)
  :use-module (math constants)
  :use-module (ice-9 popen)
  :use-module (srfi srfi-1)
  :export (<figure> plots port inhibit?
	    figure current-figure axis plot hold print replot legend
	    <plot> graphs x-coord y-coord x-size y-size ratio title-label
	    clear printer
	    held?
	    current-plot subplot
	    <graph> new-graphs new-graph
	    n-traces options title? xrange yrange title
	    xlabel key title-append!
	    start-plot plot-graph type
	    <multiline-graph> units xoffset ymin
	    <continuous-graph>
	    separate
	    call-with-deferred-plot with-deferred-plot
	    <splot> image
	    )
  )

(define format simple-format)

(define gnuplot-program "gnuplot -noraise")
(define mkfifo-program "mkfifo")

;;; Device

(define-class <device> ()
  (terminal #:accessor terminal #:init-keyword #:terminal)
  (output #:accessor output #:init-keyword #:output)
  (x-offset #:accessor x-offset #:init-keyword #:x-offset #:init-value 0.0)
  (y-offset #:accessor y-offset #:init-keyword #:y-offset #:init-value 0.0)
  (x-scale #:accessor x-scale #:init-keyword #:x-scale #:init-value 1.0)
  (y-scale #:accessor y-scale #:init-keyword #:y-scale #:init-value 1.0)
  (x-max #:accessor x-max #:init-keyword #:x-max #:init-value #f)
  (y-max #:accessor y-max #:init-keyword #:y-max #:init-value #f)
  (real-x-offset #:accessor real-x-offset)
  (real-y-offset #:accessor real-y-offset)
  (real-x-scale #:accessor real-x-scale)
  (real-y-scale #:accessor real-y-scale)
  )

(define *current-device* (make <device> #:terminal "x11" #:output #f))

;;; Figure

(define-class <figure> ()
  (plots #:accessor plots)
  (current-plot #:accessor current-plot)
  (port #:accessor port
	#:init-form (open-output-pipe gnuplot-program))
  (inhibit? #:accessor inhibit? #:init-value #f)
  )

(define *current-figure* #f)

(define-accessor figure)

(define-method (figure)
  (let* ((fig (make <figure>))
	 (plot (make <plot> #:figure fig)))
    (set! (plots fig) (list plot))
    (set! (current-plot fig) plot)
    (set! *current-figure* fig)
    fig))

(define-method (figure (fig <figure>))
  (set! *current-figure* fig))

(define (current-figure)
  (or *current-figure*
      (figure)))

;;; Printer

(define-accessor printer)

(define *current-printer* (getenv "PRINTER"))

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
	 (png? (get-keyword #:png options #f))
	 (device (make <device>
		   #:terminal (cond (png? "png")
				    (fig?
				     (if color?
					 "fig color big"
					 "fig big"))
				    (color?
				     "postscript eps color 22")
				    (else "postscript eps 22"))
		   #:x-offset 0.0
		   #:x-scale 1.5
		   #:y-scale 1.5
		   #:x-max 1.5
		   #:y-max 2.9
		   #:output file)))
    (dynamic-wind
	(lambda ()
	  (set! old-device *current-device*)
	  (set! *current-device* device))
	(lambda ()
	  (replot))
	(lambda ()
	  (set! *current-device* old-device)))))

;;; Plot

(define-class <plot> ()
  (figure #:accessor figure #:init-keyword #:figure)
  (port #:accessor port #:allocation #:propagated #:propagate-to '(figure))
  (x-coord #:accessor x-coord #:init-keyword #:x-coord #:init-value 0.0)
  (y-coord #:accessor y-coord #:init-keyword #:y-coord #:init-value 0.0)
  (x-size #:accessor x-size #:init-keyword #:x-size #:init-value 1.0)
  (y-size #:accessor y-size #:init-keyword #:y-size #:init-value 1.0)
  (graphs #:accessor graphs #:init-value '())
  (held? #:accessor held? #:init-value #f)
  (legend? #:accessor legend? #:init-value #f)
  (xrange #:accessor xrange #:init-value #f)
  (yrange #:accessor yrange #:init-value #f)
  (ratio #:accessor ratio #:init-value #f)
  (title-label #:accessor title-label #:init-value #f)
  (xlabel #:accessor xlabel #:init-value #f)
  (key #:accessor key #:init-value #f)
  #:metaclass <composite-class>
  )

(define (get-plot fig x y dx dy)
  (find (lambda (plot)
	  (and (= (x-coord plot) x)
	       (= (y-coord plot) y)
	       (= (x-size plot) dx)
	       (= (y-size plot) dy)))
	(plots fig)))

(define (place-plot! fig plot)
  (set! (plots fig)
	(append! (delete plot (plots fig) overlapping?)
		 (list plot))))

(define (overlapping? plot1 plot2)
  (and (< (x-coord plot1) (+ (x-coord plot2) (x-size plot2)))
       (< (x-coord plot2) (+ (x-coord plot1) (x-size plot1)))
       (< (y-coord plot1) (+ (y-coord plot2) (y-size plot2)))
       (< (y-coord plot2) (+ (y-coord plot1) (y-size plot1)))))

(define (ensure-plot type)
  (let* ((fig (current-figure))
	 (plot (current-plot fig)))
    (if (is-a? type plot)
	plot
	(let ((new-plot (make type
			      #:figure fig
			      #:x-coord (x-coord plot)
			      #:y-coord (y-coord plot)
			      #:x-size (x-size plot)
			      #:y-size (y-size plot))))
	  (place-plot! fig new-plot)
	  (set! (current-plot fig) new-plot)
	  new-plot))))

(define-method (current-plot)
  (current-plot (current-figure)))

(define-method (subplot (m <integer>) (n <integer>) (p <integer>))
  (let* ((fig (current-figure))
	 (i (quotient (- p 1) n))
	 (j (remainder (- p 1) n))
	 (dx (/ 1.0 n))
	 (dy (/ 1.0 m))
	 (x (* dx j))
	 (y (* dy (- m i 1))))
    (set! (current-plot fig)
	  (or (get-plot fig x y dx dy)
	      (let ((plot (make <plot>
			    #:figure fig
			    #:x-coord x #:y-coord y
			    #:x-size dx #:y-size dy)))
		(place-plot! fig plot)
		plot)))))

(define-method (x-coord (device <device>) (plot <plot>))
  (+ (real-x-offset device)
     (* (real-x-scale device) (x-coord plot))))

(define-method (y-coord (device <device>) (plot <plot>))
  (+ (real-y-offset device)
     (* (real-y-scale device) (y-coord plot))))

(define-method (x-size (device <device>) (plot <plot>))
  (* (real-x-scale device) (x-size plot)))

(define-method (y-size (device <device>) (plot <plot>))
  (* (real-y-scale device) (y-size plot)))

(define (rescale! device figure)
  (define (scale device-scale device-max plot-size)
    (if (device-max device)
	(let ((size (/ (device-scale device)
		       (fold (lambda (plot size)
			       (min size (plot-size plot)))
			     1.0
			     (plots figure)))))
	  (if (> size (device-max device))
	      (device-max device)
	      size))
	(device-scale device)))
  (let* ((xscale (scale x-scale x-max x-size))
	 (yscale (scale y-scale y-max y-size))
	 (scale (min xscale yscale))
	 (min-aspect (fold (lambda (plot aspect)
			     (min aspect (/ (y-size plot) (x-size plot))))
			   1.0
			   (plots figure)))
	 (max-aspect (fold (lambda (plot aspect)
			     (max aspect (/ (y-size plot) (x-size plot))))
			   0.0
			   (plots figure))))
    (set! (real-x-scale device) (min xscale (max scale (* scale max-aspect))))
    (set! (real-y-scale device) (min yscale (max scale (/ scale min-aspect))))
    (set! (real-x-offset device) (x-offset device))
    (set! (real-y-offset device)
	  (if (y-max device)
	      (+ (y-offset device)
		 (- (y-max device)
		    (real-y-scale device)))
	      (y-offset device))))
  )

(define-method (axis xmin xmax ymin ymax)
  (let ((plot (current-plot)))
    (set! (xrange plot) (list xmin xmax))
    (set! (yrange plot) (list ymin ymax))
    (replot plot)))

(define-method (xrange (b <boolean>))
  (xrange (current-plot) b))

(define-method (xrange (min <number>) (max <number>))
  (xrange (current-plot) min max))

(define-method (xrange (plot <plot>) (b <boolean>))
  (set! (xrange plot) b)
  (replot))

(define-method (xrange (plot <plot>) (min <number>) (max <number>))
  (set! (xrange plot) (list min max))
  (replot))

(define-method (yrange (b <boolean>))
  (yrange (current-plot) b))

(define-method (yrange (min <number>) (max <number>))
  (yrange (current-plot) min max))

(define-method (yrange (plot <plot>) (b <boolean>))
  (set! (yrange plot) b)
  (replot))

(define-method (yrange (plot <plot>) (min <number>) (max <number>))
  (set! (yrange plot) (list min max))
  (replot))

(define-method (title (plot <plot>) (t <string>))
  (set! (title-label plot) t)
  (replot))

(define-method (title (plot <plot>) (b <boolean>))
  (if (not b)
      (set! (title-label plot) b))
  (replot))

(define-method (title-append! (plot <plot>) (suffix <string>))
  (set! (title-label plot)
	(string-append (title-label plot) suffix))
  (replot))

(define-method (xlabel x)
  (xlabel (current-plot) x))

(define-method (xlabel (plot <plot>) (t <string>))
  (set! (xlabel plot) t)
  (replot))

(define-method (xlabel (plot <plot>) (b <boolean>))
  (if (not b)
      (set! (xlabel plot) b))
  (replot))

(define-method (key x)
  (key (current-plot) x))

(define-method (key (plot <plot>) (t <string>))
  (set! (key plot) t)
  (replot))

(define-method (key (plot <plot>) (b <boolean>))
  (if (not b)
      (set! (key plot) b))
  (replot))

(define-method (title (t <string>))
  (title (current-plot) t))

(define-method (title (b <boolean>))
  (title (current-plot) b))

(define-method (title-append! (suffix <string>))
  (title-append! (current-plot) suffix))

(define-method (hold)
  (hold (current-plot)))

(define-method (hold (plot <plot>))
  (if (held? plot)
      (begin
	(set! (held? plot) #f)
	(display "Plot released\n"))
      (begin
	(set! (held? plot) #t)
	(display "Plot held\n"))))

(define-class <graph> ()
  (n-traces #:accessor n-traces #:init-value 1 #:init-keyword #:n-traces)
  (options #:accessor options #:init-value "with lines" #:init-keyword #:options)
  (title? #:accessor title? #:init-keyword #:title?)
  (title #:accessor title #:init-value #f)
  (type #:accessor type #:init-keyword #:type #:init-value #f)
  )

(define-method (new-graphs (plot <plot>) gs)
  (if (not (held? plot))
      (set! (graphs plot) '()))
  (set! (graphs plot)
	(append! (graphs plot) gs))
  (replot plot))

(define-method (new-graphs gs)
  (new-graphs (current-plot) gs))

(define (new-graph g)
  (new-graphs (list g)))

(define-class <multiline-graph> (<graph>)
  (units #:accessor units #:init-keyword #:units)
  (xoffset #:accessor xoffset #:init-keyword #:xoffset #:init-value 0.0)
  (ymin #:accessor ymin #:init-keyword #:ymin #:init-value 0.0))

(define-method (initialize (g <multiline-graph>) initargs)
  (next-method)
  (set! (n-traces g) (length (units g)))
  (if (and (type g)
	   (string=? (options g) "with lines"))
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

(define-method (plot-graph (g <continuous-graph>) (plot <plot>))
  (let ((port (port plot))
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
  (legend (current-plot) x))

(define-method (legend (plot <plot>) (name <string>))
  (legend plot (list name)))

(define-method (legend (plot <plot>) (ls <pair>))
  (let loop ((graphs (graphs plot))
	     (titles ls))
    (cond ((null? graphs) *unspecified*)
	  ((title? (car graphs)) 
	   (set! (title (car graphs)) (car titles))
	   (loop (cdr graphs) (cdr titles)))
	  (else (loop (cdr graphs) titles))))
  (set! (legend? plot) #t)
  (replot))

(define-method (legend (plot <plot>) (b <boolean>))
  (set! (legend? (current-plot)) b)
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
  (let ((plot (ensure-plot <plot>))
	(n-traces (/ (cols y) inc))
	(options (get-keyword #:options options "with lines"))
	(extra (get-keyword #:extra options '()))
	(title (get-keyword #:title options #f)))
    (set! (title-label plot) title)
    (new-graphs plot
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
  (rescale! *current-device* fig)
  (format (port fig) "set terminal ~A\n" (terminal *current-device*))
  ;; set output after terminal
  (if (output *current-device*)
      (format (port fig) "set output \"~A\"\n" (output *current-device*))
      (format (port fig) "set output\n"))
  (format (port fig) "set size ~A,~A\n"
	  (real-x-scale *current-device*)
	  (real-y-scale *current-device*))
  (format (port fig) "set origin ~A,~A\n"
	  (real-x-offset *current-device*)
	  (real-y-offset *current-device*))
  (format (port fig) "set multiplot\n"))

(define-method (end-plot (fig <figure>))
  (format (port fig) "set nomultiplot\n"))

(define-method (plot-prolog (plot <plot>))
  (format (port plot) "set origin ~A,~A\n"
	  (x-coord *current-device* plot)
	  (y-coord *current-device* plot))
  (format (port plot) "set size ~A,~A\n"
	  (x-size *current-device* plot)
	  (y-size *current-device* plot))
  (if (ratio plot)
      (format (port plot) "set size ratio ~A\n" (ratio plot))
      (display "set size noratio\n" (port plot)))
  (if (xrange plot)
      (apply format (port plot) "set xrange [~A:~A]\n" (xrange plot))
      (display "set autoscale x\n" (port plot)))
  (if (yrange plot)
      (apply format (port plot) "set yrange [~A:~A]\n" (yrange plot))
      (display "set autoscale y\n" (port plot)))
  (if (title-label plot)
      (format (port plot) "set tmargin 2\nset label 1 \"~A\" at graph ~A,1.05\n"
	      (title-label plot)
	      (- 0.5 (* ;; 0.0052
		      0.0065
		      (string-length (title-label plot))))
	      )
      (display "set tmargin\nset nolabel\n" (port plot)))
  (if (xlabel plot)
      (format (port plot) "set xlabel \"~A\"\n"
	      (xlabel plot)))
  (if (key plot)
      (format (port plot) "set key ~A\n"
	      (key plot))))

(define-method (start-plot (plot <plot>))
  (display "plot" (port plot))
  (let ((first? #t))
    (for-each (lambda (g)
		(do ((i 0 (+ 1 i)))
		    ((= i (n-traces g)))
		  (if first?
		      (set! first? #f)
		      (display ", " (port plot)))
		  (display " '-'" (port plot))
		  (cond ((or (not (legend? plot))
			     (not (title? g)))
			 (display " notitle" (port plot)))
			((title g)
			 (format (port plot)
				 " title \"~A\""
				 (list-ref (title g) i))))
		  (display #\space (port plot))
		  (display (options g) (port plot)))
		)
	      (graphs plot)))
  (newline (port plot)))

(define-method (clear)
  (clear (current-plot)))

(define-method (clear (plot <plot>))
  (set! (graphs plot) '()))

(define-method (replot)
  (replot (current-figure)))

(define-method (replot (plot <plot>))
  (replot (figure plot)))

(define-method (replot (fig <figure>))
  (if (not (inhibit? fig))
      (begin
	(start-plot fig)
	(for-each (lambda (plot)
		    (plot-prolog plot)
		    (start-plot plot)
		    (for-each (lambda (g)
				(plot-graph g plot))
			      (graphs plot)))
		  (plots fig))
	(end-plot fig))))

(define-method (call-with-deferred-plot thunk (fig <figure>))
  (let ((old-inhibit? #f))
    (dynamic-wind
	(lambda ()
	  (set! old-inhibit? (inhibit? fig))
	  (set! (inhibit? fig) #t))
	thunk
	(lambda ()
	  (set! (inhibit? fig) old-inhibit?))))
  (replot fig))

(define-macro (with-deferred-plot . body)
  `(call-with-deferred-plot (lambda () ,@body) (current-figure)))

(define-method (separate (m <matrix>))
  (let* ((h (max (- (scalar-map-cols max m) (scalar-map-cols min m))))
	 (y (- h)))
    (map-cols (lambda (m)
		(set! y (+ y h))
		(+ m y))
	      m)))

;;; Splot

(define *fifo-name* #f)

(define (fifo-name)
  (or *fifo-name*
      (begin
	(set! *fifo-name* (tmpnam))
	(system (string-append mkfifo-program " " *fifo-name*))
	*fifo-name*)))

(define (make-fifo)
  (open-output-file *fifo-name*))

(define-class <splot> (<plot>))

(define-method (plot-prolog (plot <splot>))
  (next-method)
  (display "set pm3d map corners2color c2\n" (port plot)))

(define-method (start-plot (plot <splot>))
  (display "splot" (port plot))
  (let ((first? #t))
    (for-each (lambda (g)
		(do ((i 0 (+ 1 i)))
		    ((= i (n-traces g)))
		  (if first?
		      (set! first? #f)
		      (display ", " (port plot)))
		  (format (port plot) " '~A' binary" (fifo-name))
		  (cond ((or (not (legend? plot))
			     (not (title? g)))
			 (display " notitle" (port plot)))
			((title g)
			 (format (port plot)
				 " title \"~A\""
				 (list-ref (title g) i))))
		  ;;(display #\space (port plot))
		  ;;(display (options g) (port plot))
		  )
		)
	      (graphs plot)))
  (newline (port plot)))

(define-class <image-graph> (<graph>)
  (zdata #:accessor zdata #:init-keyword #:zdata))

(define-method (plot-graph (g <image-graph>) (plot <splot>))
  (let* ((z (zdata g))
	 (nx (cols z))
	 (ny (rows z))
	 (a (make-typed-array 'f32 0.0 (+ 2 ny) (+ 2 nx)))
	 (d (make-shared-array a (lambda (i j) (list (+ 2 i) (+ 2 j))) ny nx))
	 (fifo (make-fifo)))
    (array-set! a (+ 1 nx) 0 0)
    ;; x
    (do ((i 1 (+ 1 i)))
	((= i (+ 2 nx)))
      (array-set! a (- i 1) 0 i))
    ;; y
    (do ((i 1 (+ 1 i)))
	((= i (+ 2 ny)))
      (array-set! a (- ny i -1) i 0))
    (array-copy! (array z) d)
    (uniform-array-write a fifo)
    (close-output-port fifo)))

(define-method (image (m <matrix>))
  (new-graphs (ensure-plot <splot>)
	      (list (make <image-graph> #:zdata m))))
