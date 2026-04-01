                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;(load '("fft" "dft" "sigfun" "fourier" "signals" "useful" "show"))

(make-scope 7)

(define x1
  (sigfun:make (lambda (t) (sin (* 2 pi 1/2 t)))
	       (sigfun:make-span -20 20)))

(plot-trace 1 x1 #t)
;Value: (1 (-20. 20. -1. 1.))

(define s1
  (time-function->signal x1))

(define f1
  (signal->frequency-function s1))

(plot-trace 2 (magnitude f1))
;Value: (2 (-12.8 12.8 0. 20.))

(plot-trace 3 (angle f1))
;Value: (3 (-12.8 12.8 -2.3514599762025243 3.141592653589793))
;;; Hmmm... What we are seeing is the roundoff values of the
;;;  angle, where the magnitude is close to zero are dominant.

;;; The roundoff is insignificant where the magnitude is big:
((magnitude f1) 0.5)
;Value: 20.

((angle f1) 0.5)
;Value: 1.5707963267948966

((angle f1) -0.5)
;Value: -1.5707963267948966

;;; Indeed, relaxing the roundoff clipping gets a nicer picture:
(fluid-let ((heuristic-rounding-tiny 1e-14))
  (define x1
    (sigfun:make (lambda (t) (sin (* 2 pi 1/2 t)))
		 (sigfun:make-span -20 20)))
  (define s1 (time-function->signal x1))
  (define f1 (signal->frequency-function s1))
  (plot-trace 3 (angle f1)))
;Value:(3 (-12.8 12.8 -1.5707963267948966 1.5707963267948966))


(define unit-boxcar (lambda (half-width) (lambda (t)
  (if (< (abs t) half-width) 1 0))))

(define x2
  (sigfun:make (unit-boxcar 3)
	       (sigfun:make-span -20 20)))

(plot-trace 4 x2 #t)
;Value: (4 (-20. 20. 0 1))

(plot-trace 5
	    (magnitude (signal->frequency-function
			(time-function->signal x2)))
	    #t)
;Value: (5 (-12.8 12.8 0. 5.9765625))

(define p1 (time-function->signal x2))

(define x1*x2 (* x1 x2))

(plot-trace 6 x1*x2 #t)
;Value: (6 (-20. 20. -1. 1.))

(plot-trace 7
	    (imag-part (signal->frequency-function
			(time-function->signal x1*x2)))
	    #t)
;Value: (7 (-12.8 12.8 -3.0000188527905056 3.0000188527905056))

(flush-scope)