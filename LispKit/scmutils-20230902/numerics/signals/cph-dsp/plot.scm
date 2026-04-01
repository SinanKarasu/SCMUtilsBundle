                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; -*-Scheme-*-
;;;
;;; $Id: plot.scm,v 1.3 1998/06/09 03:43:42 cph Exp $
;;;
;;; Copyright (c) 1993-98 Massachusetts Institute of Technology
;;;
;;; This material was developed by the Scheme project at the
;;; Massachusetts Institute of Technology, Department of Electrical
;;; Engineering and Computer Science.  Permission to copy this
;;; software, to redistribute it, and to use it for any purpose is
;;; granted, subject to the following restrictions and understandings.
;;;
;;; 1. Any copy made of this software must include this copyright
;;; notice in full.
;;;
;;; 2. Users of this software agree to make their best efforts (a) to
;;; return to the MIT Scheme project any improvements or extensions
;;; that they make, so that these may be included in future releases;
;;; and (b) to inform MIT of noteworthy uses of this software.
;;;
;;; 3. All materials developed as a consequence of the use of this
;;; software shall duly acknowledge such use, in accordance with the
;;; usual standards of acknowledging credit in academic research.
;;;
;;; 4. MIT has made no warrantee or representation that the operation
;;; of this software will be error-free, and MIT is under no
;;; obligation to provide any services, by way of maintenance, update,
;;; or otherwise.
;;;
;;; 5. In conjunction with products arising from the use of this
;;; material, there shall be no use of the name of the Massachusetts
;;; Institute of Technology nor of any adaptation thereof in any
;;; advertising, promotional, or sales literature without prior
;;; written consent from MIT in each case.

;;;; Impulse- and Frequency-Response Plotting

;; [scmutils-lispkit] stripped MIT declare form

(define-optionals* (plot-impulse-response impulse-response (marks scmutils:default-object) (device scmutils:default-object))
  (plot-log-frequency-response
   (plot-response-map impulse-response
     (lambda (impulse-response)
       (magnitude-squared->log-magnitude!
	(fft-results->magnitude-squared!
	 (halve-fft-results!
	  (flo:real-fft
	   impulse-response
	   (and (fix:< (flo:vector-length impulse-response) 1024)
		1024)))))))
   (if (default-object? marks) #f marks)
   (if (default-object? device) #f device)))

(define-optionals* (plot-frequency-response frequency-response (marks scmutils:default-object) (device scmutils:default-object))
  (plot-log-frequency-response
   (plot-response-map frequency-response
     (lambda (frequency-response)
       (flo:vector-map frequency-response
		       (lambda (x)
			 (if (= x 0)
			     -100.
			     (|10log10| (* x x)))))))
   (if (default-object? marks) #f marks)
   (if (default-object? device) #f device)))

(define plot-y-min #f)
(define plot-y-max #f)

(define-optionals* (plot-log-frequency-response responses (marks scmutils:default-object) (device scmutils:default-object))
  (let ((responses (plot-response-map responses identity-procedure))
	(marks (if (or (default-object? marks) (not marks)) '() marks))
	(device (get-plotting-device (if (default-object? device) #f device))))
    (let ((xl 0)
	  (xu pi)
	  (yl (flo:vector-ref (car responses) 0))
	  (yu (flo:vector-ref (car responses) 0)))
      (for-each (lambda (response)
		  (let ((l (flo:vector-length response)))
		    (do ((i 0 (fix:+ i 1)))
			((fix:= i l))
		      (cond ((> (flo:vector-ref response i) yu)
			     (set! yu (flo:vector-ref response i)))
			    ((< (flo:vector-ref response i) yl)
			     (set! yl (flo:vector-ref response i)))))))
		responses)
      (set! yl (* (floor (/ yl 10.)) 10.))
      (set! yu (* (ceiling (/ yu 10.)) 10.))
      (if plot-y-min (set! yl plot-y-min))
      (if plot-y-max (set! yu plot-y-max))
      (graphics-clear device)
      (graphics-set-coordinate-limits device xl yl xu yu)
      (if (graphics-operation device 'COLOR?)
	  (graphics-operation device 'SET-FOREGROUND-COLOR "green")
	  (graphics-set-line-style device 2))
      (let ((yd (plot-floor-10 (round (/ (- yu yl) 10)))))
	(do ((y yl (+ y yd)))
	    ((>= y yu))
	  (if (> y yl)
	      (graphics-draw-line device xl y xu y))
	  (graphics-draw-text device xl y
			      (number->string (inexact->exact y)))))
      (if (not (graphics-operation device 'COLOR?))
	  (graphics-set-line-style device 0))
      (if (not (null? marks))
	  (begin
	    (graphics-set-coordinate-limits device xl yl xu yu)
	    (for-each
	     (let* ((y-delta 1)
		    (x-delta (/ (* y-delta pi) (- yu yl))))
	       (lambda (mark)
		 (let ((x (car mark)) (y (cdr mark)))
		   (graphics-draw-line device
				       (- x x-delta) (- y y-delta)
				       (+ x x-delta) (+ y y-delta))
		   (graphics-draw-line device
				       (- x x-delta) (+ y y-delta)
				       (+ x x-delta) (- y y-delta)))))
	     marks)))
      (if (graphics-operation device 'COLOR?)
	  (graphics-operation device 'SET-FOREGROUND-COLOR "red"))
      (for-each (lambda (response)
		  (let ((l (flo:vector-length response)))
		    (graphics-set-coordinate-limits device 0 yl (- l 1) yu)
		    (graphics-move-cursor device
					  0
					  (flo:vector-ref response 0))
		    (do ((i 1 (fix:+ i 1)))
			((fix:= i l))
		      (graphics-drag-cursor device
					    i
					    (flo:vector-ref response i)))))
		responses)
      (graphics-flush device))))

(define (plot-response-map response procedure)
  (let ((do-it
	 (lambda (response)
	   (procedure (if (vector? response)
			  (vector->flonum-vector response)
			  response)))))
    (if (list? response)
	(map do-it response)
	(list (do-it response)))))

(define plot-floor-10
  (let ((l2 (log10 2))
	(l5 (log10 5)))
    (lambda (x)
      (round
       (let ((lx (log10 x)))
	 (let ((flx (floor lx)))
	   (expt 10
		 (+ (let ((d0 (- lx flx)))
		      (cond ((< d0 l2) 0.)
			    ((< d0 l5) l2)
			    (else l5)))
		    flx))))))))

(define default-plotting-device #f)

(define (open-plotting-device)
  (let ((device (make-graphics-device #f)))
    (graphics-enable-buffering device)
    (if (not default-plotting-device)
	(set! default-plotting-device device))
    device))

(define-optionals* (close-plotting-device (device scmutils:default-object))
  (let ((device
	 (if (or (default-object? device) (not device))
	     default-plotting-device
	     device)))
    (graphics-close device)
    (if (eq? device default-plotting-device)
	(set! default-plotting-device #f))
    unspecific))

(define-optionals* (get-plotting-device (device scmutils:default-object))
  (if (or (default-object? device) (not device))
      (or default-plotting-device (open-plotting-device))
      device))

(define-optionals* (plot-time-response responses (device scmutils:default-object))
  (let ((responses (plot-response-map responses identity-procedure))
	(device (get-plotting-device (if (default-object? device) #f device))))
    (let ((xl 0)
	  (xu (- (apply max (map flo:vector-length responses)) 1))
	  (yl (flo:vector-ref (car responses) 0))
	  (yu (flo:vector-ref (car responses) 0)))
      (for-each (lambda (response)
		  (let ((l (flo:vector-length response)))
		    (do ((i 0 (fix:+ i 1)))
			((fix:= i l))
		      (cond ((> (flo:vector-ref response i) yu)
			     (set! yu (flo:vector-ref response i)))
			    ((< (flo:vector-ref response i) yl)
			     (set! yl (flo:vector-ref response i)))))))
		responses)
      (if plot-y-min (set! yl plot-y-min))
      (if plot-y-max (set! yu plot-y-max))
      (graphics-clear device)
      (graphics-set-coordinate-limits device xl yl xu yu)
        
                                             
                                                             
                                                  
                                     
                    
                                          
                                             
                                                           
        
      (for-each
       (lambda (response)
	 (let ((l (flo:vector-length response)))
	   (graphics-move-cursor device
				 0
				 (flo:vector-ref response 0))
	   (do ((i 1 (fix:+ i 1)))
	       ((fix:= i l))
	     (graphics-drag-cursor device
				   i
				   (flo:vector-ref response (fix:- i 1)))
	     (graphics-drag-cursor device
				   i
				   (flo:vector-ref response i)))))
       responses)
      (graphics-flush device))))

  
                                            
                                 
                                 
                                        
                                       
                                          
                                 
              
                             
                
                            
                            
             
               
            

                                                            
                        
                                                    
                 
                                                
                                      
                              
                        
                                
                         
                      
                                           
                                       
                        
              
                             
                         
                                         
                                          
                       
                                         
                                                    

                                    
              
                                               
                  
                           

                                 
              
                                               
                  
                                 

                     
                         
                         
                                                      

                                    
              
                                               
                 
                                                 
                                       
         
               

                                 
              
                                               
                 
                                                 
                                       
         
               

                                                  
                         
                                                                             
                             
                     
                                                       
                          

                                                           
                         
                                                                         
                             
                     
                                                           
                          

                                                          
                         
                                                                         
                                                                 
                             
                     
                                                            
                          

                                                      
                         
                                                                             
                             
                     
                                                          
                          

                                          
                         
                                                                  
                             
                     
                                                                       
                          
  