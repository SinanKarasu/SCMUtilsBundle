                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Fourier transform, approximated as DFT
;; [scmutils-lispkit] stripped MIT declare form

  
                                                          
                                                                      

                                               

                                               

                                               
                                               

                                               
                                               
                                               
  

  
                                                  
                          
                          

                              
                              
  

;;; Today we will just specify the total number of samples.  This can
;;; be changed to any power of two. 

(define *nsamples* #f)

;;; And we can specify the interval of time around zero, we are not
;;; allowing non-symmetric spans. (No shifts today!)

(define (symmetric-span? span)
  (= (- (sigfun:min span)) (sigfun:max span)))

;;; The following global variables are assigned to help in debugging.
;;; They will be reassigned for each transform done.

(define *time-half-width* #f)
(define *time-domain-sampling-interval* #f)

(define *frequency-half-width* #f)
(define *frequency-domain-sampling-interval* #f)

;;; This sets the defaults to DFT standard.

(define (set-nsamples! new)
  (assert (power-of-2? new))
  (set! *nsamples* new)
  (set! *frequency-domain-sampling-interval* 1)
  (set! *frequency-half-width* (/ *nsamples* 2))
  (set! *time-domain-sampling-interval* (/ 1 *nsamples*))
  (set! *time-half-width* 1/2)
  'done)
  
(set-nsamples! 1024)

(define (set-time-period! new)
  (set! *time-half-width* new)
  (set! *time-domain-sampling-interval*
	(/ (* 2 *time-half-width*) *nsamples*))
  (set! *frequency-half-width*
	(/ *nsamples* (* 4 *time-half-width*)))
  (set! *frequency-domain-sampling-interval*
	(/ (* 2 *frequency-half-width*) *nsamples*))
  'done)

(define (set-frequency-period! new)
  (set! *frequency-half-width* new)
  (set! *frequency-domain-sampling-interval*
	(/ (* 2 *frequency-half-width*) *nsamples*))
  (set! *time-half-width*
	(/ *nsamples* (* 4 *frequency-half-width*)))
  (set! *time-domain-sampling-interval*
	(/ (* 2 *time-half-width*) *nsamples*))
  'done)

(define (Fourier-transform f)
  (assert (sigfun? f))
  (assert (symmetric-span? (sigfun:span f)))
  (set-time-period! (sigfun:max (sigfun:span f)))
  (let ((period-span
	 (sigfun:make-span (- *frequency-half-width*)
			   (+ *frequency-half-width*))))
    (sigfun:make (g:* (* 2 *time-half-width*) ;=N*dt (flush 1/N in dft)
		      (circular-interpolate
		       (dft (samples *nsamples*
				     (sigfun:procedure f)
				     *time-half-width*))
		       period-span))
		 period-span)))

(define (inverse-Fourier-transform F)
  (assert (sigfun? F))
  (assert (symmetric-span? (sigfun:span F)))
  (set-frequency-period! (sigfun:max (sigfun:span F)))
  (let ((period-span (sigfun:make-span (- *time-half-width*)
				       (+ *time-half-width*))))
    (sigfun:make (g:* *frequency-domain-sampling-interval*
		      (circular-interpolate
		       (idft (samples *nsamples*
				      (sigfun:procedure F)
				      *frequency-half-width*))
		       period-span))
		 period-span)))

(define (circular-interpolate samples period-span)
  (let* ((nsamples (length samples))
	 (minx (sigfun:min period-span))
	 (maxx (sigfun:max period-span))
	 (period (- maxx minx))
	 (dx (/ period nsamples)))
    (define (interpolation x)
      (let* ((xpos (/ (- x minx) dx))
	     (ixpos (floor->exact xpos))
	     (xoffset (- xpos ixpos))
	     (ilo (modulo ixpos nsamples))
	     (stuff (list-tail samples ilo))
	     (flo (car stuff))
	     (fhi (if (null? (cdr stuff)) (car samples) (cadr stuff))))
	(+ flo (* xoffset (- fhi flo)))))
    interpolation))

  
                

                       
                          
                                       
  

  
                        

              
                             
                         
                             
                                

                                   

                                   
                          
                         

                              
          

                               
         

                                                              
                          

              
                        
                              
                             
                                    

                                   

                              
            

                                    
                         
                         

                                                                
                         
  

(define (time-domain-energy f)
  (assert (sigfun? f))
  (assert (symmetric-span? (sigfun:span f)))
  (set-time-period! (sigfun:max (sigfun:span f)))
  (let ((period-span
	 (sigfun:make-span (- *frequency-half-width*)
			   (+ *frequency-half-width*))))
    (/ (apply +
	      (map (compose square magnitude)
		   (samples *nsamples*
			    (sigfun:procedure f)
			    *time-half-width*)))
       *frequency-half-width*)))

(define (frequency-domain-energy F)
  (assert (sigfun? F))
  (assert (symmetric-span? (sigfun:span F)))
  (set-frequency-period! (sigfun:max (sigfun:span F)))
  (let ((period-span (sigfun:make-span (- *time-half-width*)
				       (+ *time-half-width*))))
    (/ (apply +
	      (map (compose square magnitude)
		   (samples *nsamples*
			    (sigfun:procedure F)
			    *frequency-half-width*)))
       *time-half-width*)))

  
                              
                                   

          
                                                            

                       
                          

                                  

                            
                       
  
