                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

(define-optionals* (unit-step (place scmutils:default-object))
  (if (default-object? place) (set! place 0))
  (lambda (t)
    (if (< t place) 0 1)))

(define-optionals* (unit-boxcar (half-width scmutils:default-object) (place scmutils:default-object))
  (if (default-object? half-width) (set! half-width 1))
  (if (default-object? place) (set! place 0))
  (lambda (t)
    (if (< (abs (- t place)) half-width) 1 0)))

  
                                   

               
                   
        
         

                                        

                        
    
  

(define-optionals* (ramp (slope scmutils:default-object) (place scmutils:default-object))
  (if (default-object? slope) (set! slope 1))
  (if (default-object? place) (set! place 0))
  (lambda (t)
    (* slope (- t place))))

;;; peak of height 1 at x1; zero and all derivs zero at x0, x2.

(define (general-bump x0 x1 x2)			
  (let* ((a 1)
	 (b (* (square (/ (- x2 x1) (- x1 x0))) a))
         (g (lambda (x)
              (exp (- (+ (/ a (- x x0)) (/ b (- x2 x))))))))
    (let ((g1 (g x1)))
      (lambda (x)
	(cond ((<= x x0) 0)
	      ((<= x2 x) 0)
	      (else (/ (g x) g1)))))))

(define (sigfun:unit-impulse span)
  (let* ((minx (sigfun:min span))
	 (maxx (sigfun:max span))
	 (period (- maxx minx))
	 (height (/ *nsamples* period)))
    (sigfun:make (circular-interpolate
		  (generate-list *nsamples*
				 (lambda (i)
				   (let ((x (fix:- i (quotient *nsamples* 2))))
				     (if (fix:= 0 x)
					 height
					 0))))
		  span)
		 span)))

(define (sigfun:impulse-train spacing span)
  (let* ((minx (sigfun:min span))
	 (maxx (sigfun:max span))
	 (period (- maxx minx))
	 (height (/ *nsamples* period))
	 (space (* height spacing))
	 (ispace (round->exact space))
         (ns/2 (quotient *nsamples* 2)))
    (assert (= (- space ispace) 0))
    (sigfun:make (circular-interpolate
		  (generate-list *nsamples*
				 (lambda (i)
				   (let ((x (fix:- i ns/2)))
				     (if (fix:= 0 (modulo x ispace))
					 height
					 0))))
		  span)
		 span)))

;;; To specify impulses of given areas at given values in the span.
;;;  specs is a list of lists, each sublist is a position and an area.

(define (sigfun:specified-impulses specs span)
  (let* ((minx (sigfun:min span))
	 (maxx (sigfun:max span))
	 (period (- maxx minx))
         (samples/period-unit (/ *nsamples* period))
         ;; To get unit area in period units
	 (height samples/period-unit) ; of a unit impulse
         (ns/2 (quotient *nsamples* 2))
         (stuff (make-vector *nsamples* 0)))
    (for-each (lambda (spec)
                (let ((x (car spec)) (area (cadr spec)))
                  ;; x is in period units
                  (let ((x-in-samples
                         (round->exact (* x samples/period-unit))))
                    (vector-set! stuff
                                   (+ ns/2 x-in-samples)
                                   (* area height)))))
              specs)
    (sigfun:make (circular-interpolate (vector->list stuff) span)
		 span))  )

  
                                                                      
                                                                       
                                        

                     
           
                                                             
                                         
                   

                           
          

                                                          

             
                                                 
           

                    
                                                                

                                        
                                                         
  

(define (evenly-divides? x y)
  (= (* (round (/ y x)) x) y))
