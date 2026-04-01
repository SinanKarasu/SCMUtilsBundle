                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Popular filters

;;;   The response functions are the defining squared magnitude
;;;   responses of filters.  To compute the actual pole and zero
;;;   positions and thus the full properties of the filters we need to
;;;   compute the roots of the rational function that fits these
;;;   responses and take only half of them.

;;; The following is useful for working in Hertz.

(define (f->s f) (* +i |2pi| f))

(define (f->omega f) (* |2pi| f))


(define group-delay (lambda (H) (lambda (omega)
  (let* ((z (H omega))
	 (x (real-part z))
	 (y (imag-part z))
	 (r (+ (square x) (square y)))
	 (Hp (derivative H))
	 (dz (Hp omega))
	 (dx (real-part dz))
	 (dy (imag-part dz)))
    (/ (- (* y dx) (* x dy)) r)))))

;;; Butterworth filter

(define Butterworth-response (lambda (omega-cutoff N) (lambda (omega)
  (/ 1
     (+ 1
	(expt (/ omega omega-cutoff) (* 2 N)))))))


(define (Butterworth-poles omega-cutoff n) 
  (let* ((dtheta (/ pi n))
	 (dtheta/2 (/ dtheta 2))
	 (poles
	  (if (even? n)
	      (apply append
		     (map (lambda (i)
			    (list (make-polar omega-cutoff
					      (+ -pi
						 (+ dtheta/2 (* i dtheta))))
				  (make-polar omega-cutoff
					      (- -pi
						 (+ dtheta/2 (* i dtheta))))))

			  (iota (/ n 2))))
	      (cons (- omega-cutoff)	; odd number of poles
		    (apply append
			   (map (lambda (i)
				  (list (make-polar omega-cutoff
						    (+ -pi (* i dtheta)))
					(make-polar omega-cutoff
						    (- -pi (* i dtheta)))))
				(cdr (iota (ceiling->exact (/ n 2))))))))))
    poles))


(define (H-Butterworth omega-cutoff n)
  (let* ((poles (Butterworth-poles omega-cutoff n))
	 (scale (apply * (map magnitude poles))))
    (define (H s)
      (/ scale
	 (apply *
		(map (lambda (sp) (- s sp))
		     poles))))
    H))

   
              

             
                                                                      
                             
        
                                             

             
               
                                                       
                               
        
                                                            
      
             
           
                                                       
                               
        
                                                           

             
                 
                            
                                 
                                    
                  
                                
        
   

;;; Chebyshev filters

(define (Chebyshev-poly n)
  (define (T n)
    (cond ((= n 0) T_0)
	  ((= n 1) T_1)
	  (else
	   (- (* 2 identity (T (- n 1)))
	      (T (- n 2))))))
  (define T_1 identity)
  (define T_0 (constant 1))
  (T n))
    

;;; epsilon=1 ==> 3dB ripple in passband

(define (Chebyshev-response omega-cutoff epsilon n)
  (let ((chebn (Chebyshev-poly n)))
    (define (response omega)
      (/ 1
	 (+ 1 (* (square epsilon)
		 (square (chebn (/ omega omega-cutoff)))))))
    response))



(define (Chebyshev-poles omega-cutoff epsilon n)
  (let* ((beta (/ (asinh (/ 1 epsilon)) n))
	 (xk (sinh beta))
	 (yk (cosh beta)))
    (map (lambda (sp)
	   (make-rectangular
	    (* (real-part sp) xk)
	    (* (imag-part sp) yk)))
	 (Butterworth-poles omega-cutoff n))))


(define (H-Chebyshev omega-cutoff epsilon n)
  (let* ((poles (Chebyshev-poles omega-cutoff epsilon n))
	 (scale
	  (* (/ 1 (sqrt (+ 1 (square epsilon))))
	     (apply * (map magnitude poles)))))
    (define (H s)
      (/ scale
	 (apply *
		(map (lambda (sp) (- s sp))
		     poles))))
    H))

  
             

              

             
                                                                       
                               
        

             
               
                                                        
                                 
        
      
             

              

             
               
                                                        
                                  
                                                               

             
           
                                                        
                                  
                                                             

             
                               
                                                        
                                  
                                                            

             
                 
                            
                                  
                                    
                  
                                   
                                                               
  

