                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Root finding by successive bisection

;; [scmutils-lispkit] stripped MIT declare form

;;; Simple bisection search 
;;;   In IEEE 754 binary floating point I think this will always
;;;   converge to full precision, but I have not proved it.  GJS

(define (bisect-1 f x0 x1)
  (let ((fx0 (f x0)) (fx1 (f x1)))
    (if (> (* fx0 fx1) 0.0)
      (error "root not bounded" x0 xm x1 fx0 fx1))
    (let loop ((x0 x0) (fx0 fx0) (x1 x1) (fx1 fx1))
      (cond ((= fx0 0.0) x0)
	    ((= fx1 0.0) x1)
	    (else
	     (let ((xm (/ (+ x0 x1) 2.0)))
	       (cond ((= x0 xm) x0)
		     ((= x1 xm) x1)
		     (else
		      (let ((fxm (f xm)))
			(if (< (* fx1 fxm) 0.0)
			    (loop xm fxm x1 fx1)
			    (loop x0 fx0 xm fxm)))))))))))
  
                                               

                      
           
              
                   
                             
      
        

                
                 
  
                 
                  
   
                  
                 
                 
                       

  

;;; Simple bisection search 
;;;  terminating when x0 close to x1.

(define (bisect-2 f x0 x1 eps)
  (let loop ((x0 x0) (fx0 (f x0)) (x1 x1) (fx1 (f x1)))
    (if (= fx0 0.0) 
	x0
	(if (= fx1 0.0)
	    x1
	    (if (> (* fx1 fx0) 0.0)
		(error "root not bounded")
		(let ((xm (/ (+ x0 x1) 2.0)))
		  (if (close-enuf? x0 x1 eps)
		      xm
		      (let ((fxm (f xm)))
			(if (< (* fx1 fxm) 0.0)
			    (loop xm fxm x1 fx1)
			    (loop x0 fx0 xm fxm))))))))))
  
               

                      
           
              
                   
                             
      
      
          

                
                 
  
                 
                  
                 
                          
                  
                  
                 
                 
                         
  

;;; Bisection with interpolation

(define (bisect-fp f x0 x1 eps)
  (let loop ((x0 x0) (fx0 (f x0)) (x1 x1) (fx1 (f x1)))
    (if (= fx0 0.0) 
	x0
	(if (= fx1 0.0)
	    x1
	    (if (> (* fx1 fx0) 0.0)
		(error "root not bounded")
		(let ((xm (/ (- (* fx1 x0) (* fx0 x1)) (- fx1 fx0))))
		  (if (close-enuf? x0 x1 eps)
		      xm
		      (let ((fxm (f xm)))
			(if (< (* fx1 fxm) 0.0)
			    (loop xm fxm x1 fx1)
			    (loop x0 fx0 xm fxm))))))))))

  
               

                      
            
              
                   
                             
      
      
          

                
                 
  
   
                  
                     
                     
                                   
                 
                 
                  
                 
                  
                
                        
  

;;; Mixed strategy
;;;   for iterations up to *bisect-break* uses midpoint 
;;;   for iterations after *bisect-break* uses linear interpolation

(define *bisect-break* 60)

(define *bisect-wallp* #f)

(define *bisect-error?* #f)

(define-optionals* (bisect f x0 x1 eps (n-break scmutils:default-object))
  (let ((n-break (if (default-object? n-break) *bisect-break* n-break)))
    (let loop ((x0 x0) (fx0 (f x0)) (x1 x1) (fx1 (f x1)) (iter 0))
      (if *bisect-wallp* (write-line (list x0 x1)))
      (if (= fx0 0.0) 
	  x0
	  (if (= fx1 0.0)
	      x1
	      (if (> (* fx1 fx0) 0.0)
                  (if *bisect-error?*
                      (error "root not bounded")
                      #f)
		  (let ((xm (if (< iter n-break) 
				(/ (+ x0 x1) 2.)
				(/ (- (* fx1 x0) (* fx0 x1)) (- fx1 fx0)))))
		    (if (close-enuf? x0 x1 eps)
			xm
			(let ((fxm (f xm)))
			  (if (< (* fx1 fxm) 0.0)
			      (loop xm fxm x1 fx1 (fix:+ iter 1))
			      (loop x0 fx0 xm fxm (fix:+ iter 1))))))))))))

  
               

                      
         
              
                   
                             
      
      
        
       

                
                 
  
                 
                  
                 
                  
                  
                 
                 
                 
                 
                
                 
                
                 
                 
                 
                 
                 
                 
                  
                 
                 
                  
                  
                          
  

;;; If we don't know anything, it is usually a good idea to 
;;;   break the interval into dx-sized pieces and look for 
;;;   roots in each interval.

(define (find-a-root f x0 x1 dx eps continue failure)
  (define (find x0 x1)
    (if (> (abs (- x0 x1)) dx)
	(let ((f1 (f x1)) (f0 (f x0)))
	  (if (< (* f0 f1) 0)
	      (continue (bisect f x0 x1 eps))
	      (let ((xm (/ (+ x0 x1) 2)))
		(find x0 xm)
		(find xm x1))))
	failure))
  (find x0 x1))


;;; Collect the roots found.

(define (search-for-roots f x0 x1 eps small)
  (define (find-roots x0 x1)
    (let ((f1 (f x1)) (f0 (f x0)))
      (if (< (abs (- x1 x0)) small)
	  (if (< (* f0 f1) 0)
	      (list (bisect f x0 x1 eps))
	      '())
	  (let ((xm (/ (+ x0 x1) 2)))
	    (append (find-roots x0 xm)
		    (find-roots xm x1))))))
  (find-roots x0 x1))
